//! E2E coverage for the Orchestrator "New Workspace" form's path-
//! completion popup behaviour:
//!
//! 1. The dropdown renders inside a bordered box (it used to be bare
//!    overlay rows painted on top of the worktree toggle).
//! 2. Tab accepts the highlighted suggestion into the field.
//! 3. Enter does NOT accept the suggestion — it leaves the typed
//!    text intact and proceeds (matches bash / fish / readline
//!    path-completion conventions). Before the fix, the host's
//!    picker-style smart-key wiring fired the completion list's
//!    activate event on Enter and silently overwrote the field.
//!
//! Each test sets up a workspace with two predictable subdirs
//! (`alpha_dir/` and `alpha_two/`). The Folder field is driven via
//! an absolute path (`<workspace>/al`) so the plugin's
//! `fetchPathCompletions` reads the workspace directly — its
//! `parent = "."` branch for un-slashed inputs would resolve
//! against the cargo-test process cwd, not the harness workspace.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::model::filesystem::Canonical;
use std::fs;
use std::path::{Path, PathBuf};

/// Build a workspace with two `alpha*` subdirs and the orchestrator
/// plugin installed. Returns (tempdir guard, canonicalized
/// workspace path). The path is canonicalized so screen matching
/// is stable on systems where `/tmp` is a symlink (e.g. macOS).
fn set_up_workspace() -> (tempfile::TempDir, PathBuf) {
    fresh::i18n::set_locale("en");

    let temp = tempfile::tempdir().unwrap();
    let workspace = temp.path().canonical().unwrap();

    fs::create_dir(workspace.join("alpha_dir")).unwrap();
    fs::create_dir(workspace.join("alpha_two")).unwrap();

    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");

    (temp, workspace)
}

/// Workspace variant for the "popup with > visible_rows
/// candidates" scenario. Creates 10 `alpha_NN` subdirs so the
/// default-5 popup needs to scroll. Returns workspace path +
/// the sorted candidate-name list so callers can spot-check
/// which entries are visible / hidden in any given scroll
/// position.
fn set_up_workspace_many_alphas() -> (tempfile::TempDir, PathBuf, Vec<String>) {
    fresh::i18n::set_locale("en");

    let temp = tempfile::tempdir().unwrap();
    let workspace = temp.path().canonical().unwrap();

    let mut names: Vec<String> = (0..10).map(|i| format!("alpha_{:02}", i)).collect();
    for n in &names {
        fs::create_dir(workspace.join(n)).unwrap();
    }
    names.sort();

    let plugins_dir = workspace.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");

    (temp, workspace, names)
}

fn wait_for_new_session_command(harness: &mut EditorTestHarness) {
    harness
        .wait_until(|h| {
            let reg = h.editor().command_registry().read().unwrap();
            reg.get_all()
                .iter()
                .any(|c| c.get_localized_name() == "Orchestrator: New Workspace")
        })
        .unwrap();
}

/// The form's frame title. The dialog is `┌ New Workspace ──…`; the
/// palette row that opens it reads `Orchestrator: New Workspace`, so the
/// frame's corner is what tells the two apart.
const FORM_TITLE: &str = "┌ New Workspace";

/// Open the form and put focus in its Folder field — the path field these
/// completion tests drive. (The form itself opens on the prompt, or on the
/// agent when the agent takes none; the Folder field is a few Tab stops
/// on.)
fn open_new_session_form(harness: &mut EditorTestHarness) {
    open_new_session_form_unfocused(harness);
    // The fold's open state is remembered across opens, so a test that ran
    // earlier can leave it open; start every test from the default.
    set_details(harness, false);
    focus_stop(harness, "Folder:");
}

/// Open or close the `Details` fold, whichever state it was left in.
fn set_details(harness: &mut EditorTestHarness, open: bool) {
    if harness.screen_to_string().contains("Hide details") == open {
        return;
    }
    focus_stop(harness, "Details");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Hide details") == open)
        .unwrap();
}

/// Open the form with `terminal` picked (a first launch has no agent), focus
/// on the agent selector.
fn open_new_session_form_unfocused(harness: &mut EditorTestHarness) {
    crate::common::launch_form::open_new_workspace_form(harness);
}

/// Tab until the focused control's line contains `needle`.
fn focus_stop(harness: &mut EditorTestHarness, needle: &str) {
    let mut guard = 0;
    while !harness
        .screen_to_string()
        .lines()
        .any(|l| l.contains('▸') && l.contains(needle))
    {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 30,
            "Tab never reached the {needle:?} stop. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
}

/// Read the bracketed text inside the Folder field from the rendered
/// screen. The field renders as `Folder: [<value>...]`, the value cell on
/// the label's own row. Returns the trimmed value.
fn project_path_field_value(screen: &str) -> String {
    let line = screen
        .lines()
        .find(|l| l.contains("Folder:"))
        .expect("Folder label must appear on screen");
    if let Some(open) = line.find('[') {
        if let Some(close_rel) = line[open + 1..].find(']') {
            return line[open + 1..open + 1 + close_rel].trim().to_string();
        }
    }
    panic!(
        "Could not find [...] field on the Folder row.\nScreen:\n{}",
        screen
    );
}

/// True when the rendered screen shows a completion list box: a `┌─...─┐`
/// top row with nothing but rule in it. A field outside a labeled section
/// drops its candidates in a bordered box of their own, the way a dropdown's
/// option list is drawn; a dialog's own top border carries its title, so it
/// never matches.
pub(crate) fn screen_has_completion_box(screen: &str) -> bool {
    screen.lines().any(|l| {
        let Some(start) = l.find('┌') else {
            return false;
        };
        let rest = &l[start + '┌'.len_utf8()..];
        let run = rest.chars().take_while(|c| *c == '─').count();
        run >= 8 && rest.chars().nth(run) == Some('┐')
    })
}

/// Type `<workspace>/al` into the focused Folder field and
/// wait for the completion dropdown to surface both `alpha_dir/`
/// and `alpha_two/` candidates. Returns the typed prefix so the
/// caller can compare against the field value.
fn type_alpha_prefix_and_wait(
    harness: &mut EditorTestHarness,
    workspace: &std::path::Path,
) -> String {
    let prefix = format!("{}/al", workspace.display());
    harness.type_text(&prefix).unwrap();
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("alpha_dir/") && s.contains("alpha_two/")
        })
        .unwrap();
    prefix
}

/// The host-rendered popup of a field outside a labeled section is a
/// bordered box under the field, drawn like a dropdown's option list — not
/// the section-joined list with its dim `┄` separator, which has no section
/// border here to join.
#[test]
fn completion_popup_renders_as_a_box_under_its_field() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_alpha_prefix_and_wait(&mut harness, &workspace);

    let screen = harness.screen_to_string();
    assert!(
        screen_has_completion_box(&screen),
        "completion popup must render as a bordered `┌─...─┐` box. Screen:\n{}",
        screen,
    );
    assert!(
        !screen.contains('┄'),
        "no section separator without a section. Screen:\n{}",
        screen,
    );
}

/// Tab on an *un-engaged* popup (one the user hasn't stepped into with
/// ↑/↓, so no row is highlighted) does NOT accept — it moves focus to
/// the next field, closing the popup and leaving the typed text intact.
/// (Accepting is `↓`-then-Tab/Enter, or a click — see
/// `down_then_tab_accepts_completion`.) Before the focus-model fix, Tab
/// always fired the completion's accept, so the number of Tabs to reach
/// a button was unpredictable.
#[test]
fn tab_advances_focus_without_accepting_completion() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    let typed = type_alpha_prefix_and_wait(&mut harness, &workspace);

    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    // Popup closes (Tab moved focus); the typed text is untouched —
    // Tab doesn't accept `alpha_dir/` because the user never stepped
    // into the dropdown.
    harness
        .wait_until(|h| !h.screen_to_string().contains("alpha_two/"))
        .unwrap();
    assert_eq!(
        project_path_field_value(&harness.screen_to_string()),
        typed,
        "Tab must leave the typed text intact (it advances focus, it does not accept). \
         Screen:\n{}",
        harness.screen_to_string(),
    );
    // Focus left the Folder field: exactly one `▸` marker is on
    // screen, and it's no longer on the path line.
    let screen = harness.screen_to_string();
    assert_eq!(
        screen.matches('▸').count(),
        1,
        "exactly one control is focused at a time. Screen:\n{}",
        screen,
    );
    let path_line = screen
        .lines()
        .find(|l| l.contains(&typed))
        .expect("project path line present");
    assert!(
        !path_line.contains('▸'),
        "Tab moved focus off Folder field, so its `▸` marker is gone. Line: {:?}",
        path_line,
    );
}

/// `↓` steps into the open dropdown (highlighting a row) and then Tab
/// applies that highlighted candidate into the field — the "accept if
/// engaged" half of Tab's behaviour. Focus stays on the field (the
/// accepted value is left visible/editable), unlike an un-engaged Tab
/// which advances. Mirrors `down_then_enter_accepts_completion`.
#[test]
fn down_then_tab_accepts_completion() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_alpha_prefix_and_wait(&mut harness, &workspace);

    // Step into the dropdown (↓ highlights the top row), then Tab
    // applies it.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();

    let expected = format!("{}/alpha_dir/", workspace.display());
    harness
        .wait_until(|h| project_path_field_value(&h.screen_to_string()) == expected)
        .unwrap();

    // Tab-accept keeps focus on the Folder field (it didn't
    // advance): the `▸` marker is still on the path line.
    let screen = harness.screen_to_string();
    let path_line = screen
        .lines()
        .find(|l| l.contains("alpha_dir/"))
        .expect("project path line present");
    assert!(
        path_line.contains('▸'),
        "Tab-accept should leave focus on the Folder field. Line: {:?}\nScreen:\n{}",
        path_line,
        screen,
    );
}

/// `↓` steps into the open dropdown (highlighting a row) and then
/// Enter accepts the highlighted candidate into the field. Together
/// with `down_then_tab_accepts_completion`, the keyboard accept paths
/// are `↓`-then-Enter and `↓`-then-Tab (plus a click).
#[test]
fn down_then_enter_accepts_completion() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_alpha_prefix_and_wait(&mut harness, &workspace);

    // Step into the dropdown, then accept.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    let expected = format!("{}/alpha_dir/", workspace.display());
    harness
        .wait_until(|h| project_path_field_value(&h.screen_to_string()) == expected)
        .unwrap();
}

/// Enter must NOT accept the highlighted completion. Before the
/// fix, Enter routed through the host's picker-style smart-key
/// wiring and overwrote the field with the highlighted suggestion.
/// After the fix, the form's explicit Enter binding closes the
/// dropdown without accepting and forwards Enter through to the
/// smart-key dispatcher's focus-advance branch — leaving the typed
/// text intact.
#[test]
fn enter_keeps_typed_text_when_completion_open() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    let typed = type_alpha_prefix_and_wait(&mut harness, &workspace);

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Dropdown should close — neither `alpha_dir/` nor `alpha_two/`
    // should remain on screen as suggestions. Wait for that so
    // we're reading a steady state, not the in-flight render.
    harness
        .wait_until(|h| !h.screen_to_string().contains("alpha_two/"))
        .unwrap();

    assert_eq!(
        project_path_field_value(&harness.screen_to_string()),
        typed,
        "Enter must leave the typed text intact (not accept the highlighted suggestion). \
         Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// Type the `<workspace>/alpha_` prefix into Folder field and
/// wait until the popup has surfaced at least the first
/// candidate (`alpha_00/`). With 10 candidates the popup spans
/// `total - visible = 5` extra rows that the user must scroll
/// to reach.
fn type_many_alphas_prefix_and_wait(harness: &mut EditorTestHarness, workspace: &std::path::Path) {
    let prefix = format!("{}/alpha_", workspace.display());
    harness.type_text(&prefix).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("alpha_00/"))
        .unwrap();
}

/// With more candidates than the default visible-rows cap, the
/// popup paints exactly `5` rows + scrollbar — never the whole
/// list. The first batch of `alpha_NN/` directories sits in the
/// window; the tail ones (`alpha_07/` … `alpha_09/`) are
/// off-screen until the user scrolls. This pins the host's
/// fixed visible-rows behaviour against accidental "render all
/// candidates" regressions.
#[test]
fn completion_popup_caps_at_visible_rows() {
    let (_temp, workspace, names) = set_up_workspace_many_alphas();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_many_alphas_prefix_and_wait(&mut harness, &workspace);

    let screen = harness.screen_to_string();
    let visible: Vec<&String> = names
        .iter()
        .filter(|n| screen.contains(&format!("{}/", n)))
        .collect();
    assert_eq!(
        visible.len(),
        5,
        "default `completions_visible_rows = 5` should cap the painted candidates to 5; \
         saw {} on screen ({:?}).\nScreen:\n{}",
        visible.len(),
        visible,
        screen,
    );
    // The first five (`alpha_00` … `alpha_04`) should be the
    // ones in view since the host starts the scroll at 0.
    for n in names.iter().take(5) {
        assert!(
            screen.contains(&format!("{}/", n)),
            "candidate `{}/` should be in the initial window. Screen:\n{}",
            n,
            screen,
        );
    }
}

/// Pressing Down past the bottom of the visible window scrolls
/// the candidate list — earlier candidates fall out the top,
/// later ones (`alpha_07/`, `alpha_08/`, `alpha_09/`) come into
/// view. Verifies the host's auto-scroll-to-keep-selection-in-
/// view path.
#[test]
fn completion_popup_scrolls_with_down_arrow() {
    let (_temp, workspace, _names) = set_up_workspace_many_alphas();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_many_alphas_prefix_and_wait(&mut harness, &workspace);

    // Sanity: tail candidate is off-screen before any Down.
    assert!(
        !harness.screen_to_string().contains("alpha_09/"),
        "precondition: `alpha_09/` must be off-screen before scrolling",
    );

    // Press Down enough times to walk selection to the last candidate.
    // The first `↓` only *steps into* the dropdown (highlighting the top
    // row without moving), so reaching the 10th candidate (index 9) from
    // the top takes one enter-press plus nine moves = ten presses.
    // Auto-scroll should snap the window so `alpha_09/` is visible at the
    // bottom.
    for _ in 0..10 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness
        .wait_until(|h| h.screen_to_string().contains("alpha_09/"))
        .unwrap();

    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("alpha_00/"),
        "after scrolling to the bottom, the first candidate `alpha_00/` should fall \
         off the top of the window. Screen:\n{}",
        screen,
    );
}

/// When the candidate count exceeds the visible-rows cap, the
/// popup paints a scrollbar in the right edge — at minimum, a
/// solid block (`█`) glyph appears somewhere inside the popup
/// area. Pinning this prevents a future "the host stopped
/// drawing the scrollbar" regression that would silently make
/// the popup feel un-scrollable.
#[test]
fn completion_popup_renders_scrollbar_when_overflowing() {
    let (_temp, workspace, _names) = set_up_workspace_many_alphas();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_many_alphas_prefix_and_wait(&mut harness, &workspace);

    let screen = harness.screen_to_string();
    assert!(
        screen.contains('█'),
        "scrollbar thumb glyph `█` should paint when the popup has more \
         candidates than fit visible rows. Screen:\n{}",
        screen,
    );
}

/// The selected candidate's row paints with `popup_selection_bg`
/// across the candidate text, trailing pad and scrollbar column, but
/// the popup's `│` side borders must stay outside the highlight — the
/// right `│` in particular keeps the list box's own ground
/// (`popup_bg`, the ground a dropdown's option list takes), not the
/// selection blue. Regression guard for a bug where the row-level
/// selection style propagated onto the border and it sat on selection
/// blue.
#[test]
fn selection_highlight_does_not_overlap_right_border() {
    let (_temp, workspace, _names) = set_up_workspace_many_alphas();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_many_alphas_prefix_and_wait(&mut harness, &workspace);

    // A freshly surfaced popup paints no highlighted row — Enter still
    // acts on the form. The first `↓` steps into the dropdown and
    // highlights the top row (`alpha_00/`, index 0) without moving the
    // selection off it, so we get a selected row to check the border
    // against.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.tick_and_render().unwrap();

    // `alpha_00/` is the first candidate, now selected after the `↓`
    // stepped into the dropdown (the host keeps `selectedIndex` at 0
    // when first entering the list).
    let (text_col, row) = harness
        .find_text_on_screen("alpha_00/")
        .expect("`alpha_00/` should be visible as the first candidate row");

    // The popup's right `│` is the first one to the right of the selected
    // candidate's text: the list box is exactly as wide as its field, so
    // that is its wall, whatever frames the dialog further out.
    let width = harness.buffer().area.width;
    let right_border_col = (text_col..width)
        .find(|&x| harness.get_cell(x, row).as_deref() == Some("│"))
        .unwrap_or_else(|| {
            panic!(
                "popup right `│` border should be visible on the selected candidate row.\nScreen:\n{}",
                harness.screen_to_string(),
            )
        });

    let (popup_selection_bg, popup_bg) = {
        let theme = harness.editor().theme();
        (theme.popup_selection_bg, theme.popup_bg)
    };
    let border_style = harness
        .get_cell_style(right_border_col, row)
        .expect("right border cell should have a style");

    assert_ne!(
        border_style.bg,
        Some(popup_selection_bg),
        "right `│` border on the selected candidate row must NOT paint with \
         `popup_selection_bg` ({:?}); the selection highlight should stop \
         inside the border, not overlap it. Border cell bg: {:?}.\nScreen:\n{}",
        popup_selection_bg,
        border_style.bg,
        harness.screen_to_string(),
    );
    assert_eq!(
        border_style.bg,
        Some(popup_bg),
        "right `│` border on the selected candidate row should paint on the \
         list box's own ground (`popup_bg` = {:?}), not {:?}.\nScreen:\n{}",
        popup_bg,
        border_style.bg,
        harness.screen_to_string(),
    );

    // Also confirm the cell *inside* the popup's right border
    // (which is either the `█` scrollbar thumb or a pad
    // space, depending on whether the popup overflows) DOES
    // carry the selection bg. Pins the "highlight reads as a
    // single solid block, not truncated at end of text"
    // requirement: the selection should extend all the way to
    // the inside of the border, including the scrollbar
    // column on selected rows.
    let inside_col = right_border_col.saturating_sub(1);
    let inside_style = harness
        .get_cell_style(inside_col, row)
        .expect("inside cell should have a style");
    assert_eq!(
        inside_style.bg,
        Some(popup_selection_bg),
        "selection highlight should extend across the row's interior up to \
         the inside of the right border (including the scrollbar column \
         when present). Cell at col {} ({:?}) bg: {:?}.\nScreen:\n{}",
        inside_col,
        harness.get_cell(inside_col, row),
        inside_style.bg,
        harness.screen_to_string(),
    );
}

/// Completion candidates render left-aligned with the input
/// field's value. The input row's leading chrome is `│ [` —
/// dialog border + section padding + value's `[` bracket —
/// putting the value's first char three columns inside the
/// dialog border. The popup row's leading chrome should match,
/// so the candidate's first char sits directly under the
/// value's first char.
#[test]
fn completion_candidates_left_aligned_with_input_value() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    let prefix = type_alpha_prefix_and_wait(&mut harness, &workspace);
    let _ = prefix;

    // The typed value starts with the workspace path; the candidate
    // popup row begins with the same workspace path followed by
    // `alpha_dir/`. So the workspace path string is the natural
    // anchor on both rows — locating its first occurrence on each
    // gives the column of the first char of the value (input row)
    // and of the candidate text (popup row).
    //
    // We must not anchor on `'/'` here: on Windows the workspace
    // path is rendered as `\\?\C:\...` so the first `/` lands deep
    // inside the path, far past the actual start of the candidate.
    let workspace_str = workspace.display().to_string();
    let screen = harness.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();
    let input_row = lines
        .iter()
        .position(|l| l.contains('[') && l.contains(']') && l.contains(&workspace_str))
        .expect("input row with [<typed path>] should be on screen");
    let popup_row = lines
        .iter()
        .position(|l| l.contains("alpha_dir/") && l.contains(&workspace_str))
        .expect("popup row with `alpha_dir/` should be on screen");

    // Compare *display* columns, not byte offsets: the focus-marker
    // gutter puts a multibyte `▸` (3 bytes, 1 column) ahead of the input
    // value, so a raw `find()` byte offset would diverge from the popup
    // row's even when the two are visually aligned. Counting chars up to
    // the match gives the column (every glyph in the leading chrome —
    // `│`, `▸`, spaces, `[` — is one display column wide).
    let display_col = |line: &str| -> usize {
        let b = line
            .find(&workspace_str)
            .expect("row should contain the workspace path");
        line[..b].chars().count()
    };
    let input_col = display_col(lines[input_row]);
    let popup_col = display_col(lines[popup_row]);

    assert_eq!(
        input_col, popup_col,
        "popup candidate's first column ({}) should match the input value's first column ({}); \
         the candidate text must sit directly under the typed value, not one column to the \
         left of it.\nInput row {}:\n{}\nPopup row {}:\n{}",
        popup_col, input_col, input_row, lines[input_row], popup_row, lines[popup_row],
    );
}

/// After the popup dismisses on Enter and a second Enter advances
/// focus to the next tabbable widget, the plugin's local focus
/// mirror must advance in lockstep with the host. Without this,
/// the plugin still thinks the text input is focused and the
/// next Up/Down walks the *previous* text input's history,
/// silently rewriting its value. This was the user-reported
/// breakage: "after using the popup and pressing enter to visit
/// the checkbox/next field, up/down still modify the input box".
///
/// We verify by typing a marker character after the focus
/// advance and asserting the original input is unchanged. If
/// focus is correctly on the next tabbable, the marker goes
/// elsewhere; if focus is stuck on the original text input, the
/// marker extends its value.
#[test]
fn enter_advance_after_popup_dismiss_moves_plugin_focus_mirror() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    let typed = type_alpha_prefix_and_wait(&mut harness, &workspace);

    // Popup is open. Enter #1 dismisses it (stays on the
    // Folder field text input).
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("alpha_two/"))
        .unwrap();
    assert_eq!(
        project_path_field_value(&harness.screen_to_string()),
        typed,
        "Enter #1 should dismiss the popup without changing the typed text",
    );

    // Enter #2 advances focus to the next tabbable widget.
    // (The worktree checkbox is disabled because the typed
    // `<workspace>/al` path doesn't exist; the focus cycle
    // skips it.)
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();

    // Now type a marker character. If the plugin's focus
    // mirror correctly advanced past Folder field, this char
    // lands somewhere else (Workspace Name's input replaces the
    // placeholder, etc.) and the Folder field value stays at
    // `typed`. If the plugin's mirror is stuck on
    // project_path, the marker extends it.
    harness.type_text("Z").unwrap();
    harness.tick_and_render().unwrap();

    assert_eq!(
        project_path_field_value(&harness.screen_to_string()),
        typed,
        "after Enter-Enter, focus must have advanced past the Folder field \
         text input; a subsequent keystroke must not extend the Folder field \
         value. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// Mouse wheel over the popup scrolls its candidate list — same
/// behaviour the user gets from Down arrow, except the selected
/// index stays put (it's a scroll, not a selection move). Goes
/// directly through `Editor::handle_mouse` since SGR mouse
/// escape sequences sent via `tmux send-keys` get filtered by
/// tmux's pane-input pipeline and never reach crossterm, so
/// interactive tmux verification isn't possible without a real
/// mouse device.
#[test]
fn completion_popup_scrolls_with_mouse_wheel() {
    let (_temp, workspace, _names) = set_up_workspace_many_alphas();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);
    type_many_alphas_prefix_and_wait(&mut harness, &workspace);

    // Sanity: bottom candidate is off-screen before scrolling.
    assert!(
        !harness.screen_to_string().contains("alpha_09/"),
        "precondition: `alpha_09/` must be off-screen before scrolling",
    );

    // Locate a row owned by the popup so the wheel lands on its
    // hit-test target. `alpha_00/` is the top candidate row when
    // the popup just opened; find its on-screen row and scroll
    // there. The wheel is the popup's own viewport's, so the
    // column only has to be inside the panel.
    let (col, row) = harness
        .find_text_on_screen("alpha_00/")
        .expect("`alpha_00/` should be visible before scrolling");
    let _ = col;

    // Each ScrollDown event ticks the popup's host-side scroll
    // by 3 (the editor's default wheel step). 5 events is enough
    // to reach the end of the 10-row list regardless of which
    // direction the step is clamped from.
    for _ in 0..5 {
        harness.mouse_scroll_down(80, row).unwrap();
    }
    harness
        .wait_until(|h| h.screen_to_string().contains("alpha_09/"))
        .unwrap();

    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("alpha_00/"),
        "after scrolling down with the mouse wheel, `alpha_00/` should fall off \
         the top of the visible window. Screen:\n{}",
        screen,
    );
}

/// A terminal bracketed paste (`Event::Paste`, the single-event path
/// a real terminal emits for clipboard paste — distinct from typed
/// keys and from `Ctrl+V`) must land in the focused Folder field
/// field, NOT in the buffer obscured by the modal.
///
/// Regression for the reported bug: with the New-Session dialog open,
/// pasting via the terminal dumped the text into the underlying file
/// buffer instead of the focused dialog field. Bracketed paste arrives
/// as one `Event::Paste` that never passes through the floating-panel
/// key dispatcher, so it fell straight through to the buffer paste
/// path. Without the fix the Folder field stays unchanged (the
/// text went to the buffer) and this assertion fails.
#[test]
fn bracketed_paste_routes_to_focused_dialog_field() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);

    // The Folder field text field is focused on open. Paste a marker
    // through the real bracketed-paste event path.
    harness.send_paste("PASTEDMARKER").unwrap();
    harness
        .wait_until(|h| project_path_field_value(&h.screen_to_string()).contains("PASTEDMARKER"))
        .unwrap();

    assert!(
        project_path_field_value(&harness.screen_to_string()).contains("PASTEDMARKER"),
        "bracketed paste should land in the focused Folder field. Screen:\n{}",
        harness.screen_to_string(),
    );

    // And it must not have leaked into the buffer underneath: close
    // the dialog (Esc cancels) and confirm the marker is nowhere on
    // the now-revealed buffer.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
    assert!(
        !harness.screen_to_string().contains("PASTEDMARKER"),
        "bracketed paste must not leak into the buffer behind the dialog. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// When the dialog is open but focus rests on a non-text widget (a
/// button / backend tab), a terminal bracketed paste must be ignored
/// — neither inserted into any field nor leaked into the obscured
/// buffer.
///
/// The form's tab cycle runs the mode switch, the agent, the prompt, then
/// `Project`, `Machine` and the fields; this test puts focus in the
/// Folder field, so a single Shift+Tab walks focus back onto the
/// `Machine` dropdown — a non-text widget,
/// regardless of git / worktree state. Pasting there must be
/// swallowed. Without the fix the paste falls through to the buffer;
/// revealing the buffer after Esc shows the marker and this fails.
#[test]
fn bracketed_paste_ignored_when_non_text_widget_focused() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);

    // Walk focus off the Folder field text field onto the Machine
    // dropdown (a non-text widget) — the tabbable immediately before it.
    harness
        .send_key(KeyCode::BackTab, KeyModifiers::NONE)
        .unwrap();

    harness.send_paste("IGNORED_PASTE").unwrap();
    harness.tick_and_render().unwrap();

    // No field absorbed it (it would render inside the dialog).
    assert!(
        !harness.screen_to_string().contains("IGNORED_PASTE"),
        "paste onto a non-text widget must not appear in any field. Screen:\n{}",
        harness.screen_to_string(),
    );

    // And — the load-bearing check — it must not have leaked into the
    // buffer underneath. Without the fix the paste falls through to
    // the hidden buffer; revealing it after Esc surfaces the marker.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
    assert!(
        !harness.screen_to_string().contains("IGNORED_PASTE"),
        "an ignored paste must not leak into the buffer behind the dialog. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// `Ctrl+V` must paste the editor clipboard into the focused dialog
/// field — same destination as a terminal bracketed paste, different
/// entry path (a key event resolved through the keybinding table, not
/// an `Event::Paste`).
///
/// Regression: the centered modal's key dispatcher swallowed every
/// Ctrl-chord that had no mode binding, so Ctrl+V (and Ctrl+A / Ctrl+C /
/// Ctrl+X) died before reaching the focused Text widget. Text copied
/// from a buffer with Ctrl+C could not be pasted into the New-Workspace
/// or Run-Agent dialogs at all.
#[test]
fn ctrl_v_pastes_into_focused_dialog_field() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    harness
        .editor_mut()
        .set_clipboard_for_test("CTRLV_MARKER".to_string());

    open_new_session_form(&mut harness);

    // The Folder field text field is focused on open.
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .wait_until(|h| project_path_field_value(&h.screen_to_string()).contains("CTRLV_MARKER"))
        .unwrap();

    // And it must not have leaked into the buffer underneath.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
    assert!(
        !harness.screen_to_string().contains("CTRLV_MARKER"),
        "Ctrl+V must not leak into the buffer behind the dialog. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// `Ctrl+A` selects the focused field's text, so a following paste
/// replaces it instead of appending — the standard select-all-then-paste
/// gesture. Same regression class as `ctrl_v_pastes_into_focused_dialog_field`:
/// the modal swallowed the chord, the selection never happened, and the
/// paste appended after the old text.
#[test]
fn ctrl_a_selects_field_text_so_paste_replaces_it() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    open_new_session_form(&mut harness);

    harness.type_text("OLDTEXT").unwrap();
    harness
        .wait_until(|h| project_path_field_value(&h.screen_to_string()).contains("OLDTEXT"))
        .unwrap();

    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.send_paste("NEWTEXT").unwrap();
    harness
        .wait_until(|h| project_path_field_value(&h.screen_to_string()).contains("NEWTEXT"))
        .unwrap();

    let value = project_path_field_value(&harness.screen_to_string());
    assert!(
        !value.contains("OLDTEXT"),
        "paste after Ctrl+A must replace the selected field text, not append. \
         Field value: {:?}. Screen:\n{}",
        value,
        harness.screen_to_string(),
    );
}

// ===========================================================================
// Focus model: visible `▸` marker, linear Tab, ←/→ within selectors,
// scoped Esc, and the Ctrl+Enter submit shortcut.
// ===========================================================================

/// The single screen line carrying the `▸` focus marker (the focused
/// control). Panics if zero or more than one marker is present — the
/// invariant the focus model guarantees is "exactly one control
/// focused at a time".
fn focused_line(screen: &str) -> String {
    let lines: Vec<&str> = screen.lines().filter(|l| l.contains('▸')).collect();
    assert_eq!(
        lines.len(),
        1,
        "exactly one `▸` focus marker must be on screen, found {}. Screen:\n{}",
        lines.len(),
        screen,
    );
    lines[0].to_string()
}

/// Open the form on a non-git workspace (so the worktree toggle and
/// Branch field are absent — a predictable, minimal field set).
fn open_form_on(workspace: &Path) -> EditorTestHarness {
    let mut harness =
        EditorTestHarness::with_working_dir(160, 50, workspace.to_path_buf()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);
    open_new_session_form(&mut harness);
    harness
}

/// Tab moves linearly between *fields* — one stop per selector, not one
/// per option. Walking a full cycle lands the marker on the "Machine:"
/// dropdown exactly once and the "Agent:" selector exactly once (the
/// options inside each are ←/→'s, never Tab stops), and reaches
/// `[ Create & Visit ]`.
#[test]
fn tab_is_linear_one_stop_per_radio_group() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // Advance to the single "Machine:" stop — the anchor for one cycle.
    // (The form opens focused on Folder field, so the "Machine:" stop is a
    // few stops away.)
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("▸ Machine:") {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 20,
            "Tab never reached the 'Machine:' stop. Screen:\n{}",
            harness.screen_to_string(),
        );
    }

    // Walk exactly one full cycle: collect the focused line at each stop
    // starting from the "Machine:" anchor, tabbing until the marker lands
    // back on a "Machine:" line. Counting over a fixed number of presses
    // would over-count once the press count exceeds the cycle length;
    // bounding on "back to the anchor" makes the assertions independent
    // of how many fields the active backend has.
    let mut cycle_lines = vec![focused_line(&harness.screen_to_string())];
    loop {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.tick_and_render().unwrap();
        let line = focused_line(&harness.screen_to_string());
        if line.contains("▸ Machine:") {
            break; // back to the anchor — one full cycle walked
        }
        cycle_lines.push(line);
        assert!(
            cycle_lines.len() < 20,
            "focus cycle never returned to the 'Machine:' anchor. Screen:\n{}",
            harness.screen_to_string(),
        );
    }

    let mut run_in_stops = 0;
    let mut agent_stops = 0;
    let mut saw_create = false;
    let mut saw_inactive_option = false;
    for line in &cycle_lines {
        if line.contains("▸ Machine:") {
            run_in_stops += 1;
            // The dropdown is one stop, and the marker sits on the row — with
            // Local still the value, since Tab never changes it.
            if !line.contains("[Local") {
                saw_inactive_option = true;
            }
        }
        if line.contains("▸ Agent:") {
            agent_stops += 1;
            if line.contains("▸ [ claude")
                || line.contains("▸ [ aider")
                || line.contains("▸ [ custom")
            {
                saw_inactive_option = true;
            }
        }
        if line.contains("[ Launch ]") {
            saw_create = true;
        }
    }

    assert!(
        !saw_inactive_option,
        "Tab must never land on an inactive option (←/→ changes the option). \
         Screen:\n{}",
        harness.screen_to_string(),
    );
    assert_eq!(
        run_in_stops, 1,
        "the 'Machine:' control is a single Tab stop per cycle (got {run_in_stops})",
    );
    assert_eq!(
        agent_stops, 1,
        "the 'Agent:' group is a single Tab stop per cycle (got {agent_stops})",
    );
    assert!(saw_create, "Tab must reach the [ Launch ] button");
}

/// ←/→ changes the option *within* the "Machine:" dropdown, while Tab
/// leaves the option alone. This is the split the help line documents: Tab
/// between fields, ←/→ within a group.
#[test]
fn arrows_switch_run_in_selector_option() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    focus_stop(&mut harness, "▸ Machine:");

    // → moves to the next option: with no saved machines that is the
    // devcontainer. Folder field stays — it is the one path field in every
    // mode.
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| focused_line(&h.screen_to_string()).contains("Devcontainer"))
        .unwrap_or_else(|_| {
            panic!(
                "→ should pick Devcontainer. Screen:\n{}",
                harness.screen_to_string()
            )
        });
    harness.assert_screen_contains("Folder:");

    // ← moves back to Local.
    harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| focused_line(&h.screen_to_string()).contains("[Local"))
        .unwrap();
    assert!(
        focused_line(&harness.screen_to_string()).contains("[Local"),
        "← should pick Local again. Screen:\n{}",
        harness.screen_to_string(),
    );
    harness.assert_screen_contains("Folder:");
}

/// Esc is scoped: the first Esc closes an open completion dropdown
/// (the form stays open with its input intact), and a second Esc
/// cancels the dialog.
#[test]
fn esc_closes_dropdown_first_then_cancels_dialog() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);
    let typed = type_alpha_prefix_and_wait(&mut harness, &workspace);

    // First Esc: dropdown closes, form stays open, input preserved.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("alpha_two/"))
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains(FORM_TITLE),
        "first Esc must NOT cancel the dialog. Screen:\n{}",
        screen,
    );
    assert_eq!(
        project_path_field_value(&screen),
        typed,
        "first Esc must preserve the typed input. Screen:\n{}",
        screen,
    );

    // Second Esc: dialog cancels.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
}

/// Ctrl+Enter submits the form from anywhere — here from a text field,
/// where a bare Enter would only advance focus. The form leaves its
/// editable state (the "Machine:" control disappears as the dialog
/// switches to the connecting/creating view or closes outright).
#[test]
#[cfg_attr(target_os = "windows", ignore)]
fn ctrl_enter_submits_from_a_text_field() {
    use portable_pty::{native_pty_system, PtySize};
    let pty_ok = native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok();
    if !pty_ok {
        eprintln!("Skipping ctrl_enter_submits test: PTY not available");
        return;
    }

    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // Focus is on the Folder field text field. A bare Enter here would
    // advance focus (and keep the editable "Machine" control). Ctrl+Enter
    // must instead submit — the editable control goes away.
    assert!(
        harness.screen_to_string().contains("Machine:"),
        "precondition: the editable Machine control is showing",
    );
    harness
        .send_key(KeyCode::Enter, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("Machine:"))
        .unwrap();
}

/// A first launch has no agent chosen: the selector reads `Choose an
/// agent…` with a note that Launch waits for one. Picking an agent clears
/// the note, and Launch then goes.
#[test]
fn a_first_launch_asks_for_an_agent_before_it_launches() {
    use portable_pty::{native_pty_system, PtySize};
    let pty_ok = native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok();
    if !pty_ok {
        eprintln!("Skipping first-launch agent test: PTY not available");
        return;
    }

    let (_temp, workspace) = set_up_workspace();
    // A data home of its own, so no earlier launch has remembered an agent.
    let data_home = tempfile::TempDir::new().unwrap();
    let dir_context = fresh::config_io::DirectoryContext::for_testing(data_home.path());
    let mut harness = EditorTestHarness::create(
        160,
        50,
        crate::common::harness::HarnessOptions::new()
            .with_working_dir(workspace)
            .with_shared_dir_context(dir_context),
    )
    .unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Orchestrator: New Workspace").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Orchestrator: New Workspace"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Agent: [Choose an agent…"),
        "a first launch has no agent chosen. Screen:\n{screen}",
    );
    assert!(
        screen.contains("Choose which agent to run — Launch waits for it."),
        "the form says Launch waits for an agent. Screen:\n{screen}",
    );

    crate::common::launch_form::choose_terminal_agent(&mut harness);
    harness.assert_screen_not_contains("Launch waits for it");

    harness
        .send_key(KeyCode::Enter, KeyModifiers::CONTROL)
        .unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
}

/// Advance Tab focus until the single "Agent:" preset stop is reached.
fn focus_agent_preset_stop(harness: &mut EditorTestHarness) {
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("▸ Agent:") {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 20,
            "Tab never reached the 'Agent:' stop. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
}

/// The launcher prioritises the coding-CLI presets — a bare `terminal`,
/// then `claude`, `codex`, `opencode` — ahead of the long-standing `aider`
/// and the `custom…` escape hatch. The agent selector is a single dropdown
/// (`Agent: [<selected> ▼]`); ←/→ cycles it through the presets in that
/// priority order. We prove the ordering by adjacency — from `claude`, one
/// `→` lands on `codex`, the next on `opencode` — which is independent of
/// whichever preset the dropdown happens to open on.
#[test]
fn preset_row_lists_prioritised_agents_in_order() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    focus_agent_preset_stop(&mut harness);

    // Step ←/→ until `claude` is the selected (focused) preset.
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("claude") {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 8,
            "cycling the agent dropdown never reached `claude`. Screen:\n{}",
            harness.screen_to_string(),
        );
    }

    // From claude, → advances to codex, then to opencode — the priority order.
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        focused_line(&harness.screen_to_string()).contains("codex"),
        "`→` from claude must select codex next. Screen:\n{}",
        harness.screen_to_string(),
    );

    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        focused_line(&harness.screen_to_string()).contains("opencode"),
        "`→` from codex must select opencode next. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// The Agent selector opens its option list as a screen-level FLOATING
/// pop-over: Enter (routed to the host's `set_dropdown_open`, not the
/// no-op `activate()`) reveals every preset at once, layered on top of
/// the form rather than reflowing it, and Esc closes it back to the
/// single compact `Agent: [<selected> ▼]` trigger. A click on an option
/// row selects it and closes the list.
#[test]
fn agent_dropdown_opens_as_floating_popover() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    focus_agent_preset_stop(&mut harness);

    // Distinctive preset names; the closed trigger shows exactly one of
    // them (the selected value), the open pop-over lists several.
    let names = ["terminal", "claude", "codex", "opencode"];
    let count_names = |screen: &str| names.iter().filter(|n| screen.contains(**n)).count();

    let closed_before = count_names(&harness.screen_to_string());

    // Enter opens the pop-over. Before the fix, Enter hit `activate()` — a
    // no-op on a Dropdown — so the list never opened.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    let open_screen = harness.screen_to_string();
    let open_count = count_names(&open_screen);
    assert!(
        open_count >= 3 && open_count > closed_before,
        "Enter must float the agent option list open (many presets visible \
         at once); before={closed_before}, open={open_count}. Screen:\n{open_screen}",
    );

    // **Web-scene parity, removed with the web's plugin-panel path.** This
    // asserted that `widgets_view` reported `agent_dropdown` as open, so the
    // web frontend could float its own native option list from the same state.
    // That projection is deleted deliberately (see the plan's "the web's
    // plugin panels, and what bringing them back takes"); the TUI assertion
    // above still covers the behaviour this test is named for. Restore this
    // block when the web renders plugin panels from the display list, and note
    // what it wanted: open/closed, and the committed selection index.

    // Esc closes the pop-over, back to the single-value trigger.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.tick_and_render().unwrap();
    let closed_screen = harness.screen_to_string();
    assert!(
        count_names(&closed_screen) < open_count,
        "Esc must close the pop-over back to the compact trigger. Screen:\n{closed_screen}",
    );

    // Re-open and pick an option by clicking its row. `claude` is a stable
    // preset that is not the default selection (`terminal`), so clicking it
    // both changes the value and closes the list.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    let (col, row) = harness
        .find_text_on_screen("claude")
        .expect("`claude` option row must be visible in the open pop-over");
    harness.mouse_click(col, row).unwrap();
    harness.tick_and_render().unwrap();
    let after_click = harness.screen_to_string();
    assert!(
        count_names(&after_click) < open_count,
        "clicking an option must close the pop-over. Screen:\n{after_click}",
    );
    assert!(
        focused_line(&after_click).contains("claude"),
        "clicking the `claude` option must select it as the Agent value. Screen:\n{after_click}",
    );

    // **Web-scene parity, removed with the web's plugin-panel path** — the
    // partner of the block above. It asserted the pop-over closed *and* that
    // `selected_index` committed to 1 (`claude`, index 1 in the prioritised
    // preset order), so selection round-tripped through the projection. The
    // two screen assertions above cover the same behaviour for the TUI.
}

/// Clicking the *closed* `Agent: [<value> ▼]` trigger opens the option
/// pop-over. The trigger is not focused when the form opens (Folder field
/// is), so the click must BOTH move focus to the dropdown AND toggle its
/// list open. Regression: the TUI floating-panel click path only focused
/// the dropdown and fired the event to the plugin — it never called
/// `set_dropdown_open`, so a click left the list closed (the pop-over only
/// opened via the keyboard `Enter` path). A second click on the now-open,
/// focused trigger must close it again.
#[test]
fn clicking_agent_dropdown_trigger_toggles_popover() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // Distinctive preset names: the closed trigger shows exactly one (the
    // selected value), the open pop-over lists several.
    let names = ["terminal", "claude", "codex", "opencode"];
    let count_names = |screen: &str| names.iter().filter(|n| screen.contains(**n)).count();
    let closed_before = count_names(&harness.screen_to_string());

    // Locate the closed trigger by its selected value and click it. `terminal`
    // is the default Agent value and (with Advanced collapsed) appears only in
    // the dropdown trigger, so its cell is inside the `[terminal ▼]` button.
    let (col, row) = harness
        .find_text_on_screen("terminal")
        .expect("the Agent dropdown trigger `[terminal ▼]` must be visible");
    harness.mouse_click(col, row).unwrap();
    harness.tick_and_render().unwrap();

    let open_screen = harness.screen_to_string();
    let open_count = count_names(&open_screen);
    assert!(
        open_count >= 3 && open_count > closed_before,
        "clicking the Agent dropdown trigger must open the option pop-over \
         (many presets visible at once); before={closed_before}, open={open_count}. \
         Screen:\n{open_screen}",
    );

    // Click the trigger again (now focused + open) — it must close.
    let (col2, row2) = harness
        .find_text_on_screen("terminal")
        .expect("the Agent trigger stays visible while open");
    harness.mouse_click(col2, row2).unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        count_names(&harness.screen_to_string()) < open_count,
        "a second click on the open trigger must close the pop-over. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// The open Agent pop-over box anchors its top-left corner directly under
/// the trigger's `[` bracket, not at the panel's left content edge.
/// Regression: the host drew the floating box at `inner.x` (panel left)
/// regardless of the trigger's column, so a labeled `Agent: [terminal ▼]`
/// dropdown showed its option list shifted far to the left of the button.
#[test]
fn agent_dropdown_popover_anchored_under_trigger() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);
    focus_agent_preset_stop(&mut harness);

    // Open the pop-over. The trigger arrow flips `▼` → `▲` and the option
    // list surfaces below.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("opencode"))
        .unwrap();

    let screen = harness.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();

    // The focused `▸ Agent: [<value> ▲]` trigger row. Its `[` marks the
    // button's start column (all leading glyphs — `│`, `▸`, spaces, letters
    // — are one display column wide, so a char count == display column).
    let trigger_row = lines
        .iter()
        .position(|l| l.contains("Agent:") && l.contains('▲'))
        .expect("the open Agent trigger row (`▸ Agent: [.. ▲]`) must be on screen");
    let bracket_col = lines[trigger_row]
        .chars()
        .position(|c| c == '[')
        .expect("the trigger row must contain the `[` button bracket");

    // The dialog's own left border is the first `│` on the trigger row; the
    // pop-over must NOT anchor there (that was the bug).
    let dialog_left = lines[trigger_row]
        .chars()
        .position(|c| c == '│')
        .expect("the dialog left border `│` must be on the trigger row");
    assert!(
        bracket_col > dialog_left + 2,
        "precondition: the labeled trigger's `[` ({bracket_col}) sits well right \
         of the dialog's left border ({dialog_left}).",
    );

    // The pop-over opens one row below the trigger; its top-left corner `┌`
    // must land exactly on the trigger's `[` column.
    let corner = harness.get_cell(bracket_col as u16, (trigger_row + 1) as u16);
    assert_eq!(
        corner.as_deref(),
        Some("┌"),
        "the pop-over's top-left corner `┌` must sit under the trigger's `[` \
         (col {bracket_col}, row {}); found {:?}. The box must anchor under the \
         button, not at the panel's left edge.\nScreen:\n{screen}",
        trigger_row + 1,
        corner,
    );
}

/// The prompt box is always on screen, so nothing moves when the agent
/// changes; for the bare `terminal` default it is read-only and says the
/// agent takes no prompt. Picking a coding agent enables it and surfaces
/// the agent's "Auto mode" checkbox. Stepping ←/→ off `terminal` onto the
/// first agent (claude) does both.
#[test]
fn selecting_an_agent_reveals_auto_mode_and_enables_prompt() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // The bare-terminal default carries no agent options, and its prompt
    // box says so.
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Auto mode") && screen.contains("This agent takes no prompt"),
        "the terminal preset must not show agent-only controls. Screen:\n{screen}",
    );

    focus_agent_preset_stop(&mut harness);

    // ←/→ steps off `terminal` onto the first agent (claude), whose
    // command fills the field and whose controls appear.
    let mut guard = 0;
    while !harness.screen_to_string().contains("Auto mode") {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 8,
            "stepping the preset selector never surfaced Auto mode. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
    assert!(
        harness
            .screen_to_string()
            .contains("Describe the task for the agent"),
        "an agent that takes a launch prompt must enable the prompt box. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// The agent controls adapt to the selected agent: opencode has no
/// launch bypass-approvals flag (it's config-driven), so it enables the
/// prompt box but shows *no* Auto mode checkbox.
#[test]
fn opencode_shows_start_prompt_without_auto_mode() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    focus_agent_preset_stop(&mut harness);

    // Step ←/→ until opencode is the selected value in the focused Agent
    // dropdown (`▸ Agent: [opencode ▼]`). The dropdown shows only the
    // selected preset, so the focused line naming opencode is the signal.
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("opencode") {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 8,
            "stepping the preset selector never reached opencode. Screen:\n{}",
            harness.screen_to_string(),
        );
    }

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Describe the task for the agent"),
        "opencode takes a launch prompt, so the prompt box must be enabled. Screen:\n{screen}",
    );
    assert!(
        !screen.contains("Auto mode"),
        "opencode has no launch auto-mode flag, so no Auto mode checkbox. Screen:\n{screen}",
    );
}

/// The "Teach Fresh CLI" toggle is an agent-only control: it is
/// disclosed by the *value* of the agent selector — hidden for the bare
/// `terminal` preset (nothing to teach), shown once a supporting agent
/// (claude) is selected — with no fold to open first.
#[test]
fn teach_fresh_cli_toggle_shown_for_agent_hidden_for_terminal() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // The bare-terminal default: a terminal has no system prompt to inject
    // into, so there is nothing to teach.
    assert!(
        !harness.screen_to_string().contains("Teach Fresh CLI"),
        "the terminal preset must not show the Teach Fresh CLI toggle. Screen:\n{}",
        harness.screen_to_string(),
    );

    // Select the first agent (claude) via the dropdown; the toggle appears.
    focus_agent_preset_stop(&mut harness);
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("claude") {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 8,
            "cycling the agent dropdown never reached `claude`. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
    assert!(
        harness.screen_to_string().contains("Teach Fresh CLI"),
        "selecting a supporting agent must reveal the Teach Fresh CLI toggle. \
         Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// True when the focus marker sits on the row of the field labelled
/// `title` — a field's label and its value cell share one row.
fn field_focused(screen: &str, title: &str) -> bool {
    focused_line(screen).contains(title)
}

/// Type `text` one settled keystroke at a time. `type_text` pushes the
/// whole string through without draining the panel's async work in
/// between, and a field in this form can then lose a leading character —
/// a separate bug this test doesn't want to trip over.
fn type_settled(harness: &mut EditorTestHarness, text: &str) {
    for ch in text.chars() {
        harness
            .send_key(KeyCode::Char(ch), KeyModifiers::NONE)
            .unwrap();
    }
}

/// A value longer than the field can show must still be navigable to its
/// start: the field paints a window over the value that follows the
/// caret, so Home (or a walk of Left) brings the head back on screen and
/// what you then type lands where you can see it.
///
/// It didn't. The field was pinned to the value's *tail* — `…` then the
/// last N chars — and a caret in the hidden head was clamped to the first
/// visible char, so Home moved the caret but nothing on screen moved with
/// it: the beginning of a long workspace name, path or agent command
/// could not be seen or visually edited at all.
#[test]
fn long_value_can_be_navigated_back_to_its_start() {
    let (_temp, workspace) = set_up_workspace();
    // A narrow screen keeps the form's fields narrow, so a modest value
    // already outgrows them.
    let mut harness = EditorTestHarness::with_working_dir(100, 40, workspace.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);
    open_new_session_form(&mut harness);

    // Walk to the Workspace field (a plain text field — the Folder field
    // opens a completion popup as it fills, which is a different test's
    // subject). It lives in the Details fold, so open that first.
    set_details(&mut harness, true);
    let mut guard = 0;
    while !field_focused(&harness.screen_to_string(), "Workspace:") {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 20,
            "Tab never reached the Workspace field. Screen:\n{}",
            harness.screen_to_string(),
        );
    }

    // Clear the suggested name (End, then backspace it away) and type a
    // value wider than the field.
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    for _ in 0..40 {
        harness
            .send_key(KeyCode::Backspace, KeyModifiers::NONE)
            .unwrap();
    }
    type_settled(&mut harness, &format!("QQQ{}ZZZ", "-abcdefghij".repeat(5)));
    harness
        .wait_until(|h| h.screen_to_string().contains("ZZZ"))
        .unwrap();

    // Typing keeps the caret end in view, so the head is off screen.
    harness.assert_screen_not_contains("QQQ");

    // Home brings the window home with the caret.
    harness.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("QQQ"))
        .unwrap();

    // And the caret is really where the screen says it is: what we type
    // now lands at the value's start, in view.
    type_settled(&mut harness, "YY");
    harness
        .wait_until(|h| h.screen_to_string().contains("YYQQQ"))
        .unwrap();

    // Walking back to the tail brings the window with it, too.
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("ZZZ"))
        .unwrap();
    harness.assert_screen_not_contains("YYQQQ");
}

/// "Run Agent…" and "New Workspace" are one dialog, distinguished only by
/// its mode switch (`( ) New workspace  ( ) Here · <name>`) — and flipping
/// that switch reshapes the form in place rather than opening a different
/// one.
///
/// This is the structural guard on the unification: two dialogs with two submit
/// paths is what let the current-workspace path silently drop the agent-resume
/// argv, so an agent started there restarted as a bare shell.
///
/// Driven from the New-Workspace entry point (the reliable one — confirming a
/// quick-open entry re-computes the suggestion list and indexes it by row while
/// plugin commands are still registering, so opening by palette twice in one
/// test is racy). The frame title follows the switch.
#[test]
fn run_agent_and_new_workspace_are_one_dialog() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // Opened as "New Workspace": the workspace-creation fields are all here.
    harness.assert_screen_contains("New workspace");
    harness.assert_screen_contains("Here ·");
    harness.assert_screen_contains("Folder:");
    harness.assert_screen_contains("Project:");
    harness.assert_screen_contains("Machine:");
    harness.assert_screen_contains("Agent:");

    // Walk back to the switch and flip it to Here.
    flip_to_here(&mut harness);

    // Everything workspace-shaped is gone and the frame says so.
    harness.assert_screen_not_contains("Folder:");
    harness.assert_screen_not_contains("Project:");
    harness.assert_screen_not_contains("Machine:");
    // The agent selector is shared by both shapes, so it stays.
    harness.assert_screen_contains("Agent:");

    // Focus stayed on the switch, so flipping back is one key — the form
    // must not fling focus elsewhere when its shape changes under the user.
    assert!(
        focused_line(&harness.screen_to_string()).contains("Here ·"),
        "flipping the switch must leave focus on it. Screen:\n{}",
        harness.screen_to_string(),
    );

    // And back again: same dialog, more of it.
    harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Folder:"))
        .unwrap();
    harness.assert_screen_contains(FORM_TITLE);
    harness.assert_screen_contains("Machine:");
}

/// Shift+Tab back to the mode switch and flip it to Here; waits for the
/// `Run Agent` frame.
fn flip_to_here(harness: &mut EditorTestHarness) {
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("New workspace") {
        harness
            .send_key(KeyCode::BackTab, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 30,
            "Shift+Tab never reached the mode switch. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("┌ Run Agent"))
        .unwrap();
}

/// Open the form in a workspace whose terminals are **relayed** to another
/// machine, the way a remote workspace's `ssh -t …` wrapper relays them
/// (`manages_cwd`). The command is a local `sh` and the filesystem stays local
/// so the orchestrator still loads from disk: what the dialogue reads is where
/// terminals run, and that is what this sets.
///
/// It carries a `display_label` only because of that local filesystem: the
/// editor's own workspace server keys a workspace by (host name, filesystem,
/// root), and an unlabelled one is named `local`, so an unlabelled local-fs
/// stand-in would be adopted onto the window's existing local workspace and
/// hand its authority straight back. A real SSH authority leaves the label
/// empty and is told apart by its remote filesystem — which is also why a
/// plugin cannot read this off `getAuthorityLabel()`.
fn open_form_on_relayed(workspace: &Path) -> EditorTestHarness {
    let mut harness =
        EditorTestHarness::with_working_dir(160, 50, workspace.to_path_buf()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);

    let authority = fresh::services::authority::Authority::from_plugin_payload(
        fresh::services::authority::AuthorityPayload {
            filesystem: fresh::services::authority::FilesystemSpec::Local,
            spawner: fresh::services::authority::SpawnerSpec::Local,
            terminal_wrapper: fresh::services::authority::TerminalWrapperSpec::Explicit {
                command: "sh".to_string(),
                args: vec!["-l".to_string()],
                manages_cwd: true,
            },
            display_label: "Host: build-01".to_string(),
            place_name: None,
            path_translation: None,
        },
        std::sync::Arc::new(fresh::services::workspace_trust::WorkspaceTrust::permissive()),
        std::sync::Arc::new(fresh::services::env_provider::EnvProvider::inactive()),
    )
    .unwrap();
    harness.editor_mut().set_boot_authority(std::sync::Arc::new(
        fresh::services::authority::Connection::plain(authority),
    ));

    open_new_session_form(&mut harness);
    harness
}

/// Walk the agent selector round to `claude` — an agent with a system-prompt
/// injection, which is what discloses the "Teach Fresh CLI" toggle.
fn choose_claude(harness: &mut EditorTestHarness) {
    focus_agent_preset_stop(harness);
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("claude") {
        harness
            .send_key(KeyCode::Right, KeyModifiers::NONE)
            .unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 8,
            "cycling the agent dropdown never reached `claude`. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
}

/// "Teach Fresh CLI" must not be offered for an agent that will run on another
/// machine (fresh#4057).
///
/// The toggle injects a contract telling the agent to drive this editor through
/// `"$FRESH_BIN" --cmd …`, and the host hands those variables only to a
/// terminal that runs where the editor does — so in a remote workspace the
/// contract points at a socket and a binary that are not on the agent's host.
/// The dialogue used to gate this on the backend *it* was about to create,
/// which says nothing about the workspace the "Here" shape launches into: that
/// one's backend was chosen when it was opened, often by `fresh <host>:<dir>`
/// with no dialogue involved.
///
/// Both shapes are checked from the same relayed workspace, because the fix is
/// not "hide it here": creating a *new, local* workspace from a remote one
/// still gets an agent that can drive the editor, and must still offer it.
#[test]
fn teach_fresh_cli_toggle_hidden_for_an_agent_that_will_run_elsewhere() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on_relayed(&workspace);

    // "Here": the agent runs in this workspace, whose terminals are relayed.
    flip_to_here(&mut harness);
    choose_claude(&mut harness);
    assert!(
        !harness.screen_to_string().contains("Teach Fresh CLI"),
        "an agent launched into a workspace whose terminals run on another \
         machine cannot reach this editor's CLI, so the toggle must not be \
         offered. Screen:\n{}",
        harness.screen_to_string(),
    );

    // The same dialogue, same relayed workspace, switched back to creating a
    // *new* local workspace: that agent does run here, so the toggle is back.
    focus_stop(&mut harness, "Here ·");
    harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(FORM_TITLE))
        .unwrap();
    assert!(
        harness.screen_to_string().contains("Teach Fresh CLI"),
        "creating a new local workspace from a remote one still launches its \
         agent where the editor runs, so the toggle must stay. Screen:\n{}",
        harness.screen_to_string(),
    );
}

/// The agent list ends in "custom…", whose whole purpose is to let the user
/// type an arbitrary command — so picking it has to reveal the Agent Command
/// field, focused, in the current-workspace shape too.
///
/// It once didn't: the field lived under a workspace-shaped fold that the
/// current-workspace shape did not render at all, so "custom…" left the form
/// claiming an agent the user had no way to name, and — because the preset
/// hands focus to a `cmd` field that wasn't in the focus cycle — dropped focus
/// back to the top of the form, where the next arrow key silently flipped
/// the mode switch to "New workspace".
#[test]
fn custom_agent_is_typable_when_running_in_the_current_workspace() {
    let (_temp, workspace) = set_up_workspace();
    let mut harness = open_form_on(&workspace);

    // Flip the switch to Here (the Run Agent shape).
    flip_to_here(&mut harness);

    // The command box is disclosed by the selector: a preset fills it, so it
    // only shows for "custom…".
    harness.assert_screen_not_contains("Agent Command");

    // Walk to the agent selector and step left, which wraps the list around to
    // "custom…" — the shortest route, and the one that used to strand focus.
    let mut guard = 0;
    while !focused_line(&harness.screen_to_string()).contains("▸ Agent:") {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.tick_and_render().unwrap();
        guard += 1;
        assert!(
            guard < 20,
            "Tab never reached the agent selector. Screen:\n{}",
            harness.screen_to_string(),
        );
    }
    harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("custom") && s.contains("Agent Command")
        })
        .unwrap();

    // Focus followed the preset onto the command field, so the user can just
    // type — and, critically, is not sitting on the mode switch.
    let focused = focused_line(&harness.screen_to_string());
    assert!(
        !focused.contains("New workspace"),
        "picking 'custom…' must not drop focus onto the mode switch — the \
         next arrow key would change the workspace target. Screen:\n{}",
        harness.screen_to_string(),
    );

    // And what gets typed lands in the command box rather than nowhere.
    for ch in "zzcustomcmd".chars() {
        harness
            .send_key(KeyCode::Char(ch), KeyModifiers::NONE)
            .unwrap();
    }
    harness
        .wait_until(|h| h.screen_to_string().contains("zzcustomcmd"))
        .unwrap();
}

/// Write `config` as the `~/.ssh/config` of the editor's resolved home.
fn plant_ssh_config(data_home: &tempfile::TempDir, config: &str) {
    let ssh = data_home.path().join("home").join(".ssh");
    fs::create_dir_all(&ssh).unwrap();
    fs::write(ssh.join("config"), config).unwrap();
}

/// Save an ssh machine before the editor starts (see the shared helper).
fn plant_saved_ssh_machine(data_home: &tempfile::TempDir, id: &str, name: &str, target: &str) {
    crate::common::launch_form::plant_saved_ssh_machine(
        &data_home.path().join("data"),
        id,
        name,
        target,
    );
}

/// Open the New Workspace form on an editor whose resolved home holds
/// `config` as its `~/.ssh/config`.
fn form_with_planted_ssh_config(
    workspace: PathBuf,
    data_home: &tempfile::TempDir,
    config: &str,
) -> EditorTestHarness {
    plant_ssh_config(data_home, config);
    let dir_context = fresh::config_io::DirectoryContext::for_testing(data_home.path());
    let mut harness = EditorTestHarness::create(
        160,
        50,
        crate::common::harness::HarnessOptions::new()
            .with_working_dir(workspace)
            .with_shared_dir_context(dir_context),
    )
    .unwrap();
    harness.tick_and_render().unwrap();
    wait_for_new_session_command(&mut harness);
    open_new_session_form(&mut harness);
    harness
}

/// Step onto the first saved machine in the Machine control: → walks off
/// Local onto it (saved machines come straight after Local).
fn step_to_first_saved_machine(harness: &mut EditorTestHarness) {
    focus_stop(harness, "▸ Machine:");
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
}

/// **A `~` path is a path.** Nothing in the plugin runs through a shell — the
/// completion list calls `readDir` and the git probe execs directly — so a
/// typed `~/…` used to reach both as a literal tilde. `readDir("~")` finds
/// nothing and `git -C ~/repo` fails, which the form reads as "not a git
/// path" and renders as a disabled worktree toggle on a repository that
/// plainly is one.
///
/// This asserts the completion half, because it is synchronous and caused
/// *only* by expansion: the entry can reach the popup by no other route.
/// Three async assertions on the worktree toggle were tried first and two of
/// them passed against the bug — `!contains("non-git")` holds before the
/// probe has run at all, and the "New branch name" row renders whenever
/// `projectPathIsGit !== false`, which includes the broken path, where the
/// probe leaves it undefined rather than false.
///
/// The directory is planted under the editor's *resolved* home, so the `~`
/// under test is the one the editor would expand.
#[test]
fn a_tilde_path_expands_for_the_completion_list() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    fs::create_dir_all(data_home.path().join("home").join("tildedir")).unwrap();

    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");

    // The form opens focused on Folder field, so this goes straight in.
    for ch in "~/tilded".chars() {
        harness
            .send_key(KeyCode::Char(ch), KeyModifiers::NONE)
            .unwrap();
    }

    harness
        .wait_until(|h| h.screen_to_string().contains("tildedir"))
        .unwrap_or_else(|_| {
            panic!(
                "`~/` must list the editor's own home: the planted directory can \
                 reach the completion popup by no other route. Screen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// **A `~/.ssh/config` host is not a machine until it is added.** The
/// Machines dialog is the one place a machine becomes usable; every picker
/// lists only saved ones, so a host shows up the same way everywhere or not
/// at all. The form's Machine control goes from Local straight to the
/// devcontainer, and the `+ Add machine…` button under it is the way in.
#[test]
fn a_config_host_is_not_offered_until_it_is_added() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    let mut harness = form_with_planted_ssh_config(
        workspace,
        &data_home,
        "Host plantedbox\n  HostName 10.0.0.9\n  User deploy\n",
    );

    harness.assert_screen_contains("+ Add machine…");
    focus_stop(&mut harness, "▸ Machine:");
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| focused_line(&h.screen_to_string()).contains("Devcontainer"))
        .unwrap_or_else(|_| {
            panic!(
                "the option after Local is the devcontainer, not the config host. Screen:\n{}",
                harness.screen_to_string()
            )
        });
    harness.assert_screen_not_contains("plantedbox");
}

/// **A saved machine is an option.** Planted the way `Add Machine` saves one.
#[test]
fn a_saved_machine_is_offered_with_what_it_resolves_to() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    plant_saved_ssh_machine(&data_home, "m-planted", "plantedbox", "deploy@10.0.0.9");
    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");

    step_to_first_saved_machine(&mut harness);
    harness
        .wait_until(|h| focused_line(&h.screen_to_string()).contains("plantedbox"))
        .unwrap_or_else(|_| {
            panic!(
                "the saved machine should be an option. Screen:\n{}",
                harness.screen_to_string()
            )
        });
    harness.assert_screen_contains("deploy@10.0.0.9");
}

/// **Typing a repository path must arm the worktree toggle.** The form opens
/// on a non-git workspace, so the group starts as the dim `[ ] Create a git
/// worktree` with "disabled — non-git" under it. Typing a real repository's
/// path has to replace that with the live toggle and the Checkout branch
/// field it reveals — the probe's answer is what the row is *for*.
///
/// Asserted on the note rather than the toggle glyph: the dim placeholder and
/// the live toggle both render `[ ]` while unchecked, so only the note tells
/// the two states apart.
#[test]
fn typing_a_repository_path_arms_the_worktree_toggle() {
    let (_temp, workspace) = set_up_workspace();
    let repo = workspace.join("alpha_dir");
    git_init_repo(&repo);

    let mut harness = open_form_on(&workspace);
    harness
        .wait_until(|h| h.screen_to_string().contains("plain folder"))
        .expect("the form opens on a non-git workspace, so the plan starts as a plain folder");

    // The form opens focused on Folder field.
    harness.type_text(repo.to_str().unwrap()).unwrap();
    // Leave the field: the path-completion popup it opened covers the plan
    // line under it, and Tab closes it without accepting a suggestion.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();

    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            !s.contains("plain folder") && s.contains("new worktree")
        })
        .unwrap_or_else(|_| {
            panic!(
                "a typed git repository path must turn the plan into a new \
                 worktree. Screen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Initialise `dir` as a repository with one commit.
fn git_init_repo(dir: &Path) {
    for args in [
        vec!["init", "-q"],
        vec!["config", "user.email", "t@example.com"],
        vec!["config", "user.name", "t"],
        vec!["commit", "-q", "--allow-empty", "-m", "seed"],
    ] {
        let out = std::process::Command::new("git")
            .args(&args)
            .current_dir(dir)
            .output()
            .unwrap();
        assert!(out.status.success(), "git {:?} failed: {:?}", args, out);
    }
}

/// The screen with the dialog frame, empty-line tilde gutter, and every
/// space removed.
///
/// The `worktree at …` note is drawn with `wrap: true`, so a path too long
/// for the dialog is split across rows mid-component — and how long is too
/// long depends on the runner: a macOS or Windows temp directory is deeper
/// than Linux's `/tmp/.tmpXXXXXX`, so a row that fits on one line here wraps
/// there. Flattening the screen makes the assertion independent of where the
/// break landed; a path holds no spaces, so nothing that matters is lost.
///
/// Only the leading `~` gutter marker on each terminal row is stripped: a
/// path may legitimately contain `~` (for example Windows 8.3 short paths
/// such as `RUNNER~1`), which must survive flattening.
fn screen_without_frame(screen: &str) -> String {
    screen
        .lines()
        .map(|line| {
            let trimmed = line.trim_start();
            trimmed.strip_prefix('~').unwrap_or(trimmed)
        })
        .flat_map(str::chars)
        .filter(|c| !c.is_whitespace() && *c != '│')
        .collect()
}

#[test]
fn screen_without_frame_preserves_tilde_in_windows_short_paths() {
    let screen = "\
~ ┌──────────────────────────────────────┐
~ │ worktree at C:/Users/RUNNER~1/AppDat │
~ │ a/Local/Temp/.tmp123/data/orchestrat │
~ │ or/repo/fix-colon                    │
~ └──────────────────────────────────────┘
~";
    let flat = screen_without_frame(screen);
    assert!(
        flat.contains(
            "C:/Users/RUNNER~1/AppData/Local/Temp/.tmp123/data/orchestrator/repo/fix-colon"
        ),
        "expected RUNNER~1 path to remain intact after flattening, got: {flat}"
    );
}

/// The directory every project's state hangs under, as the plugin renders it:
/// `pathJoin` always uses forward slashes, whatever the host separator is.
fn previewed_state_root(data_home: &tempfile::TempDir) -> String {
    format!(
        "{}/orchestrator/",
        data_home
            .path()
            .join("data")
            .display()
            .to_string()
            .replace('\\', "/")
    )
}

/// The worktree path the form previews for `name` under `repo`'s own key.
///
/// Only sound where the path reaches the form as it is on disk, which it does
/// not on Windows: `set_up_workspace` canonicalises, and there that yields the
/// extended-length `\\?\C:\…` spelling — the same form `getCwd()` hands
/// plugins, and the one `oneProjectSpelling` strips before keying. A key
/// computed from the un-normalised path names a different directory.
#[cfg(unix)]
fn expected_worktree_path(
    data_home: &tempfile::TempDir,
    repo: &std::path::Path,
    name: &str,
) -> String {
    format!(
        "{}/orchestrator/{}/{name}",
        data_home
            .path()
            .join("data")
            .display()
            .to_string()
            .replace('\\', "/"),
        fresh_core::path_encode::storage_key_for_path(repo),
    )
}

/// **A new workspace's worktree goes one level under the project's own state
/// directory, and the slug that names it is a single path component.**
///
/// `<data dir>/orchestrator/<slug of the project>/<name>` is built with
/// `editor.pathJoin`, which reads a component whose second character is `:`
/// as drive-absolute and throws away everything joined before it. A slug
/// that kept the drive colon therefore took the data dir with it, which is
/// #3811: `git worktree add` resolved the leftover against the current
/// directory, inside the project, and the absolute-path check on the other
/// side refused the session.
///
/// A Windows root cannot be driven through this form on a POSIX host — the
/// folder probe answers "non-git" for `C:\code\myrepo` and the GIT section
/// never renders — but a colon is legal in a POSIX directory name, and the
/// rule the slug has to keep is the same one. So the project here is
/// `my:repo`, and the row it draws says whether the slug still carries a
/// character `pathJoin` would read as a prefix.
///
/// The key's own matrix — the charset, the bounds, that one path gives one
/// key and two give two — is pinned by `path_encode`'s Rust tests. What this
/// adds is that the *plugin* names the directory with that key, so it asserts
/// the row equals the key exactly rather than re-proving its properties.
// A directory with a colon in its name cannot exist on Windows — which is the
// very reason the old slug was never usable there — so the POSIX spelling of
// this case can only be driven on a POSIX host.
#[cfg(unix)]
#[test]
fn the_previewed_worktree_path_stays_under_the_projects_state_dir() {
    let (_temp, workspace) = set_up_workspace();
    let repo = workspace.join("my:repo");
    fs::create_dir(&repo).unwrap();
    git_init_repo(&repo);

    // A data dir of this test's own: the row names an absolute path under it,
    // and the assertions below read it back.
    let data_home = tempfile::tempdir().unwrap();
    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");
    harness
        .wait_until(|h| h.screen_to_string().contains("plain folder"))
        .expect("the form opens on a non-git workspace, so the plan starts as a plain folder");

    // The form opens focused on the Folder field.
    harness.type_text(repo.to_str().unwrap()).unwrap();
    // Leave the field: the path-completion popup it opened covers the rows
    // under it, and Tab closes it without accepting a suggestion.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("new worktree"))
        .unwrap_or_else(|_| {
            panic!(
                "`my:repo` is a repository, so the plan must be a new worktree. Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // The worktree path is previewed in the GIT section, which the Details
    // fold reveals — and name the workspace, so the row's last component is
    // this test's own rather than an auto-generated counter.
    set_details(&mut harness, true);
    focus_stop(&mut harness, "Workspace:");
    harness.type_text("wtname").unwrap();
    harness
        .wait_until(|h| screen_without_frame(&h.screen_to_string()).contains("/wtname"))
        .unwrap_or_else(|_| {
            panic!(
                "the worktree preview follows the workspace name. Screen:\n{}",
                harness.screen_to_string()
            )
        });

    let expected = expected_worktree_path(&data_home, &repo, "wtname");
    let screen = harness.screen_to_string();
    assert!(
        screen_without_frame(&screen).contains(&expected),
        "the worktree goes under the project's own state directory, named by \
         the key the editor names its own per-path directories with. A slug \
         that kept the drive colon took the data dir off the front of this \
         row (#3811).\n  expected: {expected}\nScreen:\n{screen}",
    );
}

/// **A typed workspace name is reduced to what a directory and a branch can
/// hold, where the form previews it.** The name is both: `runLocalCreate`
/// joins it under the project's state directory and `git worktree add -b`
/// cuts a branch called it. So `fix: colon` cannot be either — `:` is
/// invalid in a Windows path component and in a git ref — and the row has to
/// say so before the launch, not fail afterwards.
#[test]
fn a_typed_workspace_name_is_previewed_as_the_directory_it_will_be() {
    let (_temp, workspace) = set_up_workspace();
    let repo = workspace.join("myrepo");
    fs::create_dir(&repo).unwrap();
    git_init_repo(&repo);

    let data_home = tempfile::tempdir().unwrap();
    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");
    harness
        .wait_until(|h| h.screen_to_string().contains("plain folder"))
        .expect("the form opens on a non-git workspace, so the plan starts as a plain folder");

    harness.type_text(repo.to_str().unwrap()).unwrap();
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("new worktree"))
        .expect("a typed repository path turns the plan into a new worktree");

    set_details(&mut harness, true);
    focus_stop(&mut harness, "Workspace:");
    harness.type_text("fix: colon").unwrap();

    // The *name* is what this pins, so it asserts the leaf and that the row is
    // still a path under the project-state level — not the project's key. That
    // is covered by `the_previewed_worktree_path_stays_under_the_projects_state_dir`
    // and by `path_encode`'s own tests, and it is not derivable here on every
    // host (see `expected_worktree_path`). The preview is the only row naming
    // that directory, so finding both in the flattened screen is finding them
    // in it.
    let state_root = previewed_state_root(&data_home);
    harness
        .wait_until(|h| {
            let flat = screen_without_frame(&h.screen_to_string());
            flat.contains(&state_root) && flat.contains("/fix-colon")
        })
        .unwrap_or_else(|_| {
            panic!(
                "the previewed worktree directory is the typed name reduced to what a \
                 directory and a branch can hold, under {state_root}.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// **And the same for a `~` path**, which is the shape the disabled toggle
/// was actually reported on: `git -C ~/repo` with a literal tilde fails, the
/// form reads that as "not a git path", and a repository that plainly is one
/// gets the dim row.
///
/// The sibling completion test could only assert the popup, because the two
/// obvious worktree assertions are vacuous on their own — `!contains(
/// "non-git")` holds before the probe has run at all. Waiting for the
/// disabled row *first* is what makes this one bite: the group is established
/// as disabled, and only the probe's answer can clear it.
#[test]
fn a_tilde_repository_path_arms_the_worktree_toggle() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    let repo = data_home.path().join("home").join("tildedir");
    fs::create_dir_all(&repo).unwrap();
    git_init_repo(&repo);

    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");
    harness
        .wait_until(|h| h.screen_to_string().contains("plain folder"))
        .expect("the form opens on a non-git workspace, so the plan starts as a plain folder");

    harness.type_text("~/tildedir").unwrap();
    // Leave the field: the path-completion popup it opened covers the plan
    // line under it, and Tab closes it without accepting a suggestion.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();

    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            !s.contains("plain folder") && s.contains("new worktree")
        })
        .unwrap_or_else(|_| {
            panic!(
                "`~/tildedir` is a repository, so the plan must be a new worktree. \
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// **A remote workspace gets the same worktree offer a local one does.** The
/// repository is simply on the other side of a connection; before the remote
/// group existed, picking an ssh machine dropped the worktree controls
/// entirely and the only way to branch on a remote checkout was to ssh in and
/// do it by hand.
#[test]
fn the_ssh_form_offers_a_worktree_too() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    plant_saved_ssh_machine(&data_home, "m-planted", "plantedbox", "deploy@10.0.0.9");
    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");

    step_to_first_saved_machine(&mut harness);
    // The worktree choice lives in the Details fold.
    set_details(&mut harness, true);
    harness
        .wait_until(|h| h.screen_to_string().contains("New worktree"))
        .unwrap_or_else(|_| {
            panic!(
                "an ssh machine should offer the worktree group. Screen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// **"Could not ask" is not "the answer is no".** A host that cannot be
/// reached and a path that is not a repository are different problems with
/// different fixes, and calling the first one "not a git repository" sends the
/// user to inspect a path that may be perfectly fine.
///
/// `ssh` passes the remote command's exit status through, so the probe used to
/// read the two apart with a regex over ssh's prose. It swallows the remote's
/// own failures instead, which leaves a non-zero status meaning only one
/// thing. The host here is `.invalid`, a name reserved never to resolve, so
/// the failure is the transport's however the runner is configured — and if
/// `ssh` is absent altogether, that is a transport failure too.
#[test]
fn an_unreachable_host_is_not_reported_as_a_missing_repository() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    plant_saved_ssh_machine(&data_home, "m-dead", "deadbox", "deploy@nowhere.invalid");
    let mut harness = form_with_planted_ssh_config(workspace, &data_home, "");

    step_to_first_saved_machine(&mut harness);
    // The remote path field, which is what the probe needs before it has
    // anything to ask about.
    focus_stop(&mut harness, "Folder:");
    harness.type_text("/srv/repo").unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("Host unreachable"))
        .unwrap_or_else(|_| {
            panic!(
                "an unresolvable host must read as unreachable. Screen:\n{}",
                harness.screen_to_string()
            )
        });
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Not a git repository"),
        "a host that never answered must not be reported as having no \
         repository. Screen:\n{screen}",
    );
}

/// **A machine added from a `~/.ssh/config` host reaches ssh as the alias.**
///
/// `Add as machine` saves the alias as the target, which is an implicit
/// promise that the user's entry for it keeps working. It once did not: the
/// form resolved the alias itself to `user@hostname:port` and handed ssh *that*,
/// and a resolved destination matches no `Host` block — so every directive
/// beyond the three this plugin's own parser reads (`HostName`, `User`,
/// `Port`) silently stopped applying. `IdentityFile` was the one that hurt:
/// a host picked from the list connected with the wrong key and failed
/// `Permission denied (publickey)`, with nothing on screen to say which half
/// of the config was live.
///
/// The shim makes the difference observable without a network: it answers the
/// probe for `aliasbox` and refuses `deploy@10.0.0.9`. The remote branch name
/// can only reach the screen through an ssh call that was given the alias.
///
/// Linux-only, like every other shim-driven test here
/// (`orchestrator_pending_ssh.rs` and the `dormant_ssh` reproducers all carry
/// the same gate): the fixture is a `#!/bin/sh` script standing in for `ssh`
/// on `$PATH`, which Windows cannot execute — so the probe never answers and
/// the wait for the remote branch name runs until the harness kills it. The
/// rest of this file is path-completion coverage that does run on Windows,
/// hence the gate on the function rather than the module.
#[cfg(target_os = "linux")]
#[test]
fn a_config_alias_is_handed_to_ssh_as_the_alias() {
    let (_temp, workspace) = set_up_workspace();
    let data_home = tempfile::tempdir().unwrap();
    let _ssh = crate::common::dormant_ssh::alias_only_ssh_on_path();
    plant_saved_ssh_machine(&data_home, "m-alias", "aliasbox", "aliasbox");

    let mut harness = form_with_planted_ssh_config(
        workspace,
        &data_home,
        "Host aliasbox\n  HostName 10.0.0.9\n  User deploy\n  Port 2222\n\
         \n  IdentityFile /keys/aliasbox\n",
    );
    step_to_first_saved_machine(&mut harness);

    // The remote probe only runs once there is a path to ask about.
    focus_stop(&mut harness, "Folder:");
    for ch in "/srv/aliasrepo".chars() {
        harness
            .send_key(KeyCode::Char(ch), KeyModifiers::NONE)
            .unwrap();
    }

    harness
        .wait_until(|h| h.screen_to_string().contains("remote-main-branch"))
        .unwrap_or_else(|_| {
            panic!(
                "the branch the host reported must reach the form, which it can \
                 only do through an ssh call given the alias `aliasbox` rather \
                 than the resolved `deploy@10.0.0.9`. Screen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// A repository whose `origin` was added by hand has no
/// `refs/remotes/origin/HEAD` (only a clone sets it). The Branch-from note
/// says that, not "no origin configured" (#3804).
#[test]
fn branch_from_note_tells_a_missing_origin_head_from_no_origin() {
    let (_temp, workspace) = set_up_workspace();
    let git = |args: &[&str]| {
        let out = std::process::Command::new("git")
            .args(args)
            .current_dir(&workspace)
            .env("GIT_AUTHOR_NAME", "t")
            .env("GIT_AUTHOR_EMAIL", "t@example.com")
            .env("GIT_COMMITTER_NAME", "t")
            .env("GIT_COMMITTER_EMAIL", "t@example.com")
            .output()
            .unwrap();
        assert!(out.status.success(), "git {args:?} failed: {out:?}");
    };
    git(&["init", "-q"]);
    fs::write(workspace.join("README"), "x").unwrap();
    git(&["add", "README"]);
    git(&["commit", "-q", "-m", "init"]);
    git(&["remote", "add", "origin", "https://example.com/repo.git"]);

    let mut harness = open_form_on(&workspace);
    set_details(&mut harness, true);
    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("origin has no default branch set")
        })
        .unwrap();
    harness.assert_screen_not_contains("no origin configured");
}
