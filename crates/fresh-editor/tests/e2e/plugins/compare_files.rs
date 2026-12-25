//! E2E tests for the compare_files plugin: two arbitrary files side by side,
//! both editable, differences aligned and highlighted — what `fresh --diff A
//! B` opens.
//!
//! Each test starts the comparison the way `fresh --diff` does:
//! `Editor::set_diff_launch` records the pair and the `ready` hook hands it
//! to the plugin, which opens both files into the panels of one tab.
//! Assertions read the screen (and, for saves, the files on disk) only
//! (CONTRIBUTING.md Testing §2), and each step waits for the screen it
//! expects (§3).

use crate::common::global_state::{pin_posix_shell, PathPin};
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use portable_pty::{native_pty_system, PtySize};
use std::fs;
use std::path::PathBuf;

/// The tab strip's glyphs, as the default theme draws them: a tab's (and a
/// pane control cluster's) close button, and the cluster's maximize button.
const CLOSE: char = '×';
const MAXIMIZE: char = '□';

const LEFT: &str = "alpha\nbravo\ncharlie\ndelta\necho\nfoxtrot\n";
const RIGHT: &str = "alpha\nbravo\nCHARLIE changed\ndelta\nfoxtrot\nextra one\nextra two\n";

struct Compare {
    h: EditorTestHarness,
    left: PathBuf,
    right: PathBuf,
    _tmp: tempfile::TempDir,
}

/// Start `fresh --diff left.txt right.txt` over `left` and `right`.
fn compare(left: &[u8], right: &[u8]) -> Compare {
    compare_sized(left, right, 120, 30)
}

fn compare_sized(left: &[u8], right: &[u8], width: u16, height: u16) -> Compare {
    awaiting_comparison(launch(left, right, width, height))
}

/// Wait for the comparison to be on screen. The one spelling of "it opened",
/// so a change to the group's title has one place to land.
fn awaiting_comparison(mut c: Compare) -> Compare {
    c.h.wait_until(|h| h.screen_to_string().contains("left.txt ↔ right.txt"))
        .unwrap();
    c
}

/// The launch alone, for a test that expects the comparison not to open.
fn launch(left: &[u8], right: &[u8], width: u16, height: u16) -> Compare {
    launch_files(("left.txt", left), ("right.txt", right), width, height)
}

/// The launch over files named `left.0` and `right.0` (relative paths under
/// the work directory) holding `left.1` and `right.1`.
fn launch_files(left: (&str, &[u8]), right: (&str, &[u8]), width: u16, height: u16) -> Compare {
    launch_files_with_config(left, right, width, height, Config::default())
}

/// Start the comparison with the `test_refocus_pane` probe plugin alongside,
/// for the tests that need a plugin to call `focusSplit`.
fn compare_with_probe(left: &[u8], right: &[u8]) -> Compare {
    awaiting_comparison(launch_files_inner(
        ("left.txt", left),
        ("right.txt", right),
        120,
        30,
        Config::default(),
        &["test_refocus_pane"],
    ))
}

/// The same under a given config, for the settings that change what the
/// comparison looks like (`editor.auto_hide_tab_bar`).
fn launch_files_with_config(
    left: (&str, &[u8]),
    right: (&str, &[u8]),
    width: u16,
    height: u16,
    config: Config,
) -> Compare {
    launch_files_inner(left, right, width, height, config, &[])
}

/// `extra_plugins` names fixture plugins under `tests/plugins/` to install
/// beside `compare_files`, for the tests that need a plugin of their own.
fn launch_files_inner(
    left: (&str, &[u8]),
    right: (&str, &[u8]),
    width: u16,
    height: u16,
    config: Config,
    extra_plugins: &[&str],
) -> Compare {
    let tmp = tempfile::TempDir::new().unwrap();
    let root = tmp.path().join("work");
    let plugins_dir = root.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "compare_files");
    copy_plugin_lib(&plugins_dir);
    for name in extra_plugins {
        let src = match *name {
            "test_refocus_pane" => include_str!(concat!(
                env!("CARGO_MANIFEST_DIR"),
                "/tests/plugins/test_refocus_pane.ts"
            )),
            other => panic!("unknown fixture plugin {other:?}"),
        };
        fs::write(plugins_dir.join(format!("{name}.ts")), src).unwrap();
    }

    let left_path = root.join(left.0);
    let right_path = root.join(right.0);
    for path in [&left_path, &right_path] {
        fs::create_dir_all(path.parent().unwrap()).unwrap();
    }
    let (left, right) = (left.1, right.1);
    fs::write(&left_path, left).unwrap();
    fs::write(&right_path, right).unwrap();

    let mut h =
        EditorTestHarness::with_config_and_working_dir(width, height, config, root).unwrap();
    // Production order (real_main): the pair is recorded, then `ready`
    // fires. The editor opens neither file itself.
    let canonical = |p: &PathBuf| fresh::model::filesystem::canonical_path(p).unwrap();
    h.editor_mut()
        .set_diff_launch(canonical(&left_path), canonical(&right_path));
    h.editor_mut().fire_ready_hook();
    Compare {
        h,
        left: left_path,
        right: right_path,
        _tmp: tmp,
    }
}

/// The screen row `text` is on, if it is on screen.
fn row_of(h: &EditorTestHarness, text: &str) -> Option<u16> {
    h.find_text_on_screen(text).map(|(_, row)| row)
}

/// The rows of every occurrence of `text`, top to bottom.
fn rows_of(h: &EditorTestHarness, text: &str) -> Vec<u16> {
    let screen = h.screen_to_string();
    screen
        .lines()
        .enumerate()
        .flat_map(|(row, line)| std::iter::repeat_n(row as u16, line.matches(text).count()))
        .collect()
}

/// `text` shows on the same screen row in both panels.
fn level(h: &EditorTestHarness, text: &str) -> bool {
    let rows = rows_of(h, text);
    rows.len() == 2 && rows[0] == rows[1]
}

/// The tab bar (row 1, under the menu bar).
fn tabs(h: &EditorTestHarness) -> String {
    h.screen_row_text(1)
}

fn status_has(h: &EditorTestHarness, text: &str) -> bool {
    h.get_status_bar().contains(text)
}

/// Only the comparison's tab is on the strip, and the comparison is still on
/// screen: neither compared file has a tab of its own beside it.
///
/// Counts the strip's close glyphs, which is also how a pane control cluster
/// draws its own — harmless here because the cluster appears only while the
/// window holds more than one pane, and every caller has just the one.
fn assert_only_the_comparison(h: &EditorTestHarness) {
    let tab_bar = tabs(h);
    assert_eq!(
        tab_bar.matches(CLOSE).count(),
        1,
        "the comparison alone: {tab_bar:?}"
    );
    assert_eq!(
        tab_bar.matches("left.txt").count(),
        1,
        "`left.txt` named once, as the comparison's left side: {tab_bar:?}"
    );
    assert!(level(h, "alpha"), "still the comparison: {tab_bar:?}");
}

/// The close-split button of the pane that is *not* showing the comparison.
///
/// Each pane's control cluster rides at the right end of its own strip row,
/// laid out `[maximize] [close]`, so the row to click is the strip row that
/// carries a maximize glyph and does not name the comparison; the close glyph
/// is the first one to the right of that row's maximize glyph, whatever
/// spacing sits between them.
fn other_pane_close_button(h: &EditorTestHarness) -> (u16, u16) {
    let screen = h.screen_to_string();
    for (row, line) in screen.lines().enumerate() {
        if line.contains('\u{2194}') {
            continue;
        }
        let Some(max_at) = line
            .chars()
            .enumerate()
            .filter(|(_, c)| *c == MAXIMIZE)
            .map(|(i, _)| i)
            .last()
        else {
            continue;
        };
        if let Some(offset) = line.chars().skip(max_at).position(|c| c == CLOSE) {
            return ((max_at + offset) as u16, row as u16);
        }
    }
    panic!("no close button on a pane other than the comparison's:\n{screen}");
}

/// The column of the tab strip's trailing `+` button.
///
/// The button rides at the end of the strip's content, so the *last* `+` on
/// the row is it — a `+` in a tab's own name would otherwise be found first.
/// Columns are summed by display width, not counted as characters: the strip
/// carries `↔`, and a comparison of CJK-named files would carry more.
fn plus_col(h: &EditorTestHarness) -> Option<u16> {
    use unicode_width::UnicodeWidthChar;
    let row = tabs(h);
    let last = row.char_indices().filter(|(_, c)| *c == '+').last()?.0;
    u16::try_from(row[..last].chars().filter_map(|c| c.width()).sum::<usize>()).ok()
}

/// The two files open side by side in one tab, and only that tab: neither
/// file gets one of its own. The lines they share sit on the same row:
/// filler rows stand in for the lines only one side has.
#[test]
fn diff_launch_opens_one_tab_with_matching_lines_level() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());

    h.wait_until(|h| {
        let changed = row_of(h, "CHARLIE changed");
        changed.is_some()
            && changed == row_of(h, "charlie")
            // `echo` is only on the left: the right holds a filler row
            // there, so `foxtrot` stays level below it.
            && row_of(h, "echo").is_some()
            && level(h, "foxtrot")
            && level(h, "alpha")
            && level(h, "delta")
            && status_has(h, "Compare: 3 difference(s)")
    })
    .unwrap();
    let tab_bar = tabs(&h);
    assert_eq!(tab_bar.matches(CLOSE).count(), 1, "one tab: {tab_bar:?}");

    // Changed lines carry a gutter glyph: `~` for a line changed on both
    // sides, `-` for one only the left has, `+` for one only the right has.
    let echo_row = h.screen_row_text(row_of(&h, "echo").unwrap());
    assert!(echo_row.contains('-'), "echo row: {echo_row:?}");
    let extra_row = h.screen_row_text(row_of(&h, "extra one").unwrap());
    assert!(extra_row.contains('+'), "extra row: {extra_row:?}");
    let charlie_row = h.screen_row_text(row_of(&h, "charlie").unwrap());
    assert_eq!(
        charlie_row.matches('~').count(),
        2,
        "charlie row: {charlie_row:?}"
    );
}

/// Both sides are the files themselves: typing edits the file, the diff
/// follows the edit, and saving writes that file.
#[test]
fn typing_in_a_side_edits_the_file_and_rediffs() {
    let same = b"one\ntwo\nthree\n";
    let Compare {
        mut h, left, _tmp, ..
    } = compare(same, same);
    h.wait_until(|h| status_has(h, "Compare: the files are identical"))
        .unwrap();

    // The left panel has the focus, its caret at the start of the file.
    h.type_text("Z").unwrap();
    h.wait_until(|h| {
        let Some(row) = row_of(h, "Zone") else {
            return false;
        };
        // Both halves of the row are marked changed.
        h.screen_row_text(row).matches('~').count() == 2
    })
    .unwrap();

    h.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|_| fs::read_to_string(&left).unwrap() == "Zone\ntwo\nthree\n")
        .unwrap();
}

/// The two sides stay unwrapped whatever Line Wrap is switched to: a line
/// wrapped on one side only would put every row after it out of step.
#[test]
fn the_line_wrap_toggle_leaves_the_sides_unwrapped() {
    let long = format!("start {}LONGEND\nafter\n", "word ".repeat(30));
    let Compare { mut h, _tmp, .. } = compare(long.as_bytes(), b"start\nafter\n");
    // On by default, so off and then on.
    for state in ["Line wrap disabled", "Line wrap enabled"] {
        h.run_palette_command("Toggle Line Wrap").unwrap();
        h.wait_until(|h| status_has(h, state)).unwrap();
        assert!(level(&h, "after"), "{state}:\n{}", h.screen_to_string());
        assert_eq!(
            row_of(&h, "LONGEND"),
            None,
            "{state}:\n{}",
            h.screen_to_string()
        );
    }
}

/// Next Difference walks the changes in order and wraps at the end.
#[test]
fn next_difference_steps_through_the_changes_and_wraps() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    // Opening lands on the first difference.
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    h.wait_until(|h| status_has(h, "Difference 2/3")).unwrap();
    h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    h.wait_until(|h| status_has(h, "Difference 3/3")).unwrap();
    h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    h.wait_until(|h| status_has(h, "Difference 1/3 [wrapped]"))
        .unwrap();
    h.send_key(KeyCode::F(5), KeyModifiers::ALT | KeyModifiers::SHIFT)
        .unwrap();
    h.wait_until(|h| status_has(h, "Difference 3/3 [wrapped]"))
        .unwrap();
}

/// Presses sent faster than the editor answers them each move one
/// difference: a step reads the cursor only once the step before has put
/// it in place.
#[test]
fn quick_presses_each_move_one_difference() {
    let left: Vec<String> = (0..100).map(|i| format!("l{i}")).collect();
    let mut right = left.clone();
    for k in (5..100).step_by(10) {
        right[k] = "X".to_string();
    }
    let Compare { mut h, _tmp, .. } = compare(
        (left.join("\n") + "\n").as_bytes(),
        (right.join("\n") + "\n").as_bytes(),
    );
    h.wait_until(|h| status_has(h, "Compare: 10 difference(s)"))
        .unwrap();

    for _ in 0..5 {
        h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    }
    h.wait_until(|h| status_has(h, "Difference 6/10")).unwrap();
}

/// Take Change copies the other side's lines of the change under the cursor
/// into this side, as one undo step; Switch Side and Copy Change do the same
/// from the other panel. Either way the change is gone from the diff, and
/// nothing is saved until the user saves.
#[test]
fn copying_a_change_across_makes_both_sides_match_there() {
    let Compare {
        mut h,
        left,
        right,
        _tmp,
    } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    let charlie_unmarked = |h: &EditorTestHarness| {
        level(h, "CHARLIE changed")
            && !h
                .screen_row_text(row_of(h, "CHARLIE changed").unwrap())
                .contains('~')
    };

    // The caret is on the first difference (charlie). Take the right's line.
    h.run_palette_command("Compare: Take Change from Other Side")
        .unwrap();
    // Level, and no longer marked changed: the diff has caught up.
    h.wait_until(charlie_unmarked).unwrap();

    // One undo puts the left's line back whole.
    h.send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| {
        row_of(h, "charlie").is_some()
            && rows_of(h, "CHARLIE changed").len() == 1
            && h.screen_row_text(row_of(h, "charlie").unwrap())
                .matches('~')
                .count()
                == 2
    })
    .unwrap();

    // From the right panel, send its extra lines over to the left. Its
    // caret is on the first difference, where opening put both.
    h.send_key(KeyCode::F(6), KeyModifiers::CONTROL).unwrap();
    for _ in 0..2 {
        h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    }
    h.wait_until(|h| status_has(h, "Difference 3/3")).unwrap();
    h.run_palette_command("Compare: Copy Change to Other Side")
        .unwrap();
    h.wait_until(|h| level(h, "extra one") && level(h, "extra two"))
        .unwrap();

    assert_eq!(fs::read_to_string(&left).unwrap(), LEFT);
    assert_eq!(fs::read_to_string(&right).unwrap(), RIGHT);
}

/// Two lines that differ only in how they end say so; taking the change
/// makes the bytes match, newline included, so the files compare equal.
#[test]
fn a_missing_final_newline_is_named_and_can_be_taken() {
    let Compare { mut h, _tmp, .. } = compare(b"a\nb", b"a\nb\n");
    h.wait_until(|h| {
        let screen = h.screen_to_string();
        screen.contains("no newline at end of file") && screen.contains("LF line ending")
    })
    .unwrap();

    h.run_palette_command("Compare: Take Change from Other Side")
        .unwrap();
    h.wait_until(|h| status_has(h, "Compare: the files are identical"))
        .unwrap();
}

/// The panels scroll together, and the matching lines stay on the same row
/// far from the top — past changes that added and removed lines.
#[test]
fn the_panels_scroll_together_with_matching_lines_level() {
    let left: Vec<String> = (1..=200).map(|i| format!("row {i:03}")).collect();
    let mut right = left.clone();
    right.drain(20..30);
    right[60] = "row CHANGED".to_string();
    for k in 0..15 {
        right.insert(100 + k, format!("inserted {k}"));
    }
    let Compare { mut h, _tmp, .. } = compare_sized(
        (left.join("\n") + "\n").as_bytes(),
        (right.join("\n") + "\n").as_bytes(),
        120,
        24,
    );
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    for _ in 0..140 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.wait_until(|h| level(h, "row 150") && level(h, "row 151"))
        .unwrap();

    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| level(h, "row 200")).unwrap();
}

/// Scrolled so the first line after lines only one side has is at the top,
/// both panels start with it: the filler rows belong to the line before.
#[test]
fn the_line_after_a_one_sided_change_is_level_at_the_top() {
    let left: Vec<String> = (1..=80).map(|i| format!("row {i:03}")).collect();
    let mut right = left.clone();
    right.drain(19..29);
    let Compare { mut h, _tmp, .. } = compare_sized(
        (left.join("\n") + "\n").as_bytes(),
        (right.join("\n") + "\n").as_bytes(),
        120,
        24,
    );
    h.wait_until(|h| status_has(h, "Compare: 1 difference(s)"))
        .unwrap();

    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    // Scroll the view (not the caret) down 29 lines: row 030 on top.
    for _ in 0..29 {
        h.send_key(KeyCode::Down, KeyModifiers::CONTROL).unwrap();
    }
    h.wait_until(|h| row_of(h, "row 030") == Some(2) && level(h, "row 030"))
        .unwrap();
}

/// `rows` lines `row 001`… on the left; the right has `inserted` extra lines
/// after `row 050`. The left's filler rows for them hang below its `row 050`.
fn with_inserted_block(rows: usize, inserted: usize) -> (String, String) {
    with_inserted_block_after(rows, 50, inserted)
}

fn with_inserted_block_after(rows: usize, after: usize, inserted: usize) -> (String, String) {
    let left: Vec<String> = (1..=rows).map(|i| format!("row {i:03}")).collect();
    let mut right = left.clone();
    for k in 0..inserted {
        right.insert(after + k, format!("inserted {k}"));
    }
    (left.join("\n") + "\n", right.join("\n") + "\n")
}

/// Every `row NNN` line on screen is on the same row in both panels.
fn all_rows_level(h: &EditorTestHarness) -> bool {
    let screen = h.screen_to_string();
    let mut labels: Vec<&str> = screen
        .lines()
        .flat_map(|line| {
            line.match_indices("row ")
                .filter_map(|(i, _)| line.get(i..i + 7))
        })
        .collect();
    labels.sort_unstable();
    labels.dedup();
    labels.iter().all(|label| level(h, label))
}

/// The wheel over the side that has no lines for a change scrolls through
/// the filler rows standing in for them, row by row, with the other side
/// showing the change's lines beside them. It used to step over the whole
/// filler block in one notch, the other side jumping past the change.
#[test]
fn the_wheel_scrolls_through_filler_rows() {
    let (left, right) = with_inserted_block(120, 40);
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| status_has(h, "Compare: 1 difference(s)"))
        .unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| row_of(h, "row 001") == Some(2)).unwrap();

    let mut saw_middle_of_change = false;
    while !(level(&h, "row 080") && row_of(&h, "row 080").is_some_and(|r| r < 10)) {
        // Over the left panel.
        h.mouse_scroll_down(10, 10).unwrap();
        assert!(
            all_rows_level(&h),
            "panels out of step:\n{}",
            h.screen_to_string()
        );
        saw_middle_of_change |= row_of(&h, "inserted 20").is_some();
    }
    assert!(
        saw_middle_of_change,
        "never showed the middle of the change"
    );
}

/// The wheel over the side that has the change's lines keeps the other side
/// level: its filler rows go by beside them, and the lines after the change
/// arrive on the same row in both. The other side used to stop at the edge
/// of the change, showing the lines after it beside lines that don't match.
#[test]
fn the_wheel_through_a_change_keeps_the_other_side_level() {
    let (left, right) = with_inserted_block(120, 40);
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| status_has(h, "Compare: 1 difference(s)"))
        .unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| row_of(h, "row 001") == Some(2)).unwrap();

    while !(level(&h, "row 080") && row_of(&h, "row 080").is_some_and(|r| r < 10)) {
        // Over the right panel.
        h.mouse_scroll_down(90, 10).unwrap();
        assert!(
            all_rows_level(&h),
            "panels out of step:\n{}",
            h.screen_to_string()
        );
    }
    while row_of(&h, "row 001").is_none() {
        h.mouse_scroll_up(90, 10).unwrap();
        assert!(
            all_rows_level(&h),
            "panels out of step:\n{}",
            h.screen_to_string()
        );
    }
}

/// Moving the cursor past a block of filler rows scrolls the panels
/// together: the line it lands on is level in both, in the frame the key
/// draws. The pane with the cursor was first placed counting lines, then
/// re-placed in rows after its partner had been synced to the first answer,
/// leaving the two a row apart.
#[test]
fn the_cursor_past_filler_rows_keeps_the_panels_level() {
    let (left, right) = with_inserted_block(120, 40);
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| status_has(h, "Compare: 1 difference(s)"))
        .unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| row_of(h, "row 001") == Some(2)).unwrap();

    for _ in 0..60 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        assert!(
            all_rows_level(&h),
            "panels out of step:\n{}",
            h.screen_to_string()
        );
    }
    assert!(
        level(&h, "row 061"),
        "the cursor's line:\n{}",
        h.screen_to_string()
    );
}

/// The same past the size where the editor stops indexing a file's rows:
/// the cursor's line, just past a block of filler rows, is on screen. Placed
/// by counting lines, the pane scrolled it off the bottom again.
#[test]
fn the_cursor_past_filler_rows_stays_on_screen_in_a_long_file() {
    let (left, right) = with_inserted_block_after(6_000, 5_950, 40);
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| status_has(h, "Compare: 1 difference(s)"))
        .unwrap();
    h.send_key(KeyCode::Char('g'), KeyModifiers::CONTROL)
        .unwrap();
    h.type_text("5948").unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| level(h, "row 5948")).unwrap();

    for _ in 0..3 {
        h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    h.wait_until(|h| status_has(h, "Ln 5951")).unwrap();
    assert!(
        level(&h, "row 5951"),
        "the cursor's line:\n{}",
        h.screen_to_string()
    );
}

/// The cursor's line number, from the status bar.
fn cursor_line(h: &EditorTestHarness) -> usize {
    let status = h.get_status_bar();
    let at = status.find("Ln ").expect("status shows the cursor's line") + 3;
    status[at..]
        .split(|c: char| !c.is_ascii_digit())
        .next()
        .and_then(|n| n.parse().ok())
        .expect("a line number")
}

/// Page Down and Page Up through a block of filler rows keep the cursor on
/// the page: on the text nearest the row it keeps, whenever the page shows
/// any. Counting lines instead of rows, a page landed the cursor as many
/// lines below the filler rows as it had rows to go, off the bottom.
#[test]
fn paging_through_filler_rows_keeps_the_cursor_on_the_page() {
    let (left, right) = with_inserted_block(120, 40);
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| status_has(h, "Compare: 1 difference(s)"))
        .unwrap();
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| row_of(h, "row 001") == Some(2)).unwrap();

    // Line 121 is the empty one after the last newline.
    let on_page = |h: &EditorTestHarness| {
        let screen = h.screen_to_string();
        let label = match cursor_line(h) {
            121 => " 121 │".to_string(),
            line => format!("row {line:03}"),
        };
        !screen.contains("row ") || screen.contains(&label)
    };
    for key in [KeyCode::PageDown, KeyCode::PageUp] {
        for _ in 0..12 {
            h.send_key(key, KeyModifiers::NONE).unwrap();
            assert!(
                on_page(&h) && all_rows_level(&h),
                "the cursor (line {}) off the page:\n{}",
                cursor_line(&h),
                h.screen_to_string()
            );
        }
    }
    assert_eq!(cursor_line(&h), 1);
}

/// When one file ends with a newline and the other doesn't, the first has an
/// empty last line the other lacks. At the end of the files the panels stay
/// level: both at their last page, they stood a row out of step.
#[test]
fn the_panels_stay_level_at_the_end_when_one_file_lacks_a_final_newline() {
    let left: String = (1..=60).map(|i| format!("row {i:03}\n")).collect();
    let right = format!("{left}added one\nadded two");
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| status_has(h, "difference(s)")).unwrap();

    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| row_of(h, "added two").is_some()).unwrap();
    assert!(
        level(&h, "row 060") && all_rows_level(&h),
        "panels out of step:\n{}",
        h.screen_to_string()
    );
}

/// A change only the right side has, taller than the panels, opens on its
/// first lines, beside the line before it, and Next Difference comes back
/// to it the same way. The cursor on the left went to the line after the
/// filler rows, and the view, following it, showed the change's last lines.
#[test]
fn a_tall_change_opens_on_its_first_lines() {
    let (left, mut right) = with_inserted_block(120, 40);
    right = right.replace("row 100\n", "row 100 changed\n");
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| {
        status_has(h, "Compare: 2 difference(s)")
            && level(h, "row 050")
            && row_of(h, "inserted 0") == row_of(h, "row 050").map(|r| r + 1)
    })
    .unwrap();

    h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    h.wait_until(|h| status_has(h, "Difference 2/2") && row_of(h, "row 100 changed").is_some())
        .unwrap();
    h.send_key(KeyCode::F(5), KeyModifiers::ALT).unwrap();
    h.wait_until(|h| {
        status_has(h, "Difference 1/2")
            && level(h, "row 050")
            && row_of(h, "inserted 0") == row_of(h, "row 050").map(|r| r + 1)
    })
    .unwrap();
}

/// The same at the very top of the files, where the filler rows go above
/// the first line: the comparison opens on the change's first line.
#[test]
fn a_tall_change_at_the_top_opens_on_its_first_line() {
    let (left, right) = with_inserted_block_after(60, 0, 40);
    let Compare { mut h, _tmp, .. } = compare_sized(left.as_bytes(), right.as_bytes(), 120, 24);
    h.wait_until(|h| {
        status_has(h, "Compare: 1 difference(s)") && row_of(h, "inserted 0") == Some(2)
    })
    .unwrap();
}

/// Closing the comparison closes its tab and the files it opened, as they
/// had no changes: nothing of the comparison is left.
#[test]
fn closing_the_comparison_closes_the_files_it_opened() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.run_palette_command("Compare: Close").unwrap();
    h.wait_until(|h| {
        let tab_bar = tabs(h);
        !tab_bar.contains("left.txt") && !tab_bar.contains("right.txt")
    })
    .unwrap();
}

/// A file with unsaved changes isn't closed with the comparison: it gets a
/// tab of its own, where it can be saved or discarded.
#[test]
fn closing_the_comparison_keeps_a_file_with_unsaved_changes_in_a_tab() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.type_text("EDIT").unwrap();
    h.wait_until(|h| h.screen_to_string().contains("EDIT"))
        .unwrap();
    h.send_key(KeyCode::Char('w'), KeyModifiers::ALT).unwrap();
    h.wait_until(|h| {
        let tab_bar = tabs(h);
        tab_bar.contains("left.txt*") && !tab_bar.contains("right.txt")
    })
    .unwrap();
}

/// A binary file is not compared: the comparison doesn't open, and the
/// status says why.
#[test]
fn a_binary_file_is_not_compared() {
    let Compare { mut h, _tmp, .. } = launch(b"\xff\x00\nold\nz\n", b"\xff\x00\nnew\nz\n", 120, 30);
    h.wait_until(|h| status_has(h, "is a binary file")).unwrap();
    assert!(!tabs(&h).contains("↔"), "no comparison tab: {:?}", tabs(&h));
}

/// Closing a new file opened from the comparison goes back to the
/// comparison, and only it: neither compared file gets a tab of its own, and
/// the comparison stays open (issue #3688). Closing the new file used to land
/// on the left file as a tab beside the comparison's, whose close then took
/// the comparison down with it.
#[test]
fn closing_a_new_file_returns_to_the_comparison_alone() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.send_key(KeyCode::Char('n'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| tabs(h).contains("[No Name]")).unwrap();

    h.run_palette_command("Close Tab").unwrap();
    h.wait_until(|h| !tabs(h).contains("[No Name]") && level(h, "alpha") && level(h, "foxtrot"))
        .unwrap();
    let tab_bar = tabs(&h);
    assert_eq!(tab_bar.matches(CLOSE).count(), 1, "one tab: {tab_bar:?}");
    assert!(tab_bar.contains("left.txt ↔ right.txt"), "{tab_bar:?}");
}

/// A click past the end of a line lands at the end of that line, on a line
/// the two sides differ in as on one they share, on either side (issue
/// #3689). A changed line's background runs on past its text, and a click
/// on that background used to put the cursor at the start of the line.
#[test]
fn a_click_past_the_end_of_a_changed_line_lands_at_its_end() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();
    let changed = row_of(&h, "charlie").unwrap();
    let shared = row_of(&h, "delta").unwrap();

    // Left panel: `charlie` is changed, `delta` is shared.
    h.mouse_click(40, changed).unwrap();
    h.wait_until(|h| status_has(h, "Ln 3, Col 8")).unwrap();
    h.mouse_click(40, shared).unwrap();
    h.wait_until(|h| status_has(h, "Ln 4, Col 6")).unwrap();

    // Right panel: `CHARLIE changed`.
    h.mouse_click(110, changed).unwrap();
    h.wait_until(|h| status_has(h, "Ln 3, Col 16")).unwrap();
}

/// An unsaved edit marks the side it was made on in the comparison's tab,
/// the way a file's own tab marks its name, and saving takes the mark away
/// again (issue #3691).
#[test]
fn an_unsaved_edit_marks_its_side_of_the_tab() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();
    assert!(
        tabs(&h).contains(" left.txt ↔ right.txt ×"),
        "unmodified: {:?}",
        tabs(&h)
    );

    // The left side has the focus, on the first change.
    h.type_text("Z").unwrap();
    h.wait_until(|h| tabs(h).contains(" left.txt* ↔ right.txt ×"))
        .unwrap();
    h.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| tabs(h).contains(" left.txt ↔ right.txt ×"))
        .unwrap();

    // The right side marks its own name.
    h.run_palette_command("Compare: Switch Side").unwrap();
    h.type_text("Y").unwrap();
    h.wait_until(|h| {
        h.screen_to_string().contains("YCHARLIE") && tabs(h).contains(" left.txt ↔ right.txt* ×")
    })
    .unwrap();

    // Both sides unsaved: both names are marked.
    h.run_palette_command("Compare: Switch Side").unwrap();
    h.type_text("X").unwrap();
    h.wait_until(|h| tabs(h).contains(" left.txt* ↔ right.txt* ×"))
        .unwrap();
}

/// The same with a second split in the window: closing the new file leaves
/// its pane on the comparison, rather than closing the pane and the
/// comparison with it, as a pane whose only *buffer* tab was the new file
/// used to (issue #3688).
#[test]
fn closing_a_new_file_beside_another_split_keeps_the_comparison() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.run_palette_command("Split Horizontal").unwrap();
    h.run_palette_command("Previous Split").unwrap();
    h.wait_until(|h| h.screen_to_string().contains("left.txt ↔ right.txt"))
        .unwrap();
    h.send_key(KeyCode::Char('n'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| h.screen_to_string().contains("[No Name]"))
        .unwrap();

    h.run_palette_command("Close Tab").unwrap();
    h.wait_until(|h| {
        let screen = h.screen_to_string();
        !screen.contains("[No Name]")
            && screen.contains("left.txt ↔ right.txt")
            && screen.contains("CHARLIE changed")
    })
    .unwrap();
}

/// A title too long for the tab strip is shortened, but each side's `*`
/// stays: the strip shortens the two names, not the marks after them. With
/// two `config.yaml`s the names carry their directories, and a narrow
/// terminal caps them; the mark used to be cut off with the name.
#[test]
fn a_shortened_tab_title_keeps_each_sides_mark() {
    let Compare { mut h, _tmp, .. } = launch_files(
        ("old/config.yaml", LEFT.as_bytes()),
        ("new/config.yaml", RIGHT.as_bytes()),
        40,
        20,
    );
    // Both names show, shortened, with no mark yet.
    h.wait_until(|h| {
        let tab_bar = tabs(h);
        tab_bar.contains('↔') && !tab_bar.contains('*') && row_of(h, "CHARLIE").is_some()
    })
    .unwrap();

    // The left side has the focus.
    h.type_text("Z").unwrap();
    h.wait_until(|h| {
        let tab_bar = tabs(h);
        let Some((left, right)) = tab_bar.split_once('↔') else {
            return false;
        };
        left.contains('*') && !right.contains('*')
    })
    .unwrap();
}

/// Creating a new file from the tab strip's `+` leaves the comparison's tab
/// and the new file's, and nothing else: neither compared file gets a tab of
/// its own beside them (issue #3960).
///
/// The `+` menu focused its pane through the buffer the split tree keeps for
/// it, which in a comparison is the left-hand file — borrowed by the group
/// without a tab. Focusing it gave it one, and closing that tab closed the
/// file and the comparison with it.
#[test]
fn a_new_file_from_the_plus_button_adds_only_its_own_tab() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    let plus = plus_col(&h).unwrap_or_else(|| panic!("a `+` on the strip: {:?}", tabs(&h)));
    h.mouse_click(plus, 1).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("New File"))
        .unwrap();
    let (col, row) = h.find_text_on_screen("New File").unwrap();
    h.mouse_click(col + 1, row).unwrap();

    h.wait_until(|h| tabs(h).contains("[No Name]")).unwrap();
    let tab_bar = tabs(&h);
    assert_eq!(
        tab_bar.matches(CLOSE).count(),
        2,
        "the comparison and the new file, and no third tab: {tab_bar:?}"
    );
    assert_eq!(
        tab_bar.matches("left.txt").count(),
        1,
        "`left.txt` named once, as the comparison's left side: {tab_bar:?}"
    );

    // And the comparison outlives the new file, as closing a tab beside it
    // should: the stray tab's close used to take it down.
    h.run_palette_command("Close Tab").unwrap();
    h.wait_until(|h| !tabs(h).contains("[No Name]") && level(h, "alpha"))
        .unwrap();
    assert!(tabs(&h).contains("left.txt ↔ right.txt"), "{:?}", tabs(&h));
}

/// With `editor.auto_hide_tab_bar` on, a window showing only a comparison
/// keeps its tab strip: the two compared files are named there and nowhere
/// else on screen (issue #3961). Auto-hide drops the strip for a window
/// showing a single tab, and the comparison's tab counted as one, so neither
/// file appeared anywhere.
#[test]
fn a_lone_comparison_keeps_its_tab_strip_under_auto_hide() {
    let mut config = Config::default();
    config.editor.auto_hide_tab_bar = true;
    let Compare { mut h, _tmp, .. } = launch_files_with_config(
        ("left.txt", LEFT.as_bytes()),
        ("right.txt", RIGHT.as_bytes()),
        100,
        20,
        config,
    );
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    assert!(
        tabs(&h).contains("left.txt ↔ right.txt"),
        "the strip names both sides: {:?}",
        tabs(&h)
    );
}

/// The host terminal's window title names both compared files, not the
/// left-hand one alone (issue #3961). The title is an OSC 2 sequence rather
/// than anything on screen, so it is read back as the string the editor
/// sends — the same one the daemon forwards.
#[test]
fn the_window_title_names_both_compared_files() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();
    h.render().unwrap();

    let title = h.editor().current_window_title().unwrap_or("").to_string();
    assert!(
        title.starts_with("left.txt ↔ right.txt"),
        "both sides in the window title: {title:?}"
    );

    // And it follows the tab: a new file beside the comparison takes the
    // title, so naming the group's tab did not pin the title to it.
    h.send_key(KeyCode::Char('n'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| tabs(h).contains("[No Name]")).unwrap();
    h.render().unwrap();
    let title = h.editor().current_window_title().unwrap_or("").to_string();
    assert!(!title.contains('↔'), "the new file's own title: {title:?}");
}

/// A plugin re-focusing the comparison's own pane leaves it on the
/// comparison, and gives neither compared file a tab (issue #3960).
///
/// `focusSplit` means "work in this pane". It named the pane by the buffer
/// the split tree keeps for it — in a comparison, a file the group borrowed
/// without a tab — so a plugin restoring the pane it had borrowed focus from
/// (the code tour's `focusSplit` once its panel closes) left a stray tab
/// beside the comparison, whose close took the comparison with it.
#[test]
fn a_plugin_refocusing_the_comparisons_pane_adds_no_tab() {
    let Compare { mut h, _tmp, .. } = compare_with_probe(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.run_palette_command("Refocus: Active Pane").unwrap();
    h.wait_until(|h| status_has(h, "REFOCUSED")).unwrap();

    assert_only_the_comparison(&h);
}

/// Closing a second pane with the mouse leaves the surviving pane on the
/// comparison it was showing, and gives neither compared file a tab
/// (issue #3960). The pane control's `×` pops a confirmation, and confirming
/// re-focused the surviving pane through the buffer the split tree keeps for
/// it, which dropped it out of the comparison and left a stray tab. The
/// keyboard "Close Split" never did this.
#[test]
fn closing_a_split_with_the_mouse_keeps_the_comparison_in_the_other_pane() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    h.run_palette_command("Split Horizontal").unwrap();
    h.wait_until(|h| h.screen_to_string().matches(MAXIMIZE).count() == 2)
        .unwrap();

    // The new pane's close button. Located relative to its row's maximize
    // glyph rather than at a fixed offset, so spacing between the two does
    // not matter.
    let (col, row) = other_pane_close_button(&h);
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Close split"))
        .unwrap();
    let (col, row) = h.find_text_on_screen("Close split").unwrap();
    h.mouse_click(col + 1, row).unwrap();

    h.wait_until(|h| h.screen_to_string().matches(MAXIMIZE).count() == 0)
        .unwrap();
    assert_only_the_comparison(&h);
}

/// Put a live terminal in the comparison's pane and leave it focused, so the
/// key context is `Terminal`. `None` where this environment has no PTY, as
/// the terminal tests do.
///
/// Opened through the editor rather than the `+` menu: the gesture that
/// opens it is not what these tests are about, and `tests/e2e/terminal.rs`
/// sets a focused terminal up the same way.
fn focused_terminal_in_the_comparisons_pane(h: &mut EditorTestHarness) -> Option<PathPin> {
    if native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_err()
    {
        eprintln!("Skipping: PTY not available in this environment");
        return None;
    }
    // `$SHELL` is process-global and other terminal tests pin it too; the
    // guard holds it for the length of the test (CONTRIBUTING Testing 4).
    let shell = pin_posix_shell();
    h.editor_mut().open_terminal();
    h.wait_until(|h| h.editor().is_terminal_mode()).unwrap();
    h.render().unwrap();
    Some(shell)
}

/// Where the comparison's tab is on screen, as `(col, row)`.
///
/// Through the harness' own search rather than a byte offset from
/// `str::find`: the strip's `↔` is three bytes, so a byte offset is a column
/// only by luck, and the search answers with the row as well.
fn comparison_tab(h: &EditorTestHarness) -> (u16, u16) {
    h.find_text_on_screen("left.txt")
        .unwrap_or_else(|| panic!("the comparison's tab: {:?}", tabs(h)))
}

/// Clicking the comparison's tab while a terminal in the same pane holds the
/// keyboard hands the keyboard back to the comparison: what is typed next
/// edits the file on screen.
///
/// A group tab is activated through the split manager, which does not pass
/// the buffer-focus path that brings the key context in line with what the
/// pane shows. The context stayed on `Terminal`, so the keystrokes went to
/// the terminal's process and the comparison the user was looking at never
/// saw them.
#[test]
fn clicking_the_comparisons_tab_away_from_a_terminal_types_into_the_comparison() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();
    let Some(_shell) = focused_terminal_in_the_comparisons_pane(&mut h) else {
        return;
    };

    let (col, row) = comparison_tab(&h);
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| level(h, "alpha")).unwrap();

    h.type_text("Z").unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Zcharlie") && tabs(h).contains("left.txt*"))
        .unwrap();
}

/// The same for the keyboard: cycling onto the comparison's tab from a
/// terminal in the same pane hands the keyboard back to the comparison.
#[test]
fn cycling_onto_the_comparisons_tab_away_from_a_terminal_types_into_it() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();
    let Some(_shell) = focused_terminal_in_the_comparisons_pane(&mut h) else {
        return;
    };

    // `Ctrl+PageDown` is `next_buffer`, one of the actions that reach the
    // editor from a live terminal rather than going to the PTY — which is
    // exactly how a user lands on `cycle_tab` with the key context still on
    // `Terminal`.
    h.send_key(KeyCode::PageDown, KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| level(h, "alpha")).unwrap();

    h.type_text("Z").unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Zcharlie") && tabs(h).contains("left.txt*"))
        .unwrap();
}

/// Clicking into the right-hand side and then leaving the comparison and
/// coming back lands on the right-hand side again — the panel the user
/// chose, not the one the comparison opened on.
///
/// A group remembers its focused panel on its own node so a tab-away/back
/// round trip can restore it, and the plugin path that moves the focus
/// writes it. A *click* into a panel did not: it updated what the pane shows
/// and left the remembered panel saying "left", so coming back silently put
/// the cursor on the other file.
#[test]
fn a_clicked_side_is_still_the_focused_side_after_a_tab_round_trip() {
    let Compare { mut h, _tmp, .. } = compare(LEFT.as_bytes(), RIGHT.as_bytes());
    h.wait_until(|h| status_has(h, "Compare: 3 difference(s)"))
        .unwrap();

    // Click into the right-hand panel, past the end of the line the two
    // sides differ in: `Ln 3, Col 16` is the end of `CHARLIE changed`, a
    // position only the right-hand file has, so it pins which panel the
    // click focused.
    let changed = row_of(&h, "CHARLIE changed").unwrap();
    h.mouse_click(110, changed).unwrap();
    h.wait_until(|h| status_has(h, "Ln 3, Col 16")).unwrap();

    // Leave the comparison for a new file, then click its tab to come back.
    h.send_key(KeyCode::Char('n'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_until(|h| tabs(h).contains("[No Name]")).unwrap();
    let (col, row) = comparison_tab(&h);
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| level(h, "alpha")).unwrap();

    // Typing marks the side it lands on, and it must be the right one.
    h.type_text("Q").unwrap();
    h.wait_until(|h| tabs(h).contains('*')).unwrap();
    let tab_bar = tabs(&h);
    let (left, right) = tab_bar.split_once('↔').unwrap();
    assert!(
        right.contains('*') && !left.contains('*'),
        "the clicked side is the one that takes the edit: {tab_bar:?}"
    );
}
