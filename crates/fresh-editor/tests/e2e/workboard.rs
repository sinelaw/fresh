//! E2E coverage for the Workboard plugin: the full-screen board over the
//! Orchestrator's workspaces. One local workspace (the project itself) is
//! enough to drive the wiring — the palette command, the lens keys, pinning
//! a card on the Board, the pin and lens surviving a close and reopen, the
//! mouse (a click selects, a double click opens), the jump command with
//! nothing to jump to, and another plugin adding sessions through the
//! exported `registerSource`. Sorting and layout are covered
//! by the plugin's own unit tests (`plugins/tests/workboard_*.test.ts`).
//!
//! Driven through the keyboard, asserted on rendered output.
#![cfg(unix)]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use std::fs;
use std::path::PathBuf;

/// A git project with the Orchestrator and the Workboard installed.
fn setup() -> (tempfile::TempDir, PathBuf) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("homeproj");
    fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");
    copy_plugin(&plugins_dir, "workboard");
    fs::write(root.join("readme.txt"), "hello\n").unwrap();
    assert!(std::process::Command::new("git")
        .args(["init", "-q"])
        .current_dir(&root)
        .status()
        .unwrap()
        .success());
    (temp_dir, root)
}

fn run_command(h: &mut EditorTestHarness, name: &str) {
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text(name).unwrap();
    h.wait_until(|h| h.screen_to_string().contains(name))
        .unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
}

fn open_board(h: &mut EditorTestHarness) {
    run_command(h, "Workboard: Open");
    h.wait_until(|h| {
        let s = h.screen_to_string();
        // The board is frameless — no title — so it is known by its own
        // lens-switch hint.
        s.contains("Tab/1-4")
            && s.contains("Inbox")
            && s.contains("Folders")
            && s.contains("homeproj")
    })
    .unwrap();
}

fn press(h: &mut EditorTestHarness, ch: char) {
    h.send_key(KeyCode::Char(ch), KeyModifiers::NONE).unwrap();
}

/// The board opens on the Inbox, where an idle workspace is parked; `4`
/// switches to the Board, where a clean idle workspace is in Backlog.
#[test]
fn board_opens_on_the_inbox_and_switches_lens() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    h.wait_until(|h| h.screen_to_string().contains("PARKED"))
        .unwrap();

    press(&mut h, '4');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Backlog  1") && s.contains("Needs me  0") && s.contains("Shipped  0")
    })
    .unwrap();

    // Projects groups the workspace under its repository's directory.
    press(&mut h, '2');
    h.wait_until(|h| !h.screen_to_string().contains("Backlog  1"))
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen.contains("homeproj  1"),
        "Projects lists the repo with its count:\n{screen}"
    );
}

/// `>` pins the card one column right; the pin and the lens survive closing
/// and reopening the board, and `p` unpins it.
#[test]
fn a_pinned_card_stays_put_across_a_reopen() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    press(&mut h, '4');
    h.wait_until(|h| h.screen_to_string().contains("Backlog  1"))
        .unwrap();

    press(&mut h, '>');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Backlog  0") && s.contains("Needs me  1") && s.contains("⊙")
    })
    .unwrap();

    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Needs me  1"))
        .unwrap();

    open_board(&mut h);
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Needs me  1") && s.contains("⊙")
    })
    .unwrap();

    press(&mut h, 'p');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Backlog  1") && !s.contains("⊙")
    })
    .unwrap();
}

/// With no agent waiting and no unseen finished work, the jump command says
/// so rather than moving anywhere.
#[test]
fn next_waiting_agent_with_nothing_waiting_says_so() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    run_command(&mut h, "Workboard: Next Waiting Agent");
    h.wait_until(|h| h.screen_to_string().contains("nothing needs you"))
        .unwrap();
}

/// The screen cell (col, row) where `needle` starts.
fn pos_of(h: &EditorTestHarness, needle: &str) -> (u16, u16) {
    let screen = h.screen_to_string();
    screen
        .lines()
        .enumerate()
        .find_map(|(r, l)| {
            l.find(needle)
                .map(|b| (l[..b].chars().count() as u16, r as u16))
        })
        .unwrap_or_else(|| panic!("screen missing '{needle}':\n{screen}"))
}

/// Past the double-click window, so the next press starts a fresh count.
fn past_double_click(h: &EditorTestHarness) {
    let window = h.config().editor.double_click_time_ms.saturating_mul(2);
    h.advance_time(std::time::Duration::from_millis(window));
}

/// A click on a card only selects it — the board stays up — and a double
/// click opens its workspace, as Enter does, which closes the board.
#[test]
fn a_click_selects_a_card_and_a_double_click_opens_it() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    h.wait_until(|h| h.screen_to_string().contains("PARKED"))
        .unwrap();
    let (col, row) = pos_of(&h, "homeproj");

    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    past_double_click(&h);
    h.render().unwrap();
    assert!(
        h.screen_to_string().contains("Tab/1-4"),
        "a single click leaves the board open:\n{}",
        h.screen_to_string()
    );

    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Tab/1-4"))
        .unwrap();
}

/// A plugin that adds one waiting cloud session through the Workboard's
/// exported API, and says which item it was asked to open.
const SOURCE_PLUGIN: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
function register(): void {
  editor.getPluginApi("workboard")?.registerSource({
    id: "test-source",
    label: "Test",
    kind: "running",
    list: () => [{ id: "s1", title: "cloud-agent", state: "blocked", where: "cloud", question: "Ship it?" }],
    open: (id: string) => {
      editor.setStatus(`test-source opened ${id}`);
      return null;
    },
  });
}
register();
registerHandler("test_source_register", register);
editor.on("ready", "test_source_register");
"#;

/// A session another plugin registers is listed by its state — waiting,
/// with its question — and Enter on it hands it back to that plugin.
#[test]
fn a_registered_source_is_listed_and_opened_through_its_plugin() {
    let (_tmp, root) = setup();
    fs::write(
        root.join("plugins").join("zz_test_source.ts"),
        SOURCE_PLUGIN,
    )
    .unwrap();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("NEEDS YOU") && s.contains("cloud-agent") && s.contains("Ship it?")
    })
    .unwrap();

    // Nothing in the editor is waiting, so the board starts on the first
    // card: the waiting session, at the top of the Inbox.
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("test-source opened s1"))
        .unwrap();
}

/// A plugin that adds `n` parked sessions (`row-00` …) and, when
/// `outside` is set, says they open outside the editor — as a Codex Cloud
/// task opens its page in the browser.
fn many_source_plugin(n: usize, outside: bool) -> String {
    format!(
        r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
function register(): void {{
  editor.getPluginApi("workboard")?.registerSource({{
    id: "many",
    label: "Many",
    kind: "running",
    list: () => Array.from({{ length: {n} }}, (_, i) => ({{
      id: `r${{i}}`,
      title: `row-${{String(i).padStart(2, "0")}}`,
      state: "idle",
      where: "cloud",
    }})),
    open: (id: string) => {{
      editor.setStatus(`many opened ${{id}}`);
      return null;
    }},
    opensOutside: () => {outside},
  }});
}}
register();
registerHandler("many_register", register);
editor.on("ready", "many_register");
"#
    )
}

fn board_with_source(plugin: &str, config: Config) -> (tempfile::TempDir, EditorTestHarness) {
    let (tmp, root) = setup();
    fs::write(root.join("plugins").join("zz_many.ts"), plugin).unwrap();
    let mut h = EditorTestHarness::with_config_and_working_dir(120, 30, config, root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    h.wait_until(|h| h.screen_to_string().contains("row-00"))
        .unwrap();
    (tmp, h)
}

/// The screen row `needle` is drawn on.
fn row_of(h: &EditorTestHarness, needle: &str) -> u16 {
    pos_of(h, needle).1
}

/// One wheel notch moves the board's lists one row — the Inbox's table and
/// the Board's columns of cards alike — whether the editor walks a notch's
/// lines one at a time (smooth scrolling) or delivers them at once.
#[test]
fn a_wheel_notch_scrolls_the_board_one_row() {
    for smooth in [false, true] {
        let mut config = Config::default();
        config.editor.smooth_scroll = smooth;
        config.editor.mouse_wheel_scroll_lines = 3;
        let (_tmp, mut h) = board_with_source(&many_source_plugin(60, false), config);
        // A card the window shows with room to move up: the Board's columns
        // hold a handful of four-row cards.
        for (lens, needle) in [('1', "row-05"), ('4', "row-03")] {
            press(&mut h, lens);
            h.wait_until(|h| h.screen_to_string().contains(needle))
                .unwrap();
            let (col, _) = pos_of(&h, needle);
            for _ in 0..2 {
                let before = row_of(&h, needle);
                h.mouse_scroll_down(col, before).unwrap();
                // Let a walk, if one were armed, play out.
                for _ in 0..10 {
                    std::thread::sleep(std::time::Duration::from_millis(20));
                    h.render().unwrap();
                }
                let after = row_of(&h, needle);
                assert_eq!(
                    before - after,
                    1,
                    "lens {lens}, smooth {smooth}: one notch, one row:\n{}",
                    h.screen_to_string()
                );
            }
        }
    }
}

/// A session that opens outside the editor (a cloud task's page in the
/// browser) leaves the board up, on that card, and says it opened.
#[test]
fn a_card_that_opens_outside_the_editor_keeps_the_board_open() {
    let (_tmp, mut h) = board_with_source(&many_source_plugin(3, true), Config::default());
    let (col, row) = pos_of(&h, "row-01");
    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| {
        h.screen_to_string()
            .contains("Opened row-01 outside the editor")
    })
    .unwrap();
    assert!(
        h.screen_to_string().contains("1 Inbox"),
        "the board stays open:\n{}",
        h.screen_to_string()
    );
    // Still focused on the card: Enter opens it again, from the keyboard.
    past_double_click(&h);
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        h.screen_to_string()
            .contains("Opened row-02 outside the editor")
    })
    .unwrap();
}

/// A click on a session's row selects it, as it does a workspace's: Enter
/// right after opens the row clicked.
#[test]
fn a_click_selects_a_session_row() {
    let (_tmp, mut h) = board_with_source(&many_source_plugin(3, false), Config::default());
    let (col, row) = pos_of(&h, "row-02");
    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    past_double_click(&h);
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("many opened r2"))
        .unwrap();
}
