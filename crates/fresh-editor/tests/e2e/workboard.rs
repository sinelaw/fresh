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
        // The board is frameless — no title — so it is known by its hint
        // bar's last entry, which a narrow bar never drops.
        s.contains("Esc close")
            && s.contains("Inbox")
            && s.contains("Folders")
            && s.contains("homeproj")
    })
    .unwrap();
}

/// The board's shortcuts are Alt chords.
fn alt(h: &mut EditorTestHarness, code: KeyCode) {
    h.send_key(code, KeyModifiers::ALT).unwrap();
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

    alt(&mut h, KeyCode::Char('4'));
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Backlog  1") && s.contains("Needs me  0") && s.contains("Shipped  0")
    })
    .unwrap();

    // Projects groups the workspace under its repository's directory.
    alt(&mut h, KeyCode::Char('2'));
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
    alt(&mut h, KeyCode::Char('4'));
    h.wait_until(|h| h.screen_to_string().contains("Backlog  1"))
        .unwrap();

    h.send_key(KeyCode::Right, KeyModifiers::SHIFT).unwrap();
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

    alt(&mut h, KeyCode::Char('p'));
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
        h.screen_to_string().contains("Esc close"),
        "a single click leaves the board open:\n{}",
        h.screen_to_string()
    );

    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Esc close"))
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
    // What opening a row does: its page in the browser, through the opener
    // command the dialog has to show exactly.
    let where_ = match outside {
        true => {
            r#"{ where: "your browser", url: `https://tasks.example/${id}?tab=diff&v=2`, commands: [["xdg-open", `https://tasks.example/${id}?tab=diff&v=2`]] }"#
        }
        false => "null",
    };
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
    opensOutside: (id: string) => ({where_}),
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
            alt(&mut h, KeyCode::Char(lens));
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
/// browser) asks first, over the board: Esc says no and leaves the board
/// up; saying yes opens it and the board stays up, on that card.
#[test]
fn a_card_that_opens_outside_the_editor_asks_first_and_keeps_the_board_open() {
    let (_tmp, mut h) = board_with_source(&many_source_plugin(3, true), Config::default());
    let (col, row) = pos_of(&h, "row-01");
    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Open outside Fresh?"))
        .unwrap();
    // The URL and the exact command, quoted as a shell would need it.
    let screen = h.screen_to_string();
    assert!(
        screen.contains("https://tasks.example/r1?tab=diff&v=2")
            && screen.contains("xdg-open 'https://tasks.example/r1?tab=diff&v=2'"),
        "the dialog shows the URL and the command it runs:\n{screen}"
    );
    assert!(
        h.screen_to_string()
            .contains("row-01 opens in your browser"),
        "the dialog names the card and where it opens:\n{}",
        h.screen_to_string()
    );

    // Esc: no — the dialog goes, the board stays, nothing opened.
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Open outside Fresh?"))
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen.contains("Esc close"),
        "Esc keeps the board open:\n{screen}"
    );
    assert!(
        !screen.contains("Opened row-01"),
        "nothing opened:\n{screen}"
    );

    // Enter on the card asks again; Enter on the dialog's Open opens it, and
    // the board stays up.
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Open outside Fresh?"))
        .unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Opened row-01 outside the editor") && !s.contains("Open outside Fresh?")
    })
    .unwrap();
    assert!(
        h.screen_to_string().contains("Esc close"),
        "the board stays open:\n{}",
        h.screen_to_string()
    );

    // Still on the card, and Esc with no dialog up closes the board.
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Esc close"))
        .unwrap();
}

/// The dialog's Cancel button says no, as Esc does.
#[test]
fn the_open_outside_dialog_cancels_from_its_button() {
    let (_tmp, mut h) = board_with_source(&many_source_plugin(3, true), Config::default());
    // The first card is the project's own workspace; the sessions follow.
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Open outside Fresh?"))
        .unwrap();
    let (col, row) = pos_of(&h, "Cancel");
    past_double_click(&h);
    h.mouse_click(col + 1, row).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Open outside Fresh?"))
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen.contains("Esc close"),
        "the board stays open:\n{screen}"
    );
    assert!(!screen.contains("Opened"), "nothing opened:\n{screen}");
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

fn open_dock(h: &mut EditorTestHarness) {
    run_command(h, "Toggle Dock");
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("+ New") && s.contains("[ Board ]")
    })
    .unwrap();
}

/// The Orchestrator dock has a Board button beside `+ New` that opens the
/// Workboard.
#[test]
fn the_dock_board_button_opens_the_workboard() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_dock(&mut h);
    let (col, row) = pos_of(&h, "[ Board ]");
    h.mouse_click(col + 2, row).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Esc close") && s.contains("Inbox") && s.contains("Board")
    })
    .unwrap();
}

/// A few sessions that read like real ones, for the screenshots below.
const SCENE_PLUGIN: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
function register(): void {
  editor.getPluginApi("workboard")?.registerSource({
    id: "scene",
    label: "Codex",
    kind: "running",
    list: () => [
      { id: "a", title: "fix flaky login test", agent: "codex", state: "blocked", where: "cloud", question: "Allow network access to npm?" },
      { id: "b", title: "add CSV export", agent: "codex", state: "done", where: "cloud", status: "codex cloud" },
      { id: "c", title: "upgrade to React 19", agent: "codex", state: "working", where: "cloud", status: "codex cloud" },
      { id: "d", title: "docs: API examples", agent: "claude", state: "idle", where: "cloud", status: "claude.ai" },
    ],
    open: () => null,
    opensOutside: (id: string) => ({
      where: "your browser",
      url: `https://chatgpt.com/codex/tasks/task_${id}9f2c`,
      commands: [["xdg-open", `https://chatgpt.com/codex/tasks/task_${id}9f2c`], ["open", `https://chatgpt.com/codex/tasks/task_${id}9f2c`]],
    }),
  });
}
register();
registerHandler("scene_register", register);
editor.on("ready", "scene_register");
"#;

/// Screenshots of the open-outside confirmation and the dock's Board
/// button, as SVG, into `$WORKBOARD_SHOTS`. Not a test: run by hand with
/// `WORKBOARD_SHOTS=dir cargo test … workboard_screenshots -- --ignored`.
#[test]
#[ignore]
fn workboard_screenshots() {
    let Ok(dir) = std::env::var("WORKBOARD_SHOTS") else {
        return;
    };
    let dir = PathBuf::from(dir);
    fs::create_dir_all(&dir).unwrap();
    let shot = |h: &mut EditorTestHarness, name: &str| {
        h.render().unwrap();
        crate::common::blog_showcase::render_showcase_frame(
            h.buffer(),
            // The renderer always draws a cursor: put it on the frame's
            // bottom-right corner, where it reads as nothing.
            (h.buffer().area.width - 1, h.buffer().area.height - 1),
            None,
            None,
            &dir.join(format!("{name}.svg")),
        )
        .unwrap();
    };

    let (_tmp, root) = setup();
    fs::write(root.join("plugins").join("zz_scene.ts"), SCENE_PLUGIN).unwrap();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_dock(&mut h);
    shot(&mut h, "dock-board-button");

    let (col, row) = pos_of(&h, "[ Board ]");
    h.mouse_click(col + 2, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("fix flaky login test"))
        .unwrap();
    alt(&mut h, KeyCode::Char('1'));
    let (col, row) = pos_of(&h, "add CSV export");
    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Open outside Fresh?"))
        .unwrap();
    shot(&mut h, "workboard-open-outside-confirm");

    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("outside the editor"))
        .unwrap();
    shot(&mut h, "workboard-opened-outside");
}

/// A session whose URL changes while its confirmation is up: Open does not
/// run the new one unseen — it asks again with the URL as it is now, and
/// only that confirmation opens it.
const SHIFTING_PLUGIN: &str = r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
let asked = 0;
function register(): void {
  editor.getPluginApi("workboard")?.registerSource({
    id: "shift",
    label: "Shift",
    kind: "running",
    list: () => [{ id: "s", title: "shifting-task", state: "idle", where: "cloud" }],
    open: () => { editor.setStatus("shift opened"); return null; },
    opensOutside: () => {
      const url = asked++ === 0 ? "https://tasks.example/first" : "https://tasks.example/second";
      return { where: "your browser", url, commands: [["xdg-open", url]] };
    },
  });
}
register();
registerHandler("shift_register", register);
editor.on("ready", "shift_register");
"#;

#[test]
fn a_url_that_changes_under_the_confirmation_is_asked_about_again() {
    let (_tmp, root) = setup();
    fs::write(root.join("plugins").join("zz_shift.ts"), SHIFTING_PLUGIN).unwrap();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    h.wait_until(|h| h.screen_to_string().contains("shifting-task"))
        .unwrap();
    let (col, row) = pos_of(&h, "shifting-task");
    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("tasks.example/first"))
        .unwrap();

    // Open: the URL is not the one shown any more, so it asks again.
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Open outside Fresh?") && s.contains("tasks.example/second")
    })
    .unwrap();
    assert!(
        !h.screen_to_string().contains("Opened shifting-task"),
        "nothing ran on the first confirmation:\n{}",
        h.screen_to_string()
    );

    // Confirmed as shown: now it opens.
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        h.screen_to_string()
            .contains("Opened shifting-task outside the editor")
    })
    .unwrap();
}

/// From the Agents board, `]` goes on to the Tasks board: its own columns,
/// To do / Doing / Done, and no lens tabs.
fn to_tasks_board(h: &mut EditorTestHarness) {
    alt(h, KeyCode::Right);
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("To do") && s.contains("Doing") && s.contains("Done") && !s.contains("Inbox")
    })
    .unwrap();
}

/// On a board too narrow for "nothing here", each empty column's
/// placeholder is cut to its column, as the headings are: none runs on into
/// the gutter and the next.
#[test]
fn a_narrow_boards_empty_columns_keep_apart() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    to_tasks_board(&mut h);
    h.resize(36, 20).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("nothing …"))
        .unwrap();
    let s = h.screen_to_string();
    assert!(
        !s.contains("her nothing") && !s.contains("hernothing"),
        "placeholders run together:\n{s}"
    );
}

fn ctrl(h: &mut EditorTestHarness, ch: char) {
    h.send_key(KeyCode::Char(ch), KeyModifiers::CONTROL)
        .unwrap();
}

/// A hand-made card, all from the keyboard: `a` opens the card page, its
/// fields take a title, labels and a due date, Ctrl+S saves; Shift+→ moves
/// it to Doing, which it keeps across a reopen; Enter edits it; `x` asks,
/// and deletes it on a yes.
#[test]
fn a_task_card_is_made_moved_edited_and_deleted() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    to_tasks_board(&mut h);

    alt(&mut h, KeyCode::Char('a'));
    h.wait_until(|h| h.screen_to_string().contains("New card"))
        .unwrap();
    h.type_text("Release notes").unwrap();
    h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    h.type_text("docs, urgent").unwrap();
    h.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    h.type_text("2099-01-15").unwrap();
    ctrl(&mut h, 's');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Release notes")
            // The due date leads the card's second line, its labels after
            // (cut to the card's width).
            && s.contains("due Jan 15 2099  docs · urg")
            && !s.contains("New card")
    })
    .unwrap();
    assert!(
        pos_of(&h, "Release notes").0 < pos_of(&h, "Doing").0,
        "a new card goes in the first column:\n{}",
        h.screen_to_string()
    );

    // Shift+→: the card slides to Doing, and stays there across a reopen.
    h.send_key(KeyCode::Right, KeyModifiers::SHIFT).unwrap();
    settle(&mut h);
    h.wait_until(|h| pos_of(h, "Release notes").0 >= pos_of(h, "Doing").0)
        .unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("To do"))
        .unwrap();
    run_command(&mut h, "Workboard: Open");
    h.wait_until(|h| h.screen_to_string().contains("Release notes"))
        .unwrap();
    assert!(
        pos_of(&h, "Release notes").0 >= pos_of(&h, "Doing").0,
        "the board reopens on the Tasks board, the card still in Doing:\n{}",
        h.screen_to_string()
    );

    // Enter opens the card's page, with what was typed; Esc goes back.
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Edit card") && s.contains("docs, urgent") && s.contains("2099-01-15")
    })
    .unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Edit card"))
        .unwrap();
    assert!(
        h.screen_to_string().contains("To do"),
        "Esc leaves the page for the board, not the board:\n{}",
        h.screen_to_string()
    );

    // `x` asks first; the dialog opens on Cancel, so Enter alone keeps it.
    alt(&mut h, KeyCode::Char('d'));
    h.wait_until(|h| h.screen_to_string().contains("Delete card?"))
        .unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Delete card?"))
        .unwrap();
    assert!(
        h.screen_to_string().contains("Release notes"),
        "Cancel keeps the card"
    );
    alt(&mut h, KeyCode::Char('d'));
    h.wait_until(|h| h.screen_to_string().contains("Delete card?"))
        .unwrap();
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        !s.contains("Delete card?") && !s.contains("Release notes")
    })
    .unwrap();
}

/// A board's columns and its name are the user's: the Columns page adds
/// one, the Board… page renames the board.
#[test]
fn a_boards_columns_and_name_are_edited() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    to_tasks_board(&mut h);

    let (col, row) = pos_of(&h, "Columns");
    h.mouse_click(col + 1, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Columns of Tasks"))
        .unwrap();
    let (col, row) = pos_of(&h, "+ Add column");
    h.mouse_click(col + 1, row).unwrap();
    // The new row is empty and focused: what is typed is its name.
    h.wait_until(|h| h.screen_to_string().contains("Column name"))
        .unwrap();
    h.type_text("QA").unwrap();
    ctrl(&mut h, 's');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        !s.contains("Columns of Tasks") && s.contains("QA  0")
    })
    .unwrap();

    let (col, row) = pos_of(&h, "Board…");
    h.mouse_click(col + 1, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Board settings"))
        .unwrap();
    h.type_text(" list").unwrap();
    ctrl(&mut h, 's');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        !s.contains("Board settings") && s.contains("Tasks list")
    })
    .unwrap();
}

/// The board needs no Orchestrator: without it, it is a plain task board
/// — cards can still be made, and the board's lenses say what they can.
#[test]
fn the_board_works_without_the_orchestrator() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("plainproj");
    fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "workboard");
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    run_command(&mut h, "Workboard: Open");
    h.wait_until(|h| h.screen_to_string().contains("Agents"))
        .unwrap();
    to_tasks_board(&mut h);
    alt(&mut h, KeyCode::Char('a'));
    h.wait_until(|h| h.screen_to_string().contains("New card"))
        .unwrap();
    h.type_text("Buy milk").unwrap();
    ctrl(&mut h, 's');
    h.wait_until(|h| h.screen_to_string().contains("Buy milk"))
        .unwrap();
}

/// A project with the Workboard, sharing `dir_context` (the editor's data
/// directory, where the board's records are saved) with other editors.
fn shared_editor(
    temp: &std::path::Path,
    name: &str,
    dir_context: &fresh::config_io::DirectoryContext,
) -> EditorTestHarness {
    let root = temp.join(name);
    fs::create_dir_all(root.join("plugins")).unwrap();
    copy_plugin_lib(&root.join("plugins"));
    copy_plugin(&root.join("plugins"), "workboard");
    let mut h = EditorTestHarness::with_shared_dir_context(
        120,
        30,
        Config::default(),
        root,
        dir_context.clone(),
    )
    .unwrap();
    h.render().unwrap();
    h
}

/// Open the board and get to the Tasks board, wherever it opens.
fn open_tasks(h: &mut EditorTestHarness) {
    run_command(h, "Workboard: Open");
    h.wait_until(|h| h.screen_to_string().contains("Board…"))
        .unwrap();
    if !h.screen_to_string().contains("To do") {
        to_tasks_board(h);
    }
}

fn add_card(h: &mut EditorTestHarness, title: &str) {
    alt(h, KeyCode::Char('a'));
    h.wait_until(|h| h.screen_to_string().contains("New card"))
        .unwrap();
    h.type_text(title).unwrap();
    ctrl(h, 's');
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains(title) && !s.contains("New card")
    })
    .unwrap();
}

/// Two editors open at once (two projects) each add a card: neither
/// overwrites the other's, as they did while every card was saved under
/// one key. A third editor started afterwards has both.
#[test]
fn two_editors_at_once_keep_each_others_cards() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir_context = fresh::config_io::DirectoryContext::for_testing(temp.path());
    let mut a = shared_editor(temp.path(), "a", &dir_context);
    let mut b = shared_editor(temp.path(), "b", &dir_context);
    open_tasks(&mut a);
    add_card(&mut a, "Card from A");
    // B read the saved cards before A added its own.
    open_tasks(&mut b);
    add_card(&mut b, "Card from B");
    assert!(
        !b.screen_to_string().contains("Card from A"),
        "B shows what it read when it started"
    );
    drop(a);
    drop(b);

    let mut c = shared_editor(temp.path(), "c", &dir_context);
    open_tasks(&mut c);
    c.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Card from A") && s.contains("Card from B")
    })
    .unwrap();
}

/// The header's board switch follows the board, however it changed:
/// picked in the switch, then `[` back to Agents.
#[test]
fn the_board_switch_follows_the_board() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    let (col, row) = pos_of(&h, "[Agents");
    h.mouse_click(col + 2, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("+ New board…"))
        .unwrap();
    let (col, row) = pos_of(&h, "Tasks");
    h.mouse_click(col + 1, row).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("To do"))
        .unwrap();
    alt(&mut h, KeyCode::Left);
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Inbox") && s.contains("[Agents") && !s.contains("[Tasks")
    })
    .unwrap();
}

/// A plugin's `showConfirm` replaced by another prompt before it is
/// answered still answers: `""`.
#[test]
fn a_replaced_confirmation_answers_empty() {
    let (_tmp, root) = setup();
    fs::write(
        root.join("plugins").join("zz_replaced.ts"),
        r#"/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
editor.on("confirm_result", (d) => editor.setStatus(`answered ${d.id} [${d.button_id}]`));
registerHandler("replaced_ask", () => {
  editor.showConfirm({ id: "q1", title: "Sure?", message: "Really?", buttons: [{ id: "yes", label: "Yes" }, { id: "no", label: "No" }] });
  editor.startPrompt("Something else: ", "other");
});
editor.registerCommand("Replaced Ask", "x", "replaced_ask", null);
"#,
    )
    .unwrap();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    run_command(&mut h, "Replaced Ask");
    h.wait_until(|h| h.screen_to_string().contains("answered q1 []"))
        .unwrap();
}

/// A session whose link is not a web address is not offered: the board
/// says why instead of asking to run nothing.
#[test]
fn a_link_that_is_not_a_web_address_is_refused() {
    let plugin = many_source_plugin(2, true).replace(
        r#"{ where: "your browser", url: `https://tasks.example/${id}?tab=diff&v=2`, commands: [["xdg-open", `https://tasks.example/${id}?tab=diff&v=2`]] }"#,
        r#"{ where: "your browser", url: "file:///etc/passwd", commands: [] }"#,
    );
    let (_tmp, mut h) = board_with_source(&plugin, Config::default());
    let (col, row) = pos_of(&h, "row-01");
    past_double_click(&h);
    h.mouse_click(col, row).unwrap();
    h.mouse_click(col, row).unwrap();
    h.wait_until(|h| {
        h.screen_to_string()
            .contains("Could not open row-01: its link is not a web address")
    })
    .unwrap();
    assert!(
        !h.screen_to_string().contains("Open outside Fresh?"),
        "nothing is offered"
    );
}

/// `a` on a list lens goes to the Board, where the new card shows.
#[test]
fn a_card_added_from_a_list_lens_is_shown() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    alt(&mut h, KeyCode::Char('1'));
    h.wait_until(|h| h.screen_to_string().contains("PARKED"))
        .unwrap();
    add_card(&mut h, "Seen");
    assert!(
        h.screen_to_string().contains("Backlog"),
        "the Board lens is up:\n{}",
        h.screen_to_string()
    );
}

/// Press at `from`, move to `to` a cell at a time (drawing each step, as a
/// terminal's motion events arrive one per frame), and release there when
/// `release` is set.
fn drag(h: &mut EditorTestHarness, from: (u16, u16), to: (u16, u16), release: bool) {
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};
    let ev = |kind, (column, row): (u16, u16)| MouseEvent {
        kind,
        column,
        row,
        modifiers: KeyModifiers::empty(),
    };
    h.send_mouse(ev(MouseEventKind::Down(MouseButton::Left), from))
        .unwrap();
    h.render().unwrap();
    let steps = (to.0 as i32 - from.0 as i32)
        .abs()
        .max((to.1 as i32 - from.1 as i32).abs())
        .max(1);
    for i in 1..=steps {
        let t = i as f32 / steps as f32;
        let at = (
            (from.0 as f32 + (to.0 as f32 - from.0 as f32) * t).round() as u16,
            (from.1 as f32 + (to.1 as f32 - from.1 as f32) * t).round() as u16,
        );
        h.send_mouse(ev(MouseEventKind::Drag(MouseButton::Left), at))
            .unwrap();
        h.render().unwrap();
    }
    if release {
        h.send_mouse(ev(MouseEventKind::Up(MouseButton::Left), to))
            .unwrap();
        h.render().unwrap();
    }
}

/// Let every slide play out: a gap opening or closing takes a fraction of
/// a second on the editor's clock.
fn settle(h: &mut EditorTestHarness) {
    h.advance_time(std::time::Duration::from_millis(400));
    h.wait_until(|h| !h.screen_to_string().contains('┆'))
        .unwrap();
}

/// Dragging a card: it leaves a gap where it was, a gap opens in the
/// column under the pointer with the card outlined in it, and the drop
/// puts it there — to another column, or down its own — in an order that
/// survives a reopen. `Shift+↑` moves it back up from the keyboard.
#[test]
fn a_card_is_dragged_to_another_column_and_down_its_own() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    to_tasks_board(&mut h);
    for t in ["Alpha", "Beta", "Gamma"] {
        add_card(&mut h, t);
    }
    let rows = |h: &EditorTestHarness| ["Alpha", "Beta", "Gamma"].map(|t| pos_of(h, t));
    let [alpha, beta, gamma] = rows(&h);
    assert!(alpha.1 < beta.1 && beta.1 < gamma.1, "made top to bottom");

    // Gamma, held over the empty Doing column: its own place is a gap, and
    // Doing opens one with Gamma outlined in it.
    let doing = pos_of(&h, "Doing");
    let over_doing = (doing.0 + 4, doing.1 + 4);
    drag(&mut h, gamma, over_doing, false);
    h.advance_time(std::time::Duration::from_millis(400));
    h.render().unwrap();
    let mid = h.screen_to_string();
    assert!(mid.contains('┆'), "gaps are outlined:\n{mid}");
    assert!(
        pos_of(&h, "Gamma").0 >= doing.0,
        "Gamma shows where it would land, in Doing:\n{mid}"
    );
    let gap_rows: Vec<usize> = mid
        .lines()
        .enumerate()
        .filter(|(_, l)| l.chars().take(doing.0 as usize).any(|c| c == '┆'))
        .map(|(i, _)| i)
        .collect();
    assert!(
        gap_rows.contains(&(gamma.1 as usize)),
        "To do keeps a gap where Gamma was:\n{mid}"
    );

    // Dropped: Gamma is in Doing, the gap it left closes.
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};
    h.send_mouse(MouseEvent {
        kind: MouseEventKind::Up(MouseButton::Left),
        column: over_doing.0,
        row: over_doing.1,
        modifiers: KeyModifiers::empty(),
    })
    .unwrap();
    settle(&mut h);
    assert!(pos_of(&h, "Gamma").0 >= doing.0, "{}", h.screen_to_string());
    assert!(pos_of(&h, "Alpha").0 < doing.0);

    // Alpha, dragged below Beta in its own column: Beta, then Alpha.
    let [alpha, beta, _] = rows(&h);
    drag(&mut h, alpha, (beta.0, beta.1 + 4), true);
    settle(&mut h);
    let [alpha, beta, _] = rows(&h);
    assert!(
        beta.1 < alpha.1 && alpha.0 < doing.0,
        "Alpha now below Beta:\n{}",
        h.screen_to_string()
    );

    // The order is the user's, kept across a reopen.
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("To do"))
        .unwrap();
    run_command(&mut h, "Workboard: Open");
    h.wait_until(|h| h.screen_to_string().contains("Alpha"))
        .unwrap();
    let [alpha, beta, gamma] = rows(&h);
    assert!(
        beta.1 < alpha.1 && gamma.0 >= doing.0,
        "{}",
        h.screen_to_string()
    );

    // Select Alpha with a click, then Shift+↑: back above Beta.
    past_double_click(&h);
    h.mouse_click(alpha.0, alpha.1).unwrap();
    h.send_key(KeyCode::Up, KeyModifiers::SHIFT).unwrap();
    settle(&mut h);
    h.wait_until(|h| {
        let [a, b, _] = ["Alpha", "Beta", "Gamma"].map(|t| pos_of(h, t));
        a.1 < b.1
    })
    .unwrap();
}

/// Folders lens: a card from the "Outside the editor" group dropped on a
/// folder is refused in the words of the group it is in. It used to say the
/// source's own label ("many are not filed in folders here", or "sessions
/// found in history …") under a heading that names neither.
#[test]
fn dropping_an_outside_card_on_a_folder_names_the_outside_group() {
    let (_tmp, mut h) = board_with_source(&many_source_plugin(1, false), Config::default());
    alt(&mut h, KeyCode::Char('3'));
    h.wait_until(|h| {
        let s = h.screen_to_string();
        s.contains("Outside the editor") && s.contains("Not in a folder")
    })
    .unwrap();

    let card = pos_of(&h, "row-00");
    let folder = pos_of(&h, "Not in a folder");
    drag(&mut h, card, folder, true);
    h.wait_until(|h| h.screen_to_string().contains("Could not move row-00"))
        .unwrap();
    let screen = h.screen_to_string();
    assert!(
        screen
            .contains("Could not move row-00: sessions outside the editor can't be put in folders"),
        "the refusal names the group the card is in:\n{screen}"
    );
}

/// Whether the card titled `title` has the board's selection: its row's
/// border, left of the title, is the heavy one.
fn is_selected(h: &EditorTestHarness, title: &str) -> bool {
    let (x, y) = pos_of(h, title);
    let screen = h.screen_to_string();
    let line: Vec<char> = screen
        .lines()
        .nth(y as usize)
        .unwrap_or("")
        .chars()
        .collect();
    line[..(x as usize).min(line.len())]
        .iter()
        .rev()
        .find(|c| matches!(c, '│' | '┃'))
        == Some(&'┃')
}

/// Where the keyboard goes as cards come and go: an empty board keeps the
/// arrows (they do not switch boards), a deleted card leaves the cursor on
/// the card after it, a page with edits asks before Esc throws them away,
/// and cancelling a new card goes back to the card the cursor was on.
#[test]
fn focus_stays_with_the_cards_through_adds_deletes_and_cancels() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    to_tasks_board(&mut h);

    // Empty: ← and → are the board's, not the board switch's.
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.render().unwrap();
    let s = h.screen_to_string();
    assert!(
        s.contains("To do") && !s.contains("Inbox") && !s.contains("New board"),
        "still on the empty Tasks board:\n{s}"
    );

    for t in ["Alpha", "Beta", "Gamma"] {
        add_card(&mut h, t);
    }
    h.wait_until(|h| is_selected(h, "Gamma")).unwrap();
    h.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| is_selected(h, "Beta")).unwrap();

    // Beta deleted: the cursor is on Gamma, the card after it.
    alt(&mut h, KeyCode::Char('d'));
    h.wait_until(|h| h.screen_to_string().contains("Delete card?"))
        .unwrap();
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !h.screen_to_string().contains("Beta"))
        .unwrap();
    h.wait_until(|h| is_selected(h, "Gamma")).unwrap();

    // A new card with a title typed: Esc asks; Esc there keeps editing.
    alt(&mut h, KeyCode::Char('a'));
    h.wait_until(|h| h.screen_to_string().contains("New card"))
        .unwrap();
    h.type_text("Half").unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Discard changes?"))
        .unwrap();
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        !s.contains("Discard changes?") && s.contains("New card")
    })
    .unwrap();
    // Asked again, Discard: back on the board, on Gamma, and no card made.
    h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("Discard changes?"))
        .unwrap();
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        let s = h.screen_to_string();
        !s.contains("New card") && !s.contains("Discard changes?")
    })
    .unwrap();
    h.wait_until(|h| is_selected(h, "Gamma")).unwrap();
    assert!(!h.screen_to_string().contains("Half"));
}

/// Whether the Inbox shows the workspace's row (the PARKED group is open).
fn card_row_shown(h: &EditorTestHarness) -> bool {
    h.screen_to_string()
        .lines()
        .any(|l| l.contains("homeproj") && !l.contains("PARKED") && !l.contains("Tab/M-1-4"))
}

/// A folded group stays folded across a lens switch and back, and → on a
/// folded heading unfolds it with the cursor left on the heading (Enter
/// there folds it again rather than opening the card under it).
#[test]
fn a_fold_survives_a_lens_switch_and_right_keeps_the_heading() {
    let (_tmp, root) = setup();
    let mut h =
        EditorTestHarness::with_config_and_working_dir(120, 30, Config::default(), root).unwrap();
    h.render().unwrap();
    open_board(&mut h);
    h.wait_until(|h| h.screen_to_string().contains("PARKED") && card_row_shown(h))
        .unwrap();

    // ← climbs from the card to its heading, ← again folds it.
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.render().unwrap();
    h.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !card_row_shown(h)).unwrap();

    // → unfolds it with the cursor still on the heading: Enter there folds
    // it again rather than opening the card.
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.wait_until(card_row_shown).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !card_row_shown(h) && h.screen_to_string().contains("PARKED"))
        .unwrap();

    alt(&mut h, KeyCode::Char('2'));
    h.wait_until(|h| h.screen_to_string().contains("homeproj  1"))
        .unwrap();
    alt(&mut h, KeyCode::Char('1'));
    h.wait_until(|h| h.screen_to_string().contains("PARKED"))
        .unwrap();
    for _ in 0..5 {
        h.render().unwrap();
    }
    let screen = h.screen_to_string();
    assert!(
        !card_row_shown(&h),
        "the fold is kept across lenses:\n{screen}"
    );

    // And the cursor came back onto the folded heading: → and Enter work there.
    h.send_key(KeyCode::Right, KeyModifiers::NONE).unwrap();
    h.wait_until(card_row_shown).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| !card_row_shown(h) && h.screen_to_string().contains("PARKED"))
        .unwrap();
}
