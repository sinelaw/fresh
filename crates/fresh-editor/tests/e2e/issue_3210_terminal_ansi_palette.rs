//! The 16 ANSI colors programs print in the embedded terminal (`ls --color`,
//! `git`, fastfetch) were one fixed table, whatever the theme or the terminal
//! Fresh runs in shows for them (#3210).
//!
//! They are the theme's (`ui.terminal_ansi_*`), else the outer terminal's own,
//! drawn by number so that it is the one to say what they look like; and a
//! program that asks for one is told what shows. The scrollback follows suit.
//!
//! Output is produced through `printf` with a split argument (`RED_%s`), so
//! the echoed command line never matches what a test looks for.
#![cfg(not(windows))]

use crate::common::global_state::pin_posix_shell;
use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh_input_parser::ColorReport;
use portable_pty::{native_pty_system, PtySize};
use ratatui::style::Color;

/// A theme that sets some of the ANSI colors, and one that sets others.
const FIRST: &str = r#"{
    "name": "ansi-first",
    "ui": {
        "terminal_ansi_red": [1, 2, 3],
        "terminal_ansi_bright_green": [4, 5, 6]
    }
}"#;
const SECOND: &str = r#"{
    "name": "ansi-second",
    "ui": { "terminal_ansi_red": [70, 80, 90] }
}"#;

/// An editor on theme `theme`, a terminal open in it. The temp dir holds the
/// themes and has to outlive it.
fn terminal_on(theme: &str) -> Option<(EditorTestHarness, tempfile::TempDir)> {
    let pty = native_pty_system().openpty(PtySize {
        rows: 1,
        cols: 1,
        pixel_width: 0,
        pixel_height: 0,
    });
    if pty.is_err() {
        eprintln!("Skipping terminal test: PTY not available in this environment");
        return None;
    }
    let temp_dir = tempfile::TempDir::new().unwrap();
    let dirs = fresh::config_io::DirectoryContext::for_testing(temp_dir.path());
    std::fs::create_dir_all(dirs.themes_dir()).unwrap();
    for (name, json) in [("ansi-first", FIRST), ("ansi-second", SECOND)] {
        std::fs::write(dirs.themes_dir().join(format!("{name}.json")), json).unwrap();
    }
    let root = temp_dir.path().join("project_root");
    std::fs::create_dir_all(&root).unwrap();
    let mut config = Config {
        theme: theme.into(),
        ..Config::default()
    };
    // The colors a theme switch settles on, not its cross-fade.
    config.editor.animations = false;
    let mut h = EditorTestHarness::create(
        80,
        24,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(root)
            .with_shared_dir_context(dirs),
    )
    .unwrap();
    h.editor_mut().open_terminal();
    h.render().unwrap();
    Some((h, temp_dir))
}

fn type_into_shell(h: &mut EditorTestHarness, line: &str) {
    h.editor_mut()
        .active_window_mut()
        .send_terminal_input(line.as_bytes());
}

/// Print `RED_n` in red on bright green, and `GREEN_n` in green.
fn print_colors(h: &mut EditorTestHarness, n: u32) {
    type_into_shell(
        h,
        &format!(r"printf '\033[31;102mRED_%s\033[0m \033[32mGREEN_%s\033[0m\n' {n} {n}"),
    );
    type_into_shell(h, "\n");
    h.wait_for_screen_contains(&format!("GREEN_{n}")).unwrap();
}

/// The foreground and background `text` shows in.
fn colors_of(h: &EditorTestHarness, text: &str) -> (Color, Color) {
    let (x, y) = h
        .find_text_on_screen(text)
        .unwrap_or_else(|| panic!("{text:?} not on screen:\n{}", h.screen_to_string()));
    let style = h.get_cell_style(x, y).unwrap();
    (style.fg.unwrap(), style.bg.unwrap())
}

/// Turn the wheel up until `text` shows, on the rows in the middle: it is in
/// the scrollback, whose edge rows are drawn faded.
fn scroll_up_to(h: &mut EditorTestHarness, text: &str) {
    while !h
        .find_text_on_screen(text)
        .is_some_and(|(_, y)| (6..18).contains(&y))
    {
        let before = h.screen_to_string();
        h.mouse_scroll_up(40, 12).unwrap();
        assert_ne!(h.screen_to_string(), before, "{text:?} is not above");
    }
}

fn select_theme(h: &mut EditorTestHarness, name: &str) {
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text("Select Theme").unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_for_screen_contains("Select theme").unwrap();
    h.send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    h.type_text(name).unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_for_prompt_closed().unwrap();
}

/// The theme's ANSI colors are the ones shown, in the live screen and in the
/// scrollback, and output already there follows a change of theme.
#[test]
fn ansi_colors_are_the_themes() {
    let _sh = pin_posix_shell();
    let Some((mut h, _dir)) = terminal_on("ansi-first") else {
        return;
    };
    let first = (Color::Rgb(1, 2, 3), Color::Rgb(4, 5, 6));
    // (Lines above it, so that it can be scrolled to the middle.)
    type_into_shell(&mut h, "seq 60\n");
    print_colors(&mut h, 1);
    assert_eq!(colors_of(&h, "RED_1"), first);

    type_into_shell(
        &mut h,
        "for i in $(seq 60); do echo L$i; done; echo END_$((1+1))\n",
    );
    h.wait_for_screen_contains("END_2").unwrap();
    scroll_up_to(&mut h, "RED_1");
    assert_eq!(colors_of(&h, "RED_1"), first, "in the scrollback");

    // Bright green is not the second theme's: the outer terminal's own.
    let second = (Color::Rgb(70, 80, 90), Color::Indexed(10));
    select_theme(&mut h, "ansi-second");
    scroll_up_to(&mut h, "RED_1");
    assert_eq!(colors_of(&h, "RED_1"), second, "in the scrollback");

    // Back to the live screen.
    h.send_key(KeyCode::Char(' '), KeyModifiers::CONTROL)
        .unwrap();
    print_colors(&mut h, 3);
    assert_eq!(colors_of(&h, "RED_3"), second);
}

/// What a terminal printed keeps its colors when its process exits, and
/// follows the theme from then on too.
#[test]
fn an_exited_terminals_ansi_colors_are_the_themes() {
    let _sh = pin_posix_shell();
    let Some((mut h, _dir)) = terminal_on("ansi-first") else {
        return;
    };
    print_colors(&mut h, 1);
    let live = colors_of(&h, "RED_1");
    type_into_shell(&mut h, "exit\n");
    h.wait_for_screen_contains("(exited)").unwrap();
    assert_eq!(colors_of(&h, "RED_1"), live);

    select_theme(&mut h, "ansi-second");
    assert_eq!(
        colors_of(&h, "RED_1"),
        (Color::Rgb(70, 80, 90), Color::Indexed(10))
    );
}

/// Colors the theme leaves unset are the outer terminal's own, by number,
/// whether or not it ever says what they look like; a program that asks is
/// told what it said, and one the program sets itself is that.
#[test]
fn unset_ansi_colors_are_the_outer_terminals() {
    let _sh = pin_posix_shell();
    let Some((mut h, _dir)) = terminal_on("ansi-second") else {
        return;
    };
    print_colors(&mut h, 1);
    assert_eq!(colors_of(&h, "GREEN_1").0, Color::Indexed(2));

    h.editor_mut()
        .host_color(ColorReport::Palette(2, (0x12, 0x34, 0x56)));
    h.render().unwrap();
    assert_eq!(colors_of(&h, "GREEN_1").0, Color::Indexed(2));
    // Red is the theme's (70, 80, 90), green what the outer terminal said.
    for (n, answer) in [(1, "4;1;rgb:4646/5050/5a5a"), (2, "4;2;rgb:1212/3434/5656")] {
        let length = answer.len() + 3;
        type_into_shell(
            &mut h,
            &format!(
                r"old=$(stty -g); stty raw -echo; printf '\033]4;{n};?\007'; \
                a=$(dd bs=1 count={length} 2>/dev/null | tr -d '\033\007]'); stty $old; echo; echo $a"
            ),
        );
        type_into_shell(&mut h, "\n");
        h.wait_for_screen_contains(answer).unwrap();
    }

    type_into_shell(&mut h, "printf '\\033]4;2;rgb:0a/0b/0c\\007'\n");
    print_colors(&mut h, 4);
    assert_eq!(colors_of(&h, "GREEN_4").0, Color::Rgb(10, 11, 12));
}

/// An editor that draws its own window has no outer terminal to leave a
/// color to.
#[test]
fn unset_ansi_colors_in_the_editors_own_window_are_the_default_ones() {
    let _sh = pin_posix_shell();
    let Some((mut h, _dir)) = terminal_on("ansi-second") else {
        return;
    };
    h.editor_mut().set_outer_terminal(false);
    print_colors(&mut h, 1);
    assert_eq!(
        colors_of(&h, "RED_1"),
        (Color::Rgb(70, 80, 90), Color::Rgb(35, 209, 139))
    );
    assert_eq!(colors_of(&h, "GREEN_1").0, Color::Rgb(13, 188, 121));
}
