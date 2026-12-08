//! What a child program in the integrated terminal actually receives.
//!
//! Each test runs a tiny raw-mode byte dumper as the terminal's shell: it
//! prints every byte it reads from the PTY as ` xx` hex, so the screen shows
//! exactly what the editor forwarded. A sentinel key (`z`, ` 7a`) typed after
//! the key under test is the semantic wait — it lands under either behaviour,
//! and what precedes it says whether the key reached the child.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, Keybinding, TerminalShellConfig};
use fresh::session_daemon::input_parser::{Event, InputParser};
use portable_pty::{native_pty_system, PtySize};

pub(crate) fn pty_available() -> bool {
    native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok()
}

/// A config whose terminal runs the byte dumper, on the default keymap
/// (`Config::default()` picks `macos` on macOS).
fn dumper_config() -> Config {
    dumper_config_with_setup("")
}

/// [`dumper_config`] whose child first writes `setup` — terminal mode
/// requests, as a TUI would make them — before reporting `READY`.
pub(crate) fn dumper_config_with_setup(setup: &str) -> Config {
    let mut config = Config::default();
    config.active_keybinding_map = fresh::config::KeybindingMapName("default".to_string());
    config.terminal.shell = Some(TerminalShellConfig {
        command: "/bin/sh".into(),
        args: vec![
            "-c".into(),
            format!(
                "stty raw -echo; printf '{setup}READY\\r\\n'; \
                 while :; do \
                   b=$(dd bs=1 count=1 2>/dev/null | od -An -tx1 | tr -d ' \\n'); \
                   printf ' %s' \"$b\"; \
                 done"
            ),
        ],
    });
    config
}

/// Open the dumper terminal and wait until it is reading.
pub(crate) fn open_dumper(config: Config) -> EditorTestHarness {
    let mut harness = EditorTestHarness::with_temp_project_and_config(100, 30, config).unwrap();
    harness.editor_mut().open_terminal();
    harness.wait_for_screen_contains("READY").unwrap();
    harness
}

/// Feed raw bytes, as the host terminal sends them, through the input parser
/// into the editor — the path a real keystroke takes.
fn send_bytes(harness: &mut EditorTestHarness, bytes: &[u8]) {
    for event in InputParser::new().parse(bytes) {
        if let Event::Key(press) = event {
            harness.send_key_press(press).unwrap();
        }
    }
}

/// Press the sentinel and wait for the child to report it.
pub(crate) fn send_sentinel(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_screen_contains(" 7a").unwrap();
}

/// Issue #3270: a user `noop` binding for Ctrl+Q in the `terminal` context
/// must stop the editor's own Ctrl+Q (quit) and hand the key to the child,
/// so a non-modal editor running in the terminal can use it.
#[test]
#[cfg(unix)]
fn terminal_noop_binding_sends_ctrl_q_to_the_child_instead_of_quitting() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut config = dumper_config();
    config.keybindings.push(Keybinding {
        key: "q".into(),
        modifiers: vec!["ctrl".into()],
        keys: Vec::new(),
        chord: String::new(),
        action: "noop".into(),
        args: Default::default(),
        when: Some("terminal".into()),
    });
    let mut harness = open_dumper(config);

    harness
        .send_key(KeyCode::Char('q'), KeyModifiers::CONTROL)
        .unwrap();
    send_sentinel(&mut harness);

    let screen = harness.screen_to_string();
    assert!(
        !harness.editor().should_quit(),
        "Ctrl+Q bound to noop in the terminal context must not quit the editor"
    );
    assert!(
        screen.contains(" 11 7a"),
        "Ctrl+Q (0x11) must reach the child before the sentinel.\nScreen:\n{screen}"
    );
}

/// Issue #3169: Ctrl+J arrives from the host terminal as LF (0x0A) and must
/// reach the child as LF, not as Enter's CR — programs such as coding agents
/// insert a newline on Ctrl+J and submit on Enter.
#[test]
#[cfg(unix)]
fn ctrl_j_reaches_the_child_as_lf_and_enter_as_cr() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut harness = open_dumper(dumper_config());

    send_bytes(&mut harness, b"\n");
    send_bytes(&mut harness, b"\r");
    send_sentinel(&mut harness);

    let screen = harness.screen_to_string();
    assert!(
        screen.contains(" 0a 0d 7a"),
        "Ctrl+J must reach the child as LF (0a) and Enter as CR (0d).\nScreen:\n{screen}"
    );
}

/// Issue #3323: a TUI that turns on the kitty keyboard protocol (`CSI > 1 u`)
/// must be able to tell Shift+Enter from Enter — it arrives as `CSI 13;2u`
/// (`1b 5b 31 33 3b 32 75`), while plain Enter stays a CR. The child's
/// protocol query (`CSI ? u`) is answered first with the pushed flags
/// (`CSI ? 1 u`), which is how a TUI learns it can ask for this at all.
#[test]
#[cfg(unix)]
fn shift_enter_reaches_a_kitty_protocol_child_as_csi_u() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut harness = open_dumper(dumper_config_with_setup("\\033[>1u\\033[?u"));

    harness
        .send_key(KeyCode::Enter, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    send_sentinel(&mut harness);

    let screen = harness.screen_to_string();
    assert!(
        screen.contains(" 1b 5b 3f 31 75 1b 5b 31 33 3b 32 75 0d 7a"),
        "Shift+Enter must reach a kitty-protocol child as CSI 13;2u, and Enter \
         as CR.\nScreen:\n{screen}"
    );
}

/// The control: a child that never asked for the kitty protocol keeps the
/// legacy encoding, where Shift+Enter has no form of its own and is a CR.
#[test]
#[cfg(unix)]
fn shift_enter_stays_cr_for_a_legacy_child() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut harness = open_dumper(dumper_config());

    harness
        .send_key(KeyCode::Enter, KeyModifiers::SHIFT)
        .unwrap();
    send_sentinel(&mut harness);

    let screen = harness.screen_to_string();
    assert!(
        screen.contains(" 0d 7a"),
        "Without the kitty protocol, Shift+Enter must stay a plain CR.\nScreen:\n{screen}"
    );
}

/// Issue #3408: the disambiguate level covers more than Enter/Tab/Backspace.
/// Esc (`CSI 27u`), Ctrl+I — legacy Tab — (`CSI 105;5u`), Alt+A — legacy
/// `ESC a` — (`CSI 97;3u`) and Shift+Tab (`CSI 9;2u`) must each reach a
/// kitty-protocol child in their CSI-u form, while plain text (the sentinel)
/// stays text.
#[test]
#[cfg(unix)]
fn esc_and_ctrl_alt_chords_reach_a_kitty_protocol_child_as_csi_u() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut harness = open_dumper(dumper_config_with_setup("\\033[>1u"));

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('i'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::BackTab, KeyModifiers::NONE)
        .unwrap();
    send_sentinel(&mut harness);

    let screen = harness.screen_to_string();
    assert!(
        screen.contains(
            " 1b 5b 32 37 75 \
             1b 5b 31 30 35 3b 35 75 \
             1b 5b 39 37 3b 33 75 \
             1b 5b 39 3b 32 75 7a"
        ),
        "Esc, Ctrl+I, Alt+A and Shift+Tab must reach a kitty-protocol child as \
         CSI 27u, CSI 105;5u, CSI 97;3u and CSI 9;2u.\nScreen:\n{screen}"
    );
}

/// The control: without the protocol the same keys keep their legacy bytes
/// (ESC, TAB, `ESC a`, `CSI Z`).
#[test]
#[cfg(unix)]
fn esc_and_ctrl_alt_chords_stay_legacy_for_a_legacy_child() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut harness = open_dumper(dumper_config());

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('i'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::BackTab, KeyModifiers::NONE)
        .unwrap();
    send_sentinel(&mut harness);

    let screen = harness.screen_to_string();
    assert!(
        screen.contains(" 1b 09 1b 61 1b 5b 5a 7a"),
        "Without the kitty protocol these keys must keep their legacy bytes.\n\
         Screen:\n{screen}"
    );
}

/// Issue #3408: a child that pushes "report all keys as escape codes"
/// (`CSI > 9 u`, with disambiguate) gets text keys and plain Enter as CSI u
/// too: `a` is `CSI 97u` and Enter `CSI 13u`. The sentinel `z` is itself
/// `CSI 122u` (`31 32 32 75`) here.
#[test]
#[cfg(unix)]
fn report_all_keys_sends_text_and_enter_as_csi_u() {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return;
    }
    let mut harness = open_dumper(dumper_config_with_setup("\\033[>9u"));

    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::NONE)
        .unwrap();
    // The sentinel in either encoding, so a child handed legacy bytes fails
    // the assertion below instead of never satisfying the wait.
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(" 31 32 32 75") || screen.contains(" 7a")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains(" 1b 5b 39 37 75 1b 5b 31 33 75 1b 5b 31 32 32 75"),
        "Under \"report all keys\", `a`, Enter and `z` must reach the child as \
         CSI 97u, CSI 13u and CSI 122u.\nScreen:\n{screen}"
    );
}

/// Issue #3785: leave the live terminal for scrollback with `leave`, resume it
/// with `resume` (both raw host bytes), then press a second sentinel (`y`,
/// ` 79`). Returns the screen once that reached the child.
#[cfg(unix)]
fn scrollback_round_trip(leave: &[u8], resume: &[u8]) -> Option<String> {
    if !pty_available() {
        eprintln!("Skipping: PTY not available in this environment");
        return None;
    }
    let mut config = dumper_config();
    // Late PTY output must not snap the scrollback view back to live while
    // the test is looking at it.
    config.terminal.jump_to_end_on_output = false;
    let mut harness = open_dumper(config);
    // Settle input routing on the live terminal before the chords under test.
    send_sentinel(&mut harness);
    send_bytes(&mut harness, leave);
    assert!(
        !harness.editor().is_terminal_mode(),
        "the leave chord must switch to scrollback"
    );
    send_bytes(&mut harness, resume);
    assert!(
        harness.editor().is_terminal_mode(),
        "the resume chord must switch back to the live terminal"
    );
    harness
        .send_key(KeyCode::Char('y'), KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_screen_contains(" 79").unwrap();
    Some(harness.screen_to_string())
}

/// Legacy Ctrl+Space arrives as NUL (Ctrl+@). It used to leave the terminal
/// but not come back from scrollback.
#[test]
#[cfg(unix)]
fn legacy_ctrl_space_resumes_from_scrollback_without_reaching_the_child() {
    let Some(screen) = scrollback_round_trip(&[0x00], &[0x00]) else {
        return;
    };
    assert!(
        !screen.contains(" 00"),
        "the resume chord must not reach the child.\nScreen:\n{screen}"
    );
}

/// Ctrl+Space as CSI-u resumed, but its NUL was also sent to the program.
#[test]
#[cfg(unix)]
fn kitty_ctrl_space_resume_is_not_sent_to_the_child() {
    let Some(screen) = scrollback_round_trip(b"\x1b[32;5u", b"\x1b[32;5u") else {
        return;
    };
    assert!(
        !screen.contains(" 00"),
        "the resume chord must not reach the child.\nScreen:\n{screen}"
    );
}

/// Resuming with Ctrl+] sent a stray `^]`, which bash reads as
/// character-search and which then swallows the next key typed.
#[test]
#[cfg(unix)]
fn ctrl_bracket_resume_is_not_sent_to_the_child() {
    let Some(screen) = scrollback_round_trip(&[0x00], &[0x1d]) else {
        return;
    };
    assert!(
        !screen.contains(" 1d"),
        "the resume chord must not reach the child.\nScreen:\n{screen}"
    );
}
