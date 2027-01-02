//! E2E: a plugin adds a language server in the settings and starts it, or
//! takes it out and stops it, leaving the language's other servers be.
//!
//! This is how Check Spelling (the spell_check plugin) turns a spell
//! checker on for Markdown: `saveSetting("lsp.markdown", [...])`, a value
//! that leaves the server's other fields to their defaults, applied live,
//! then `restartLspForLanguage("markdown", "<its name>")`.
#![cfg(feature = "plugins")]

use crate::common::fake_lsp::FakeLspServer;
use crate::common::harness::{copy_plugin_lib, EditorTestHarness, HarnessOptions};
use fresh::input::keybindings::Action;
use std::fs;

/// Whether the file on screen has diagnostics: the status bar counts them.
fn diagnostics_shown(h: &EditorTestHarness) -> bool {
    h.get_status_bar().contains("E:")
}

/// Bring `file`, which has `text` in it, to the front.
fn show(h: &mut EditorTestHarness, file: &std::path::Path, text: &str) {
    h.open_file(file).unwrap();
    h.wait_for_screen_contains(text).unwrap();
}

#[test]
#[cfg_attr(target_os = "windows", ignore = "FakeLspServer uses Bash")]
fn a_server_a_plugin_adds_starts_and_one_it_removes_stops() {
    let temp = tempfile::TempDir::new().unwrap();
    let _server = FakeLspServer::spawn_many_diagnostics(temp.path(), 2).unwrap();
    let script = FakeLspServer::many_diagnostics_script_path(temp.path());
    let root = temp.path().join("project");
    let plugins_dir = root.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    let plugin = format!(
        r#"
const editor = getEditor();
const CHECKER = {{ command: {script:?}, args: [], name: "Checker", auto_start: true }};
function setChecker(on: boolean): void {{
  editor.setStatus("checker " + on);
  editor.saveSetting("lsp.markdown", on ? [CHECKER] : []);
  editor.restartLspForLanguage("markdown", "Checker");
}}
registerHandler("checkerOn", () => setChecker(true));
registerHandler("checkerOff", () => setChecker(false));
editor.registerCommand("Checker On", "", "checkerOn", null);
editor.registerCommand("Checker Off", "", "checkerOff", null);
"#,
        script = script.to_string_lossy()
    );
    fs::write(plugins_dir.join("checker.ts"), plugin).unwrap();
    let doc = root.join("doc.md");
    fs::write(&doc, "line one here\nline two here\n").unwrap();

    let mut h = EditorTestHarness::create(
        100,
        20,
        HarnessOptions::new()
            .with_working_dir(root)
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(Action::WorkspaceTrustTrust);
    h.open_file(&doc).unwrap();
    h.wait_for_screen_contains("line one").unwrap();
    assert!(!diagnostics_shown(&h));

    h.run_palette_command("Checker On").unwrap();
    h.wait_until(diagnostics_shown).unwrap();

    h.run_palette_command("Checker Off").unwrap();
    h.wait_until(|h| !diagnostics_shown(h)).unwrap();
}

/// One program may be a server of several languages under one name: Check
/// Spelling's Harper is Markdown's and plain text's. Each is a process of
/// its own, so starting or stopping one must leave the other's be. Started
/// one after the other, the second used to shut the first down: with any
/// text file open beside the Markdown one, spelling was "on" and nothing in
/// the Markdown file was marked.
#[test]
#[cfg_attr(target_os = "windows", ignore = "FakeLspServer uses Bash")]
fn servers_of_one_name_in_two_languages_start_and_stop_apart() {
    let temp = tempfile::TempDir::new().unwrap();
    let _server = FakeLspServer::spawn_many_diagnostics(temp.path(), 2).unwrap();
    let script = FakeLspServer::many_diagnostics_script_path(temp.path());
    let root = temp.path().join("project");
    let plugins_dir = root.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    let plugin = format!(
        r#"
const editor = getEditor();
const CHECKER = {{ command: {script:?}, args: [], name: "Checker", auto_start: true }};
function setChecker(languages: string[], on: boolean): void {{
  for (const l of languages) editor.saveSetting("lsp." + l, on ? [CHECKER] : []);
  for (const l of languages) editor.restartLspForLanguage(l, "Checker");
}}
registerHandler("bothOn", () => setChecker(["markdown", "text"], true));
registerHandler("bothOff", () => setChecker(["markdown", "text"], false));
registerHandler("textOff", () => setChecker(["text"], false));
// As Check Spelling does with no Markdown file open: set for both languages,
// started for the one that has files.
registerHandler("onForText", () => {{
  editor.saveSetting("lsp.markdown", [CHECKER]);
  setChecker(["text"], true);
}});
editor.registerCommand("Both On", "", "bothOn", null);
editor.registerCommand("Both Off", "", "bothOff", null);
editor.registerCommand("Text Off", "", "textOff", null);
editor.registerCommand("On For Text", "", "onForText", null);
"#,
        script = script.to_string_lossy()
    );
    fs::write(plugins_dir.join("checker.ts"), plugin).unwrap();
    let text = root.join("notes.txt");
    let doc = root.join("doc.md");
    fs::write(&text, "text one here\ntext two here\n").unwrap();
    fs::write(&doc, "line one here\nline two here\n").unwrap();

    let mut h = EditorTestHarness::create(
        100,
        20,
        HarnessOptions::new()
            .with_working_dir(root)
            .without_empty_plugins_dir(),
    )
    .unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(Action::WorkspaceTrustTrust);
    h.open_file(&text).unwrap();
    h.open_file(&doc).unwrap();
    h.wait_for_screen_contains("line one").unwrap();

    // On, off and on again, as the switch is used.
    for _ in 0..2 {
        h.run_palette_command("Both On").unwrap();
        h.wait_until(diagnostics_shown).unwrap();
        show(&mut h, &text, "text one");
        h.wait_until(diagnostics_shown).unwrap();
        h.run_palette_command("Both Off").unwrap();
        h.wait_until(|h| !diagnostics_shown(h)).unwrap();
        show(&mut h, &doc, "line one");
        h.wait_until(|h| !diagnostics_shown(h)).unwrap();
    }

    // One language's stops; the other's keeps running, and what it found
    // stays.
    h.run_palette_command("Both On").unwrap();
    h.wait_until(diagnostics_shown).unwrap();
    show(&mut h, &text, "text one");
    h.wait_until(diagnostics_shown).unwrap();
    h.run_palette_command("Text Off").unwrap();
    h.wait_until(|h| !diagnostics_shown(h)).unwrap();
    show(&mut h, &doc, "line one");
    h.wait_until(diagnostics_shown).unwrap();

    // Off, and on again while no Markdown file is open: one opened later is
    // checked. Stopping a language's last server used to keep it stopped.
    h.run_palette_command("Both Off").unwrap();
    h.wait_until(|h| !diagnostics_shown(h)).unwrap();
    h.run_palette_command("Close Buffer").unwrap();
    h.wait_for_screen_contains("text one").unwrap();
    h.run_palette_command("On For Text").unwrap();
    h.wait_until(diagnostics_shown).unwrap();
    show(&mut h, &doc, "line one");
    h.wait_until(diagnostics_shown).unwrap();
}

/// A server reports on whatever files it likes, not only its language's:
/// rust-analyzer on `Cargo.toml`. Those findings are shown too, and go when
/// the server stops.
#[test]
#[cfg_attr(target_os = "windows", ignore = "FakeLspServer uses Bash")]
fn a_server_marks_an_open_file_of_another_language() {
    let temp = tempfile::TempDir::new().unwrap();
    let _server = FakeLspServer::spawn_many_diagnostics(temp.path(), 2).unwrap();
    let script = FakeLspServer::many_diagnostics_script_path(temp.path());
    // This one, told of `doc.md`, reports on the `notes.txt` beside it.
    let source = fs::read_to_string(&script).unwrap();
    let elsewhere = source.replace("'$uri'", "'${uri/doc.md/notes.txt}'");
    assert_ne!(source, elsewhere);
    fs::write(&script, elsewhere).unwrap();
    let root = temp.path().join("project");
    fs::create_dir_all(&root).unwrap();
    let doc = root.join("doc.md");
    let text = root.join("notes.txt");
    fs::write(&doc, "line one here\nline two here\n").unwrap();
    fs::write(&text, "text one here\ntext two here\n").unwrap();
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "markdown".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script.to_string_lossy().to_string(),
            name: Some("Checker".to_string()),
            enabled: true,
            auto_start: true,
            ..Default::default()
        }]),
    );
    let mut h = EditorTestHarness::create(
        100,
        20,
        HarnessOptions::new()
            .with_config(config)
            .with_working_dir(root),
    )
    .unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(Action::WorkspaceTrustTrust);
    show(&mut h, &text, "text one");
    show(&mut h, &doc, "line one");
    show(&mut h, &text, "text one");
    h.wait_until(diagnostics_shown).unwrap();

    h.run_palette_command("Stop LSP Server").unwrap();
    h.wait_until(|h| !diagnostics_shown(h)).unwrap();
}
