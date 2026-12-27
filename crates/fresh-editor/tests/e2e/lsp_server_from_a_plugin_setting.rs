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

fn diagnostics_shown(h: &EditorTestHarness) -> bool {
    let ns = fresh::services::lsp::diagnostics::lsp_diagnostic_namespace();
    h.editor()
        .active_state()
        .overlays
        .all()
        .iter()
        .any(|o| o.namespace.as_ref() == Some(&ns))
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
editor.registerCommand("Both On", "", "bothOn", null);
editor.registerCommand("Both Off", "", "bothOff", null);
editor.registerCommand("Text Off", "", "textOff", null);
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

    let marked = |h: &EditorTestHarness, file: &str| {
        h.editor()
            .get_stored_diagnostics()
            .iter()
            .any(|(uri, found)| uri.ends_with(file) && !found.is_empty())
    };
    // On, off and on again, as the switch is used.
    for _ in 0..2 {
        h.run_palette_command("Both On").unwrap();
        h.wait_until(|h| marked(h, "notes.txt") && diagnostics_shown(h))
            .unwrap();
        h.run_palette_command("Both Off").unwrap();
        h.wait_until(|h| !marked(h, "notes.txt") && !diagnostics_shown(h))
            .unwrap();
    }

    // One language's stops; the other's keeps running, and what it found
    // stays.
    h.run_palette_command("Both On").unwrap();
    h.wait_until(|h| marked(h, "notes.txt") && diagnostics_shown(h))
        .unwrap();
    h.run_palette_command("Text Off").unwrap();
    h.wait_until(|h| !marked(h, "notes.txt")).unwrap();
    assert!(diagnostics_shown(&h));
    let lsp = h.editor().active_window().running_lsp_servers();
    assert_eq!(lsp, vec!["markdown".to_string()]);
}
