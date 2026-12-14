//! E2E regression tests for #3970 — what a language server is told about a
//! document after it is opened.
//!
//! Two servers were being left with the text `didOpen` carried and nothing
//! more, so their diagnostics described text the user had since replaced:
//!
//! - one that declares `textDocumentSync.change = 1` (Full), which reads a
//!   change's `text` as the whole new document and so cannot be sent ranges.
//!   #3715 stopped sending it ranges; the whole text that was supposed to
//!   take their place never followed.
//! - one configured under `universal_lsp`, which was told of no edit and no
//!   save whatever sync kind it declared, and which the status bar reported
//!   as `LSP (off)` while it was up and serving the buffer.
//!
//! The shared document-tracking fake server
//! ([`crate::common::fake_lsp::write_document_tracking_server`]) keeps its own
//! copy of the document the way a real one does — applying the changes it is
//! sent — and is asked here to publish an error while that copy holds the
//! typo the test types. So "the server was told" is observable as the
//! editor's error indicator, and a server left behind on the opened text
//! simply never reports it.

use crate::common::fake_lsp::{
    saved_text, server_document, write_document_tracking_server, DocumentTracking,
};
use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

/// Run an editor command from the palette, as a user does.
fn run_command(harness: &mut EditorTestHarness, command: &str) -> anyhow::Result<()> {
    harness.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
    harness.render()?;
    harness.type_text(command)?;
    harness.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
    harness.render()?;
    Ok(())
}

/// The typo typed into the buffer. The fake server publishes one error
/// while its own copy of the document contains it.
const TYPO: &str = " wrold";

/// The file's text before anything is typed into it.
const HELLO: &str = "Hello world\n";

/// How many of the log's lines are exactly `what`.
///
/// Read fresh on every call: the server appends as it applies what it is
/// sent, so a count read earlier says nothing about where it has got to.
fn logged(log: &std::path::Path, what: &str) -> usize {
    std::fs::read_to_string(log)
        .unwrap_or_default()
        .lines()
        .filter(|line| *line == what)
        .count()
}

/// A temporary workspace with the fake server written into it and one Rust
/// file for the tests to open. The server's log and the file it is told
/// about are the two things a test watches.
struct Fixture {
    _dir: tempfile::TempDir,
    root: std::path::PathBuf,
    script: std::path::PathBuf,
    log: std::path::PathBuf,
    file: std::path::PathBuf,
}

fn fixture() -> anyhow::Result<Fixture> {
    let dir = tempfile::tempdir()?;
    let root = dir.path().to_path_buf();
    let script = write_document_tracking_server(&root);
    let file = root.join("test.rs");
    std::fs::write(&file, HELLO)?;
    Ok(Fixture {
        _dir: dir,
        log: root.join("lsp.log"),
        script,
        file,
        root,
    })
}

/// Rust configured with a server of its own, switched off, so a universal
/// server is the only one serving the buffer. Configured rather than absent:
/// the status bar reads a language with nothing configured differently.
fn disabled_language_server() -> fresh::types::LspLanguageConfig {
    fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
        command: "rust-analyzer".to_string(),
        enabled: false,
        ..Default::default()
    }])
}

/// One server, as `config.lsp.<language>` or `config.universal_lsp.<name>`
/// declares it: it declares `sync` as the change kind it takes, publishes an
/// error while its copy of the document holds [`TYPO`], and answers hovers
/// with `hover` — which is how a test tells one server's answers from
/// another's.
fn server_config(
    script: &std::path::Path,
    log_file: &std::path::Path,
    sync: u8,
    hover: &str,
) -> fresh::types::LspLanguageConfig {
    fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
        command: script.to_string_lossy().to_string(),
        args: Some(
            DocumentTracking {
                sync: Some(sync),
                hover: Some(hover),
                error_on: Some(TYPO.trim()),
            }
            .args(log_file),
        ),
        enabled: true,
        auto_start: true,
        ..Default::default()
    }])
}

/// An editor on the fixture's workspace with its Rust file open and the
/// server holding the document, `config` deciding where that server is
/// declared. Every test starts from here, and from the server having been
/// told of the document: an edit typed before that is part of the text
/// `didOpen` carries, which says nothing about what follows it.
fn editor_on(
    fixture: &Fixture,
    config: fresh::config::Config,
) -> anyhow::Result<EditorTestHarness> {
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(120, 30, config, fixture.root.clone())?;
    harness.open_file(&fixture.file)?;
    let log = fixture.log.clone();
    harness.wait_until(|_| logged(&log, "DIDOPEN") >= 1)?;
    Ok(harness)
}

/// The per-language case: a server declaring `sync` is told of what is typed
/// into the buffer, so the diagnostic it derives from the typed text arrives.
///
/// With `change = 1` this is the #3970 regression: the range edits were
/// dropped as unsendable and the whole text that should have replaced them
/// never went, so the error indicator never appeared. `change = 2` is the
/// control — the same flow for a server that takes ranges, which worked
/// throughout.
fn language_server_is_told_of_edits(sync: u8) -> anyhow::Result<()> {
    let fx = fixture()?;
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        server_config(&fx.script, &fx.log, sync, "hover"),
    );

    let mut harness = editor_on(&fx, config)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;

    // The server only publishes this error while its own copy of the
    // document holds the typo, so the indicator appearing means the server
    // was told of the edits rather than left on the text `didOpen` carried.
    harness.wait_until(|h| h.screen_to_string().contains("E:1"))?;
    Ok(())
}

#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn full_sync_language_server_is_told_of_edits() -> anyhow::Result<()> {
    language_server_is_told_of_edits(1)
}

#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn incremental_language_server_is_told_of_edits() -> anyhow::Result<()> {
    language_server_is_told_of_edits(2)
}

/// A server configured under `universal_lsp`, with no server of its own for
/// the language, is told of edits and of the save — whatever sync kind it
/// declares. Before #3970 it was told of neither, so a universal spell
/// checker never saw a word typed after the file was opened.
fn universal_server_is_told_of_edits_and_saves(sync: u8) -> anyhow::Result<()> {
    let fx = fixture()?;
    let mut config = fresh::config::Config::default();
    // Nothing of its own for Rust: the universal server is the only one.
    config
        .lsp
        .insert("rust".to_string(), disabled_language_server());
    config.universal_lsp.insert(
        "typo-checker".to_string(),
        server_config(&fx.script, &fx.log, sync, "hover"),
    );

    let mut harness = editor_on(&fx, config)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;
    harness.wait_until(|h| h.screen_to_string().contains("E:1"))?;

    // And the save, with the text a server that asked for `includeText`
    // reads.
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.wait_until(|_| {
        saved_text(&fx.log, "test.rs").is_some_and(|text| text.contains(TYPO.trim()))
    })?;

    // And the close. A server never told the document went on serving it,
    // and because the client keeps the version it sent, the `didOpen` of a
    // reopen was discarded as a duplicate: the copy holding the typo
    // outlived the buffer, and nothing could replace it again.
    run_command(&mut harness, "Close Buffer")?;
    harness.wait_until(|_| logged(&fx.log, "DIDCLOSE") >= 1)?;
    std::fs::write(&fx.file, HELLO)?;
    harness.open_file(&fx.file)?;

    // The server's own last word on what it holds. It last reported the
    // text with the typo, so it saying it holds the file's text again is
    // the reopen landing — which only happens once the close did.
    harness.wait_until(|_| server_document(&fx.log).as_deref() == Some(HELLO))?;
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("E:1"),
        "the typo is gone from the file the server was handed, so nothing \
         should report it.\nScreen:\n{screen}"
    );
    Ok(())
}

#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn full_sync_universal_server_is_told_of_edits_and_saves() -> anyhow::Result<()> {
    universal_server_is_told_of_edits_and_saves(1)
}

#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn incremental_universal_server_is_told_of_edits_and_saves() -> anyhow::Result<()> {
    universal_server_is_told_of_edits_and_saves(2)
}

/// With a universal server running and nothing of its own for the language,
/// the status bar says the LSP is on. It read `LSP (off)` before #3970:
/// a universal server is reported under its own label rather than under any
/// one language, and the indicator only looked for the buffer's language.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn status_bar_reports_a_universal_server_as_running() -> anyhow::Result<()> {
    let fx = fixture()?;
    let mut config = fresh::config::Config::default();
    config
        .lsp
        .insert("rust".to_string(), disabled_language_server());
    config.universal_lsp.insert(
        "typo-checker".to_string(),
        server_config(&fx.script, &fx.log, 2, "hover"),
    );

    let mut harness = editor_on(&fx, config)?;
    harness.wait_until(|h| h.screen_to_string().contains("LSP (on)"))?;
    Ok(())
}

/// A workspace server's own server is told of an edit exactly once.
///
/// The editor skips the document notifications for the servers a workspace
/// server holds, because that server sends them itself; the ones started here
/// it must still tell. Getting that split wrong is silent in both directions,
/// and this is the half that says nothing at all: a second `didChange` for
/// the same keystroke applies the edit to the server's copy twice, and no
/// diagnostic spells that out — the copy simply stops being the document,
/// which is what the error indicator alone cannot see.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn a_workspace_servers_own_server_is_told_of_an_edit_once() -> anyhow::Result<()> {
    let fx = fixture()?;
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        server_config(&fx.script, &fx.log, 2, "hover"),
    );

    let mut harness = editor_on(&fx, config)?;
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;

    // The server's own last word on what it holds: the buffer's text, which
    // is not what the same edits applied twice leave behind.
    let typed = format!("Hello world{TYPO}\n");
    harness.wait_until(|_| server_document(&fx.log).as_deref() == Some(typed.as_str()))?;
    Ok(())
}

/// The close of a shared buffer reaches its language server once.
///
/// A document the workspace server keeps in step is closed by that server,
/// when the last client holding it lets go — not by whichever editor closes
/// its tab. An editor that closes it too sends the client a `didClose` for a
/// document that is still open elsewhere: the client forgets the version it
/// holds, so every later change the workspace server sends for that document
/// is discarded as one for a document that was never opened, and another
/// client types on with the server's copy frozen. The server is also sent a
/// second `didClose` for a document it has already closed, which the protocol
/// leaves undefined.
///
/// Observable here with one editor as the count: the one close its server
/// should see.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn a_shared_buffers_close_reaches_its_server_once() -> anyhow::Result<()> {
    let fx = fixture()?;
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        server_config(&fx.script, &fx.log, 2, "hover"),
    );

    let mut harness = editor_on(&fx, config)?;

    // Typing first, so the server is holding a document that is really in
    // step when the close goes out.
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;
    harness.wait_until(|h| h.screen_to_string().contains("E:1"))?;

    // Saved, so closing does not stop to ask about unsaved work.
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.wait_until(|_| saved_text(&fx.log, "test.rs").is_some())?;

    run_command(&mut harness, "Close Buffer")?;

    // Reopening sends a fresh `didOpen`, and the client's stream to the
    // server is in order: the server logging that open is every close sent
    // before it having been logged too. Waiting for it is what makes the
    // count below mean something.
    harness.open_file(&fx.file)?;
    harness.wait_until(|_| logged(&fx.log, "DIDOPEN") >= 2)?;
    assert_eq!(
        logged(&fx.log, "DIDCLOSE"),
        1,
        "the workspace server closes its own document; this editor must not \
         close it as well.\nLog:\n{}",
        std::fs::read_to_string(&fx.log).unwrap_or_default()
    );
    Ok(())
}

/// Restarting a language's server leaves the universal one alone.
///
/// A universal server serves every language and is nobody's per-language
/// server. Taking a language's servers away took it too — it was dropped
/// from the manager without being stopped, so the editor stopped telling it
/// anything, its process was left running, and the next file opened started a
/// second one that opened every document again. Which is the "two instances,
/// the same diagnostics twice" shape, arrived at from a restart rather than
/// from the configuration.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn restarting_a_languages_server_leaves_the_universal_one_serving() -> anyhow::Result<()> {
    let fx = fixture()?;
    let universal_log = fx.root.join("universal.log");

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        server_config(&fx.script, &fx.log, 2, "hover"),
    );
    config.universal_lsp.insert(
        "typo-checker".to_string(),
        server_config(&fx.script, &universal_log, 2, "hover"),
    );

    let mut harness = editor_on(&fx, config)?;
    harness.wait_until(|_| logged(&universal_log, "DIDOPEN") == 1)?;

    run_command(&mut harness, "Start/Restart LSP Server")?;

    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;

    // The same universal server, still holding the document and still being
    // told of the typing.
    let typed = format!("Hello world{TYPO}\n");
    harness.wait_until(|_| server_document(&universal_log).as_deref() == Some(typed.as_str()))?;
    assert_eq!(
        logged(&universal_log, "DIDOPEN"),
        1,
        "the universal server was replaced by a second one.\nLog:\n{}",
        std::fs::read_to_string(&universal_log).unwrap_or_default()
    );
    Ok(())
}

/// Two servers started from one command each get their own capabilities.
///
/// A server's display name is its command's basename unless the
/// configuration gives it one, so one spell checker or linter configured for
/// two languages — `codebook-lsp` under `markdown` and `text`, an
/// `efm-langserver` per language — gives two servers the same name. The
/// capability summary used to be filed by that name, so the first of them
/// got both and the second got none, which reads as a server that can do
/// nothing: it is sent no request it would have answered. Hover is the
/// visible end of that.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn two_servers_from_one_command_each_get_their_capabilities() -> anyhow::Result<()> {
    let fx = fixture()?;
    // The same basename in two directories: one display name, two servers.
    let (first_dir, second_dir) = (fx.root.join("a"), fx.root.join("b"));
    std::fs::create_dir_all(&first_dir)?;
    std::fs::create_dir_all(&second_dir)?;
    let first = write_document_tracking_server(&first_dir);
    let second = write_document_tracking_server(&second_dir);
    assert_eq!(first.file_name(), second.file_name(), "one display name");

    let python_file = fx.root.join("test.py");
    std::fs::write(&python_file, HELLO)?;

    let rust_log = fx.root.join("rust.log");
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        server_config(&first, &rust_log, 2, "HOVER-FROM-RUST"),
    );
    config.lsp.insert(
        "python".to_string(),
        server_config(&second, &fx.root.join("python.log"), 2, "HOVER-FROM-PYTHON"),
    );

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(120, 30, config, fx.root.clone())?;
    harness.open_file(&fx.file)?;
    harness.wait_until(|_| logged(&rust_log, "DIDOPEN") >= 1)?;
    harness.open_file(&python_file)?;

    // Both servers answer hover, so both buffers must get an answer — which
    // one of them was the loser of the name collision depends on the order
    // the handles were started in, so ask in both.
    for (file, expected) in [
        (&python_file, "HOVER-FROM-PYTHON"),
        (&fx.file, "HOVER-FROM-RUST"),
    ] {
        harness.open_file(file)?;
        run_command(&mut harness, "Show Hover Info")?;
        harness.wait_until(|h| h.screen_to_string().contains(expected))?;
    }
    Ok(())
}
