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
//! The fake server below keeps its own copy of the document the way a real
//! one does — applying the changes it is sent — and publishes an error while
//! that copy holds the typo the test types. So "the server was told" is
//! observable as the editor's error indicator, and a server left behind on
//! the opened text simply never reports it.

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

/// The document the server holds, as its last `PUBLISH` line reports it.
///
/// Read fresh on every call: the server appends as it applies what it is
/// sent, so a value read earlier says nothing about where it has got to.
fn last_published_document(log_file: &std::path::Path) -> Option<String> {
    let log = std::fs::read_to_string(log_file).ok()?;
    let last = log
        .lines()
        .rev()
        .find_map(|line| line.strip_prefix("PUBLISH"))?;
    let (_errors, doc) = last.split_once(" doc=")?;
    serde_json::from_str::<String>(doc).ok()
}

/// A fake LSP server that keeps the document and reports the typo.
///
/// Arguments: `<log> [hover-label]`. `sync` is the `textDocumentSync.change`
/// kind it declares — 1 (Full) or 2 (Incremental). It logs `DIDOPEN`,
/// `DIDCHANGE` and `DIDSAVE <text>`, so a test can wait for what the server
/// has actually been handed. It answers `textDocument/hover` with
/// `hover-label`, which is how a test tells one server's answers from
/// another's.
fn write_typo_server(dir: &std::path::Path, sync: u8) -> std::path::PathBuf {
    let script = format!(
        r#"#!/usr/bin/env python3
import sys, os, json

LOG = sys.argv[1]
HOVER = sys.argv[2] if len(sys.argv) > 2 else "hover"
SYNC = {sync}
fin = os.fdopen(sys.stdin.fileno(), "rb", 0)
fout = os.fdopen(sys.stdout.fileno(), "wb", 0)

docs = {{}}


def log(msg):
    with open(LOG, "a") as f:
        f.write(msg + "\n")


def send(payload):
    body = json.dumps(payload).encode()
    fout.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)


def read_message():
    length = 0
    while True:
        line = fin.readline()
        if not line:
            return None
        line = line.strip()
        if not line:
            break
        key, _, value = line.decode().partition(":")
        if key.strip().lower() == "content-length":
            length = int(value.strip())
    if length <= 0:
        return None
    body = b""
    while len(body) < length:
        chunk = fin.read(length - len(body))
        if not chunk:
            return None
        body += chunk
    return json.loads(body.decode())


def apply_change(text, change):
    # A change with no range replaces the whole document.
    if change.get("range") is None:
        return change["text"]
    lines = text.split("\n")

    def offset(pos):
        line = max(0, min(pos["line"], len(lines) - 1))
        base = sum(len(l) + 1 for l in lines[:line])
        return base + min(pos["character"], len(lines[line]))

    start = max(0, min(offset(change["range"]["start"]), len(text)))
    end = max(start, min(offset(change["range"]["end"]), len(text)))
    return text[:start] + change["text"] + text[end:]


def publish(uri):
    text = docs.get(uri, "")
    items = []
    if "{typo}".strip() in text:
        items = [{{"range": {{"start": {{"line": 0, "character": 0}},
                            "end": {{"line": 0, "character": 1}}}},
                  "severity": 1, "message": "typo"}}]
    send({{"jsonrpc": "2.0", "method": "textDocument/publishDiagnostics",
          "params": {{"uri": uri, "diagnostics": items}}}})
    log("PUBLISH errors=%d doc=%s" % (len(items), json.dumps(text)))


while True:
    msg = read_message()
    if msg is None:
        break
    method = msg.get("method")
    params = msg.get("params") or {{}}

    if method == "initialize":
        send({{"jsonrpc": "2.0", "id": msg.get("id"), "result": {{"capabilities": {{
            "hoverProvider": True,
            "textDocumentSync": {{"change": SYNC, "openClose": True,
                                 "save": {{"includeText": True}}}}}}}}}})
    elif method == "textDocument/hover":
        log("HOVER")
        send({{"jsonrpc": "2.0", "id": msg.get("id"),
              "result": {{"contents": {{"kind": "plaintext", "value": HOVER}}}}}})
    elif method == "shutdown":
        send({{"jsonrpc": "2.0", "id": msg.get("id"), "result": None}})
    elif method == "exit":
        break
    elif method == "textDocument/didOpen":
        doc = params["textDocument"]
        docs[doc["uri"]] = doc["text"]
        log("DIDOPEN")
        publish(doc["uri"])
    elif method == "textDocument/didChange":
        doc = params["textDocument"]
        uri = doc["uri"]
        text = docs.get(uri, "")
        for change in params.get("contentChanges", []):
            text = apply_change(text, change)
        docs[uri] = text
        log("DIDCHANGE")
        publish(uri)
    elif method == "textDocument/didSave":
        log("DIDSAVE %s" % json.dumps(params.get("text")))
    elif method == "textDocument/didClose":
        log("DIDCLOSE")
    elif msg.get("id") is not None:
        send({{"jsonrpc": "2.0", "id": msg["id"], "result": None}})
"#,
        typo = TYPO,
    );

    let script_path = dir.join(format!("typo_lsp_sync{sync}.py"));
    std::fs::write(&script_path, script).expect("write fake server");

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)
            .expect("script metadata")
            .permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms).expect("chmod script");
    }

    script_path
}

/// One server, as `config.lsp.<language>` or `config.universal_lsp.<name>`
/// declares it.
fn server_config(
    script: &std::path::Path,
    log_file: &std::path::Path,
) -> fresh::types::LspLanguageConfig {
    labelled_server_config(script, log_file, "hover")
}

/// [`server_config`], with the label the server answers hovers with.
fn labelled_server_config(
    script: &std::path::Path,
    log_file: &std::path::Path,
    hover: &str,
) -> fresh::types::LspLanguageConfig {
    fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
        command: script.to_string_lossy().to_string(),
        args: Some(vec![
            log_file.to_string_lossy().to_string(),
            hover.to_string(),
        ]),
        enabled: true,
        auto_start: true,
        ..Default::default()
    }])
}

/// An editor on its own temporary workspace with one Rust file open,
/// `config` deciding where its server is declared.
fn harness_with(
    dir: &std::path::Path,
    config: fresh::config::Config,
    file: &std::path::Path,
) -> anyhow::Result<EditorTestHarness> {
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(120, 30, config, dir.to_path_buf())?;
    harness.open_file(file)?;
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
    let temp_dir = tempfile::tempdir()?;
    let script = write_typo_server(temp_dir.path(), sync);
    let log_file = temp_dir.path().join("lsp.log");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    config
        .lsp
        .insert("rust".to_string(), server_config(&script, &log_file));

    let mut harness = harness_with(temp_dir.path(), config, &test_file)?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("DIDOPEN")
    })?;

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
    let temp_dir = tempfile::tempdir()?;
    let script = write_typo_server(temp_dir.path(), sync);
    let log_file = temp_dir.path().join("lsp.log");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    // Nothing of its own for Rust: the universal server is the only one.
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: "rust-analyzer".to_string(),
            enabled: false,
            ..Default::default()
        }]),
    );
    config.universal_lsp.insert(
        "typo-checker".to_string(),
        server_config(&script, &log_file),
    );

    let mut harness = harness_with(temp_dir.path(), config, &test_file)?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("DIDOPEN")
    })?;

    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;
    harness.wait_until(|h| h.screen_to_string().contains("E:1"))?;

    // And the save, with the text a server that asked for `includeText`
    // reads.
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .lines()
            .any(|line| line.starts_with("DIDSAVE") && line.contains(TYPO.trim()))
    })?;

    // And the close. A server never told the document went on serving it,
    // and because the client keeps the version it sent, the `didOpen` of a
    // reopen was discarded as a duplicate: the copy holding the typo
    // outlived the buffer, and nothing could replace it again.
    run_command(&mut harness, "Close Buffer")?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("DIDCLOSE")
    })?;
    std::fs::write(&test_file, "Hello world\n")?;
    harness.open_file(&test_file)?;

    // The server's own last word on what it holds. It last reported the
    // text with the typo, so it saying it holds the file's text again is
    // the reopen landing — which only happens once the close did.
    harness
        .wait_until(|_| last_published_document(&log_file).as_deref() == Some("Hello world\n"))?;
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
    let temp_dir = tempfile::tempdir()?;
    let script = write_typo_server(temp_dir.path(), 2);
    let log_file = temp_dir.path().join("lsp.log");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: "rust-analyzer".to_string(),
            enabled: false,
            ..Default::default()
        }]),
    );
    config.universal_lsp.insert(
        "typo-checker".to_string(),
        server_config(&script, &log_file),
    );

    let mut harness = harness_with(temp_dir.path(), config, &test_file)?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("DIDOPEN")
    })?;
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
    let temp_dir = tempfile::tempdir()?;
    let script = write_typo_server(temp_dir.path(), 2);
    let log_file = temp_dir.path().join("lsp.log");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    config
        .lsp
        .insert("rust".to_string(), server_config(&script, &log_file));

    let mut harness = harness_with(temp_dir.path(), config, &test_file)?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("DIDOPEN")
    })?;

    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;

    // The server's own last word on what it holds: the buffer's text, which
    // is not what the same edits applied twice leave behind.
    let typed = format!("Hello world{TYPO}\n");
    harness
        .wait_until(|_| last_published_document(&log_file).as_deref() == Some(typed.as_str()))?;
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
    let temp_dir = tempfile::tempdir()?;
    let script = write_typo_server(temp_dir.path(), 2);
    let log_file = temp_dir.path().join("lsp.log");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    config
        .lsp
        .insert("rust".to_string(), server_config(&script, &log_file));

    let count = |log: &std::path::Path, what: &str| {
        std::fs::read_to_string(log)
            .unwrap_or_default()
            .lines()
            .filter(|line| *line == what)
            .count()
    };

    let mut harness = harness_with(temp_dir.path(), config, &test_file)?;
    harness.wait_until(|_| count(&log_file, "DIDOPEN") == 1)?;

    // Typing first, so the server is holding a document that is really in
    // step when the close goes out.
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;
    harness.wait_until(|h| h.screen_to_string().contains("E:1"))?;

    // Saved, so closing does not stop to ask about unsaved work.
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.wait_until(|_| {
        std::fs::read_to_string(&log_file)
            .unwrap_or_default()
            .contains("DIDSAVE")
    })?;

    run_command(&mut harness, "Close Buffer")?;

    // Reopening sends a fresh `didOpen`, and the client's stream to the
    // server is in order: the server logging that open is every close sent
    // before it having been logged too. Waiting for it is what makes the
    // count below mean something.
    harness.open_file(&test_file)?;
    harness.wait_until(|_| count(&log_file, "DIDOPEN") >= 2)?;
    let closes = count(&log_file, "DIDCLOSE");
    assert_eq!(
        closes,
        1,
        "the workspace server closes its own document; this editor must not \
         close it as well.\nLog:\n{}",
        std::fs::read_to_string(&log_file).unwrap_or_default()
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
    let temp_dir = tempfile::tempdir()?;
    let script = write_typo_server(temp_dir.path(), 2);
    let language_log = temp_dir.path().join("language.log");
    let universal_log = temp_dir.path().join("universal.log");
    let test_file = temp_dir.path().join("test.rs");
    std::fs::write(&test_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    config
        .lsp
        .insert("rust".to_string(), server_config(&script, &language_log));
    config.universal_lsp.insert(
        "typo-checker".to_string(),
        server_config(&script, &universal_log),
    );

    let opens = |log: &std::path::Path| {
        std::fs::read_to_string(log)
            .unwrap_or_default()
            .lines()
            .filter(|line| *line == "DIDOPEN")
            .count()
    };

    let mut harness = harness_with(temp_dir.path(), config, &test_file)?;
    harness.wait_until(|_| opens(&language_log) == 1 && opens(&universal_log) == 1)?;

    run_command(&mut harness, "Start/Restart LSP Server")?;

    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;

    // The same universal server, still holding the document and still being
    // told of the typing.
    let typed = format!("Hello world{TYPO}\n");
    harness.wait_until(|_| {
        last_published_document(&universal_log).as_deref() == Some(typed.as_str())
    })?;
    assert_eq!(
        opens(&universal_log),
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
    let temp_dir = tempfile::tempdir()?;
    // The same basename in two directories: one display name, two servers.
    let (first_dir, second_dir) = (temp_dir.path().join("a"), temp_dir.path().join("b"));
    std::fs::create_dir_all(&first_dir)?;
    std::fs::create_dir_all(&second_dir)?;
    let first = write_typo_server(&first_dir, 2);
    let second = write_typo_server(&second_dir, 2);
    assert_eq!(first.file_name(), second.file_name(), "one display name");

    let rust_file = temp_dir.path().join("test.rs");
    let python_file = temp_dir.path().join("test.py");
    std::fs::write(&rust_file, "Hello world\n")?;
    std::fs::write(&python_file, "Hello world\n")?;

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        labelled_server_config(&first, &temp_dir.path().join("rust.log"), "HOVER-FROM-RUST"),
    );
    config.lsp.insert(
        "python".to_string(),
        labelled_server_config(
            &second,
            &temp_dir.path().join("python.log"),
            "HOVER-FROM-PYTHON",
        ),
    );

    let mut harness = harness_with(temp_dir.path(), config, &rust_file)?;
    harness.open_file(&python_file)?;

    // Both servers answer hover, so both buffers must get an answer — which
    // one of them was the loser of the name collision depends on the order
    // the handles were started in, so ask in both.
    for (file, expected) in [
        (&python_file, "HOVER-FROM-PYTHON"),
        (&rust_file, "HOVER-FROM-RUST"),
    ] {
        harness.open_file(file)?;
        run_command(&mut harness, "Show Hover Info")?;
        harness.wait_until(|h| h.screen_to_string().contains(expected))?;
    }
    Ok(())
}
