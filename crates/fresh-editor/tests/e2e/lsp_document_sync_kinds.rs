//! E2E regression tests for #3970 — what a language server is told about a
//! document after it is opened.
//!
//! A server that declares `textDocumentSync.change = 1` (Full) reads a
//! change's `text` as the whole new document and so cannot be sent ranges.
//! #3715 stopped sending it ranges; the whole text that was supposed to take
//! their place never followed, so the server was left with the text
//! `didOpen` carried and every diagnostic it published after that described
//! text the user had since replaced.
//!
//! The fake server below keeps its own copy of the document the way a real
//! one does — applying the changes it is sent — and publishes an error while
//! that copy holds the typo the test types. So "the server was told" is
//! observable as the editor's error indicator, and a server left behind on
//! the opened text simply never reports it.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};

/// The typo typed into the buffer. The fake server publishes one error
/// while its own copy of the document contains it.
const TYPO: &str = " wrold";

/// A fake LSP server that keeps the document and reports the typo.
///
/// Arguments: `<log>`. `sync` is the `textDocumentSync.change` kind it
/// declares — 1 (Full) or 2 (Incremental). It logs `DIDOPEN`, `DIDCHANGE`
/// and `DIDSAVE <text>`, so a test can wait for what the server has
/// actually been handed.
fn write_typo_server(dir: &std::path::Path, sync: u8) -> std::path::PathBuf {
    let script = format!(
        r#"#!/usr/bin/env python3
import sys, os, json

LOG = sys.argv[1]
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
            "textDocumentSync": {{"change": SYNC, "openClose": True,
                                 "save": {{"includeText": True}}}}}}}}}})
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
    fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
        command: script.to_string_lossy().to_string(),
        args: Some(vec![log_file.to_string_lossy().to_string()]),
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
