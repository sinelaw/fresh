//! E2E regression test for #4002 — a language pack's language server, when
//! the documents are a workspace server's.
//!
//! A pack declares its file extensions and its language server in its own
//! `package.json` and in no configuration file. The editor scans the
//! installed packages and lays them under its own configuration, but the
//! workspace server reads the editor's configuration from the files — so it
//! knew nothing of the pack. Its copy of the document therefore had no
//! language, and a document with no language is one no server is told
//! anything about: the pack's server was handed the file once and then left
//! on that text for good, with every later keystroke and every save going
//! nowhere (no `didChange`, no `didSave`).
//!
//! Only reachable where the server's configuration is not an editor's: a
//! daemon opens its first window's workspace from the configuration it read
//! at boot, before its editor exists, which is what this test stands up. In
//! a plain `fresh FILE` the editor is the one that configures the server, so
//! the pack came along and the whole flow worked — which is why this is the
//! one shape the LSP suite had no cover for.
//!
//! The fake server publishes an error for as long as its own copy of the
//! document contains the typo typed here, so "the server was told" is
//! visible as the editor's error indicator, and a server left behind on the
//! opened text simply never reports it.

use crate::common::fake_lsp::{saved_text, write_document_tracking_server, DocumentTracking};
use crate::common::global_state::pin_config_globals;
use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh::workspace_server::host::authority::Authority;
use fresh::workspace_server::host::orchestrator::Orchestrator;
use fresh::workspace_server::host::registry::Registry;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// The typo typed into the buffer, which the fake server reports an error
/// for while its own copy of the document holds it.
const TYPO: &str = " wrold";

/// The file's text before anything is typed into it.
const HELLO: &str = "Hello world\n";

/// Write the language pack `stublang` into `config_dir`, as the package
/// manager installs one: a grammar claiming `.stub` files and a language
/// server, both declared in the pack's manifest and nowhere else.
fn install_language_pack(config_dir: &Path, server: &Path, log: &Path) {
    let pack = config_dir
        .join("languages")
        .join("packages")
        .join("stublang");
    std::fs::create_dir_all(pack.join("grammars")).expect("the pack's folder");
    std::fs::write(
        pack.join("grammars").join("Stub.sublime-syntax"),
        "%YAML 1.2\n---\nname: StubLang\nscope: source.stublang\n\
         file_extensions: [stub]\n\ncontexts:\n  main: []\n",
    )
    .expect("the pack's grammar");
    let manifest = serde_json::json!({
        "name": "stublang",
        "version": "1.0.0",
        "fresh": {
            "grammar": {
                "file": "grammars/Stub.sublime-syntax",
                "extensions": ["stub"],
            },
            "lsp": {
                "command": server.to_string_lossy(),
                "args": DocumentTracking {
                    sync: Some(2),
                    hover: None,
                    error_on: Some(TYPO.trim()),
                }.args(log),
            },
        },
    });
    std::fs::write(
        pack.join("package.json"),
        serde_json::to_string_pretty(&manifest).expect("the pack's manifest"),
    )
    .expect("the pack's manifest");
}

/// A workspace server on `dirs`, holding the workspace at `root` already —
/// opened from the configuration the editor's files give for that folder,
/// as a daemon opens its first window's workspace before its editor is
/// built.
fn server_holding(dirs: &DirectoryContext, root: &Path) -> Arc<Orchestrator> {
    let orch = Arc::new(
        Orchestrator::new(Some(Registry::at(
            Arc::new(fresh::model::filesystem::StdFileSystem),
            dirs.data_dir.clone(),
        )))
        .with_directories(dirs.clone()),
    );
    orch.adopt(
        Arc::new(Authority::local()),
        root.to_path_buf(),
        &fresh_core::WindowId::generate(),
        Some(&Config::load_with_layers(dirs, root)),
    );
    orch
}

/// A workspace with the pack installed and one of its files in it, and the
/// server's log — which is where the save it should be handed shows up.
struct Fixture {
    _dir: tempfile::TempDir,
    dirs: DirectoryContext,
    root: PathBuf,
    file: PathBuf,
    log: PathBuf,
}

fn fixture() -> anyhow::Result<Fixture> {
    let dir = tempfile::tempdir()?;
    // Canonical, so the workspace the server holds and the one the editor's
    // window asks for are the same folder on macOS too (`/var` -> `/private/var`).
    let base = dir.path().canonicalize()?;
    let dirs = DirectoryContext::for_testing(&base);
    std::fs::create_dir_all(&dirs.config_dir)?;
    let root = base.join("project");
    std::fs::create_dir_all(&root)?;
    let log = base.join("lsp.log");
    install_language_pack(
        &dirs.config_dir,
        &write_document_tracking_server(&base),
        &log,
    );
    // A language server is not started in a project nobody has vouched for
    // (#4028), and this test is about what one is told, not about trust.
    std::fs::write(
        dirs.config_dir.join("config.json"),
        r#"{"workspace_trust": {"default_level": "trusted"}}"#,
    )?;
    let file = root.join("test.stub");
    std::fs::write(&file, HELLO)?;
    Ok(Fixture {
        _dir: dir,
        dirs,
        root,
        file,
        log,
    })
}

/// A language pack's server is told of what is typed into one of the
/// workspace server's documents, and of the save.
///
/// Before the fix the pack reached the editor and nothing else: the status
/// bar named the language and the server was up, but the server's copy of
/// the document stayed as `didOpen` left it, so the error the typed text
/// earns never arrived and the save was never passed on.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // fake server is a POSIX script
fn a_language_packs_server_is_told_of_edits_and_saves() -> anyhow::Result<()> {
    // The languages are one table per process, built from the first
    // configuration a workspace server is given; this test's are the pack's,
    // so it takes the pin that owns the config globals and forgets whatever
    // a neighbouring test left behind.
    let _pinned = pin_config_globals();
    fresh::workspace_server::host::languages::forget();

    let fx = fixture()?;
    let server = server_holding(&fx.dirs, &fx.root);
    let mut harness = EditorTestHarness::create(
        120,
        30,
        HarnessOptions::new()
            .with_shared_dir_context(fx.dirs.clone())
            .with_working_dir(fx.root.clone())
            .with_workspace_server(server)
            .with_orchestrator_mode()
            // The editor builds the full catalog in production, the pack's
            // grammar in it, and the status bar names the language from it.
            .with_full_grammar_registry(),
    )?;

    harness.open_file(&fx.file)?;
    // The pack's own grammar names the language, and its server is up for it.
    harness.wait_until(|h| {
        let screen = h.screen_to_string();
        screen.contains("StubLang") && screen.contains("LSP (on)")
    })?;

    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.type_text(TYPO)?;

    // The server publishes this error only while its own copy of the
    // document holds the typo, so the indicator appearing means the server
    // was told of the edit rather than left on the text `didOpen` carried.
    harness.wait_until(|h| h.screen_to_string().contains("E:1"))?;

    // And the save, with the text a server that asked for `includeText`
    // reads.
    harness.send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)?;
    harness.wait_until(|_| {
        saved_text(&fx.log, "test.stub").is_some_and(|text| text.contains(TYPO.trim()))
    })?;
    Ok(())
}
