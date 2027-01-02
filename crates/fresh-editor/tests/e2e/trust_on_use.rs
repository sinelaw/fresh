//! Workspace Trust is asked for when something needs it, not when a folder
//! opens.
//!
//! What a folder holds when it opens says nothing about what it holds after
//! the next `git pull`, so no folder is trusted, or asked about, for what it
//! looks like. An undecided folder is Restricted, and what runs by itself there
//! (a language server, a gutter's git) stays off without a word. The first time
//! the user does something that needs trust (a git command), the prompt asks,
//! naming what they ran. "Not now" puts the question off for the session.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::services::workspace_trust::{TrustLevel, TrustStore};

const WIDTH: u16 = 120;
const HEIGHT: u16 = 40;

/// The harness's project as a git repository with project files that nobody
/// has decided about: a real per-project trust store, nothing recorded.
fn undecided_repository() -> EditorTestHarness {
    let mut harness = EditorTestHarness::with_temp_project(WIDTH, HEIGHT).unwrap();
    let dir = harness.editor().working_dir().to_path_buf();
    std::fs::create_dir(dir.join(".git")).unwrap();
    std::fs::write(dir.join("Cargo.toml"), "[package]\nname = \"x\"\n").unwrap();
    let store_path = harness.editor().dir_context().project_state_dir(&dir);
    harness
        .editor()
        .authority()
        .workspace_trust
        .set_store(Some(TrustStore::for_project_dir(&store_path)));
    harness.editor_mut().anchor_workspace_trust();
    harness.render().unwrap();
    harness
}

/// Run `git status` the way every git feature does: through the window's
/// process spawner, which Workspace Trust gates. Whether git ran.
fn run_git(harness: &EditorTestHarness) -> bool {
    let spawner = harness
        .editor()
        .authority()
        .programs()
        .process_spawner
        .clone();
    let cwd = harness
        .editor()
        .working_dir()
        .to_string_lossy()
        .into_owned();
    tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap()
        .block_on(spawner.spawn("git".into(), vec!["status".into()], Some(cwd)))
        .is_ok()
}

/// The user ran a git command on the files in `dir` (`None`: the workspace's),
/// which git plugins ask for with `requestWorkspaceTrust`.
fn ask_for_git(harness: &mut EditorTestHarness, dir: Option<&std::path::Path>) {
    #[cfg(feature = "plugins")]
    harness
        .editor_mut()
        .handle_plugin_command(fresh_core::api::PluginCommand::RequestWorkspaceTrust {
            program: "git".into(),
            path: dir.map(Into::into),
        })
        .unwrap();
    #[cfg(not(feature = "plugins"))]
    {
        let authority = harness.editor().authority();
        authority
            .workspace_trust
            .ask_to_run(authority.filesystem.as_ref(), dir, "git");
    }
}

/// A git command of the user's: git is refused, and the plugin asks for it.
fn user_runs_git(harness: &mut EditorTestHarness) {
    assert!(!run_git(harness), "git waits for trust in a repository");
    ask_for_git(harness, None);
}

/// What of the trust question is on disk: nothing, until it is answered.
fn recorded(harness: &EditorTestHarness) -> std::path::PathBuf {
    harness
        .editor()
        .dir_context()
        .project_state_dir(harness.editor().working_dir())
        .join("trust.json")
}

#[test]
fn opening_a_folder_with_project_files_asks_nothing() {
    let mut harness = undecided_repository();
    // Nor does what runs by itself, refused.
    assert!(!run_git(&harness), "git waits for trust in a repository");
    for _ in 0..5 {
        harness.editor_mut().process_async_messages();
        harness.render().unwrap();
    }
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Trust this project?"),
        "the user did nothing that needs trust.\nScreen:\n{screen}"
    );
    assert!(!recorded(&harness).exists(), "and nothing is written");
    assert_eq!(
        harness.editor().authority().workspace_trust.level(),
        TrustLevel::Restricted
    );
}

#[test]
fn a_git_command_in_an_undecided_repository_asks_naming_git() {
    let mut harness = undecided_repository();
    user_runs_git(&mut harness);

    harness
        .wait_until(|h| h.screen_to_string().contains("Trust this project?"))
        .expect("what the user ran asks");
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Wants to run: git"),
        "the prompt names what wanted to run.\nScreen:\n{screen}"
    );
    assert!(screen.contains("Not now"), "Screen:\n{screen}");
    assert!(
        !screen.contains("Quit"),
        "putting the question off never quits the editor.\nScreen:\n{screen}"
    );
}

#[test]
fn cancel_puts_the_question_off_for_the_session() {
    let mut harness = undecided_repository();
    user_runs_git(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("Trust this project?"))
        .unwrap();

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| {
            h.get_status_bar()
                .contains("Folder not trusted for now: git stays off")
        })
        .expect("cancelling says what stays off");
    assert!(!harness.screen_to_string().contains("Trust this project?"));
    let trust = &harness.editor().authority().workspace_trust;
    assert!(!trust.is_chosen(), "the folder stays undecided");

    // Refused again, not asked again: the status bar says why.
    user_runs_git(&mut harness);
    for _ in 0..5 {
        harness.render().unwrap();
    }
    if cfg!(feature = "plugins") {
        assert!(harness.get_status_bar().contains("git needs trust"));
    }
    assert!(!recorded(&harness).exists(), "no answer, nothing written");
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Trust this project?"),
        "put off for the session.\nScreen:\n{screen}"
    );
}

/// Text typed as the prompt comes up can't trust the folder: letters do
/// nothing, and Enter gives the safe answer.
#[test]
fn typing_into_the_prompt_never_trusts() {
    let mut harness = undecided_repository();
    user_runs_git(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("Trust this project?"))
        .unwrap();
    for c in "start a task".chars() {
        harness
            .send_key(KeyCode::Char(c), KeyModifiers::NONE)
            .unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_contains("Trust this project?");
    harness.assert_screen_not_contains("[x]");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    let trust = &harness.editor().authority().workspace_trust;
    assert_eq!(trust.level(), TrustLevel::Restricted);
    assert!(trust.is_chosen(), "Enter keeps it restricted");
}

#[test]
fn trusting_the_folder_from_the_prompt_lets_git_run() {
    let mut harness = undecided_repository();
    user_runs_git(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("Trust this project?"))
        .unwrap();

    harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("Trust this project?"))
        .unwrap();
    let trust = &harness.editor().authority().workspace_trust;
    assert_eq!(trust.level(), TrustLevel::Trusted);
    assert!(trust.is_chosen());
    // It runs (and reports the empty `.git` as no repository: what matters
    // is that it was started).
    assert!(run_git(&harness), "git runs once the folder is trusted");
}

#[test]
fn git_outside_a_repository_runs_and_asks_nothing() {
    let mut harness = EditorTestHarness::with_temp_project(WIDTH, HEIGHT).unwrap();
    let dir = harness.editor().working_dir().to_path_buf();
    // Not a repository, here or above (a temp dir).
    if dir.ancestors().any(|d| d.join(".git").exists()) {
        eprintln!("the temp dir is inside a git repository: skipped");
        return;
    }
    let store_path = harness.editor().dir_context().project_state_dir(&dir);
    harness
        .editor()
        .authority()
        .workspace_trust
        .set_store(Some(TrustStore::for_project_dir(&store_path)));
    let spawner = harness
        .editor()
        .authority()
        .programs()
        .process_spawner
        .clone();
    let ran = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .unwrap()
        .block_on(spawner.spawn(
            "git".into(),
            vec!["--version".into()],
            Some(dir.to_string_lossy().into_owned()),
        ));
    if ran
        .as_ref()
        .is_err_and(|e| !e.to_string().contains("trust"))
    {
        eprintln!("git is not available: skipped");
        return;
    }
    assert!(ran.is_ok(), "{ran:?}");
    for _ in 0..5 {
        harness.render().unwrap();
    }
    assert!(!harness.screen_to_string().contains("Trust this project?"));
}

/// A browser on the folder's workspace server shares the window's trust: a
/// person answering there (the server's `workspace.trust` sets the level on
/// that same trust) answers here too, and the question here goes.
#[test]
fn an_answer_in_another_client_closes_the_question_here() {
    let mut harness = undecided_repository();
    user_runs_git(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("Wants to run: git"))
        .unwrap();

    harness
        .editor()
        .authority()
        .workspace_trust
        .set_level(TrustLevel::Trusted);
    harness
        .wait_until(|h| !h.screen_to_string().contains("Trust this project?"))
        .expect("answered elsewhere: not asked here");
    assert!(run_git(&harness), "git runs once trusted");
}

/// "Not now" in another client (the server's `workspace.trust_later`) puts
/// the question off here too; the folder stays undecided.
#[test]
fn putting_it_off_in_another_client_closes_the_question_here() {
    let mut harness = undecided_repository();
    user_runs_git(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("Wants to run: git"))
        .unwrap();

    harness.editor().authority().workspace_trust.not_now();
    harness
        .wait_until(|h| !h.screen_to_string().contains("Trust this project?"))
        .expect("put off elsewhere: not asked here");
    user_runs_git(&mut harness);
    for _ in 0..5 {
        harness.render().unwrap();
    }
    assert!(
        !harness.screen_to_string().contains("Trust this project?"),
        "not asked again this session"
    );
    assert!(!harness.editor().authority().workspace_trust.is_chosen());
}

/// A change of the trust made in another client of the folder (a browser
/// on its workspace server, which shares the window's trust) gets the answer
/// a change made here gets: the status bar says so, and lowered, the
/// project's environment no longer reaches what runs.
#[test]
fn a_trust_change_in_another_client_is_followed_here() {
    let mut harness = undecided_repository();
    let trust = harness.editor().authority().workspace_trust.clone();
    let env = harness.editor().authority().env_provider.clone();
    // The editor has looked at the window's trust once: what it sees from
    // now on is a change.
    harness.editor_mut().process_async_messages();

    trust.set_level(TrustLevel::Trusted);
    harness
        .wait_until(|h| h.screen_to_string().contains("Workspace trusted"))
        .expect("trusted elsewhere: said here");

    env.set("export FROM_THE_PROJECT=1".into(), None);
    assert!(env.is_active());
    trust.set_level(TrustLevel::Restricted);
    harness
        .wait_until(|h| h.screen_to_string().contains("Workspace restricted"))
        .expect("restricted elsewhere: said here");
    assert!(!env.is_active(), "the project's environment is cleared");
}

/// A language server is the project's tooling: one started while the folder
/// was trusted stops when the trust is lowered, here or in another client,
/// and starts again when the folder is trusted again.
#[test]
#[cfg_attr(
    target_os = "windows",
    ignore = "FakeLspServer uses a Bash script which is not available on Windows"
)]
fn lowering_the_trust_stops_the_language_servers_it_let_run() {
    use crate::common::fake_lsp::FakeLspServer;
    let temp = tempfile::tempdir().unwrap();
    let dir = temp.path().canonicalize().unwrap();
    let _fake = FakeLspServer::spawn(&dir).unwrap();
    let file = dir.join("main.rs");
    std::fs::write(&file, "fn main() {}\n").unwrap();
    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: FakeLspServer::script_path(&dir)
                .to_string_lossy()
                .to_string(),
            args: Some(vec![]),
            enabled: true,
            auto_start: true,
            ..Default::default()
        }]),
    );
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(WIDTH, HEIGHT, config, dir.clone()).unwrap();
    harness.trust_folder(&dir);
    harness.editor_mut().anchor_workspace_trust();
    harness.editor_mut().process_async_messages();
    let running = |h: &EditorTestHarness| {
        h.editor()
            .active_window()
            .running_lsp_servers()
            .contains(&"rust".to_string())
    };
    harness.open_file(&file).unwrap();
    harness
        .wait_until(running)
        .expect("trusted: the language server starts");

    let trust = harness.editor().authority().workspace_trust.clone();
    trust.set_level(TrustLevel::Restricted);
    harness
        .wait_until(|h| !running(h))
        .expect("restricted elsewhere: the language server stops here");

    trust.set_level(TrustLevel::Trusted);
    harness
        .wait_until(running)
        .expect("trusted again: it starts again");
}

/// A folder on another machine keeps its own decision, kept for that host:
/// trusting the folder at the same path on this machine does not trust it.
/// Here the decision is read by `anchor_workspace_trust` through the remote
/// agent, whose files are another host's to the editor; the other ways in
/// (`fresh user@host:path`, an Orchestrator SSH session) read it with the
/// same `workspace_trust::anchor`, and the Orchestrator's is tested with
/// its sessions.
#[test]
fn a_remote_folder_is_not_trusted_by_the_local_folder_at_its_path() {
    use fresh::services::remote::{spawn_local_agent, RemoteFileSystem};
    use std::sync::Arc;
    let rt = tokio::runtime::Runtime::new().unwrap();
    let Ok(channel) = rt.block_on(spawn_local_agent()) else {
        eprintln!("Skipping test: the remote agent cannot start (no python3)");
        return;
    };
    let fs: Arc<dyn fresh::model::filesystem::FileSystem + Send + Sync> =
        Arc::new(RemoteFileSystem::new(channel, "me@host".to_string()));
    let temp = tempfile::tempdir().unwrap();
    // As the editor spells it (on Windows, without `\\?\`).
    let project = fresh::model::filesystem::canonical_path(temp.path())
        .unwrap()
        .join("project");
    std::fs::create_dir(&project).unwrap();
    let mut harness = EditorTestHarness::create(
        WIDTH,
        HEIGHT,
        crate::common::harness::HarnessOptions::new()
            .with_working_dir(project.clone())
            .with_filesystem(fs.clone()),
    )
    .unwrap();
    // This machine's folder at that path is trusted.
    harness.trust_folder(&project);
    harness.editor_mut().anchor_workspace_trust();
    harness.render().unwrap();
    harness.assert_screen_contains("Restricted");
    harness.assert_screen_not_contains("Trusted");

    // Trusted there, as the prompt's "Trust" records it on that host: for
    // the folder the window works in.
    let working_dir = harness.editor().working_dir().to_path_buf();
    fresh::services::workspace_trust::store_for_workspace(
        harness.editor().dir_context(),
        fs.as_ref(),
        &working_dir,
    )
    .record(TrustLevel::Trusted)
    .unwrap();
    harness.editor_mut().anchor_workspace_trust();
    harness.render().unwrap();
    harness.assert_screen_contains("Trusted");
}

/// The checkbox makes the answer every folder's, in the user's config, and
/// records nothing for this one.
#[test]
fn checkbox_answers_for_every_folder() {
    let mut harness = undecided_repository();
    let recorded = harness
        .editor()
        .dir_context()
        .project_state_dir(harness.editor().working_dir())
        .join("trust.json");
    harness.editor_mut().anchor_workspace_trust();
    user_runs_git(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("Trust this project?"))
        .unwrap();
    // Letters never tick it, so typing that lands here can't.
    for key in [KeyCode::Char('a'), KeyCode::Char(' ')] {
        harness.send_key(key, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_not_contains("[x]");
    for key in [KeyCode::Tab, KeyCode::Char(' '), KeyCode::Tab] {
        harness.send_key(key, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();
    harness.assert_screen_contains("[x]");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Workspace trusted"))
        .unwrap();
    harness.assert_screen_not_contains("Trust this project?");
    assert!(run_git(&harness));

    let saved = std::fs::read_to_string(harness.editor().dir_context().config_path()).unwrap();
    assert!(saved.contains(r#""default_level": "trusted""#), "{saved}");
    assert!(!recorded.exists(), "the default is not a decision");

    // A decision for the folder wins over it.
    std::fs::create_dir_all(recorded.parent().unwrap()).unwrap();
    std::fs::write(&recorded, r#"{"level":"restricted"}"#).unwrap();
    harness.editor_mut().anchor_workspace_trust();
    assert_eq!(
        harness.editor().authority().workspace_trust.level(),
        TrustLevel::Restricted
    );
}

/// A repository can't vouch for itself, and a plugin can't grant trust.
#[test]
fn project_config_and_plugins_cannot_set_the_default_level() {
    let mut harness = undecided_repository();
    let project = harness.editor().working_dir().join(".fresh");
    std::fs::create_dir_all(&project).unwrap();
    let trusted = r#"{"workspace_trust": {"default_level": "trusted"}}"#;
    std::fs::write(project.join("config.json"), trusted).unwrap();
    std::fs::write(project.join("session.json"), trusted).unwrap();
    for (path, value) in [
        (
            "workspace_trust.default_level",
            serde_json::json!("trusted"),
        ),
        (
            ".workspace_trust",
            serde_json::json!({"default_level": "trusted"}),
        ),
    ] {
        let editor = harness.editor_mut();
        editor.handle_set_setting(path.to_string(), value.clone());
        editor.handle_save_setting(path.to_string(), value);
    }
    let config_file = harness.editor().dir_context().config_path();
    let saved = std::fs::read_to_string(config_file).unwrap_or_default();
    assert!(!saved.contains("workspace_trust"), "{saved}");
    harness.editor_mut().anchor_workspace_trust();
    assert_eq!(
        harness.editor().authority().workspace_trust.level(),
        TrustLevel::Restricted
    );
}

/// A file of another project opens without a question and without its language
/// server, also in a trusted workspace. What the user runs on it asks about
/// that project, and the answer is that project's.
#[test]
#[cfg(unix)]
fn a_file_from_another_project_asks_about_its_own() {
    let temp = tempfile::tempdir().unwrap();
    let other = temp.path().canonicalize().unwrap().join("other-project");
    std::fs::create_dir_all(other.join("src")).unwrap();
    std::fs::write(other.join("Cargo.toml"), "[package]\nname = \"x\"\n").unwrap();
    std::fs::write(other.join("src/main.rs"), "fn main() {}\n").unwrap();

    let mut config = fresh::config::Config::default();
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: "cat".to_string(),
            enabled: true,
            auto_start: true,
            ..Default::default()
        }]),
    );
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(WIDTH, HEIGHT, config).unwrap();
    harness.trust_folder(&harness.editor().working_dir().to_path_buf());
    harness.editor_mut().anchor_workspace_trust();
    harness.open_file(&other.join("src/main.rs")).unwrap();
    for _ in 0..5 {
        harness.editor_mut().process_async_messages();
        harness.render().unwrap();
    }
    harness.assert_screen_not_contains("Trust this project?");
    assert!(harness
        .editor()
        .active_window()
        .running_lsp_servers()
        .is_empty());

    ask_for_git(&mut harness, Some(&other.join("src")));
    harness
        .wait_until(|h| h.screen_to_string().contains("Wants to run: git"))
        .unwrap();
    harness.assert_screen_contains("other-project");

    // "Keep restricted" is preselected.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_not_contains("Trust this project?");
    let recorded = harness
        .editor()
        .dir_context()
        .project_state_dir(&other)
        .join("trust.json");
    let recorded = std::fs::read_to_string(recorded).unwrap();
    assert!(recorded.contains("restricted"), "{recorded}");
    assert_eq!(
        harness.editor().authority().workspace_trust.level(),
        TrustLevel::Trusted,
        "the workspace keeps its own"
    );
}

/// git goes by the repository of the file it works on, not by the open
/// folder: a git command in one nobody decided about asks, and its answer is
/// its own.
#[test]
fn git_in_the_repository_of_an_outside_file_goes_by_that_repository() {
    let temp = tempfile::tempdir().unwrap();
    let other = temp.path().canonicalize().unwrap().join("other-repo");
    std::fs::create_dir_all(other.join(".git")).unwrap();
    std::fs::write(other.join("notes.txt"), "text\n").unwrap();
    let mut harness = EditorTestHarness::with_temp_project(WIDTH, HEIGHT).unwrap();
    harness.trust_folder(&harness.editor().working_dir().to_path_buf());
    harness.editor_mut().anchor_workspace_trust();
    harness.open_file(&other.join("notes.txt")).unwrap();
    let trust = harness.editor().authority().workspace_trust.clone();
    let git = |dir: &std::path::Path| {
        use fresh::services::workspace_trust::SpawnDecision;
        let decision = trust.decide("git", Some(&dir.to_string_lossy()));
        matches!(decision, SpawnDecision::Allow)
    };
    assert!(git(harness.editor().working_dir()));
    assert!(!git(&other), "nobody trusted the other repository");
    ask_for_git(&mut harness, Some(&other));
    harness
        .wait_until(|h| h.screen_to_string().contains("Wants to run: git"))
        .unwrap();
    harness.assert_screen_contains("other-repo");
    for key in [KeyCode::Left, KeyCode::Enter] {
        harness.send_key(key, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();
    assert!(git(&other), "trusted: git runs there");

    // The other way round: the open folder's restriction doesn't hold back
    // the project the user trusts, and Blocked holds back everything.
    trust.set_level(TrustLevel::Restricted);
    assert!(git(&other));
    trust.set_level(TrustLevel::Blocked);
    assert!(!git(&other));
}
