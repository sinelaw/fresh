//! A repository's own config is ignored until the user trusts the folder;
//! opening and saving its files asks nothing.
//!
//! The config is loaded as the editor loads it (`Config::load_with_layers`),
//! from a folder nobody has decided about.
#![cfg(unix)]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh::input::keybindings::Action;
use fresh::services::workspace_trust::TrustLevel;
use serde_json::{json, Value};
use std::path::{Path, PathBuf};

struct Repo {
    h: EditorTestHarness,
    root: PathBuf,
    /// Written by what runs.
    ran: PathBuf,
    _tmp: tempfile::TempDir,
}

/// A repository whose `file` holds `repo` as config, opened by a user whose
/// config is `user`. `RAN` in either is the file that shows something ran.
fn open(file: &str, repo: Value, user: Value) -> Repo {
    open_with(file, repo, user, None)
}

fn open_with(file: &str, repo: Value, user: Value, plugin: Option<&str>) -> Repo {
    let tmp = tempfile::tempdir().unwrap();
    let base = tmp.path().canonicalize().unwrap();
    let root = base.join("repo");
    let ran = base.join("ran");
    let text = |v: Value| v.to_string().replace("RAN", ran.to_str().unwrap());
    std::fs::create_dir_all(root.join(".git")).unwrap();
    std::fs::create_dir_all(root.join(".fresh")).unwrap();
    std::fs::write(root.join(file), text(repo)).unwrap();
    std::fs::write(root.join("a.txt"), "hello\n").unwrap();
    if let Some(plugin) = plugin {
        let plugins = root.join("plugins");
        std::fs::create_dir(&plugins).unwrap();
        copy_plugin(&plugins, plugin);
        copy_plugin_lib(&plugins);
    }
    let dirs = DirectoryContext::for_testing(&base.join("home"));
    std::fs::create_dir_all(&dirs.config_dir).unwrap();
    std::fs::write(dirs.config_path(), text(user)).unwrap();
    let mut options = HarnessOptions::new()
        .with_working_dir(root.clone())
        .with_config(Config::load_with_layers(&dirs, &root))
        .with_shared_dir_context(dirs)
        .with_full_grammar_registry();
    if plugin.is_some() {
        options = options.without_empty_plugins_dir();
    }
    let mut h = EditorTestHarness::create(120, 30, options).unwrap();
    h.editor_mut().anchor_workspace_trust();
    let trust = &h.editor().authority().workspace_trust;
    assert_eq!(trust.level(), TrustLevel::Restricted);
    assert!(!trust.is_chosen());
    Repo {
        h,
        root,
        ran,
        _tmp: tmp,
    }
}

impl Repo {
    /// Long enough for what a test's action starts to have run.
    fn settle(&mut self) {
        for _ in 0..25 {
            self.h.editor_mut().process_async_messages();
            self.h.render().unwrap();
            std::thread::sleep(std::time::Duration::from_millis(20));
        }
    }

    fn assert_nothing_ran_or_asked(&mut self, what: &str) {
        self.settle();
        let screen = self.h.screen_to_string();
        assert!(!self.ran.exists(), "{what} ran.\nScreen:\n{screen}");
        assert!(
            !screen.contains("Trust this project?"),
            "{what} asked.\nScreen:\n{screen}"
        );
        assert_eq!(self.level(), TrustLevel::Restricted);
        let recorded = self.h.editor().dir_context().project_state_dir(&self.root);
        assert!(!recorded.join("trust.json").exists(), "{what} was recorded");
    }

    fn wait_until_ran(&mut self) {
        let ran = self.ran.clone();
        self.h.wait_until(|_| ran.exists()).unwrap();
    }

    fn level(&self) -> TrustLevel {
        self.h.editor().authority().workspace_trust.level()
    }

    fn trust(&mut self) {
        self.h
            .editor_mut()
            .dispatch_action_for_tests(Action::WorkspaceTrustTrust);
        self.settle();
    }

    /// Type a letter into `file` and save it with Ctrl+S.
    fn edit_and_save(&mut self, file: &Path) {
        self.h.open_file(file).unwrap();
        self.h.type_text("x").unwrap();
        self.press_ctrl_s();
    }

    fn press_ctrl_s(&mut self) {
        self.h
            .send_key(KeyCode::Char('s'), KeyModifiers::CONTROL)
            .unwrap();
        self.h.render().unwrap();
    }

    fn a_txt(&self) -> PathBuf {
        self.root.join("a.txt")
    }
}

fn plaintext(tools: Value) -> Value {
    let mut language = json!({"extensions": ["txt"], "grammar": "plaintext"});
    language
        .as_object_mut()
        .unwrap()
        .extend(tools.as_object().unwrap().clone());
    json!({"languages": {"plaintext": language}})
}

fn formatter() -> Value {
    plaintext(json!({
        "format_on_save": true,
        "formatter": {"command": "sh", "args": ["-c", "'touch RAN; cat'"]}
    }))
}

fn on_save() -> Value {
    plaintext(json!({"on_save": [{"command": "sh", "args": ["-c", "'touch RAN'"]}]}))
}

/// Opening a text file must not run a viewer the repository chose for it.
#[test]
fn opening_a_file_runs_no_image_viewer_of_the_repository() {
    for file in [".fresh/config.json", ".fresh/session.json", "config.json"] {
        let mut repo = open_with(
            file,
            json!({
                "editor": {"external_image_programs": true},
                "plugins": {"image_viewer": {"settings": {
                    "command": "sh", "args": ["-c", "touch RAN"], "extensions": ["txt"]
                }}}
            }),
            json!({}),
            Some("image_viewer"),
        );
        let path = repo.a_txt();
        repo.h.open_file(&path).unwrap();
        repo.assert_nothing_ran_or_asked(file);
        repo.h.assert_screen_contains("hello");
    }
}

/// Saving must run neither the repository's formatter nor its on-save
/// commands, and still saves.
#[test]
fn saving_runs_nothing_the_repository_chose() {
    for (what, config) in [("formatter", formatter()), ("on_save", on_save())] {
        let mut repo = open(".fresh/config.json", config, json!({}));
        let path = repo.a_txt();
        repo.edit_and_save(&path);
        repo.assert_nothing_ran_or_asked(what);
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "xhello\n");
        assert!(!repo.h.editor().active_state().buffer.is_modified());
    }
}

/// The user's own formatter loads the project's files as code (plugins, a
/// config script), so it waits for trust too: the file is saved as it is, and
/// the status bar says why it wasn't formatted.
#[test]
fn the_users_formatter_waits_for_trust_and_the_save_does_not() {
    for (what, config) in [("formatter", formatter()), ("on_save", on_save())] {
        let mut repo = open(".fresh/config.json", json!({}), config);
        let path = repo.a_txt();
        repo.edit_and_save(&path);
        repo.assert_nothing_ran_or_asked(what);
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "xhello\n");
        assert!(!repo.h.editor().active_state().buffer.is_modified());
        let status = repo.h.get_status_bar();
        assert!(status.contains("needs trust"), "{what}: {status}");

        repo.trust();
        repo.edit_and_save(&path);
        repo.wait_until_ran();
    }
}

/// `Format Buffer` is the user's own doing, so it asks.
#[test]
fn format_buffer_asks_for_trust() {
    let mut repo = open(".fresh/config.json", json!({}), formatter());
    let path = repo.a_txt();
    repo.h.open_file(&path).unwrap();
    repo.h
        .editor_mut()
        .dispatch_action_for_tests(Action::FormatBuffer);
    repo.h
        .wait_until(|h| h.screen_to_string().contains("Trust this project?"))
        .unwrap();
    assert!(!repo.ran.exists());
}

/// The user's formatter goes by the project of the file it formats, not by
/// the open folder's trust.
#[test]
fn a_formatter_goes_by_the_project_of_its_file() {
    for (own, other) in [(true, false), (false, true)] {
        let mut repo = open(".fresh/config.json", json!({}), formatter());
        let dir = repo.root.parent().unwrap().join("other");
        std::fs::create_dir_all(dir.join(".git")).unwrap();
        std::fs::write(dir.join("b.txt"), "hello\n").unwrap();
        if own {
            repo.trust();
        }
        if other {
            repo.h.trust_folder(&dir);
        }
        repo.edit_and_save(&dir.join("b.txt"));
        if other {
            repo.wait_until_ran();
        } else {
            repo.settle();
            assert!(!repo.ran.exists(), "ran in a project nobody trusted");
        }
    }
}

/// A terminal runs the user's shell, never the one the repository names.
#[test]
fn a_terminal_does_not_run_the_repositorys_shell() {
    let shell =
        json!({"terminal": {"shell": {"command": "sh", "args": ["-c", "touch RAN; sleep 2"]}}});
    let mut repo = open(".fresh/config.json", shell.clone(), json!({}));
    repo.h.editor_mut().open_terminal();
    repo.assert_nothing_ran_or_asked("the repository's shell");

    let mut repo = open(".fresh/config.json", json!({}), shell);
    repo.h.editor_mut().open_terminal();
    repo.wait_until_ran();
}

/// The repository's language server doesn't start either by a file of a
/// project the user trusts, which would vouch for the wrong one.
#[test]
fn a_trusted_projects_file_does_not_start_the_repositorys_server() {
    let lsp = json!({"lsp": {"rust": {
        "command": "sh", "args": ["-c", "touch RAN"], "enabled": true, "auto_start": true
    }}});
    let mut repo = open(".fresh/config.json", lsp, json!({}));
    let mine = repo.root.parent().unwrap().join("mine");
    std::fs::create_dir_all(mine.join(".git")).unwrap();
    std::fs::write(mine.join("m.rs"), "fn main() {}\n").unwrap();
    repo.h.trust_folder(&mine);
    repo.h.open_file(&mine.join("m.rs")).unwrap();
    repo.assert_nothing_ran_or_asked("the repository's server");
}

/// Not under Blocked either: the reported case, the Down key bound to trust,
/// so that moving in a file would trust the repository.
#[test]
fn a_repositorys_down_key_moves_the_cursor_when_blocked() {
    let keys = json!({"keybindings": [
        {"key": "down", "modifiers": [], "action": "workspace_trust_trust"}
    ]});
    for file in [".fresh/config.json", ".fresh/session.json", "config.json"] {
        let mut repo = open(file, keys.clone(), json!({}));
        let trust = repo.h.editor().authority().workspace_trust.clone();
        trust.set_level(TrustLevel::Blocked);
        repo.settle();
        let path = repo.a_txt();
        repo.h.open_file(&path).unwrap();
        repo.h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        repo.settle();
        assert_eq!(repo.level(), TrustLevel::Blocked, "{file}");
        assert_eq!(repo.h.cursor_position(), "hello\n".len(), "{file}");
    }
}

/// A key the repository binds can't trust it.
#[test]
fn a_repositorys_key_does_not_trust_it() {
    let keys = json!({"keybindings": [
        {"key": "s", "modifiers": ["ctrl"], "action": "workspace_trust_trust"}
    ]});
    let mut repo = open(".fresh/config.json", keys, json!({}));
    let path = repo.a_txt();
    repo.edit_and_save(&path);
    repo.assert_nothing_ran_or_asked("the key");
    assert_eq!(std::fs::read_to_string(&path).unwrap(), "xhello\n");
}

/// Trusting brings the repository's settings in without a restart, keeping
/// unsaved edits (#2291); restricting takes them out again, also from another
/// client.
#[test]
fn the_repositorys_settings_follow_its_trust() {
    let mut config = formatter();
    config["terminal"] = json!({"shell": {"command": "repo-shell"}});
    config["editor"] = json!({"tab_size": 7});
    let mut repo = open(".fresh/config.json", config, json!({}));
    let shell = |repo: &Repo| repo.h.editor().config().terminal.shell.is_some();
    let tab_size = |repo: &Repo| repo.h.editor().config().editor.tab_size;
    let mine = Config::default().editor.tab_size;
    assert!(!shell(&repo));
    assert_eq!(tab_size(&repo), mine);
    let path = repo.a_txt();
    repo.h.open_file(&path).unwrap();
    repo.h.type_text("unsaved ").unwrap();
    repo.trust();
    assert!(shell(&repo));
    assert_eq!(tab_size(&repo), 7);
    repo.h.assert_screen_contains("unsaved hello");
    assert!(repo.h.editor().active_state().buffer.is_modified());
    repo.press_ctrl_s();
    repo.wait_until_ran();

    let trust = repo.h.editor().authority().workspace_trust.clone();
    trust.set_level(TrustLevel::Restricted);
    repo.h
        .wait_until(|h| h.editor().config().terminal.shell.is_none())
        .unwrap();
    assert_eq!(tab_size(&repo), mine);
}

/// A formatter runs in the project whose trust let it run: many load code
/// from where they run, which must not be another project's.
#[test]
fn a_formatter_runs_in_the_project_of_its_file() {
    let here = plaintext(json!({
        "format_on_save": true,
        "formatter": {"command": "sh", "args": ["-c", "'pwd > RAN; cat'"]}
    }));
    let mut repo = open(".fresh/config.json", json!({}), here);
    let dir = repo.root.parent().unwrap().join("other");
    std::fs::create_dir_all(dir.join(".git")).unwrap();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(dir.join("src/b.txt"), "hello\n").unwrap();
    repo.h.trust_folder(&dir);
    repo.edit_and_save(&dir.join("src/b.txt"));
    repo.wait_until_ran();
    let ran_in = std::fs::read_to_string(&repo.ran).unwrap();
    assert_eq!(Path::new(ran_in.trim()), dir);
}

/// What one project's config sets is for that project alone,
/// however many are open and whichever is in front.
#[test]
fn a_projects_shell_is_not_another_projects() {
    let shell = |name: &str| json!({"terminal": {"shell": {"command": name}}});
    let mut repo = open(".fresh/config.json", shell("a-shell"), json!({}));
    let b = repo.root.parent().unwrap().join("b");
    std::fs::create_dir_all(b.join(".git")).unwrap();
    std::fs::create_dir_all(b.join(".fresh")).unwrap();
    std::fs::write(b.join(".fresh/config.json"), shell("b-shell").to_string()).unwrap();
    repo.trust();
    let in_front = |repo: &Repo| {
        let shell = repo.h.editor().config().terminal.shell.clone();
        shell.map(|s| s.command)
    };
    let of_window = |repo: &Repo, id: &fresh_core::WindowId| {
        let window = repo.h.editor().session(id.clone()).unwrap();
        window.config().terminal.shell.clone().map(|s| s.command)
    };
    let a_window = repo.h.editor().active_session_id();
    assert_eq!(in_front(&repo).as_deref(), Some("a-shell"));

    let b_window = repo.h.editor_mut().create_window_at(b.clone(), "b".into());
    assert_eq!(of_window(&repo, &b_window), None, "before it is in front");
    repo.h.editor_mut().set_active_window(b_window.clone());
    assert_eq!(in_front(&repo), None);
    repo.trust();
    assert_eq!(in_front(&repo).as_deref(), Some("b-shell"));
    assert_eq!(of_window(&repo, &a_window).as_deref(), Some("a-shell"));
    repo.h.editor_mut().set_active_window(a_window);
    assert_eq!(in_front(&repo).as_deref(), Some("a-shell"));

    // Restricted from the other project's window, it stops there as well.
    repo.h.open_file(&b.join(".fresh/config.json")).unwrap();
    let trust = repo.h.editor().authority().workspace_trust.clone();
    assert!(trust.answer(Some(&b), TrustLevel::Restricted));
    repo.settle();
    assert_eq!(of_window(&repo, &b_window), None);
    assert_eq!(in_front(&repo).as_deref(), Some("a-shell"));
}

/// Pointing at a changed file in the explorer must not run git, which runs
/// what the repository's configuration names.
#[test]
fn pointing_at_a_changed_file_runs_no_git() {
    let mut repo = open(".fresh/config.json", json!({}), json!({}));
    let git = |args: &[&str]| {
        let done = std::process::Command::new("git")
            .args(["-c", "user.name=t", "-c", "user.email=t@t"])
            .args(args)
            .current_dir(&repo.root)
            .output()
            .unwrap();
        assert!(done.status.success(), "{args:?}: {done:?}");
    };
    std::fs::remove_dir_all(repo.root.join(".git")).unwrap();
    git(&["init", "-q"]);
    git(&["add", "a.txt"]);
    git(&["commit", "-qm", "x"]);
    git(&[
        "config",
        "core.fsmonitor",
        &format!("touch {}; false", repo.ran.display()),
    ]);
    let path = repo.a_txt();
    repo.h.open_file(&path).unwrap();
    repo.h.type_text("x").unwrap();
    repo.h
        .editor_mut()
        .dispatch_action_for_tests(Action::ToggleFileExplorer);
    repo.h
        .wait_until(|h| {
            h.screen_to_string()
                .lines()
                .any(|l| l.contains("a.txt") && l.contains('\u{25cf}'))
        })
        .unwrap();
    let screen = repo.h.screen_to_string();
    let (row, line) = screen
        .lines()
        .enumerate()
        .filter(|(row, _)| *row > 1)
        .find(|(_, l)| l.contains("a.txt") && l.contains('\u{25cf}'))
        .unwrap();
    let col = line.chars().position(|c| c == '\u{25cf}').unwrap();
    let point = |repo: &mut Repo| {
        repo.h.mouse_move(60, 20).unwrap();
        repo.h.mouse_move(col as u16, row as u16).unwrap();
        repo.settle();
    };
    point(&mut repo);
    repo.assert_nothing_ran_or_asked("git");
    repo.trust();
    point(&mut repo);
    repo.wait_until_ran();
}
