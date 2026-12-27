//! Regression: an agent terminal whose shell runs on **another machine** must
//! not be handed this editor's own session handles (fresh#4057).
//!
//! The Orchestrator spawns every agent with `allowScript`, which advertises
//! `FRESH_BIN` (this process's executable), starts the local control socket and
//! advertises it as `FRESH_SESSION`, and mints a `FRESH_CMD_TOKEN` bound to the
//! window. All three name things that exist only where the editor runs: a path
//! in this filesystem, a unix socket under this user's runtime dir, and an
//! entry in this process's in-memory token table.
//!
//! In a remote workspace (`fresh <host>:~/project`) the window's authority
//! relays its terminals — `ssh -t … 'cd <dir>; exec …'` — so the agent runs on
//! the remote host. The three variables went into the spawn's `extra_env`
//! regardless, which is how a Fedora-side `claude` came to be told to drive the
//! editor through a `local-24035-…` socket and an Arch-side binary path, with
//! neither present on its machine. The terminal manager already withholds the
//! two it injects universally from a relaying wrapper, for exactly this reason;
//! these two were handed to it by the caller and slipped past that rule.
//!
//! Both tests assert on what the *child process* saw — the terminal prints its
//! own `$FRESH_*` into its transcript — so what is checked is the environment
//! the agent would itself read, not an intermediate map.
//!
//! The relaying authority here runs `sh -c …` with `manages_cwd` set rather
//! than a real `ssh`: `manages_cwd` **is** the editor's "this shell is reached
//! through a client on this machine" signal (see
//! `services::terminal::place::ShellPlace`), and a second host is not something
//! a test can stand up. What that costs in fidelity is the remote hop itself,
//! which is not what decides this.
//!
//! Gated on `plugins` like `terminal_restore_script_token.rs`: the grant under
//! test is a plugin-API capability, and the spawn path that hands it out is the
//! plugin `createTerminal` command.
#![cfg(all(target_os = "linux", feature = "plugins"))]

use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh::model::filesystem::{Canonical, StdFileSystem};
use fresh::services::authority::{
    Authority, AuthorityPayload, Connection, FilesystemSpec, SpawnerSpec, TerminalWrapperSpec,
};
use fresh::services::env_provider::EnvProvider;
use fresh::services::workspace_trust::WorkspaceTrust;
use fresh_core::api::PluginCommand;
use std::path::Path;
use std::sync::Arc;

use crate::common::global_state::{isolated_dir_context, DataDirPin};

/// Marker each announcement carries. The value follows on the same line, and
/// is `none` when the variable is unset — a value the test can read, rather
/// than a blank it might mistake for missing output.
const MARKER: &str = "FRESH_ENV_IS:";

/// What the terminal's child prints before parking: one announcement per
/// variable, in this order, then `cat` so the terminal stays live.
fn announce_script() -> String {
    format!(
        "printf '{MARKER}%s\\n' \"${{FRESH_SESSION:-none}}\" \"${{FRESH_BIN:-none}}\" \
         \"${{FRESH_CMD_TOKEN:-none}}\"; exec cat"
    )
}

fn editor_in(project: &Path, dir_context: &DirectoryContext) -> fresh::app::Editor {
    let filesystem: Arc<dyn fresh::model::filesystem::FileSystem + Send + Sync> =
        Arc::new(StdFileSystem);
    let config = Config {
        check_for_updates: false,
        ..Config::default()
    };
    fresh::app::Editor::for_test(
        config,
        80,
        24,
        Some(project.to_path_buf()),
        fresh::workspace_server::editor_client::start_server(&dir_context.data_dir),
        dir_context.clone(),
        fresh::view::color_support::ColorCapability::TrueColor,
        filesystem,
        None,
        None,
        false,
        false,
        false,
    )
    .unwrap()
}

fn pty_available() -> bool {
    use portable_pty::{native_pty_system, PtySize};
    native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok()
}

/// Install an authority whose integrated terminal is *relayed*: `manages_cwd`
/// says the shell it starts is reached through a client on this machine, the
/// way the `ssh -t …` wrapper of a remote workspace does. The command is a
/// local `sh` so the child still runs here and can be read back.
fn attach_relaying_authority(editor: &mut fresh::app::Editor, script: &str) {
    let payload = AuthorityPayload {
        filesystem: FilesystemSpec::Local,
        spawner: SpawnerSpec::Local,
        terminal_wrapper: TerminalWrapperSpec::Explicit {
            command: "sh".to_string(),
            args: vec!["-c".to_string(), script.to_string()],
            manages_cwd: true,
        },
        display_label: "Host: build-01".to_string(),
        place_name: None,
        path_translation: None,
    };
    let authority = Authority::from_plugin_payload(
        payload,
        Arc::new(WorkspaceTrust::permissive()),
        Arc::new(EnvProvider::inactive()),
    )
    .unwrap();
    editor.set_boot_authority(Arc::new(Connection::plain(authority)));
}

/// Spawn an agent terminal the way the Orchestrator's "Run Agent…" does —
/// the plugin `createTerminal` API with `allowScript`, which is what mints the
/// token. `command` is `None` for the relaying case, whose wrapper carries the
/// script itself (an explicit argv would be re-wrapped by the authority).
fn spawn_agent_terminal(editor: &mut fresh::app::Editor, command: Option<Vec<String>>) {
    editor
        .handle_plugin_command(PluginCommand::CreateTerminal {
            cwd: None,
            direction: None,
            ratio: None,
            focus: Some(true),
            persistent: false,
            window_id: None,
            command,
            title: None,
            resume: None,
            resume_requires: None,
            relaunch: None,
            env: None,
            allow_script: true,
            local: false,
            request_id: 0,
        })
        .expect("agent terminal should spawn");
}

fn transcript_path(editor: &fresh::app::Editor) -> std::path::PathBuf {
    let window = editor.active_window();
    let terminal_id = window
        .last_focused_terminal()
        .expect("the window has a terminal");
    window
        .terminal_log_files
        .get(&terminal_id)
        .cloned()
        .expect("a spawned terminal records its log file")
}

/// Block until the transcript holds all three announcements, then return them
/// in the order [`announce_script`] prints them.
///
/// Semantic wait, no deadline: the PTY reader thread writes this file on its
/// own, so the only thing to wait for is the child having run. The count stays
/// honest either way — an unset variable still announces, as `none`.
fn announced_env(path: &Path) -> Vec<String> {
    loop {
        let transcript = std::fs::read_to_string(path).unwrap_or_default();
        let values: Vec<String> = transcript
            .split(MARKER)
            .skip(1)
            .map(|rest| {
                rest.split(|c: char| c.is_whitespace())
                    .next()
                    .unwrap_or_default()
                    .to_string()
            })
            .collect();
        if values.len() >= 3 {
            return values;
        }
        std::thread::yield_now();
    }
}

/// A sandbox with its own data dir, and the project folder the editor opens.
/// The tempdir and the data-dir pin are returned so the caller holds them for
/// the body of the test.
fn set_up() -> (
    tempfile::TempDir,
    DirectoryContext,
    std::path::PathBuf,
    DataDirPin,
) {
    let sandbox = tempfile::tempdir().unwrap();
    let (dir_context, data_dir_pin) = isolated_dir_context(sandbox.path());
    let project = sandbox.path().join("project");
    std::fs::create_dir(&project).unwrap();
    let project = project.canonical().unwrap();
    (sandbox, dir_context, project, data_dir_pin)
}

/// The regression. An agent spawned with `allowScript` into a workspace whose
/// terminals are relayed sees none of the three handles: they describe this
/// computer, and its shell is not on it.
#[test]
fn a_relayed_agent_terminal_is_told_nothing_of_this_editors_session() {
    if !pty_available() {
        eprintln!("Skipping: no PTY available in this environment");
        return;
    }
    let (_sandbox, dir_context, project, _pin) = set_up();

    let mut editor = editor_in(&project, &dir_context);
    attach_relaying_authority(&mut editor, &announce_script());
    assert!(
        !editor.authority().terminals_run_here(),
        "sanity: a `manages_cwd` wrapper means this window's terminals run \
         elsewhere"
    );
    spawn_agent_terminal(&mut editor, None);

    let announced = announced_env(&transcript_path(&editor));
    assert_eq!(
        announced,
        vec!["none".to_string(), "none".to_string(), "none".to_string()],
        "an agent whose shell runs on another machine must see no \
         FRESH_SESSION, FRESH_BIN or FRESH_CMD_TOKEN: all three name this \
         computer's socket, binary and token table, none of which exist where \
         it runs. Announcements are [FRESH_SESSION, FRESH_BIN, \
         FRESH_CMD_TOKEN]."
    );
}

/// The other half of the same rule: nothing is withheld from an agent that
/// does run here. Without this the fix could be "withhold always", which would
/// take the capability away from every local workspace.
#[test]
fn a_local_agent_terminal_still_gets_them() {
    if !pty_available() {
        eprintln!("Skipping: no PTY available in this environment");
        return;
    }
    let (_sandbox, dir_context, project, _pin) = set_up();

    let mut editor = editor_in(&project, &dir_context);
    assert!(
        editor.authority().terminals_run_here(),
        "sanity: the default authority runs its terminals here"
    );
    spawn_agent_terminal(
        &mut editor,
        Some(vec![
            "sh".to_string(),
            "-c".to_string(),
            announce_script(),
        ]),
    );

    let announced = announced_env(&transcript_path(&editor));
    assert_ne!(
        announced[1], "none",
        "a local agent must still be told which binary is running this \
         workspace (FRESH_BIN)"
    );
    assert!(
        fresh::session_daemon::command_access::may_script(&announced[2]),
        "a local agent must still be handed a token that authorizes scripts, \
         got {:?}",
        announced[2]
    );
}
