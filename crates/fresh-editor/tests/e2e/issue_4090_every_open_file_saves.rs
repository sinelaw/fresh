//! #4090, "Cannot save: the buffer is not one of the workspace's documents".
//! Only the workspace server writes files, so a file open for editing has to
//! be a document of the server its window is on now. Here, the ways a window
//! came to be on another one, or on none.

use crate::common::global_state::isolated_dir_context;
use crate::common::harness::{EditorTestHarness, HarnessOptions};
use fresh::config_io::DirectoryContext;
use fresh::services::authority::{
    AuthorityPayload, FilesystemSpec, RemoteAgentSpec, RemoteTransportSpec, SessionAuthoritySpec,
    SpawnerSpec, TerminalWrapperSpec,
};
use std::path::{Path, PathBuf};

fn container() -> AuthorityPayload {
    AuthorityPayload {
        filesystem: FilesystemSpec::Local,
        spawner: SpawnerSpec::Local,
        terminal_wrapper: TerminalWrapperSpec::HostShell,
        display_label: "Box".to_string(),
        place_name: None,
        path_translation: None,
    }
}

fn ssh() -> SessionAuthoritySpec {
    SessionAuthoritySpec::RemoteAgent(RemoteAgentSpec {
        transport: RemoteTransportSpec::Ssh {
            user: None,
            host: "never-reached.invalid".into(),
            port: None,
            identity_file: None,
            remote_path: None,
            extra_args: Vec::new(),
        },
        base_env: Vec::new(),
        window: true,
        label: None,
        command: None,
        adopt_window: None,
    })
}

fn launch(dir: &Path, dir_context: &DirectoryContext) -> EditorTestHarness {
    EditorTestHarness::create(
        160,
        24,
        HarnessOptions::new()
            .with_working_dir(dir.to_path_buf())
            .with_shared_dir_context(dir_context.clone())
            .with_empty_plugins_dir(),
    )
    .unwrap()
}

/// Launched where the folder's last workspace was on `spec`, a file outside
/// the folder opens, takes an edit and saves.
fn saves_where_the_last_workspace_was_on(spec: SessionAuthoritySpec) {
    let temp = tempfile::tempdir().unwrap();
    let (dir_context, _pin) = isolated_dir_context(temp.path());
    let project = temp.path().join("project");
    let config = temp.path().join("dotconfig");
    std::fs::create_dir_all(&project).unwrap();
    std::fs::create_dir_all(&config).unwrap();
    let file = config.join("kitty.conf");
    std::fs::write(&file, "font_size 11\n").unwrap();
    {
        let mut before = launch(&project, &dir_context);
        let window = before.editor().active_window_id();
        before.editor_mut().set_session_authority_spec(window, spec);
        before.editor_mut().save_workspace().unwrap();
    }

    let mut harness = launch(&project, &dir_context);
    harness.open_file(&file).unwrap();
    harness.type_text("# ").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "# font_size 11\n");
}

#[test]
fn a_file_saves_where_the_last_workspace_was_in_a_container() {
    saves_where_the_last_workspace_was_on(SessionAuthoritySpec::Plugin(container()));
}

#[test]
fn a_file_saves_where_the_same_path_was_last_a_remote_workspace() {
    saves_where_the_last_workspace_was_on(ssh());
}

/// A project of one file, `text`, open in the editor.
fn with_file(text: &[u8]) -> (EditorTestHarness, PathBuf) {
    let mut harness = EditorTestHarness::with_temp_project(160, 24).unwrap();
    let file = harness.project_dir().unwrap().join("a.txt");
    std::fs::write(&file, text).unwrap();
    harness.open_file(&file).unwrap();
    (harness, file)
}

fn attach(harness: &mut EditorTestHarness) {
    use fresh::services::authority::Authority;
    let (trust, env) = {
        let a = harness.editor().authority();
        (a.workspace_trust.clone(), a.env_provider.clone())
    };
    let authority = Authority::from_plugin_payload(container(), trust, env).unwrap();
    harness.editor_mut().install_authority(authority);
}

/// Attaching a container to the window, and detaching it, leaves its open
/// files its own: the edits made before are saved with those made after.
#[test]
fn open_files_save_after_a_container_attaches_and_detaches() {
    let (mut harness, file) = with_file(b"hello\n");
    harness.type_text("one ").unwrap();
    attach(&mut harness);
    harness.type_text("two ").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "one two hello\n");

    // Nothing unsaved this time.
    harness.editor_mut().clear_authority();
    harness.type_text("three ").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(
        std::fs::read_to_string(&file).unwrap(),
        "one two three hello\n"
    );
}

/// The encoding the user chose goes along, with unsaved edits and without.
#[test]
fn open_files_keep_their_chosen_encoding_as_a_container_attaches() {
    use fresh::model::buffer::Encoding;
    // Detected as a Western European encoding, where 0xE9 is "\u{e9}"; in
    // Windows-1251 it is "\u{439}".
    let (mut harness, file) = with_file(b"caf\xE9\n");
    harness
        .editor_mut()
        .reload_with_encoding(Encoding::Windows1251)
        .unwrap();
    attach(&mut harness);
    harness.type_text("\u{414}").unwrap();
    harness.editor_mut().clear_authority();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read(&file).unwrap(), b"\xC4caf\xE9\n");
}
