//! #4090, "Cannot save: the buffer is not one of the workspace's documents".
//! Only the workspace server writes files, so a file open for editing has to
//! be a document of the server its window is on now. Here, the ways a window
//! came to be on another one, or on none.

use crate::common::global_state::isolated_dir_context;
use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crate::common::remote_fs::RemoteFs;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config_io::DirectoryContext;
use fresh::services::authority::{
    Authority, AuthorityPayload, FilesystemSpec, HostId, Machine, RemoteAgentSpec,
    RemoteTransportSpec, SessionAuthoritySpec, SpawnerSpec, TerminalWrapperSpec,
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

/// The document goes along with what its file was when it was read: a change
/// another program made to it since is not saved over unasked.
#[test]
fn a_change_from_outside_is_noticed_after_a_container_attaches() {
    let (mut harness, file) = with_file(b"hello\n");
    harness.type_text("one ").unwrap();
    std::fs::write(&file, "written by another program\n").unwrap();
    attach(&mut harness);
    assert!(harness.editor().check_save_conflict().is_some());
}

/// What was typed before can be undone after.
#[test]
fn open_files_keep_their_history_as_a_container_attaches() {
    let (mut harness, _) = with_file(b"hello\n");
    harness.type_text("one").unwrap();
    attach(&mut harness);
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(harness.get_buffer_content().unwrap(), "hello\n");
    assert!(!harness.editor().active_state().buffer.is_modified());
}

/// The window's files are read and written over `fs` from now on.
fn move_to(harness: &mut EditorTestHarness, fs: std::sync::Arc<RemoteFs>) {
    let (trust, env) = {
        let a = harness.editor().authority();
        (a.workspace_trust.clone(), a.env_provider.clone())
    };
    let mut authority = Authority::local(trust, env);
    authority.host = HostId::Machine(Machine::Ssh {
        user: Some("dev".into()),
        host: "far".into(),
        port: None,
        extra_args: Vec::new(),
    });
    authority.filesystem = fs;
    let window = harness.editor().active_window_id();
    harness
        .editor_mut()
        .set_session_authority(window, authority);
}

/// On another machine, the same path is another file: one open from here is
/// never saved there. It keeps its text, read-only; opened again once the
/// window is back, it has its unsaved text and saves.
#[test]
fn a_file_is_never_saved_on_another_machine() {
    let (mut harness, file) = with_file(b"hello\n");
    harness.type_text("one ").unwrap();
    move_to(&mut harness, RemoteFs::connected("dev@far"));
    harness.type_text("two ").unwrap();
    assert!(harness.editor_mut().save().is_err());
    assert_eq!(harness.get_buffer_content().unwrap(), "one hello\n");
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "hello\n");

    harness.editor_mut().clear_authority();
    // Not the last tab as it closes: that would show the file explorer,
    // which takes the keys.
    let left = harness.editor().active_buffer_id();
    let other = file.with_file_name("other.txt");
    std::fs::write(&other, "").unwrap();
    harness.open_file(&other).unwrap();
    harness.editor_mut().force_close_buffer(left).unwrap();
    harness.open_file(&file).unwrap();
    harness.type_text("three ").unwrap();
    harness.editor_mut().save().unwrap();
    let saved = std::fs::read_to_string(&file).unwrap();
    assert!(saved.contains("three "), "{saved:?}");
    assert_eq!(saved.replacen("three ", "", 1), "one hello\n");
}

/// Opened again on the other machine, the path is that machine's file, in
/// the tab the window came with; the one from here is not shown for it.
#[test]
fn a_tab_left_from_another_machine_is_opened_anew() {
    let (mut harness, file) = with_file(b"a longer text, from here\n");
    harness
        .send_key(KeyCode::End, KeyModifiers::CONTROL)
        .unwrap();
    move_to(&mut harness, RemoteFs::connected("dev@far"));
    std::fs::write(&file, "there\n").unwrap();
    harness.open_file(&file).unwrap();
    assert_eq!(harness.get_buffer_content().unwrap(), "there\n");
    harness
        .send_key(KeyCode::Home, KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("one ").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "one there\n");
}

/// Left behind with nothing unsaved, a tab is editable again once the window
/// is back on its machine, without being opened again.
#[test]
fn a_tab_with_nothing_unsaved_comes_back_with_its_machine() {
    let (mut harness, file) = with_file(b"hello\n");
    move_to(&mut harness, RemoteFs::connected("dev@far"));
    assert!(harness.editor().active_state().editing_disabled);
    harness.editor_mut().clear_authority();
    harness
        .wait_until(|h| !h.editor().active_state().editing_disabled)
        .unwrap();
    harness.type_text("one ").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "one hello\n");
}

/// The window reconnects to the machine it lost: its files are saved over
/// the new connection, the text typed while there was none with them. No
/// file is taken for changed or deleted for having been out of reach.
#[test]
fn open_files_save_after_a_reconnect() {
    let (mut harness, _) = with_file(b"here\n");
    let file = harness.project_dir().unwrap().join("remote.txt");
    std::fs::write(&file, "hello\n").unwrap();
    let lost = RemoteFs::connected("dev@far");
    move_to(&mut harness, lost.clone());
    harness.open_file(&file).unwrap();
    lost.disconnect();
    harness.type_text("one ").unwrap();
    harness.editor_mut().check_disk_now();
    assert!(harness.editor_mut().save().is_err());

    move_to(&mut harness, RemoteFs::connected("dev@far"));
    harness.type_text("two ").unwrap();
    assert!(harness.editor().check_save_conflict().is_none());
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "one two hello\n");
}

/// A file taken for a binary one is text once the user says what it is in.
#[test]
fn a_file_taken_for_binary_saves_in_a_chosen_encoding() {
    use fresh::model::buffer::Encoding;
    let (mut harness, file) = with_file(b"caf\xE9\0\x01\n");
    assert!(harness.editor().active_state().buffer.is_binary());
    harness
        .editor_mut()
        .reload_with_encoding(Encoding::Latin1)
        .unwrap();
    harness.type_text("\u{e8}").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read(&file).unwrap(), b"\xE8caf\xE9\0\x01\n");
}
