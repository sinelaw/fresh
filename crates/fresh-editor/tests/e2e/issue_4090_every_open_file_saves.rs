//! #4090, "Cannot save: the buffer is not one of the workspace's documents".
//! Only the workspace server writes files, so a file open for editing has to
//! be a document of the server its window is on. Here, what used to leave a
//! window's files behind on another one, or on none.

use crate::common::global_state::isolated_dir_context;
use crate::common::harness::{EditorTestHarness, HarnessOptions};
use crate::common::remote_fs::{far, open_far_window, RemoteFs};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config_io::DirectoryContext;
use fresh::services::authority::{
    AuthorityPayload, FilesystemSpec, SessionAuthoritySpec, SpawnerSpec, TerminalWrapperSpec,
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
    saves_where_the_last_workspace_was_on(far());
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
    let window = harness.editor().active_window_id();
    harness
        .editor_mut()
        .run_programs_in(&window, Some(container()))
        .unwrap();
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

/// On another machine, the same path is another file, in a window of its
/// own: each is saved where it was opened, and keeps its own unsaved text.
#[test]
fn a_file_is_saved_on_the_machine_it_was_opened_on() {
    let (mut harness, file) = with_file(b"hello\n");
    harness.type_text("one ").unwrap();
    let here = harness.editor().active_window_id();
    let project = harness.project_dir().unwrap();

    open_far_window(
        harness.editor_mut(),
        RemoteFs::connected("dev@far"),
        &project,
    );
    harness.open_file(&file).unwrap();
    assert_eq!(harness.get_buffer_content().unwrap(), "hello\n");
    harness.type_text("two ").unwrap();
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "two hello\n");

    harness.editor_mut().set_active_window(here);
    assert_eq!(harness.get_buffer_content().unwrap(), "one hello\n");
    assert!(harness.editor().active_state().buffer.is_modified());
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "one hello\n");
}

/// Left and reached again, another machine's folder comes back as it was,
/// its unsaved text with it.
#[test]
fn a_machine_left_and_reached_again_has_its_unsaved_text() {
    let temp = tempfile::tempdir().unwrap();
    let (dir_context, _pin) = isolated_dir_context(temp.path());
    let project = temp.path().join("project");
    std::fs::create_dir_all(&project).unwrap();
    let file = project.join("a.txt");
    std::fs::write(&file, "hello\n").unwrap();
    let mut harness = launch(&project, &dir_context);
    let reach = |harness: &mut EditorTestHarness| {
        let link = RemoteFs::connected("dev@far");
        open_far_window(harness.editor_mut(), link, &project)
    };
    let far = reach(&mut harness);
    harness.open_file(&file).unwrap();
    harness.type_text("one ").unwrap();

    harness.editor_mut().clear_authority();
    assert!(harness.editor().session(far.clone()).is_none());
    assert_eq!(reach(&mut harness), far);
    // Its files are read in the background, over the connection.
    harness
        .wait_until(|h| h.screen_to_string().contains("one hello"))
        .unwrap();
    assert_eq!(harness.get_buffer_content().unwrap(), "one hello\n");
    harness.editor_mut().save().unwrap();
    assert_eq!(std::fs::read_to_string(&file).unwrap(), "one hello\n");
}

/// The link to the window's machine is lost and comes back: its files are
/// saved over it, the text typed in between with them. No file is taken for
/// changed or deleted for having been out of reach.
#[test]
fn open_files_save_after_a_reconnect() {
    let (mut harness, file) = with_file(b"hello\n");
    let project = harness.project_dir().unwrap();
    let link = RemoteFs::connected("dev@far");
    open_far_window(harness.editor_mut(), link.clone(), &project);
    harness.open_file(&file).unwrap();
    link.disconnect();
    harness.type_text("one ").unwrap();
    harness.editor_mut().check_disk_now();
    assert!(harness.editor_mut().save().is_err());

    link.reconnect();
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
