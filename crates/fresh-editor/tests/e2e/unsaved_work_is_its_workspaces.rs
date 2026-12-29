//! Unsaved work is the work of the workspace it was last edited in, and
//! comes back there: not in another workspace on the same folder that happens
//! to be opened first, however the editor stopped and however old the saved
//! layouts are.

use crate::common::harness::{layout, EditorTestHarness, HarnessOptions};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh_core::WindowId;
use std::path::Path;
use tempfile::TempDir;

fn launch(dir: &Path, dir_context: &DirectoryContext) -> EditorTestHarness {
    launch_with(dir, dir_context, Config::default())
}

fn launch_with(
    dir: &Path,
    dir_context: &DirectoryContext,
    mut config: Config,
) -> EditorTestHarness {
    config.editor.hot_exit = true;
    config.editor.auto_recovery_save_interval_secs = 0;
    let options = HarnessOptions::new()
        .with_config(config)
        .with_working_dir(dir.to_path_buf())
        .with_shared_dir_context(dir_context.clone())
        .without_empty_plugins_dir();
    let mut harness = EditorTestHarness::create(120, 24, options).unwrap();
    harness.startup(true, &[]).unwrap();
    harness.render().unwrap();
    harness
}

/// What workspace `id` shows once switched to: its tab bar, and the text of
/// its buffers with unsaved changes.
fn shown(harness: &mut EditorTestHarness, id: &WindowId) -> (String, Vec<String>) {
    // As the dock listing them does: a launch loads only its own folder's
    harness.editor_mut().ensure_all_workspaces_loaded();
    harness.editor_mut().set_active_window(id.clone());
    harness.render().unwrap();
    let unsaved = harness
        .editor()
        .session(id.clone())
        .unwrap()
        .buffers
        .iter()
        .filter(|(_, state)| state.buffer.is_modified())
        .filter_map(|(_, state)| state.buffer.to_string())
        .collect();
    let tabs = harness.screen_row_text(layout::TAB_BAR_ROW as u16);
    (tabs, unsaved)
}

/// Two workspaces on one folder; `edit` leaves unsaved work in the second,
/// and the editor crashes there. `saved`: both layouts were saved before the
/// edit. The next editor opens the first workspace before the second:
/// returns what each shows.
fn after_a_crash(
    saved: bool,
    edit: impl Fn(&mut EditorTestHarness, &Path),
) -> ((String, Vec<String>), (String, Vec<String>)) {
    let sandbox = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(sandbox.path());
    let (project, other) = (sandbox.path().join("project"), sandbox.path().join("other"));
    for dir in [&project, &other] {
        std::fs::create_dir(dir).unwrap();
    }
    for name in ["a.txt", "b.txt", "c.txt"] {
        std::fs::write(project.join(name), "on disk\n").unwrap();
    }

    let (first, second) = {
        let mut h = launch(&project, &dir_context);
        h.open_file(&project.join("a.txt")).unwrap();
        h.open_file(&project.join("b.txt")).unwrap();
        let first = h.editor().active_window_id();
        let before = h.editor().window_ids_sorted();
        let b = h.editor().active_buffer();
        h.editor_mut().extract_tab_to_new_workspace(b);
        let second = h
            .editor()
            .window_ids_sorted()
            .into_iter()
            .find(|id| !before.contains(id))
            .expect("the tab has a workspace of its own");
        if saved {
            h.editor_mut().save_all_windows_workspaces().unwrap();
        }
        h.editor_mut().set_active_window(second.clone());
        h.render().unwrap();
        edit(&mut h, &project);
        h.editor_mut().auto_recovery_save_dirty_buffers().unwrap();
        (first, second)
        // Dropped without a shutdown: a crash.
    };

    let mut h = launch(&other, &dir_context);
    let first = shown(&mut h, &first);
    let second = shown(&mut h, &second);
    (first, second)
}

fn type_a_note(h: &mut EditorTestHarness, _: &Path) {
    h.new_buffer().unwrap();
    h.type_text("UNSAVED-WORK").unwrap();
}

fn edit_a_file(h: &mut EditorTestHarness, project: &Path) {
    h.open_file(&project.join("c.txt")).unwrap();
    h.type_text("UNSAVED-WORK").unwrap();
}

/// `editor.restore_previous_session` off (or `--no-restore`) shows every
/// workspace's unsaved work in the one it opens, and leaves it whose it is:
/// the next session that restores has it back in its own workspace.
#[test]
fn work_shown_without_restoring_stays_its_workspaces() {
    let sandbox = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(sandbox.path());
    let (project, other) = (sandbox.path().join("project"), sandbox.path().join("other"));
    for dir in [&project, &other] {
        std::fs::create_dir(dir).unwrap();
    }
    for name in ["a.txt", "b.txt"] {
        std::fs::write(project.join(name), "on disk\n").unwrap();
    }
    let (first, second) = {
        let mut h = launch(&project, &dir_context);
        h.open_file(&project.join("a.txt")).unwrap();
        h.open_file(&project.join("b.txt")).unwrap();
        let first = h.editor().active_window_id();
        let before = h.editor().window_ids_sorted();
        let b = h.editor().active_buffer();
        h.editor_mut().extract_tab_to_new_workspace(b);
        let mut ids = h.editor().window_ids_sorted().into_iter();
        let second = ids.find(|id| !before.contains(id)).unwrap();
        h.editor_mut().set_active_window(first.clone());
        type_a_note(&mut h, &project);
        h.editor_mut().set_active_window(second.clone());
        h.render().unwrap();
        h.shutdown(true).unwrap();
        (first, second)
    };

    let mut config = Config::default();
    config.editor.restore_previous_session = false;
    let mut h = launch_with(&project, &dir_context, config);
    assert_eq!(h.editor().active_window_id(), second);
    h.assert_screen_contains("UNSAVED-WORK");
    h.editor_mut().auto_recovery_save_dirty_buffers().unwrap();
    h.shutdown(true).unwrap();
    drop(h);

    let mut h = launch(&other, &dir_context);
    assert_eq!(shown(&mut h, &second).1, Vec::<String>::new());
    assert_eq!(shown(&mut h, &first).1, ["UNSAVED-WORK"]);
}

/// The work is in the second workspace's tab `tab`, once, and not in the
/// first.
fn assert_is_the_seconds(
    (first, second): ((String, Vec<String>), (String, Vec<String>)),
    tab: &str,
    text: &str,
) {
    assert!(!first.0.contains(tab), "in the first: {}", first.0);
    assert_eq!(first.1, Vec::<String>::new());
    assert!(second.0.contains(tab), "not in the second: {}", second.0);
    assert_eq!(second.1, [text]);
}

#[test]
fn a_note_typed_since_the_layout_was_saved_comes_back_in_its_workspace() {
    let shown = after_a_crash(true, type_a_note);
    assert_is_the_seconds(shown, "No Name", "UNSAVED-WORK");
}

#[test]
fn a_file_opened_since_the_layout_was_saved_comes_back_in_its_workspace() {
    let shown = after_a_crash(true, edit_a_file);
    assert_is_the_seconds(shown, "c.txt", "UNSAVED-WORKon disk\n");
}

/// A workspace that was never saved is, once it has unsaved work: it is there
/// after the crash to have it back.
#[test]
fn a_note_in_a_new_workspace_comes_back_in_it() {
    let shown = after_a_crash(false, type_a_note);
    assert_is_the_seconds(shown, "No Name", "UNSAVED-WORK");
}

#[test]
fn a_file_edited_in_a_new_workspace_comes_back_in_it() {
    let shown = after_a_crash(false, edit_a_file);
    assert_is_the_seconds(shown, "c.txt", "UNSAVED-WORKon disk\n");
}

/// "Recover Unsaved Buffer" brings a note back into any window, though the
/// folder it was left in is gone and no launch is of that folder again.
#[test]
fn a_note_is_recovered_from_a_folder_that_is_gone() {
    use crossterm::event::{KeyCode, KeyModifiers};
    use fresh::input::keybindings::Action;

    let sandbox = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(sandbox.path());
    let (project, other) = (sandbox.path().join("project"), sandbox.path().join("other"));
    for dir in [&project, &other] {
        std::fs::create_dir(dir).unwrap();
    }
    let mut h = launch(&project, &dir_context);
    type_a_note(&mut h, &project);
    h.shutdown(true).unwrap();
    drop(h);
    std::fs::remove_dir_all(&project).unwrap();

    let mut h = launch(&other, &dir_context);
    h.assert_screen_not_contains("UNSAVED-WORK");
    h.editor_mut()
        .dispatch_action_for_tests(Action::RecoverUnsavedBuffer);
    h.render().unwrap();
    h.assert_screen_contains("UNSAVED-WORK");
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.render().unwrap();
    let id = h.editor().active_window_id();
    h.shutdown(true).unwrap();
    drop(h);

    // It is that window's work from now on
    let mut h = launch(&other, &dir_context);
    assert_eq!(shown(&mut h, &id).1, ["UNSAVED-WORK"]);
}
