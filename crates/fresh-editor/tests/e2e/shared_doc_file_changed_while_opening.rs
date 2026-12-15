//! A file buffer is built from the workspace server's document of the file,
//! never from a read of the editor's own. A file that changes while it is
//! opened — one still being written, as the git log's diff of a commit is
//! while `git show` streams it — would read differently each time: the
//! buffer is neither refused as a document (and left read-only) nor left
//! holding other text than the document's. What is appended later reaches
//! the buffer as the server's edits, when the server looks at the file.
//!
//! The file changes between the server's read and the editor's open without
//! racing anything: a first editor holds the document, so the server keeps
//! the text it read then, and the file changes before a second editor, a
//! client of the same server, opens it. Each editor has its own data
//! directory, so neither finds the file locked by the other, and neither
//! has the server look at the files until the test asks.

use crate::common::harness::{EditorTestHarness, HarnessOptions};
use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh::model::filesystem::Canonical;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

fn options(root: &Path, data: &Path) -> HarnessOptions {
    // The editor's poll of the files waits an hour: the server looks only
    // when the test asks (`check_disk_now`).
    let mut config = Config::default();
    config.editor.auto_revert_poll_interval_ms = 3_600_000;
    HarnessOptions::new()
        .with_config(config)
        .with_working_dir(root.to_path_buf())
        .with_shared_dir_context(DirectoryContext::for_testing(data))
        .with_empty_plugins_dir()
}

/// A project holding one file with `text`, and a first editor that has it
/// open: the server holds the document of that text.
fn first_editor_holding(temp: &TempDir, text: &str) -> (EditorTestHarness, PathBuf, PathBuf) {
    let root = temp.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let file = root.join("shared.txt");
    std::fs::write(&file, text).unwrap();
    let file = file.canonical().unwrap();
    let data = temp.path().join("first");
    std::fs::create_dir(&data).unwrap();
    let mut first = EditorTestHarness::create(100, 20, options(&root, &data)).unwrap();
    first.open_file(&file).unwrap();
    // From the editor's first look on, the server looks at the files only
    // when the editor asks it to.
    first.editor_mut().check_disk_now();
    first.render().unwrap();
    (first, root, file)
}

/// A second editor, a client of `first`'s server, with `file` open.
fn second_editor_opening(
    temp: &TempDir,
    first: &EditorTestHarness,
    root: &Path,
    file: &Path,
) -> EditorTestHarness {
    let data = temp.path().join("second");
    std::fs::create_dir(&data).unwrap();
    let mut second = EditorTestHarness::create(
        100,
        20,
        options(root, &data).with_workspace_server(first.workspace_server().clone()),
    )
    .unwrap();
    second.open_file(file).unwrap();
    second.render().unwrap();
    second
}

#[test]
fn a_file_that_grew_since_the_server_read_it_opens_editable() {
    let temp = TempDir::new().unwrap();
    let (first, root, file) = first_editor_holding(&temp, "first line\n");
    first.assert_screen_contains("first line");

    // The file grows; the server still has the text it read.
    std::fs::write(&file, "first line\nsecond line\n").unwrap();

    let mut second = second_editor_opening(&temp, &first, &root, &file);
    second.assert_screen_contains("first line");

    // The buffer is the document's, so it takes an edit.
    second.type_text("TYPED ").unwrap();
    second.wait_for_screen_contains("TYPED first line").unwrap();
}

#[test]
fn a_file_that_changed_but_kept_its_length_opens_as_the_documents_text() {
    let temp = TempDir::new().unwrap();
    let (mut first, root, file) = first_editor_holding(&temp, "old text\n");
    first.assert_screen_contains("old text");

    // The file changes, its length the same; the server still has the text
    // it read.
    std::fs::write(&file, "new text\n").unwrap();

    let mut second = second_editor_opening(&temp, &first, &root, &file);

    // An edit in the second editor is one of the document: both editors
    // show it in the same text. A buffer that kept its own read would show
    // it in the other.
    second.type_text("X").unwrap();
    second.wait_for_screen_contains("Xold text").unwrap();
    first.wait_for_screen_contains("Xold text").unwrap();
}

#[test]
fn what_is_appended_within_the_files_mtime_reaches_the_buffer() {
    let temp = TempDir::new().unwrap();
    let (mut editor, _root, file) = first_editor_holding(&temp, "first line\n");
    editor.assert_screen_contains("first line");
    let mtime = std::fs::metadata(&file).unwrap().modified().unwrap();

    // Appended within the mtime's tick, as `git show` appends to the diff
    // the git log streams: the file keeps its mtime.
    let mut appended = std::fs::OpenOptions::new()
        .append(true)
        .open(&file)
        .unwrap();
    std::io::Write::write_all(&mut appended, b"second line\n").unwrap();
    appended.set_modified(mtime).unwrap();
    drop(appended);

    // The server looks at the file (as the git log's refresh asks it to):
    // the appended text arrives as its edit.
    editor.editor_mut().check_disk_now();
    editor.wait_for_screen_contains("second line").unwrap();
}
