//! The bundled Open in File Manager plugin: show a file's folder, or a
//! folder itself, in the system's file manager, from the file explorer's and
//! the tabs' right-click menus and from the command palette.
//!
//! The test swaps the editor's opener for a stand-in that launches nothing
//! and succeeds only for the folder it should be asked to open; assertions
//! are on the rendered screen.

use crate::common::context_menu::{click_text, right_click_explorer_entry, right_click_tab};
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::Config;
use fresh::model::filesystem::Canonical;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::Arc;

const WIDTH: u16 = 120;
const HEIGHT: u16 = 30;
const ITEM: &str = "Open in File Manager";

/// Loads after the plugin under test (plugins in one folder load in name
/// order) and says so last: the editor applies plugin commands in order, so
/// once this is on screen the menu items are registered.
const READY_GATE: &str = r#"
const editor = getEditor();
editor.setStatus("plugins ready");
"#;

/// A project (its folder is named `project`) holding `notes.txt` and
/// `folder/inner.txt`.
fn setup() -> (tempfile::TempDir, PathBuf, EditorTestHarness) {
    let temp = tempfile::TempDir::new().unwrap();
    let project_root = temp.path().join("project");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "open_in_file_manager");
    fs::write(plugins_dir.join("zz_ready_gate.ts"), READY_GATE).unwrap();
    fs::write(project_root.join("notes.txt"), "some notes\n").unwrap();
    fs::create_dir(project_root.join("folder")).unwrap();
    fs::write(project_root.join("folder").join("inner.txt"), "inside\n").unwrap();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        WIDTH,
        HEIGHT,
        Config::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.wait_for_screen_contains("plugins ready").unwrap();
    // As the frontends do once started; the plugin checks the window again.
    harness.editor_mut().fire_ready_hook();
    (temp, project_root, harness)
}

/// A stand-in for the system's launcher: launches nothing, and succeeds only
/// for `folder`, named by a full path a launcher takes (on Windows, not the
/// `\\?\` form `start` refuses). Asked for anything else, such as a file
/// instead of its folder, it fails and the screen says what it got.
fn expect_folder(harness: &mut EditorTestHarness, folder: &Path) {
    let folder = folder.canonical().unwrap();
    harness
        .editor_mut()
        .set_system_opener(Arc::new(move |path: &Path| -> Result<(), String> {
            let usable = path.is_absolute() && !path.to_string_lossy().starts_with(r"\\?\");
            // The same folder, however the platform spells its canonical path.
            if usable && path.canonical().ok().as_deref() == Some(folder.as_path()) {
                Ok(())
            } else {
                Err(format!("asked for {}", path.display()))
            }
        }));
}

const OPENED: &str = "Opened folder in the file manager";
const OPENED_ROOT: &str = "Opened project in the file manager";

fn open_explorer(harness: &mut EditorTestHarness, item: &str) {
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item(item).unwrap();
}

fn open_file(harness: &mut EditorTestHarness, path: &Path) {
    harness.open_file(path).unwrap();
    harness.render().unwrap();
}

fn run_from_palette(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text(ITEM).unwrap();
    harness.wait_for_screen_contains(ITEM).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
}

#[test]
fn the_explorer_opens_a_folder_in_the_file_manager() {
    let (_temp, root, mut harness) = setup();
    expect_folder(&mut harness, &root.join("folder"));
    open_explorer(&mut harness, "folder");

    right_click_explorer_entry(&mut harness, "folder");
    harness.wait_for_screen_contains(ITEM).unwrap();
    click_text(&mut harness, ITEM);
    harness.wait_for_screen_contains(OPENED).unwrap();
}

#[test]
fn the_explorer_opens_a_files_folder_in_the_file_manager() {
    let (_temp, root, mut harness) = setup();
    expect_folder(&mut harness, &root);
    open_explorer(&mut harness, "notes.txt");

    right_click_explorer_entry(&mut harness, "notes.txt");
    harness.wait_for_screen_contains(ITEM).unwrap();
    click_text(&mut harness, ITEM);
    harness.wait_for_screen_contains(OPENED_ROOT).unwrap();
}

#[test]
fn a_file_tab_opens_its_files_folder_in_the_file_manager() {
    let (_temp, root, mut harness) = setup();
    expect_folder(&mut harness, &root.join("folder"));
    open_file(&mut harness, &root.join("folder").join("inner.txt"));

    right_click_tab(&mut harness, "inner.txt");
    harness.wait_for_screen_contains(ITEM).unwrap();
    click_text(&mut harness, ITEM);
    harness.wait_for_screen_contains(OPENED).unwrap();
}

#[test]
fn the_palette_opens_the_active_files_folder_in_the_file_manager() {
    let (_temp, root, mut harness) = setup();
    expect_folder(&mut harness, &root.join("folder"));
    open_file(&mut harness, &root.join("folder").join("inner.txt"));

    run_from_palette(&mut harness);
    harness.wait_for_screen_contains(OPENED).unwrap();
}

#[test]
fn a_failing_file_manager_is_reported() {
    let (_temp, root, mut harness) = setup();
    harness
        .editor_mut()
        .set_system_opener(Arc::new(|_path: &Path| -> Result<(), String> {
            Err("no handler".to_string())
        }));
    open_file(&mut harness, &root.join("folder").join("inner.txt"));

    run_from_palette(&mut harness);
    harness
        .wait_for_screen_contains("Could not open folder in the file manager: no handler")
        .unwrap();
}
