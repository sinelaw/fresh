use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh_editor_core::model::host_path::AsHostPath;
use std::fs;

/// Test that Alt+X opens the Explorer menu
#[test]
fn test_alt_x_opens_explorer_menu() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();
    harness.render().unwrap();

    // Explorer menu dropdown should not be visible initially
    harness.assert_screen_not_contains("New Directory");

    // Press Alt+X to open Explorer menu
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Explorer menu dropdown should now be visible with its items
    harness.assert_screen_contains("New File");
    harness.assert_screen_contains("New Directory");
    harness.assert_screen_contains("Refresh");
}

/// Test that Explorer menu shows all expected items
#[test]
fn test_explorer_menu_items() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();
    harness.render().unwrap();

    // Open Explorer menu with Alt+X
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Verify all expected menu items are present
    harness.assert_screen_contains("New File");
    harness.assert_screen_contains("New Directory");
    harness.assert_screen_contains("Open");
    harness.assert_screen_contains("Rename");
    harness.assert_screen_contains("Delete");
    harness.assert_screen_contains("Refresh");
    harness.assert_screen_contains("Show Hidden Files");
    harness.assert_screen_contains("Show Gitignored Files");
}

/// Test that Explorer menu shows checkbox states for toggles
#[test]
fn test_explorer_menu_checkbox_states() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();

    // Open file explorer first (checkbox states are read from file explorer state)
    harness.editor_mut().toggle_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Open Explorer menu with Alt+X
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();

    // Should show unchecked boxes for hidden and gitignored by default
    // The checkbox format is "☐ " for unchecked and "☑ " for checked
    assert!(
        screen.contains("☐ Show Hidden Files") || screen.contains("Show Hidden Files"),
        "Should show Show Hidden Files menu item"
    );
    assert!(
        screen.contains("☐ Show Gitignored Files") || screen.contains("Show Gitignored Files"),
        "Should show Show Gitignored Files menu item"
    );
}

/// Test that toggling hidden files via menu updates checkbox state
#[test]
fn test_explorer_menu_checkbox_updates_on_toggle() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();

    // Open file explorer and focus it
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Open Explorer menu and click on Show Hidden Files
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Navigate to Show Hidden Files and select it. The arrows pass over
    // separators only, so the disabled Paste (the clipboard is empty) is
    // one of the steps:
    //   New File, New Directory, Open, Rename, Delete, Cut, Copy, Paste,
    //   Refresh, Show Hidden Files
    // That's 9 Down presses to land on "Show Hidden Files" from the
    // initial highlight on "New File".
    for _ in 0..9 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Now open Explorer menu again to check checkbox state
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();

    // Should now show checked box for Show Hidden Files
    assert!(
        screen.contains("☑ Show Hidden Files"),
        "Show Hidden Files should be checked after toggling. Screen:\n{}",
        screen
    );
}

/// Test escape closes Explorer menu
#[test]
fn test_escape_closes_explorer_menu() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();
    harness.render().unwrap();

    // Open Explorer menu
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("New Directory");

    // Press Escape to close
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Menu should be closed
    harness.assert_screen_not_contains("New Directory");
}

/// Test Explorer menu navigation with arrow keys
#[test]
fn test_explorer_menu_navigation() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();
    harness.render().unwrap();

    // Open Explorer menu
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Navigate down through the menu items
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Navigate up
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Menu should still be visible
    harness.assert_screen_contains("New File");
    harness.assert_screen_contains("New Directory");
}

/// Test navigating from Explorer menu to other menus
#[test]
fn test_explorer_menu_left_right_navigation() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();
    harness.render().unwrap();

    // Focus file explorer so Explorer menu becomes visible
    harness.editor_mut().focus_file_explorer();
    harness.render().unwrap();

    // Open Explorer menu
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("New Directory");

    // Navigate right to Help menu
    harness
        .send_key(KeyCode::Right, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Should now show Help menu items
    harness.assert_screen_contains("Show Fresh Manual");
    harness.assert_screen_not_contains("New Directory");

    // Navigate left back to Explorer menu
    harness.send_key(KeyCode::Left, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Should now show Explorer menu items again
    harness.assert_screen_contains("New Directory");
    harness.assert_screen_not_contains("Show Fresh Manual");
}

/// Test that 'n' keybinding creates a new file in file explorer
#[test]
fn test_explorer_n_keybinding_creates_file() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Count initial files
    let initial_count = fs::read_dir(&project_root).unwrap().count();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Ctrl+N asks for a name and writes nothing yet.
    harness
        .send_key(KeyCode::Char('n'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_screen_contains("New file name:").unwrap();
    assert_eq!(
        fs::read_dir(&project_root).unwrap().count(),
        initial_count,
        "nothing should exist until the name is given"
    );

    harness.type_text("from_ctrl_n.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    assert!(
        project_root.join("from_ctrl_n.txt").is_file(),
        "the file should carry the typed name.\n{}",
        harness.screen_to_string()
    );
}

/// Test that Ctrl+i keybinding toggles gitignored files in file explorer
#[test]
fn test_explorer_i_keybinding_toggles_gitignored() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Press Ctrl+i to toggle gitignored files
    harness
        .send_key(KeyCode::Char('i'), KeyModifiers::CONTROL)
        .unwrap();

    // Check status bar for confirmation message
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("gitignored") || screen.contains("Gitignored"),
        "Status bar should show gitignored files toggle message. Screen:\n{}",
        screen
    );
}

/// Test that F2 keybinding triggers rename in file explorer
#[test]
fn test_explorer_f2_keybinding_renames() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create a test file
    fs::write(project_root.join("to_rename.txt"), "rename me").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is automatically expanded during init, so just wait for the file to appear
    harness
        .wait_for_file_explorer_item("to_rename.txt")
        .unwrap();

    // Navigate down to select the file (root is initially selected)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Press F2 to rename
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // The test passes if no panic occurs - actual rename depends on the selected item
    let screen = harness.screen_to_string();
    println!("Screen after rename attempt:\n{}", screen);
}

/// Test executing New File action from Explorer menu
#[test]
fn test_explorer_menu_new_file_action() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Open file explorer first
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    let initial_count = fs::read_dir(&project_root).unwrap().count();

    // Open Explorer menu with Alt+X
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // "New File" should be the first item, so just press Enter
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    // The prompt opens empty — nothing is written until it is named — so the
    // name has to be typed where this used to accept a generated one.
    harness.type_text("from_explorer_menu.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
    // Wait for a new file to actually be created on the filesystem
    harness
        .wait_until(|_| fs::read_dir(&project_root).unwrap().count() > initial_count)
        .unwrap();
}

/// Test executing New Directory action from Explorer menu
#[test]
fn test_explorer_menu_new_folder_action() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Open file explorer first
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    let initial_dirs: Vec<_> = fs::read_dir(&project_root)
        .unwrap()
        .filter_map(|e| e.ok())
        .filter(|e| e.path().is_dir())
        .collect();
    let initial_dir_count = initial_dirs.len();

    // Open Explorer menu with Alt+X
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Navigate to "New Directory" (second item)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Press Enter to execute
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    // The prompt opens empty — nothing is created until it is named — so the
    // name has to be typed where this used to accept a generated one.
    harness.type_text("from_explorer_menu").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Verify a new directory was created
    let final_dirs: Vec<_> = fs::read_dir(&project_root)
        .unwrap()
        .filter_map(|e| e.ok())
        .filter(|e| e.path().is_dir())
        .collect();
    let final_dir_count = final_dirs.len();

    assert!(
        final_dir_count > initial_dir_count,
        "A new directory should have been created via menu. Initial: {}, Final: {}",
        initial_dir_count,
        final_dir_count
    );
}

/// Test that Explorer menu appears in the menu bar when file explorer is focused
#[test]
fn test_explorer_menu_in_menu_bar() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();

    // Focus file explorer first (Explorer menu is only visible when file explorer is focused)
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.render().unwrap();

    // Check that Explorer appears in the menu bar
    let menu_bar = harness.get_menu_bar();
    assert!(
        menu_bar.contains("Explorer"),
        "Menu bar should contain 'Explorer' when file explorer is focused. Menu bar: {}",
        menu_bar
    );

    // Focus editor and check that Explorer menu is hidden
    harness.editor_mut().active_window_mut().focus_editor();
    harness.render().unwrap();

    let menu_bar_after = harness.get_menu_bar();
    assert!(
        !menu_bar_after.contains("Explorer"),
        "Menu bar should NOT contain 'Explorer' when file explorer is not focused. Menu bar: {}",
        menu_bar_after
    );
}

/// Test that Show Hidden Files toggle via menu updates state
#[test]
fn test_explorer_menu_toggle_hidden_via_menu() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();

    // Open file explorer first
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Open Explorer menu
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Navigate to "Show Hidden Files". The arrows pass over separators
    // only, so the disabled Paste (the clipboard is empty) is a step:
    //   New File -> New Directory -> Open -> Rename -> Delete -> Cut
    //   -> Copy -> Paste -> Refresh -> Show Hidden Files
    // That's 9 Down presses from New File to Show Hidden Files.
    for _ in 0..9 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();

    // Execute the toggle
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Status bar should show toggle message
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("hidden") || screen.contains("Hidden"),
        "Should show hidden files toggle message. Screen:\n{}",
        screen
    );
}

/// Test Ctrl+R refresh keybinding in file explorer
#[test]
fn test_explorer_ctrl_r_refresh() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create initial file
    fs::write(project_root.join("initial.txt"), "initial").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Create another file
    fs::write(project_root.join("new_file.txt"), "new").unwrap();

    // Press Ctrl+R to refresh
    harness
        .send_key(KeyCode::Char('r'), KeyModifiers::CONTROL)
        .unwrap();
    // Wait for file explorer to show the new file
    harness.wait_for_file_explorer_item("new_file.txt").unwrap();

    let screen = harness.screen_to_string();
    println!("Screen after refresh:\n{}", screen);
}

/// Refresh reloads the whole tree, whatever the selection happens to be.
///
/// It used to work on the selected node: with nothing selected it returned in
/// silence, with a *file* selected it refused, and `refresh_node` recycled
/// every descendant id, which collapsed expanded directories. The header's
/// `⟳` carries no selection at all, so the action could not keep asking for
/// one.
#[test]
fn test_refresh_reloads_the_tree_from_a_file_selection() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::create_dir_all(project_root.join("nest")).unwrap();
    fs::write(project_root.join("nest/inner.txt"), "inner").unwrap();
    fs::write(project_root.join("top.txt"), "top").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("nest").unwrap();

    // Open `nest`, then put the selection on a file — the case that used to be
    // refused outright.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_file_explorer_item("inner.txt").unwrap();
    select_entry(&mut harness, "top.txt");

    fs::write(project_root.join("nest/added.txt"), "added").unwrap();
    fs::write(project_root.join("later.txt"), "later").unwrap();

    harness
        .send_key(KeyCode::Char('r'), KeyModifiers::CONTROL)
        .unwrap();

    harness
        .wait_for_file_explorer_item("later.txt")
        .unwrap_or_else(|e| {
            panic!(
                "refresh should pick up a new entry at the root: {e}\n{}",
                harness.screen_to_string()
            )
        });
    harness
        .wait_for_file_explorer_item("added.txt")
        .unwrap_or_else(|e| {
            panic!(
                "an expanded directory should stay open and be reloaded too: {e}\n{}",
                harness.screen_to_string()
            )
        });
    let status = harness.get_status_bar();
    assert!(
        status.contains("Refreshed"),
        "the status line should report the refresh, not an error: {status:?}"
    );
}

/// Escaping out of an explorer prompt says what was cancelled.
///
/// Both prompts used to fall through to the prompt layer's default message,
/// "Search cancelled." — naming a feature the user never opened.
#[test]
fn test_cancelling_an_explorer_prompt_names_what_was_cancelled() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("existing.txt"), "content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("existing").unwrap();

    harness.editor_mut().file_explorer_new_file();
    harness.wait_for_prompt().unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    let status = harness.get_status_bar();
    assert!(
        status.contains("Create cancelled"),
        "escaping the create prompt should say the create was cancelled: {status:?}"
    );

    select_entry(&mut harness, "existing.txt");
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    let status = harness.get_status_bar();
    assert!(
        status.contains("Rename cancelled"),
        "and escaping the rename prompt should say the rename was: {status:?}"
    );
}

/// Test that Explorer menu items are disabled (grayed out) when explorer is not focused
#[test]
fn test_explorer_menu_items_disabled_when_not_focused() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();

    // File explorer is not open/focused initially
    harness.render().unwrap();

    // Open Explorer menu with Alt+X
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Try to execute "New File" action (first item) - should not work when explorer not focused
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Menu should close but no file should be created since explorer isn't focused
    let project_root = harness.project_dir().unwrap();
    let files: Vec<_> = fs::read_dir(&project_root)
        .unwrap()
        .filter_map(|e| e.ok())
        .collect();

    // Should have no files (action was disabled)
    assert!(
        files.is_empty(),
        "No files should be created when explorer menu action is disabled. Found: {:?}",
        files.iter().map(|f| f.file_name()).collect::<Vec<_>>()
    );
}

/// New Directory asks for a name and writes nothing until it gets one.
///
/// It used to create `New Directory <timestamp>` on disk first and then offer a
/// rename, which is two of the things #3427 reported: the placeholder was
/// briefly the entry's real name, and cancelling left it behind for good.
#[test]
fn test_new_folder_asks_before_it_writes() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    let before = dir_names(&project_root);
    harness.editor_mut().file_explorer_new_directory();
    harness.wait_for_prompt().unwrap();

    assert!(
        harness.editor().is_prompting(),
        "the name prompt should be open"
    );
    assert_eq!(
        dir_names(&project_root),
        before,
        "nothing should be on disk before the name is given"
    );

    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    assert!(
        !harness.editor().is_prompting(),
        "Escape should close the prompt"
    );
    assert_eq!(
        dir_names(&project_root),
        before,
        "cancelling should leave nothing behind"
    );
}

/// The name typed into the prompt is the name the entry gets — no placeholder
/// and no second rename step.
#[test]
fn test_new_folder_uses_the_name_it_was_given() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    harness.editor_mut().file_explorer_new_directory();
    harness.wait_for_prompt().unwrap();
    harness.type_text("chosen").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        project_root.join("chosen").is_dir(),
        "the directory should carry the typed name"
    );
    assert!(
        !dir_names(&project_root)
            .iter()
            .any(|n| n.starts_with("New Directory")),
        "and no placeholder should have been left: {:?}",
        dir_names(&project_root)
    );
}

/// The same for a file, including the relative path a name may be.
#[test]
fn test_new_file_writes_only_on_confirm() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Listed before and after, not matched against a name pattern: the old
    // placeholder prefix is a name this code can no longer produce, so looking
    // for it could not fail however much a cancel wrote.
    let before = entry_names(&project_root);
    harness.editor_mut().file_explorer_new_file();
    harness.wait_for_prompt().unwrap();
    harness.type_text("typed_then_cancelled.txt").unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    assert_eq!(
        entry_names(&project_root),
        before,
        "a cancelled New File should leave nothing behind, named or not"
    );

    harness.editor_mut().file_explorer_new_file();
    harness.wait_for_prompt().unwrap();
    harness.type_text("deep/named.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        project_root.join("deep/named.txt").is_file(),
        "a relative name should create the directories it asked for"
    );
}

/// A name with directories in it shows up in the tree, not just on disk.
///
/// The directories a relative name creates are not loaded, so there is no
/// node to reload and nothing to put the cursor on unless the tree is walked
/// down to the new entry.
#[test]
fn test_new_file_with_a_path_appears_in_the_tree() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    harness.editor_mut().file_explorer_new_file();
    harness.wait_for_prompt().unwrap();
    harness.type_text("deep/named.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
    harness.render().unwrap();

    assert!(
        project_root.join("deep/named.txt").is_file(),
        "the file should be on disk"
    );
    harness
        .wait_for_file_explorer_item("deep")
        .unwrap_or_else(|e| {
            panic!(
                "the directory the name created should be in the tree: {e}\n{}",
                harness.screen_to_string()
            )
        });
    harness
        .wait_for_file_explorer_item("named.txt")
        .unwrap_or_else(|e| {
            panic!(
                "and so should the file: {e}\n{}",
                harness.screen_to_string()
            )
        });
}

/// Put the cursor on `rel`, named from the tree's own root.
///
/// `navigate_to_path` matches by path, so the path has to be spelled the way
/// the tree spells it. `project_dir()` is the temp directory as the *test*
/// holds it, which is not always what the editor resolved the working
/// directory to: on macOS the temp directory sits behind the `/var` →
/// `/private/var` symlink, and on Windows it can carry a short `NAME~1`
/// component that resolves to its long form. Either way the lookup finds
/// nothing, the cursor stays on the project root, and whatever the test does
/// next is done to the wrong entry — or, if it opens a prompt, to nothing at
/// all, and the test hangs waiting for one. Hence the assertion: the cursor
/// either moved or the test says so now.
fn select_entry(harness: &mut EditorTestHarness, rel: &str) {
    let wanted = {
        let explorer = harness
            .editor_mut()
            .file_explorer_mut()
            .expect("the file explorer should be open");
        // One name at a time: `rel` is written with `/`, which on Windows
        // is not how the tree spells a path.
        let wanted = rel
            .split('/')
            .fold(explorer.tree().root_path().to_path_buf(), |p, name| {
                p.join(name)
            });
        explorer.navigate_to_path(&wanted);
        wanted
    };
    harness.render().unwrap();
    let selected = harness
        .editor()
        .file_explorer()
        .and_then(|e| e.get_selected_entry().map(|entry| entry.path.clone()));
    assert_eq!(
        selected.as_deref(),
        Some(wanted.as_path().as_host()),
        "the cursor should be on {rel}: `navigate_to_path` cannot reach a node \
         the tree has not loaded, and matches by path"
    );
}

/// Clear a prompt that opened with text already in it, the way a reader does:
/// Ctrl+U, the readline kill-to-start the prompt line answers.
///
/// The rename prompt starts with the entry's current name in it, so a test
/// that only types would be naming `old.txtnew.txt`.
fn clear_prompt_line(harness: &mut EditorTestHarness) {
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('u'), KeyModifiers::CONTROL)
        .unwrap();
    assert_eq!(
        harness
            .editor_mut()
            .prompt_mut()
            .map(|p| p.input_str().to_string()),
        Some(String::new()),
        "the prompt line should be empty before the new name is typed"
    );
}

/// Every entry name directly under `root`, sorted.
fn entry_names(root: &std::path::Path) -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(root)
        .unwrap()
        .filter_map(|e| e.ok())
        .map(|e| e.file_name().to_string_lossy().to_string())
        .collect();
    names.sort();
    names
}

/// The directory names directly under `root`, sorted.
fn dir_names(root: &std::path::Path) -> Vec<String> {
    let mut names: Vec<String> = fs::read_dir(root)
        .unwrap()
        .filter_map(|e| e.ok())
        .filter(|e| e.path().is_dir())
        .map(|e| e.file_name().to_string_lossy().to_string())
        .collect();
    names.sort();
    names
}

/// Test that rename prompt appears and ESC aborts the rename
#[test]
fn test_rename_prompt_escape_aborts() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create a test file to rename
    let original_name = "original_file.txt";
    fs::write(project_root.join(original_name), "content").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is automatically expanded during init, so just wait for the file to appear
    harness
        .wait_for_file_explorer_item("original_file")
        .unwrap();

    // Navigate down to select the file (root is initially selected)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Press F2 to start rename
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // Should be in rename mode (prompting)
    assert!(
        harness.editor().is_prompting(),
        "Should be prompting for rename after F2"
    );

    // Type a new name
    harness.type_text("new_name.txt").unwrap();
    harness.render().unwrap();

    // Press ESC to abort
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Should no longer be prompting
    assert!(
        !harness.editor().is_prompting(),
        "Should not be prompting after ESC"
    );

    // Original file should still exist with original name
    assert!(
        project_root.join(original_name).exists(),
        "Original file should still exist after ESC abort"
    );

    // New name should NOT exist
    assert!(
        !project_root.join("new_name.txt").exists(),
        "New name should not exist after ESC abort"
    );
}

/// Test that rename prompt accepts new name on Enter and updates filesystem
#[test]
fn test_rename_prompt_enter_accepts() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create a test file to rename
    let original_name = "file_to_rename.txt";
    let new_name = "renamed_file.txt";
    fs::write(project_root.join(original_name), "content").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is automatically expanded during init, so just wait for the file to appear
    harness
        .wait_for_file_explorer_item("file_to_rename")
        .unwrap();

    // Navigate down to select the file (root is initially selected)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Press F2 to start rename
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // Should be in rename mode (prompting)
    assert!(
        harness.editor().is_prompting(),
        "Should be prompting for rename after F2"
    );

    // Directly set the prompt input to the new name
    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        assert!(
            prompt.input_str().contains("file_to_rename"),
            "Should be renaming file_to_rename.txt, but prompt shows: {}",
            prompt.input_str()
        );
        prompt.clear();
        prompt.insert_str(new_name);
    }
    harness.render().unwrap();

    // Press Enter to confirm
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Should no longer be prompting
    assert!(
        !harness.editor().is_prompting(),
        "Should not be prompting after Enter"
    );

    // New name should exist on filesystem
    assert!(
        project_root.join(new_name).exists(),
        "Renamed file should exist at new path: {:?}",
        project_root.join(new_name)
    );

    // Original name should NOT exist
    assert!(
        !project_root.join(original_name).exists(),
        "Original file should not exist after rename"
    );
}

/// Test that new folder via menu creates folder and filesystem is updated
#[test]
fn test_new_folder_via_menu_affects_filesystem() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Count initial directories
    let initial_dirs: Vec<_> = fs::read_dir(&project_root)
        .unwrap()
        .filter_map(|e| e.ok())
        .filter(|e| e.path().is_dir())
        .collect();

    // Open Explorer menu and select New Directory
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // Navigate to New Directory (second item)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Execute - enters rename mode
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // The prompt opens empty — nothing is created until it is named — so the
    // name has to be typed where this used to accept a generated one.
    harness.type_text("from_menu_fs").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Count final directories
    let final_dirs: Vec<_> = fs::read_dir(&project_root)
        .unwrap()
        .filter_map(|e| e.ok())
        .filter(|e| e.path().is_dir())
        .collect();

    assert!(
        final_dirs.len() > initial_dirs.len(),
        "A new folder should have been created. Initial: {}, Final: {}",
        initial_dirs.len(),
        final_dirs.len()
    );
}

/// Test that rename via menu triggers prompt and affects filesystem
#[test]
fn test_rename_via_menu_affects_filesystem() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create a test file
    let original_name = "menu_rename_test.txt";
    let new_name = "menu_renamed.txt";
    fs::write(project_root.join(original_name), "test content").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is automatically expanded during init, so just wait for the file to appear
    harness
        .wait_for_file_explorer_item("menu_rename_test")
        .unwrap();

    // Navigate down to select the file (root is initially selected)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Trigger rename via F2 key
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // Should be prompting for new name
    assert!(
        harness.editor().is_prompting(),
        "Should be prompting for rename after triggering rename"
    );

    // Directly set the prompt input to the new name
    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        prompt.clear();
        prompt.insert_str(new_name);
    }
    harness.render().unwrap();

    // Confirm with Enter
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Verify filesystem was updated
    assert!(
        project_root.join(new_name).exists(),
        "Renamed file should exist"
    );
    assert!(
        !project_root.join(original_name).exists(),
        "Original file should not exist after rename"
    );
}

/// Test that after rename completes, the renamed item is selected
#[test]
fn test_selection_after_rename_on_renamed_item() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create a test file to rename
    let original_name = "select_test.txt";
    let new_name = "renamed_select.txt";
    fs::write(project_root.join(original_name), "content").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is automatically expanded during init, so just wait for the file to appear
    harness.wait_for_file_explorer_item("select_test").unwrap();

    // Navigate down to select the file (root is initially selected)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Start rename via F2 key
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // Set new name and confirm
    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        prompt.clear();
        prompt.insert_str(new_name);
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Verify renamed file is shown in explorer (should be selected)
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("renamed_select"),
        "Renamed file should be visible in the explorer after rename. Screen:\n{}",
        screen
    );

    // Check that file explorer is still focused
    assert!(
        harness.editor().file_explorer_is_focused(),
        "File explorer should remain focused after rename"
    );
}

/// Test that arrow keys work to navigate after rename completes
#[test]
fn test_navigation_after_rename_completes() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create multiple files
    fs::write(project_root.join("aaa_first.txt"), "first").unwrap();
    fs::write(project_root.join("bbb_second.txt"), "second").unwrap();
    fs::write(project_root.join("ccc_third.txt"), "third").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is auto-expanded during init, wait for file to appear
    harness.wait_for_file_explorer_item("aaa_first").unwrap();

    // Navigate to first file and rename it
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Use F2 key to trigger rename (user-facing action)
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // Rename the file
    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        prompt.clear();
        prompt.insert_str("aaa_renamed.txt");
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Verify we're not in prompting mode anymore
    assert!(
        !harness.editor().is_prompting(),
        "Should not be prompting after rename completes"
    );

    // Navigate down to the next file - this should work after rename
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Navigate down again
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Navigate up - should work to go back
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Navigation should work without errors
    // File explorer should still be focused
    assert!(
        harness.editor().file_explorer_is_focused(),
        "File explorer should remain focused after navigation post-rename"
    );
}

/// Test that new folder rename allows navigation after completing
#[test]
fn test_new_folder_navigation_after_rename() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create an existing file
    fs::write(project_root.join("existing_file.txt"), "existing").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Create new folder (enters rename mode automatically)
    harness.editor_mut().file_explorer_new_directory();
    harness.wait_for_prompt().unwrap();

    // Should be prompting for folder name
    assert!(
        harness.editor().is_prompting(),
        "Should be in rename mode after creating new folder"
    );

    // Set folder name and confirm
    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        prompt.clear();
        prompt.insert_str("my_new_folder");
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // Should no longer be prompting
    assert!(
        !harness.editor().is_prompting(),
        "Should not be prompting after confirming folder name"
    );

    // Verify file explorer is still focused
    assert!(
        harness.editor().file_explorer_is_focused(),
        "File explorer should be focused after creating new folder"
    );

    // Try navigating - should work
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Verify the folder was created on filesystem
    assert!(
        project_root.join("my_new_folder").exists(),
        "New folder should exist on filesystem"
    );
    assert!(
        project_root.join("my_new_folder").is_dir(),
        "my_new_folder should be a directory"
    );
}

/// Test that focus returns to file explorer after rename and navigation works to open another file
#[test]
fn test_focus_returns_after_rename() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create test files with content we can verify
    fs::write(project_root.join("aaa_file.txt"), "content of aaa").unwrap();
    fs::write(project_root.join("bbb_file.txt"), "content of bbb").unwrap();

    // Open and focus file explorer
    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // Root is auto-expanded during init, wait for file to appear
    harness.wait_for_file_explorer_item("aaa_file").unwrap();

    // Navigate to aaa_file.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Verify file explorer has focus before rename
    assert!(
        harness.editor().file_explorer_is_focused(),
        "File explorer should be focused before rename"
    );

    // Start rename using F2 key (user-facing action)
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    // Type new name and confirm
    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        prompt.clear();
        prompt.insert_str("aaa_renamed.txt");
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    // CRITICAL: Verify file explorer still has focus after rename
    assert!(
        harness.editor().file_explorer_is_focused(),
        "File explorer should still be focused after rename completes"
    );

    // CRITICAL: Navigate to bbb_file.txt using arrow keys and open it
    // This tests that navigation works after rename
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Press Enter to open the file
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    // Wait for the file content to be loaded
    harness.wait_for_screen_contains("content of bbb").unwrap();

    // Verify the file was opened by checking the screen contains the file content
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("content of bbb"),
        "Should have opened bbb_file.txt after navigating with arrow keys. Screen:\n{}",
        screen
    );
}

/// Test that Ctrl+C on a selected file produces a "Copied:" status
#[test]
fn test_copy_file_shows_copied_status() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("copy_me.txt"), "content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("copy_me").unwrap();

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // "Copied: copy_me.txt" is the locale string for explorer.copied
    harness.assert_screen_contains("Copied:");
    harness.assert_screen_contains("copy_me.txt");
}

/// Test that Ctrl+X on a selected file produces a "Marked for cut:" status
#[test]
fn test_cut_file_shows_cut_status() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("cut_me.txt"), "content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("cut_me").unwrap();

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // "Marked for cut: cut_me.txt" is the locale string for explorer.cut
    harness.assert_screen_contains("Marked for cut:");
    harness.assert_screen_contains("cut_me.txt");
}

/// Test that pasting with an empty clipboard shows an error
#[test]
fn test_paste_empty_clipboard_shows_error() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();

    // No copy/cut — clipboard is empty
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Nothing to paste") || screen.contains("paste"),
        "Should show 'nothing to paste' error. Screen:\n{}",
        screen
    );
}

/// Test that copying a file then pasting it to a subdirectory works
#[test]
fn test_copy_paste_file_to_subdirectory() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create source file and destination directory
    fs::write(project_root.join("source.txt"), "hello").unwrap();
    fs::create_dir(project_root.join("subdir")).unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("source").unwrap();

    // Directories sort before files, so: root → subdir → source.txt
    // Navigate to source.txt (index 2) and copy it
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → subdir
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → source.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();

    // Navigate up to subdir and paste into it
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Verify file was copied
    assert!(
        project_root.join("subdir").join("source.txt").exists(),
        "File should be copied to subdirectory"
    );
    // Original should still exist
    assert!(
        project_root.join("source.txt").exists(),
        "Original file should still exist after copy"
    );
}

/// Test that cutting a file and pasting it to a subdirectory moves it
#[test]
fn test_cut_paste_moves_file() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("move_me.txt"), "hello").unwrap();
    fs::create_dir(project_root.join("dest")).unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("move_me").unwrap();

    // Directories sort before files: root → dest → move_me.txt
    // Navigate to move_me.txt (index 2) and cut it
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → dest
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → move_me.txt
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();

    // Navigate back to dest and paste into it
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // File should be at new location
    assert!(
        project_root.join("dest").join("move_me.txt").exists(),
        "File should be moved to dest/"
    );
    // Original should be gone
    assert!(
        !project_root.join("move_me.txt").exists(),
        "Original file should be removed after cut+paste"
    );
    // A second Ctrl+V should fail with "Nothing to paste" — confirms the
    // clipboard was cleared after the cut+paste completed.
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Nothing to paste");
}

/// Test that copying a file to the same directory auto-renames with " copy" suffix
#[test]
fn test_copy_to_same_dir_auto_renames() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("original.txt"), "data").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("original").unwrap();

    // Select and copy the file
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();

    // Paste in same directory (root is still selected as destination parent)
    // Navigate back to root
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Should have auto-renamed to "original copy.txt"
    assert!(
        project_root.join("original copy.txt").exists(),
        "Copy to same dir should auto-rename to 'original copy.txt'"
    );
    assert!(
        project_root.join("original.txt").exists(),
        "Original should still exist"
    );
}

/// Cutting and pasting to the same directory cancels the cut — the user
/// effectively changed their mind. The file stays in place, the clipboard
/// is cleared, and the status line says so.
#[test]
fn test_cut_paste_same_location_cancels_cut() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("stay.txt"), "data").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("stay").unwrap();

    // Select and cut the file
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();

    // Navigate to parent (same directory) and paste
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Cannot paste"),
        "Same-dir paste of a cut should be a cancel, not an error. Screen:\n{}",
        screen
    );
    assert!(
        screen.contains("Cut cancelled"),
        "Status line should say the cut was cancelled. Screen:\n{}",
        screen
    );
    // File should not be moved
    assert!(
        project_root.join("stay.txt").exists(),
        "File should not be moved when pasting to same location"
    );
}

/// Test that Edit menu shows Copy, Cut, and Paste items when file explorer is focused
#[test]
fn test_edit_menu_shows_file_copy_cut_paste_when_explorer_focused() {
    let mut harness = EditorTestHarness::new(100, 30).unwrap();
    harness.render().unwrap();

    // Open Edit menu (Alt+E)
    harness
        .send_key(KeyCode::Char('e'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    harness.assert_screen_contains("Copy");
    harness.assert_screen_contains("Cut");
    harness.assert_screen_contains("Paste");
}

/// A rename to a path moves the entry, creating the directories on the way.
///
/// This used to be refused — "Name cannot contain '/'" — which is what #3427
/// reported: with no drag and no move command, a rename was the only way to
/// move an entry, and the one character that would have done it was rejected.
#[test]
fn test_rename_to_a_subpath_moves_the_entry() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("valid.txt"), "content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("valid").unwrap();

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    clear_prompt_line(&mut harness);
    harness.type_text("sub/moved.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        project_root.join("sub/moved.txt").exists(),
        "the entry should have moved into the directory the name named"
    );
    assert_eq!(
        fs::read_to_string(project_root.join("sub/moved.txt")).unwrap(),
        "content",
        "it should be the same file, not a new empty one"
    );
    assert!(
        !project_root.join("valid.txt").exists(),
        "the entry should no longer be where it was"
    );
}

/// `..` in a rename takes the entry up a directory — the half of the move the
/// report called out by name.
#[test]
fn test_rename_with_dot_dot_moves_the_entry_up() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::create_dir_all(project_root.join("nest")).unwrap();
    fs::write(project_root.join("nest/inner.txt"), "content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("nest").unwrap();

    // Open `nest` first: `navigate_to_path` cannot reach a node the tree has
    // not loaded, and a selection left on the root would make F2 refuse
    // ("cannot rename project root") with nothing to type into.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_file_explorer_item("inner.txt").unwrap();
    select_entry(&mut harness, "nest/inner.txt");

    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    assert!(
        harness.editor().is_prompting(),
        "F2 should have opened the rename prompt; the selection is probably \
         not on inner.txt.\n{}",
        harness.screen_to_string()
    );
    clear_prompt_line(&mut harness);
    harness.type_text("../inner.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert!(
        project_root.join("inner.txt").exists(),
        "`..` should have moved the entry to the parent directory"
    );
    assert!(
        !project_root.join("nest/inner.txt").exists(),
        "and it should be gone from where it was"
    );
}

/// A rename onto a name that already exists is refused.
///
/// `fs::rename` replaces its destination without a word, and the guard against
/// that only covered newly-created entries — so renaming `a.txt` to `b.txt`
/// destroyed `b.txt`.
#[test]
fn test_rename_onto_an_existing_entry_is_refused() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("source.txt"), "source").unwrap();
    fs::write(project_root.join("victim.txt"), "victim").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("source").unwrap();
    select_entry(&mut harness, "source.txt");

    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();
    clear_prompt_line(&mut harness);
    harness.type_text("victim.txt").unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        fs::read_to_string(project_root.join("victim.txt")).unwrap(),
        "victim",
        "the entry that was already there must survive"
    );
    assert!(
        project_root.join("source.txt").exists(),
        "and the rename must not have happened"
    );
}

/// Test that rename rejects '.' and '..' as names
#[test]
fn test_rename_rejects_dot_names() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    fs::write(project_root.join("keep.txt"), "content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("keep").unwrap();

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt().unwrap();

    if let Some(prompt) = harness.editor_mut().prompt_mut() {
        prompt.clear();
        prompt.insert_str("..");
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Original should still exist (rename was rejected)
    assert!(
        project_root.join("keep.txt").exists(),
        "Original file should still exist after rejected rename to '..'"
    );
}

/// After a cut+paste completes, the clipboard is empty; a second Ctrl+V
/// in the explorer must show "Nothing to paste".
#[test]
fn test_clipboard_cleared_after_cut_paste() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("moveme.txt"), "data").unwrap();
    fs::create_dir(project_root.join("dst")).unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("moveme").unwrap();

    // dirs sort first: root → dst → moveme.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → dst
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → moveme.txt
    harness
        .send_key(KeyCode::Char('x'), KeyModifiers::CONTROL)
        .unwrap();

    // Navigate to dst, paste
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // → dst
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Moved:");

    // A second Ctrl+V should now show the empty-clipboard error.
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Nothing to paste");
}

/// Test paste conflict: overwrite replaces existing file
#[test]
fn test_paste_conflict_overwrite() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("src.txt"), "new content").unwrap();
    fs::create_dir(project_root.join("subdir")).unwrap();
    fs::write(project_root.join("subdir").join("src.txt"), "old content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("src").unwrap();

    // dirs sort first: root → subdir → src.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → subdir
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → src.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();

    // Navigate to subdir and paste — conflict
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Choose overwrite
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        fs::read_to_string(project_root.join("subdir").join("src.txt")).unwrap(),
        "new content",
        "Overwrite should replace file with new content"
    );
}

/// Test paste conflict: cancel leaves both files untouched
#[test]
fn test_paste_conflict_cancel() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("file.txt"), "new").unwrap();
    fs::create_dir(project_root.join("dest")).unwrap();
    fs::write(project_root.join("dest").join("file.txt"), "original").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("file").unwrap();

    // dirs sort first: root → dest → file.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → dest
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → file.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();

    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Choose Cancel, by its accelerator.
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    assert_eq!(
        fs::read_to_string(project_root.join("dest").join("file.txt")).unwrap(),
        "original",
        "Cancel should leave existing file untouched"
    );
    // Clipboard is preserved after cancel — a second Ctrl+V should re-prompt
    // for the same conflict instead of erroring with "Nothing to paste".
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.assert_screen_contains("exists");
}

/// Test that pasting into a directory does not cause it to visually collapse.
///
/// This verifies that `reload_expanded_node` is used instead of `refresh_node`
/// so the destination directory stays expanded after a paste.
#[test]
fn test_paste_does_not_collapse_destination_directory() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("paste_src.txt"), "content").unwrap();
    fs::create_dir(project_root.join("paste_dst")).unwrap();
    // Put a file in the destination so it is non-empty (and thus expandable)
    fs::write(project_root.join("paste_dst").join("existing.txt"), "old").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("paste_src").unwrap();

    // dirs sort first: root → paste_dst → paste_src.txt
    // Expand paste_dst first so we can verify it stays expanded after paste
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → paste_dst
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap(); // expand paste_dst
    harness.render().unwrap();

    // Navigate back to paste_src.txt and copy it
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → existing.txt (inside paste_dst)
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → paste_src.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Navigate to paste_dst and paste
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // → existing.txt
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // → paste_dst
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // paste_src.txt should now be in paste_dst
    assert!(
        project_root
            .join("paste_dst")
            .join("paste_src.txt")
            .exists(),
        "paste_src.txt should have been copied into paste_dst"
    );

    // paste_dst's children should be visible (directory still expanded)
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("existing"),
        "existing.txt should still be visible — paste_dst should not have collapsed. Screen:\n{}",
        screen
    );
}

/// Test that focus remains on the file explorer after a paste operation
#[test]
fn test_explorer_focus_preserved_after_paste() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("focus_src.txt"), "data").unwrap();
    fs::create_dir(project_root.join("focus_dst")).unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("focus_src").unwrap();

    // dirs first: root → focus_dst → focus_src.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → focus_dst
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → focus_src.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Navigate to focus_dst and paste
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // → focus_dst
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Pasted item should be visible on screen (focus stayed in the explorer
    // so the tree re-rendered with the new child).
    harness.assert_screen_contains("focus_src");

    // Sending an explorer-specific key must still be handled by the explorer:
    // Ctrl+C on the newly pasted item should produce the explorer's copy
    // status, not an editor-level clipboard action.
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Copied:");
}

// ─────────────────────────────────────────────────────────────────────────────
// Multi-selection tests
// ─────────────────────────────────────────────────────────────────────────────

/// Shift+Down extends the selection; Ctrl+C on the extended selection
/// produces a multi-copy status ("Copied 2 items").
#[test]
fn test_shift_down_extends_selection() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("a.txt"), "a").unwrap();
    fs::write(project_root.join("b.txt"), "b").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("a.txt").unwrap();

    // root → a.txt → (Shift+Down) → b.txt also selected
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    harness.assert_screen_contains("Copied 2 items");
}

/// Ctrl+A selects every visible node; Ctrl+C then copies them all at once.
#[test]
fn test_ctrl_a_selects_all() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("file1.txt"), "1").unwrap();
    fs::write(project_root.join("file2.txt"), "2").unwrap();
    fs::write(project_root.join("file3.txt"), "3").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("file1.txt").unwrap();

    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // Root is excluded from the clipboard, so the three files are copied.
    harness.assert_screen_contains("Copied 3 items");
}

/// Space toggles the cursor item into the multi-selection; a second Space
/// toggles it back out, returning to single-cursor mode.
#[test]
fn test_space_toggles_selection() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("alpha.txt"), "a").unwrap();
    fs::write(project_root.join("beta.txt"), "b").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("alpha.txt").unwrap();

    // Toggle alpha.txt into the selection, then Shift+Down to add beta.txt.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → alpha.txt
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Copied 2 items");

    // Toggle beta.txt back out of the selection: only alpha.txt remains
    // (cursor is on beta.txt after the Shift+Down).
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Copied:");
    harness.assert_screen_contains("alpha.txt");
}

/// Escape clears multi-selection first: a subsequent Ctrl+C must copy only
/// the cursor item, not the previously multi-selected set.
#[test]
fn test_escape_clears_multi_selection() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("esc_a.txt"), "a").unwrap();
    fs::write(project_root.join("esc_b.txt"), "b").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("esc_a.txt").unwrap();

    // Move cursor onto esc_a.txt so that after Escape clears the multi-selection
    // the cursor is still on a real file, not the project root.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::CONTROL)
        .unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // Ctrl+C now copies only the cursor item → single-item status, not "Copied N items".
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Copied:") && screen.contains("esc_a.txt"),
        "Should show single-item copy status after Escape cleared the multi-selection. Screen:\n{}",
        screen
    );
    assert!(
        !screen.contains("Copied 2 items"),
        "Multi-selection should have been cleared by Escape. Screen:\n{}",
        screen
    );
}

/// Ctrl+C on a Shift+Down range produces the multi-copy status; a subsequent
/// paste into a subdirectory lands both files there.
#[test]
fn test_copy_multi_selection_stores_multiple_paths() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("multi_a.txt"), "a").unwrap();
    fs::write(project_root.join("multi_b.txt"), "b").unwrap();
    fs::create_dir(project_root.join("out")).unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("multi_a.txt").unwrap();

    // dirs first: root → out/ → multi_a.txt → (Shift+Down) → multi_b.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // out/
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // multi_a.txt
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap(); // extend to multi_b.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Copied 2 items");

    // Paste into out/ — both files should land there.
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // multi_a.txt
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // out/
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    assert!(project_root.join("out").join("multi_a.txt").exists());
    assert!(project_root.join("out").join("multi_b.txt").exists());
}

/// Delete on a multi-selection should show a prompt with item count
#[test]
fn test_multi_delete_shows_count_prompt() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("del_a.txt"), "a").unwrap();
    fs::write(project_root.join("del_b.txt"), "b").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("del_a.txt").unwrap();

    // Navigate to first file and extend selection down
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap();

    // Press Delete
    harness
        .send_key(KeyCode::Delete, KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Delete") && (screen.contains('2') || screen.contains("items")),
        "Should show multi-delete prompt with item count. Screen:\n{}",
        screen
    );

    // Cancel
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();
}

/// Plain Up/Down navigation clears multi-selection: after extending the
/// range then pressing Down alone, Ctrl+C copies only the cursor item.
#[test]
fn test_navigation_clears_multi_selection() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();
    fs::write(project_root.join("nav_a.txt"), "a").unwrap();
    fs::write(project_root.join("nav_b.txt"), "b").unwrap();
    fs::write(project_root.join("nav_c.txt"), "c").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("nav_a.txt").unwrap();

    // Extend selection over nav_a.txt + nav_b.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // → nav_a.txt
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap(); // extend to nav_b.txt
                   // Plain Down clears the multi-selection and moves cursor to nav_c.txt.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Copied:") && screen.contains("nav_c.txt"),
        "Plain navigation should clear multi-selection, leaving only cursor copied. Screen:\n{}",
        screen
    );
    assert!(
        !screen.contains("Copied 2 items"),
        "Multi-selection should have been cleared by plain navigation. Screen:\n{}",
        screen
    );
}

/// Multi-paste per-conflict prompt: (O) overwrite all at first conflict
#[test]
fn test_multi_paste_per_conflict_overwrite_all() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Flat layout: dst/ already has both files; a.txt + b.txt are at root level.
    // Sorted order in explorer: dst/ → a.txt → b.txt
    let dst = project_root.join("dst");
    fs::create_dir_all(&dst).unwrap();
    fs::write(dst.join("a.txt"), "old_a").unwrap();
    fs::write(dst.join("b.txt"), "old_b").unwrap();
    fs::write(project_root.join("a.txt"), "new_a").unwrap();
    fs::write(project_root.join("b.txt"), "new_b").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("a.txt").unwrap();

    // root → dst/ → a.txt → (Shift+Down) → b.txt also selected
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // dst/
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // a.txt
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap(); // extend to b.txt

    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Copied 2 items");

    // Navigate to dst/ and paste — both conflict
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // a.txt
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // dst/
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("exists") && screen.contains("verwrite"),
        "Should show per-conflict prompt. Screen:\n{}",
        screen
    );

    // Choose Overwrite All — the `A` of "All"; `o` is plain Overwrite.
    harness
        .send_key(KeyCode::Char('a'), KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    assert_eq!(fs::read_to_string(dst.join("a.txt")).unwrap(), "new_a");
    assert_eq!(fs::read_to_string(dst.join("b.txt")).unwrap(), "new_b");
}

/// Multi-paste per-conflict: (s)kip first conflict, then second prompt appears and can overwrite
#[test]
fn test_multi_paste_per_conflict_skip_one() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Same flat layout
    let dst = project_root.join("dst2");
    fs::create_dir_all(&dst).unwrap();
    fs::write(dst.join("p.txt"), "old_p").unwrap();
    fs::write(dst.join("q.txt"), "old_q").unwrap();
    fs::write(project_root.join("p.txt"), "new_p").unwrap();
    fs::write(project_root.join("q.txt"), "new_q").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("p.txt").unwrap();

    // root → dst2/ → p.txt → (Shift+Down) → q.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // dst2/
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // p.txt
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap(); // extend to q.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();

    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // p.txt
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // dst2/
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // First conflict: skip
    harness
        .send_key(KeyCode::Char('s'), KeyModifiers::NONE)
        .unwrap();

    // Second conflict prompt must appear
    harness.wait_for_prompt().unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("exists"),
        "Second conflict prompt should appear. Screen:\n{}",
        screen
    );

    // Overwrite second
    harness
        .send_key(KeyCode::Char('o'), KeyModifiers::NONE)
        .unwrap();
    harness.wait_for_prompt_closed().unwrap();

    assert_eq!(
        fs::read_to_string(dst.join("p.txt")).unwrap(),
        "old_p",
        "p.txt skipped"
    );
    assert_eq!(
        fs::read_to_string(dst.join("q.txt")).unwrap(),
        "new_q",
        "q.txt overwritten"
    );
}

/// Multi-paste with no conflicts: all files land in destination without any prompt
#[test]
fn test_multi_paste_no_conflict() {
    let mut harness = EditorTestHarness::with_temp_project(100, 30).unwrap();
    let project_root = harness.project_dir().unwrap();

    let dst = project_root.join("out");
    fs::create_dir_all(&dst).unwrap();
    fs::write(project_root.join("x.txt"), "x_content").unwrap();
    fs::write(project_root.join("y.txt"), "y_content").unwrap();

    harness.editor_mut().focus_file_explorer();
    harness.wait_for_file_explorer().unwrap();
    harness.wait_for_file_explorer_item("x.txt").unwrap();

    // root → out/ → x.txt → (Shift+Down) → y.txt
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // out/
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap(); // x.txt
    harness
        .send_key(KeyCode::Down, KeyModifiers::SHIFT)
        .unwrap(); // extend to y.txt
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.assert_screen_contains("Copied 2 items");

    // Navigate to out/ and paste
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // x.txt
    harness.send_key(KeyCode::Up, KeyModifiers::NONE).unwrap(); // out/
    harness
        .send_key(KeyCode::Char('v'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    // No conflict prompt should appear — multi-paste status is shown directly.
    harness.assert_screen_contains("Pasted 2 items");
    harness.assert_screen_not_contains("exists.");

    assert_eq!(fs::read_to_string(dst.join("x.txt")).unwrap(), "x_content");
    assert_eq!(fs::read_to_string(dst.join("y.txt")).unwrap(), "y_content");
}
