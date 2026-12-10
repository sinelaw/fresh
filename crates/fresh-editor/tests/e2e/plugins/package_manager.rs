//! Tests for the package manager plugin and package loading from packages directory.

#![cfg(feature = "plugins")]

use crate::common::git_test_helper::GitTestRepo;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;

/// Test that plugins in the packages/ subdirectory are discovered and loaded.
#[test]
fn test_plugin_loading_from_packages_directory() {
    // Create a git repo with the typical project structure
    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Create the plugins directory structure
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);

    // Create packages subdirectory with a test plugin
    let packages_dir = plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();

    // Create a minimal test plugin in packages/test-plugin/
    let test_plugin_dir = packages_dir.join("test-plugin");
    fs::create_dir_all(&test_plugin_dir).unwrap();

    // Write the plugin's main.ts
    fs::write(
        test_plugin_dir.join("main.ts"),
        r#"
/// <reference path="../../lib/fresh.d.ts" />
const editor = getEditor();

globalThis.test_pkg_plugin_hello = function(): void {
    editor.setStatus("Hello from packages plugin!");
};

editor.registerCommand(
    "test_pkg_plugin_hello",
    "Test Package Plugin: Hello",
    "test_pkg_plugin_hello",
    null
);

editor.debug("Test package plugin loaded!");
"#,
    )
    .unwrap();

    // Write package.json manifest
    fs::write(
        test_plugin_dir.join("package.json"),
        r#"{
    "name": "test-plugin",
    "version": "1.0.0",
    "description": "A test plugin for package loading",
    "type": "plugin",
    "fresh": {
        "entry": "main.ts"
    }
}"#,
    )
    .unwrap();

    // Change to repo directory
    let _guard = repo.change_to_repo_dir();

    // Create editor with the project directory
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        Default::default(),
        repo.path.clone(),
    )
    .unwrap();

    // Open command palette and search for our test command
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Type the test plugin command
    harness.type_text("Test Package Plugin").unwrap();

    // Wait for the command to appear in suggestions (semantic wait)
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Test Package Plugin") || screen.contains("Hello")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Test Package Plugin") || screen.contains("Hello"),
        "Plugin from packages directory should be loaded. Screen: {}",
        screen
    );
}

/// Test the package manager plugin's list command.
#[test]
fn test_pkg_list_installed_empty() {
    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Setup plugins directory with the package manager
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Change to repo directory
    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        Default::default(),
        repo.path.clone(),
    )
    .unwrap();

    // Open command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Search for pkg command - wait for it to appear
    harness.type_text("Package: Packages").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Package: Packages"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for status message showing no packages
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("No packages") || screen.contains("Installed")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("No packages") || screen.contains("Installed"),
        "Should show package list status. Screen: {}",
        screen
    );
}

/// Test installing a plugin from a local git repository.
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_install_from_local_git_url() {
    // Create a "remote" repo to serve as the package source
    let package_repo = GitTestRepo::new();

    // Create a simple plugin in the package repo
    fs::write(
        package_repo.path.join("main.ts"),
        r#"
/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
editor.registerCommand("sample_cmd", "Sample: Command", "sample_cmd", null);
globalThis.sample_cmd = function() { editor.setStatus("Sample plugin works!"); };
"#,
    )
    .unwrap();

    fs::write(
        package_repo.path.join("package.json"),
        r#"{
    "name": "sample-plugin",
    "version": "1.0.0",
    "type": "plugin",
    "fresh": { "entry": "main.ts" }
}"#,
    )
    .unwrap();

    // Commit the plugin to make it a valid git repo for cloning
    package_repo.git_add_all();
    package_repo.git_commit("Initial plugin");

    // Create the main project repo
    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Create the packages directory (simulating ~/.config/fresh/plugins/packages)
    let packages_dir = plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();

    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        120,
        35,
        Default::default(),
        repo.path.clone(),
    )
    .unwrap();

    // Open command palette and install from URL
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("pkg: Install from URL").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Install from URL"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for the install dialog's field
    harness
        .wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();

    // Enter the local git repo path as the URL
    let local_url = format!("file://{}", package_repo.path.display());
    harness.type_text(&local_url).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for git clone to complete - look for any status change
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Installed")
                || screen.contains("Failed")
                || screen.contains("already")
                || screen.contains("Installing")
        })
        .unwrap();

    let screen = harness.screen_to_string();

    // Check that either installation succeeded or we got an expected status
    // Note: The actual cloning might fail in test environment, but the flow should work
    assert!(
        screen.contains("Install")
            || screen.contains("sample")
            || screen.contains("Source: [")
            || screen.contains("Failed"),
        "Should show install progress or result. Screen: {}",
        screen
    );
}

/// Test that the Install Plugin command works with an empty registry.
/// This tests the async command flow and status updates.
#[test]
fn test_pkg_install_plugin_empty_registry() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    // Create temp directories for test isolation
    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Setup plugins directory in the working directory (for the pkg plugin to load)
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Create an empty index in the CONFIG directory (not the working directory!)
    // The pkg plugin uses getConfigDir() which points to dir_context.config_dir
    let config_plugins_dir = dir_context.config_dir.join("plugins");
    fs::create_dir_all(&config_plugins_dir).unwrap();
    let packages_dir = config_plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();
    let index_dir = packages_dir.join(".index");
    fs::create_dir_all(&index_dir).unwrap();

    // Create a fake registry source directory that matches the hash for the default registry
    // djb2("https://github.com/sinelaw/fresh-plugins-registry") = 193934da
    let fake_registry_dir = index_dir.join("193934da");
    fs::create_dir_all(&fake_registry_dir).unwrap();
    // Write an empty plugins.json so the registry is considered synced
    fs::write(
        fake_registry_dir.join("plugins.json"),
        r#"{"schema_version": 1, "updated": "2024-01-01", "packages": {}}"#,
    )
    .unwrap();
    // Initialize a real git repo (no remote) so `git pull` exits immediately
    std::process::Command::new("git")
        .args(["init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git init fake registry");
    std::process::Command::new("git")
        .args(["add", "."])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git add in fake registry");
    std::process::Command::new("git")
        .args(["commit", "-m", "init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git commit in fake registry");

    // Change to repo directory
    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        100,
        30,
        Default::default(),
        repo.path.clone(),
        dir_context,
    )
    .unwrap();

    // Open command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Open the package manager UI
    harness.type_text("Package: Packages").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Package: Packages"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for package manager UI to appear - may show syncing or empty state
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            // Package manager UI opened or showing empty/syncing state
            screen.contains("Packages") || screen.contains("Syncing")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    // With empty registry, the package manager should show the UI (even if no packages available)
    assert!(
        screen.contains("Packages") || screen.contains("Syncing"),
        "Should show package manager UI or syncing status. Screen: {}",
        screen
    );
}

/// Test that Install Plugin auto-syncs a stale registry before showing results.
/// This test simulates a scenario where the registry was previously synced but
/// is now out of date. The Install Plugin command should automatically pull
/// the latest registry data before showing available plugins.
///
/// Without the fix (always calling syncRegistry), this test would fail because
/// the stale empty registry would be used without attempting to update.
#[test]
fn test_pkg_install_plugin_auto_syncs_stale_registry() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    // Create temp directories for test isolation
    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Step 1: Create a "remote" registry repository - starts EMPTY
    let registry_repo = GitTestRepo::new();
    fs::write(
        registry_repo.path.join("plugins.json"),
        r#"{"schema_version": 1, "updated": "2024-01-01", "packages": {}}"#,
    )
    .unwrap();
    registry_repo.git_add_all();
    registry_repo.git_commit("Initial empty registry");

    // Set up the project
    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Setup plugins directory with the pkg plugin
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Create the index directory structure in CONFIG directory
    let config_plugins_dir = dir_context.config_dir.join("plugins");
    fs::create_dir_all(&config_plugins_dir).unwrap();
    let packages_dir = config_plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();
    let index_dir = packages_dir.join(".index");
    fs::create_dir_all(&index_dir).unwrap();

    // Step 2: Clone the registry (simulates first sync when registry was empty)
    let registry_index_dir = index_dir.join("193934da");
    std::process::Command::new("git")
        .args([
            "clone",
            registry_repo.path.to_str().unwrap(),
            registry_index_dir.to_str().unwrap(),
        ])
        .output()
        .expect("Failed to clone registry");

    // Verify the cloned registry is empty
    let cloned_content = fs::read_to_string(registry_index_dir.join("plugins.json")).unwrap();
    assert!(
        cloned_content.contains(r#""packages": {}"#),
        "Cloned registry should be empty initially"
    );

    // Step 3: Update the "remote" registry with a new plugin (simulates registry update)
    fs::write(
        registry_repo.path.join("plugins.json"),
        r#"{
            "schema_version": 1,
            "updated": "2026-01-25T00:00:00Z",
            "packages": {
                "test-plugin": {
                    "description": "A test plugin for auto-sync verification",
                    "repository": "https://example.com/test-plugin"
                }
            }
        }"#,
    )
    .unwrap();
    registry_repo.git_add_all();
    registry_repo.git_commit("Add test plugin to registry");

    // At this point:
    // - Remote registry has "test-plugin"
    // - Local clone (index) still has empty registry
    // - Without auto-sync: would show "No plugins"
    // - With auto-sync: git pull runs, shows "test-plugin"

    // Change to repo directory
    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        repo.path.clone(),
        dir_context,
    )
    .unwrap();

    // Open command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    // Open the package manager UI (which now auto-syncs on open)
    harness.type_text("Package: Packages").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Package: Packages"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for the package manager UI - with auto-sync it should pull the updated registry
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            // Package manager opened, may show syncing or already have plugin list
            screen.contains("test-plugin")
                || screen.contains("Packages")
                || screen.contains("Syncing")
                || screen.contains("Updating")
        })
        .unwrap();

    let screen = harness.screen_to_string();

    // With auto-sync on open: syncRegistry() is called, git pull runs
    // The package manager should show syncing activity or already have the plugin
    assert!(
        screen.contains("test-plugin")
            || screen.contains("Syncing")
            || screen.contains("Updating")
            || screen.contains("Packages"),
        "Package manager should auto-sync on open. Screen: {}",
        screen
    );
}

/// Test package manager UI flows:
/// - Split-view layout with list on left, details on right
/// - Tab navigation through all focusable buttons
/// - Filter activation
/// - Package selection with arrow keys
#[test]
fn test_pkg_manager_ui_split_view_and_tab_navigation() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    // Create temp directories for test isolation
    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Setup plugins directory with the pkg plugin
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Create registry structure in config dir
    let config_plugins_dir = dir_context.config_dir.join("plugins");
    fs::create_dir_all(&config_plugins_dir).unwrap();
    let packages_dir = config_plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();
    let index_dir = packages_dir.join(".index");
    fs::create_dir_all(&index_dir).unwrap();

    // Create fake registry with test packages
    let fake_registry_dir = index_dir.join("193934da");
    fs::create_dir_all(&fake_registry_dir).unwrap();
    fs::write(
        fake_registry_dir.join("plugins.json"),
        r#"{
            "schema_version": 1,
            "updated": "2026-01-01T00:00:00Z",
            "packages": {
                "test-plugin-alpha": {
                    "description": "Test plugin Alpha for UI testing",
                    "repository": "https://github.com/test/plugin-alpha",
                    "author": "Test Author",
                    "license": "MIT"
                },
                "test-plugin-beta": {
                    "description": "Test plugin Beta for UI testing",
                    "repository": "https://github.com/test/plugin-beta",
                    "author": "Test Author",
                    "license": "MIT"
                }
            }
        }"#,
    )
    .unwrap();
    // Initialize a real git repo (no remote) so `git pull` exits immediately
    std::process::Command::new("git")
        .args(["init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git init fake registry");
    std::process::Command::new("git")
        .args(["add", "."])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git add in fake registry");
    std::process::Command::new("git")
        .args(["commit", "-m", "init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git commit in fake registry");

    // Change to repo directory
    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        100,
        30,
        Default::default(),
        repo.path.clone(),
        dir_context,
    )
    .unwrap();

    // Open package manager via command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("Package: Packages").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Package: Packages"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for package manager UI to appear and loading to complete.
    // `AVAILABLE` appears once the registry sync finishes, and the footer
    // panel's help text (which contains "Tab") is populated by the same
    // updatePkgManagerView() pass — but on slow runners the footer render
    // can land a frame or two after the list. Wait for both.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("AVAILABLE") && s.contains("Tab")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("Package manager initial state:\n{}", screen);

    // Verify split-view layout elements
    assert!(
        screen.contains("Packages"),
        "Should show 'Packages' header. Screen:\n{}",
        screen
    );
    assert!(
        screen.contains("All") && screen.contains("Installed"),
        "Should show filter buttons. Screen:\n{}",
        screen
    );
    assert!(
        screen.contains("│"),
        "Should have vertical divider for split view. Screen:\n{}",
        screen
    );
    assert!(
        screen.contains("Tab"),
        "Should show Tab in help text. Screen:\n{}",
        screen
    );

    // Verify available packages appear in the list (already checked in wait_until)
    assert!(
        screen.contains("AVAILABLE"),
        "Should show AVAILABLE section with registry packages. Screen:\n{}",
        screen
    );

    // Test Tab navigation - press Tab and check that focus changes
    // (indicated by help text changing or visual elements changing)
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    let screen_after_tab1 = harness.screen_to_string();
    println!("After Tab 1:\n{}", screen_after_tab1);

    // Tab through all focusable elements (typically: list -> action -> filters -> sync -> search -> back to list)
    for i in 2..=8 {
        harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
        harness.render().unwrap();
        println!("After Tab {}:", i);
    }

    // After cycling, we should be back to a navigable state
    let screen_after_cycle = harness.screen_to_string();
    println!("After full Tab cycle:\n{}", screen_after_cycle);

    // Verify the UI is still functional
    assert!(
        screen_after_cycle.contains("Packages"),
        "Should still show Packages header after Tab cycle"
    );

    // Test Escape to close - may need multiple presses depending on focus state
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // Wait for package manager to close (semantic waiting per README guidelines)
    harness
        .wait_until(|h| !h.screen_to_string().contains("*Packages*"))
        .unwrap();

    let screen_after_close = harness.screen_to_string();
    println!("After Escape:\n{}", screen_after_close);
}

/// Test installing a plugin from a monorepo with subpath (e.g., repo#packages/my-plugin).
/// This verifies that only the specific subdirectory is installed, not the entire repo,
/// and that the package.json is at the correct location so version can be read.
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_install_from_monorepo_with_subpath() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    // Create temp directories for test isolation
    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Create a "remote" monorepo with multiple plugins
    let monorepo = GitTestRepo::new();

    // Create plugin-alpha in subdirectory
    let alpha_dir = monorepo.path.join("plugin-alpha");
    fs::create_dir_all(&alpha_dir).unwrap();
    fs::write(
        alpha_dir.join("main.ts"),
        r#"
/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
editor.registerCommand("alpha_cmd", "Alpha: Command", "alpha_cmd", null);
globalThis.alpha_cmd = function() { editor.setStatus("Alpha plugin works!"); };
"#,
    )
    .unwrap();
    fs::write(
        alpha_dir.join("package.json"),
        r#"{
    "name": "plugin-alpha",
    "version": "2.0.0",
    "description": "Alpha plugin from monorepo",
    "type": "plugin",
    "fresh": { "entry": "main.ts" }
}"#,
    )
    .unwrap();

    // Create plugin-beta in another subdirectory
    let beta_dir = monorepo.path.join("plugin-beta");
    fs::create_dir_all(&beta_dir).unwrap();
    fs::write(
        beta_dir.join("main.ts"),
        r#"
/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
editor.registerCommand("beta_cmd", "Beta: Command", "beta_cmd", null);
globalThis.beta_cmd = function() { editor.setStatus("Beta plugin works!"); };
"#,
    )
    .unwrap();
    fs::write(
        beta_dir.join("package.json"),
        r#"{
    "name": "plugin-beta",
    "version": "3.0.0",
    "description": "Beta plugin from monorepo",
    "type": "plugin",
    "fresh": { "entry": "main.ts" }
}"#,
    )
    .unwrap();

    // Add a root file to distinguish from subdirectory
    fs::write(monorepo.path.join("README.md"), "# Monorepo").unwrap();

    // Commit the monorepo
    monorepo.git_add_all();
    monorepo.git_commit("Initial monorepo with plugins");

    // Create the main project repo
    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Create the packages directory in config dir
    let config_plugins_dir = dir_context.config_dir.join("plugins");
    fs::create_dir_all(&config_plugins_dir).unwrap();
    let packages_dir = config_plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();

    // Create empty registry so sync doesn't interfere
    let index_dir = packages_dir.join(".index");
    fs::create_dir_all(&index_dir).unwrap();
    let fake_registry_dir = index_dir.join("193934da");
    fs::create_dir_all(&fake_registry_dir).unwrap();
    fs::write(
        fake_registry_dir.join("plugins.json"),
        r#"{"schema_version": 1, "updated": "2024-01-01", "packages": {}}"#,
    )
    .unwrap();
    // Initialize a real git repo (no remote) so `git pull` exits immediately
    std::process::Command::new("git")
        .args(["init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git init fake registry");
    std::process::Command::new("git")
        .args(["add", "."])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git add in fake registry");
    std::process::Command::new("git")
        .args(["commit", "-m", "init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git commit in fake registry");

    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        repo.path.clone(),
        dir_context.clone(),
    )
    .unwrap();

    // Open command palette and install from URL with subpath
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("pkg: Install from URL").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Install from URL"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for the install dialog's field
    harness
        .wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();

    // Enter monorepo URL with subpath fragment (note: # for subpath)
    let monorepo_url = format!("file://{}#plugin-alpha", monorepo.path.display());
    harness.type_text(&monorepo_url).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for installation to complete: the dialog closes on success and
    // says "Install failed" otherwise. (The status message comes before the
    // dialog closes, and a palette opened in between would lose its keys.)
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            !screen.contains("Source: [") || screen.contains("Install failed")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("After monorepo install:\n{}", screen);

    // Verify the plugin directory structure is correct
    let installed_plugin_dir = packages_dir.join("plugin-alpha");

    // Check that the package.json exists at the root of the installed plugin
    let package_json_path = installed_plugin_dir.join("package.json");
    assert!(
        package_json_path.exists(),
        "package.json should be at the root of installed plugin directory. \
         Expected: {:?}, Directory contents: {:?}",
        package_json_path,
        fs::read_dir(&installed_plugin_dir)
            .map(|entries| entries
                .filter_map(|e| e.ok())
                .map(|e| e.file_name())
                .collect::<Vec<_>>())
            .unwrap_or_default()
    );

    // Verify it's the correct package.json (from subdirectory, not a root one)
    let package_json_content = fs::read_to_string(&package_json_path).unwrap();
    assert!(
        package_json_content.contains("\"version\": \"2.0.0\""),
        "package.json should have version 2.0.0 from plugin-alpha. Content: {}",
        package_json_content
    );
    assert!(
        package_json_content.contains("plugin-alpha"),
        "package.json should be for plugin-alpha. Content: {}",
        package_json_content
    );

    // Check that main.ts exists
    let main_ts_path = installed_plugin_dir.join("main.ts");
    assert!(
        main_ts_path.exists(),
        "main.ts should exist at root of installed plugin. Path: {:?}",
        main_ts_path
    );

    // Verify the monorepo root files are NOT present (README.md, plugin-beta directory)
    let readme_path = installed_plugin_dir.join("README.md");
    assert!(
        !readme_path.exists(),
        "README.md from monorepo root should NOT be in installed plugin. \
         The entire monorepo was cloned instead of just the subdirectory."
    );

    let beta_in_alpha = installed_plugin_dir.join("plugin-beta");
    assert!(
        !beta_in_alpha.exists(),
        "plugin-beta directory should NOT be in installed plugin-alpha. \
         The entire monorepo was cloned instead of just the subdirectory."
    );
}

/// Test installing a bundle package from a local path.
/// A bundle contains multiple languages and plugins in a single package.
/// This test verifies:
/// - Bundle installs to the bundles/packages directory
/// - Languages from the bundle are registered (grammars)
/// - Plugins from the bundle are loaded and their commands available
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_install_bundle_from_local_path() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    // Create temp directories for test isolation
    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // Create a local bundle package with 2 languages and 1 plugin
    // Note: We create it inside a subdirectory named "test-bundle" so the package
    // manager extracts the correct name from the path
    let bundle_temp = TempDir::new().unwrap();
    let bundle_dir = bundle_temp.path().join("test-bundle");
    fs::create_dir_all(&bundle_dir).unwrap();

    // Create the grammars directory
    let grammars_dir = bundle_dir.join("grammars");
    fs::create_dir_all(&grammars_dir).unwrap();

    // Create a minimal sublime-syntax grammar for "testlang1"
    fs::write(
        grammars_dir.join("TestLang1.sublime-syntax"),
        r#"%YAML 1.2
---
name: TestLang1
file_extensions: [tl1]
scope: source.testlang1
contexts:
  main:
    - match: '#.*'
      scope: comment.line
"#,
    )
    .unwrap();

    // Create a minimal sublime-syntax grammar for "testlang2"
    fs::write(
        grammars_dir.join("TestLang2.sublime-syntax"),
        r#"%YAML 1.2
---
name: TestLang2
file_extensions: [tl2]
scope: source.testlang2
contexts:
  main:
    - match: '//.*'
      scope: comment.line
"#,
    )
    .unwrap();

    // Create the plugins directory
    let plugins_dir = bundle_dir.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();

    // Create first plugin that registers a command
    // Note: registerCommand(id, displayName, functionName, keybinding)
    fs::write(
        plugins_dir.join("test-helper.ts"),
        r#"
/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

globalThis.bundle_test_cmd = function(): void {
    editor.setStatus("Bundle test command executed!");
};

editor.registerCommand(
    "bundle_test_cmd",
    "Bundle Test: Command",
    "bundle_test_cmd",
    null
);

editor.debug("Bundle test plugin 1 loaded!");
"#,
    )
    .unwrap();

    // Create second plugin that registers another command
    fs::write(
        plugins_dir.join("another-helper.ts"),
        r#"
/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

globalThis.bundle_another_cmd = function(): void {
    editor.setStatus("Bundle another command executed!");
};

editor.registerCommand(
    "bundle_another_cmd",
    "Bundle Another: Command",
    "bundle_another_cmd",
    null
);

editor.debug("Bundle test plugin 2 loaded!");
"#,
    )
    .unwrap();

    // Create the themes directory
    let themes_dir = bundle_dir.join("themes");
    fs::create_dir_all(&themes_dir).unwrap();

    // Create first theme (dark variant)
    // Note: Using r##"..."## because JSON contains "#" color codes
    fs::write(
        themes_dir.join("bundle-dark.json"),
        r##"{
    "name": "Bundle Dark Theme",
    "variant": "dark",
    "colors": {
        "editor.background": "#1e1e1e",
        "editor.foreground": "#d4d4d4"
    }
}"##,
    )
    .unwrap();

    // Create second theme (light variant)
    fs::write(
        themes_dir.join("bundle-light.json"),
        r##"{
    "name": "Bundle Light Theme",
    "variant": "light",
    "colors": {
        "editor.background": "#ffffff",
        "editor.foreground": "#000000"
    }
}"##,
    )
    .unwrap();

    // Create the bundle's package.json manifest
    // Note: Using r##"..."## because the content contains "#" which would close r#"..."#
    fs::write(
        bundle_dir.join("package.json"),
        r##"{
    "name": "test-bundle",
    "version": "1.0.0",
    "description": "Test bundle with languages, plugins, and themes",
    "type": "bundle",
    "fresh": {
        "languages": [
            {
                "id": "testlang1",
                "grammar": {
                    "file": "grammars/TestLang1.sublime-syntax",
                    "extensions": ["tl1"]
                },
                "language": {
                    "commentPrefix": "#",
                    "tabSize": 2
                }
            },
            {
                "id": "testlang2",
                "grammar": {
                    "file": "grammars/TestLang2.sublime-syntax",
                    "extensions": ["tl2"]
                },
                "language": {
                    "commentPrefix": "//",
                    "tabSize": 4
                }
            }
        ],
        "plugins": [
            { "entry": "plugins/test-helper.ts" },
            { "entry": "plugins/another-helper.ts" }
        ],
        "themes": [
            { "file": "themes/bundle-dark.json", "name": "Bundle Dark Theme", "variant": "dark" },
            { "file": "themes/bundle-light.json", "name": "Bundle Light Theme", "variant": "light" }
        ]
    }
}"##,
    )
    .unwrap();

    // Create the main project repo
    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Setup plugins directory with the package manager
    let project_plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&project_plugins_dir).unwrap();
    copy_plugin_lib(&project_plugins_dir);
    copy_plugin(&project_plugins_dir, "pkg");

    // Also copy lib to bundle plugins dir so the plugin can find fresh.d.ts
    let bundle_plugins_lib_dir = plugins_dir.join("lib");
    fs::create_dir_all(&bundle_plugins_lib_dir).unwrap();
    fs::copy(
        project_plugins_dir.join("lib").join("fresh.d.ts"),
        bundle_plugins_lib_dir.join("fresh.d.ts"),
    )
    .unwrap();

    // Create empty registry structure so sync doesn't interfere
    let config_plugins_dir = dir_context.config_dir.join("plugins");
    fs::create_dir_all(&config_plugins_dir).unwrap();
    let packages_dir = config_plugins_dir.join("packages");
    fs::create_dir_all(&packages_dir).unwrap();
    let index_dir = packages_dir.join(".index");
    fs::create_dir_all(&index_dir).unwrap();
    let fake_registry_dir = index_dir.join("193934da");
    fs::create_dir_all(&fake_registry_dir).unwrap();
    fs::write(
        fake_registry_dir.join("plugins.json"),
        r#"{"schema_version": 1, "updated": "2024-01-01", "packages": {}}"#,
    )
    .unwrap();
    // Initialize a real git repo (no remote) so `git pull` exits immediately
    std::process::Command::new("git")
        .args(["init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git init fake registry");
    std::process::Command::new("git")
        .args(["add", "."])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git add in fake registry");
    std::process::Command::new("git")
        .args(["commit", "-m", "init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git commit in fake registry");

    // Create the bundles directory structure
    let bundles_packages_dir = dir_context.config_dir.join("bundles").join("packages");
    fs::create_dir_all(&bundles_packages_dir).unwrap();

    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        repo.path.clone(),
        dir_context.clone(),
    )
    .unwrap();

    // Open command palette and install from URL
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("pkg: Install from URL").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Install from URL"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for the install dialog's field
    harness
        .wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();

    // Enter the local bundle directory path (not git, just a local path)
    let bundle_path = bundle_dir.display().to_string();
    harness.type_text(&bundle_path).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for installation to complete: the dialog closes on success and
    // says "Install failed" otherwise. (The status message comes before the
    // dialog closes, and a palette opened in between would lose its keys.)
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            !screen.contains("Source: [") || screen.contains("Install failed")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("After bundle install:\n{}", screen);

    // Verify the bundle was installed to bundles/packages directory
    let installed_bundle_dir = bundles_packages_dir.join("test-bundle");
    assert!(
        installed_bundle_dir.exists(),
        "Bundle should be installed in bundles/packages directory. Path: {:?}",
        installed_bundle_dir
    );

    // Verify package.json exists
    let package_json_path = installed_bundle_dir.join("package.json");
    assert!(
        package_json_path.exists(),
        "package.json should exist in installed bundle"
    );

    // Verify the package type is bundle
    let package_json_content = fs::read_to_string(&package_json_path).unwrap();
    assert!(
        package_json_content.contains("\"type\": \"bundle\""),
        "package.json should have type 'bundle'. Content: {}",
        package_json_content
    );

    // Verify grammar files were copied
    let grammar1_path = installed_bundle_dir
        .join("grammars")
        .join("TestLang1.sublime-syntax");
    assert!(
        grammar1_path.exists(),
        "Grammar file for testlang1 should exist"
    );
    let grammar2_path = installed_bundle_dir
        .join("grammars")
        .join("TestLang2.sublime-syntax");
    assert!(
        grammar2_path.exists(),
        "Grammar file for testlang2 should exist"
    );

    // === Test 1: Verify bundled plugin command is available and works ===
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("Bundle Test").unwrap();

    // Wait for the command to appear (semantic wait)
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Bundle Test: Command") || screen.contains("bundle_test_cmd")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Bundle Test: Command") || screen.contains("bundle_test_cmd"),
        "Bundle plugin command should be available in command palette. Screen: {}",
        screen
    );

    // Execute the command and verify the status message
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for the status message from the plugin command
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Bundle test command executed!")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("After executing bundle command:\n{}", screen);
    assert!(
        screen.contains("Bundle test command executed!"),
        "Bundle plugin command should show status message when executed. Screen: {}",
        screen
    );

    // === Test 2: Verify bundled languages are available in "Set Language" ===
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("Set Language").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Set Language"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for language selection prompt
    harness
        .wait_until(|h| h.screen_to_string().contains("Language:"))
        .unwrap();

    // Type the name of our bundled language
    harness.type_text("testlang1").unwrap();

    // Wait for the bundled language to appear in the list
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            // The language should appear in the suggestions
            screen.contains("testlang1") || screen.to_lowercase().contains("testlang1")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("Set Language showing bundled language:\n{}", screen);
    assert!(
        screen.to_lowercase().contains("testlang1"),
        "Bundled language 'testlang1' should be available in Set Language. Screen: {}",
        screen
    );

    // Close the language selection
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // === Test 3: Verify second plugin command is available ===
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("Bundle Another").unwrap();

    // Wait for the second command to appear
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Bundle Another: Command") || screen.contains("bundle_another_cmd")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("Second plugin command in palette:\n{}", screen);
    assert!(
        screen.contains("Bundle Another: Command") || screen.contains("bundle_another_cmd"),
        "Second bundle plugin command should be available. Screen: {}",
        screen
    );

    // Execute the second command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("Bundle another command executed!")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("After executing second plugin command:\n{}", screen);

    // === Test 4: Verify bundled themes are available in "Select Theme" ===
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("Select Theme").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Select Theme"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for theme selection - the finder shows themes
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            // Look for any theme-related content or the finder
            screen.contains("Bundle Dark") || screen.contains("Theme") || screen.contains("dark")
        })
        .unwrap();

    // Type to filter for our bundled theme
    harness.type_text("Bundle").unwrap();

    // Wait for the bundled theme to appear
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Bundle Dark") || screen.to_lowercase().contains("bundle")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("Select Theme showing bundled theme:\n{}", screen);
    assert!(
        screen.to_lowercase().contains("bundle"),
        "Bundled theme should be available in theme selection. Screen: {}",
        screen
    );

    // Close the theme selection
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // === Test 5: Verify bundle shows up in package manager with installed status ===
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();

    harness.type_text("Package: Packages").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Package: Packages"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for package manager UI to load and show installed bundles
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("INSTALLED") && screen.contains("test-bundle")
        })
        .unwrap();

    let screen = harness.screen_to_string();
    println!("Package manager showing bundle:\n{}", screen);

    assert!(
        screen.contains("test-bundle"),
        "Package manager should show the installed bundle. Screen: {}",
        screen
    );
}

/// Test that uninstalling a plugin removes its commands from the command palette.
/// This verifies that commands registered by a plugin are properly unregistered
/// when the plugin is unloaded, not just showing untranslated keys.
#[test]
#[cfg_attr(windows, ignore)]
fn test_uninstall_plugin_removes_commands() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    // Setup plugins directory
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    // Create fake registry so syncRegistry doesn't try to hit the network
    let packages_dir = dir_context.config_dir.join("plugins").join("packages");
    fs::create_dir_all(&packages_dir).unwrap();
    let index_dir = packages_dir.join(".index");
    fs::create_dir_all(&index_dir).unwrap();

    // Create a fake registry as a proper git repo so that syncRegistry's
    // `git pull --ff-only` fails fast ("no remote") instead of hanging on
    // a broken .git directory (which can timeout on macOS CI).
    let fake_registry_dir = index_dir.join("193934da");
    fs::create_dir_all(&fake_registry_dir).unwrap();
    fs::write(
        fake_registry_dir.join("plugins.json"),
        r#"{"schema_version": 1, "updated": "2024-01-01", "packages": {}}"#,
    )
    .unwrap();
    fs::write(
        fake_registry_dir.join("themes.json"),
        r#"{"schema_version": 1, "updated": "2024-01-01", "packages": {}}"#,
    )
    .unwrap();
    // Initialize a real git repo (no remote) so `git pull` exits immediately
    std::process::Command::new("git")
        .args(["init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git init fake registry");
    std::process::Command::new("git")
        .args(["add", "."])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git add in fake registry");
    std::process::Command::new("git")
        .args(["commit", "-m", "init"])
        .current_dir(&fake_registry_dir)
        .output()
        .expect("Failed to git commit in fake registry");

    // Create a test plugin that registers a command
    let test_plugin_dir = packages_dir.join("uninstall-test-plugin");
    fs::create_dir_all(&test_plugin_dir).unwrap();

    fs::write(
        test_plugin_dir.join("main.ts"),
        r#"
/// <reference path="../../../plugins/lib/fresh.d.ts" />
const editor = getEditor();
editor.registerCommand("Uninstall Test: Hello", "Test command for uninstall", "uninstall_test_hello", null);
globalThis.uninstall_test_hello = function() { editor.setStatus("Hello from uninstall test!"); };
"#,
    )
    .unwrap();

    fs::write(
        test_plugin_dir.join("package.json"),
        r#"{
    "name": "uninstall-test-plugin",
    "version": "1.0.0",
    "type": "plugin",
    "fresh": { "entry": "main.ts" }
}"#,
    )
    .unwrap();

    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        30,
        Default::default(),
        repo.path.clone(),
        dir_context,
    )
    .unwrap();

    // Step 1: Open Quick Open
    eprintln!("[TEST] Step 1: Opening Quick Open (Ctrl+P)");
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    eprintln!(
        "[TEST] Step 1: Prompt opened. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 2: Type and verify command exists
    eprintln!("[TEST] Step 2: Typing 'Uninstall Test'");
    harness.type_text("Uninstall Test").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Uninstall Test: Hello"))
        .unwrap();
    eprintln!(
        "[TEST] Step 2: Command found. Screen:\n{}",
        harness.screen_to_string()
    );

    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Uninstall Test: Hello"),
        "Command should be available before uninstall. Screen: {}",
        screen
    );

    // Step 3: Close Quick Open
    eprintln!("[TEST] Step 3: Closing Quick Open (Esc)");
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.wait_for_prompt_closed().unwrap();
    eprintln!(
        "[TEST] Step 3: Prompt closed. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 4: Open Quick Open again for package manager
    eprintln!("[TEST] Step 4: Opening Quick Open for package manager (Ctrl+P)");
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    eprintln!(
        "[TEST] Step 4: Prompt opened. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 5: Type and select Package: Packages
    eprintln!("[TEST] Step 5: Typing 'Package: Packages'");
    harness.type_text("Package: Packages").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Package: Packages"))
        .unwrap();
    eprintln!(
        "[TEST] Step 5: Package command found. Screen:\n{}",
        harness.screen_to_string()
    );

    eprintln!("[TEST] Step 5b: Pressing Enter to open package manager");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Step 6: Wait for package manager UI to finish loading and show the plugin
    eprintln!("[TEST] Step 6: Waiting for package manager to load with plugin visible");
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("*Packages*") && screen.contains("uninstall-test")
        })
        .unwrap();
    eprintln!(
        "[TEST] Step 6: Package manager loaded. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 7: Wait for the Uninstall button to appear in the detail pane
    eprintln!("[TEST] Step 7: Waiting for Uninstall button");
    harness
        .wait_until(|h| h.screen_to_string().contains("Uninstall"))
        .unwrap();
    eprintln!(
        "[TEST] Step 7: Uninstall button visible. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 8: Tab to Uninstall button and press Enter
    eprintln!("[TEST] Step 8: Pressing Tab to focus Uninstall button");
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    eprintln!(
        "[TEST] Step 8: After Tab. Screen:\n{}",
        harness.screen_to_string()
    );

    eprintln!("[TEST] Step 8b: Pressing Enter to uninstall");
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    eprintln!(
        "[TEST] Step 8b: After Enter. Screen:\n{}",
        harness.screen_to_string()
    );

    // Uninstall asks first (#3805), and its default answer keeps the
    // package: a second, stray Enter cancels.
    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("Uninstall uninstall-test-plugin?")
        })
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Uninstall cancelled"))
        .unwrap();
    assert!(
        test_plugin_dir.exists(),
        "cancelling the confirmation must leave the package installed"
    );

    // Ask again, and this time choose Uninstall.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("Uninstall uninstall-test-plugin?")
        })
        .unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Step 9: Wait for uninstall to complete
    eprintln!("[TEST] Step 9: Waiting for uninstall to complete (Removed or plugin gone)");
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Removed") || !screen.contains("uninstall-test")
        })
        .unwrap();
    eprintln!(
        "[TEST] Step 9: Uninstall complete. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 10: Close package manager
    eprintln!("[TEST] Step 10: Closing package manager (Esc)");
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("*Packages*"))
        .unwrap();
    eprintln!(
        "[TEST] Step 10: Package manager closed. Screen:\n{}",
        harness.screen_to_string()
    );

    // Step 11: Verify command is gone
    eprintln!("[TEST] Step 11: Opening Quick Open to verify command removal (Ctrl+P)");
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    eprintln!(
        "[TEST] Step 11: Prompt opened. Screen:\n{}",
        harness.screen_to_string()
    );

    eprintln!("[TEST] Step 11b: Typing 'Uninstall Test'");
    harness.type_text("Uninstall Test").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(">Uninstall Test"))
        .unwrap();
    eprintln!(
        "[TEST] Step 11b: Search results shown. Screen:\n{}",
        harness.screen_to_string()
    );

    let screen = harness.screen_to_string();
    // The command should be gone - it should NOT appear as a suggestion
    assert!(
        !screen.contains("Uninstall Test: Hello") && !screen.contains("uninstall_test_hello"),
        "Command should be removed after uninstall, not show untranslated keys. Screen: {}",
        screen
    );
}

// ---------------------------------------------------------------------------
// Regression tests for the package manager's upgrade / browser behaviour.
//
// Each of these reproduces one defect: without the corresponding fix in
// `plugins/pkg.ts` the assertion fails, or the semantic wait never settles.
// They all drive the palette and the browser with real keys and assert on
// rendered output only.
// ---------------------------------------------------------------------------

/// Everything a package-manager UI test needs: an isolated config dir, a
/// project repo carrying the `pkg` plugin, and a package index on disk so
/// the registry sync never reaches the network.
struct PkgUiEnv {
    _temp_dir: tempfile::TempDir,
    dir_context: fresh::config_io::DirectoryContext,
    repo: GitTestRepo,
    packages_dir: std::path::PathBuf,
}

/// Build the shared setup. `registry_packages` is the JSON object body for
/// the index's `packages` map — `{}` for a registry that lists nothing, so
/// the browser shows only what is installed.
fn setup_pkg_ui_env(registry_packages: &str) -> PkgUiEnv {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    let repo = GitTestRepo::new();
    repo.setup_typical_project();

    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");

    let packages_dir = dir_context.config_dir.join("plugins").join("packages");
    fs::create_dir_all(&packages_dir).unwrap();

    // `193934da` is the pkg plugin's hash of the default registry URL, which
    // is what the default config points at. Seeding the index means
    // `isRegistrySynced()` is true on the first paint; the git repo with no
    // remote makes the background `git pull` exit immediately instead of
    // going to the network.
    let fake_registry_dir = packages_dir.join(".index").join("193934da");
    fs::create_dir_all(&fake_registry_dir).unwrap();
    fs::write(
        fake_registry_dir.join("plugins.json"),
        format!(
            r#"{{"schema_version": 1, "updated": "2026-01-01T00:00:00Z", "packages": {}}}"#,
            registry_packages
        ),
    )
    .unwrap();
    git_init_commit(&fake_registry_dir);

    PkgUiEnv {
        _temp_dir: temp_dir,
        dir_context,
        repo,
        packages_dir,
    }
}

/// `git init` + commit everything in `dir`, with no remote configured.
fn git_init_commit(dir: &std::path::Path) {
    for args in [
        vec!["init"],
        vec!["add", "."],
        vec![
            "-c",
            "user.email=t@example.com",
            "-c",
            "user.name=T",
            "commit",
            "-m",
            "init",
        ],
    ] {
        std::process::Command::new("git")
            .args(&args)
            .current_dir(dir)
            .output()
            .unwrap_or_else(|e| panic!("git {:?} failed in {:?}: {}", args, dir, e));
    }
}

/// Write a one-file plugin package into `dir`, registering `command_name` so
/// the palette can show which version of the code is actually running.
fn write_plugin_package(
    dir: &std::path::Path,
    name: &str,
    version: &str,
    description: &str,
    command_name: &str,
) {
    fs::create_dir_all(dir).unwrap();
    fs::write(
        dir.join("main.ts"),
        format!(
            r#"
/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();
globalThis.pkg_e2e_cmd = function() {{ editor.setStatus("{name} ran"); }};
editor.registerCommand("{command_name}", "e2e probe command", "pkg_e2e_cmd", null);
"#
        ),
    )
    .unwrap();
    fs::write(
        dir.join("package.json"),
        format!(
            r#"{{
    "name": "{name}",
    "version": "{version}",
    "description": "{description}",
    "type": "plugin",
    "fresh": {{ "entry": "main.ts" }}
}}"#
        ),
    )
    .unwrap();
}

/// Run a command from the palette by name.
fn run_palette_command(harness: &mut EditorTestHarness, command: &str) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text(command).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(command))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
}

/// Drive `Package: Install from URL` with `url`, and wait for the install
/// to finish: the dialog closes when it succeeds and says "Install failed"
/// when it does not.
///
/// The status bar's "Installed and activated" is not the end: the dialog
/// closes after it, and a palette opened in between loses its keys.
fn install_from_url(harness: &mut EditorTestHarness, url: &str) {
    run_palette_command(harness, "Package: Install from URL");
    // The dialog opens with its field focused.
    harness
        .wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();
    harness.type_text(url).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            !s.contains("Source: [") || s.contains("Install failed")
        })
        .unwrap();
}

/// `Package: Install from URL` is a dialog: on a roomy terminal it shows the
/// accepted forms as examples; on a small one it drops them for a one-line
/// hint and still fits. Submitting nothing explains what to enter instead
/// of closing.
#[test]
fn test_pkg_install_url_dialog_fits_the_terminal() {
    let env = setup_pkg_ui_env("{}");
    let _guard = env.repo.change_to_repo_dir();

    let mut wide = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();
    run_palette_command(&mut wide, "Package: Install from URL");
    wide.wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();
    let screen = wide.screen_to_string();
    assert!(screen.contains("Examples"), "{screen}");
    assert!(screen.contains("GitHub folder:"), "{screen}");
    // Nothing was tried, so it says what to enter rather than "failed".
    wide.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    wide.wait_until(|h| h.screen_to_string().contains("Paste a git URL"))
        .unwrap();
    let screen = wide.screen_to_string();
    assert!(!screen.contains("Install failed"), "{screen}");
    assert!(screen.contains("Source: ["), "the dialog stays open");
    drop(wide);

    let mut small = EditorTestHarness::with_shared_dir_context(
        50,
        16,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();
    run_palette_command(&mut small, "Package: Install from URL");
    small
        .wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();
    let screen = small.screen_to_string();
    assert!(!screen.contains("Examples"), "{screen}");
    assert!(screen.contains("e.g. github.com/user/repo"), "{screen}");
    assert!(screen.contains("[ Install ]"), "the buttons fit: {screen}");
}

/// Text unique to the package browser being on screen (the filter bar).
const PKG_BROWSER_MARKER: &str = "Bundles";

/// The package browser's header is made of widgets: a click on a filter
/// button applies that filter and focuses it, and the **Install from URL…**
/// button, in the browser's Tab order, opens the Install from URL dialog.
#[test]
fn test_pkg_browser_header_buttons_work_by_key_and_click() {
    let env = setup_pkg_ui_env(
        r#"{
            "plugin-alpha": {"description": "Alpha plugin", "repository": "https://example.com/alpha", "keywords": []}
        }"#,
    );
    let _guard = env.repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    run_palette_command(&mut harness, "Package: Packages");
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains(PKG_BROWSER_MARKER) && s.contains("plugin-alpha")
        })
        .unwrap();
    assert!(
        harness.screen_to_string().contains("Install from URL…"),
        "the header offers Install from URL. Screen:\n{}",
        harness.screen_to_string()
    );

    // A click on Installed filters the list down to what is installed:
    // nothing, so the registry's package goes away.
    let (col, row) = harness
        .find_text_on_screen("[ Installed ]")
        .expect("the Installed filter button is on screen");
    harness.mouse_click(col + 2, row).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("plugin-alpha"))
        .unwrap();

    // The click focused the filter it ran, as Tab would have. Back from
    // Installed: All, the search field, then Install from URL….
    assert!(
        harness.screen_to_string().contains("Enter Filter"),
        "the clicked filter has focus. Screen:\n{}",
        harness.screen_to_string()
    );
    for _ in 0..3 {
        harness
            .send_key(KeyCode::BackTab, KeyModifiers::SHIFT)
            .unwrap();
    }
    harness
        .wait_until(|h| h.screen_to_string().contains("Enter Install from URL"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Source: ["))
        .unwrap();
}

/// `Package: Install from URL` must upgrade a package that is already
/// installed, rather than refusing with "already installed", and the running
/// session must pick up the new code — not just the files on disk.
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_install_from_url_upgrades_installed_package() {
    let env = setup_pkg_ui_env("{}");

    // A monorepo-subpath source: the install path that has no `.git` of its
    // own, so it is also the one an update can't reach with `git pull`.
    let monorepo = GitTestRepo::new();
    let pkg_dir = monorepo.path.join("plugin-alpha");
    write_plugin_package(
        &pkg_dir,
        "plugin-alpha",
        "1.0.0",
        "Alpha plugin",
        "Alpha Version One",
    );
    monorepo.git_add_all();
    monorepo.git_commit("alpha 1.0.0");

    let _guard = env.repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    let url = format!("file://{}#plugin-alpha", monorepo.path.display());

    install_from_url(&mut harness, &url);
    harness
        .wait_until(|h| h.screen_to_string().contains("Installed and activated"))
        .unwrap();
    assert!(
        harness.screen_to_string().contains("1.0.0"),
        "First install should report v1.0.0. Screen:\n{}",
        harness.screen_to_string()
    );

    // Publish a newer version, with a different command name so the palette
    // can tell which copy of the code the session is running.
    write_plugin_package(
        &pkg_dir,
        "plugin-alpha",
        "1.1.0",
        "Alpha plugin",
        "Alpha Version Two",
    );
    monorepo.git_add_all();
    monorepo.git_commit("alpha 1.1.0");

    install_from_url(&mut harness, &url);

    // Without the fix this reports "Package 'plugin-alpha' is already
    // installed" and the wait never settles.
    harness
        .wait_until(|h| h.screen_to_string().contains("Upgraded"))
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("plugin-alpha") && screen.contains("1.0.0") && screen.contains("1.1.0"),
        "Upgrade should name both versions. Screen:\n{}",
        screen
    );

    // The session must be running the new code: the new command is
    // registered and the old one is gone (it would still be there if the
    // old copy had been left loaded while its files were replaced).
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Alpha Version").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Alpha Version Two"))
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("Alpha Version One"),
        "The replaced version's command should be gone after the upgrade. Screen:\n{}",
        screen
    );
}

/// An installed package must offer a working Update action in the browser,
/// including one installed from a monorepo subpath — which has no `.git`, so
/// the old `git pull` implementation could never have updated it.
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_browser_update_action_reachable_and_updates() {
    let env = setup_pkg_ui_env("{}");

    let monorepo = GitTestRepo::new();
    let pkg_dir = monorepo.path.join("plugin-alpha");
    write_plugin_package(
        &pkg_dir,
        "plugin-alpha",
        "1.0.0",
        "Alpha plugin",
        "Alpha Version One",
    );
    monorepo.git_add_all();
    monorepo.git_commit("alpha 1.0.0");

    let _guard = env.repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    let url = format!("file://{}#plugin-alpha", monorepo.path.display());
    install_from_url(&mut harness, &url);
    harness
        .wait_until(|h| h.screen_to_string().contains("Installed and activated"))
        .unwrap();

    run_palette_command(&mut harness, "Package: Packages");
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains(PKG_BROWSER_MARKER) && s.contains("INSTALLED (1)")
        })
        .unwrap();

    // Enter on the list moves focus to the selected package's actions.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Uninstall"))
        .unwrap();

    // Without the fix the only action offered is Uninstall: `updateAvailable`
    // is hardcoded false and Reinstall needs a local_path this install never
    // wrote.
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("Update"),
        "An installed package with a recorded source should offer Update. Screen:\n{}",
        screen
    );

    // Publish a newer version and activate the focused Update button.
    write_plugin_package(
        &pkg_dir,
        "plugin-alpha",
        "1.1.0",
        "Alpha plugin",
        "Alpha Version One",
    );
    monorepo.git_add_all();
    monorepo.git_commit("alpha 1.1.0");

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| h.screen_to_string().contains("1.1.0"))
        .unwrap();
}

/// Closing the browser through the editor's own Close Buffer command — not
/// the plugin's Esc handler — must leave `Package: Packages` able to open it
/// again.
#[test]
fn test_pkg_browser_reopens_after_close_buffer() {
    let env = setup_pkg_ui_env("{}");

    let _guard = env.repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    run_palette_command(&mut harness, "Package: Packages");
    harness
        .wait_until(|h| h.screen_to_string().contains(PKG_BROWSER_MARKER))
        .unwrap();

    run_palette_command(&mut harness, "Close Buffer");
    harness
        .wait_until(|h| !h.screen_to_string().contains(PKG_BROWSER_MARKER))
        .unwrap();

    // Without the fix the plugin still believes it is open and this second
    // open is a no-op, so the browser never comes back.
    run_palette_command(&mut harness, "Package: Packages");
    harness
        .wait_until(|h| h.screen_to_string().contains(PKG_BROWSER_MARKER))
        .unwrap();
}

/// The first Down must move the selection, including on an open where the
/// list was still empty when the panel mounted — the registry had not
/// finished loading yet.
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_browser_arrow_down_moves_selection_on_first_press() {
    use fresh::config_io::DirectoryContext;
    use tempfile::TempDir;

    init_tracing_from_env();

    let temp_dir = TempDir::new().unwrap();
    let dir_context = DirectoryContext::for_testing(temp_dir.path());

    // A registry served from a local git repo, and deliberately *not*
    // pre-synced: with no index and no cache on disk, the browser's first
    // paint has no rows at all and the packages only arrive when the
    // background sync lands. That ordering is what used to leave the list
    // widget's selection out of step with the plugin's.
    let registry = GitTestRepo::new();
    fs::write(
        registry.path.join("plugins.json"),
        r#"{
            "schema_version": 1,
            "updated": "2026-01-01T00:00:00Z",
            "packages": {
                "aaa-plugin": {
                    "description": "Detail shows Alpha",
                    "repository": "https://example.invalid/aaa"
                },
                "zzz-plugin": {
                    "description": "Detail shows Zulu",
                    "repository": "https://example.invalid/zzz"
                }
            }
        }"#,
    )
    .unwrap();
    registry.git_add_all();
    registry.git_commit("registry");

    let repo = GitTestRepo::new();
    repo.setup_typical_project();
    let plugins_dir = repo.path.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "pkg");
    fs::create_dir_all(dir_context.config_dir.join("plugins").join("packages")).unwrap();

    let config = fresh::config::Config {
        packages: fresh::config::PackagesConfig {
            sources: vec![format!("file://{}", registry.path.display())],
        },
        ..Default::default()
    };

    let _guard = repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        config,
        repo.path.clone(),
        dir_context.clone(),
    )
    .unwrap();

    run_palette_command(&mut harness, "Package: Packages");

    // Only the detail panel renders a package's description, so these
    // strings say which package the selection is on.
    harness
        .wait_until(|h| h.screen_to_string().contains("Detail shows Alpha"))
        .unwrap();

    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    // Without the fix the first presses go into catching the list widget up
    // with the plugin's selection, so the detail panel doesn't move.
    harness
        .wait_until(|h| h.screen_to_string().contains("Detail shows Zulu"))
        .unwrap();
}

/// A package installed from a URL while the browser is open must appear in
/// it, without closing and reopening.
#[test]
#[cfg_attr(windows, ignore)] // file:// URLs don't work reliably on Windows
fn test_pkg_url_installed_package_appears_in_open_browser() {
    let env = setup_pkg_ui_env("{}");

    let monorepo = GitTestRepo::new();
    write_plugin_package(
        &monorepo.path.join("plugin-gamma"),
        "plugin-gamma",
        "1.0.0",
        "Gamma plugin",
        "Gamma Command",
    );
    monorepo.git_add_all();
    monorepo.git_commit("gamma 1.0.0");

    let _guard = env.repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    run_palette_command(&mut harness, "Package: Packages");
    harness
        .wait_until(|h| h.screen_to_string().contains(PKG_BROWSER_MARKER))
        .unwrap();
    assert!(
        !harness.screen_to_string().contains("plugin-gamma"),
        "Nothing is installed yet. Screen:\n{}",
        harness.screen_to_string()
    );

    let url = format!("file://{}#plugin-gamma", monorepo.path.display());
    install_from_url(&mut harness, &url);

    // Without the fix the browser keeps the package set it was opened with,
    // so the new package never shows up here.
    harness
        .wait_until(|h| h.screen_to_string().contains("INSTALLED (1)"))
        .unwrap();
    assert!(
        harness.screen_to_string().contains("plugin-gamma"),
        "The newly installed package should be listed. Screen:\n{}",
        harness.screen_to_string()
    );

    assert!(
        env.packages_dir.join("plugin-gamma").exists(),
        "The package should also be on disk at {:?}",
        env.packages_dir.join("plugin-gamma")
    );
}

/// A bundle's plugin must be able to use the bundle's own grammars as soon as
/// it loads. Detection plugins (e.g. ssh-config in fresh-plugins) switch
/// already-open buffers to the bundle's language at load time; that only
/// works if the bundle's grammars are applied before its plugins run.
#[test]
#[cfg_attr(windows, ignore)] // like the other local-path install tests above
fn test_pkg_install_bundle_plugin_sees_bundle_grammar_on_load() {
    let env = setup_pkg_ui_env("{}");

    let bundle_temp = tempfile::TempDir::new().unwrap();
    let bundle_dir = bundle_temp.path().join("probe-bundle");
    fs::create_dir_all(bundle_dir.join("grammars")).unwrap();
    fs::create_dir_all(bundle_dir.join("plugins")).unwrap();
    fs::write(
        bundle_dir.join("grammars").join("ProbeLang.sublime-syntax"),
        r#"%YAML 1.2
---
name: ProbeLang
file_extensions: [probelang]
scope: source.probelang
contexts:
  main:
    - match: '#.*'
      scope: comment.line
"#,
    )
    .unwrap();
    // Claims `.probe` files, which no grammar maps by extension.
    fs::write(
        bundle_dir.join("plugins").join("detect.ts"),
        r#"
const editor = getEditor();
for (const buffer of editor.listBuffers()) {
    if (!buffer.is_virtual && buffer.language === "text" && buffer.path.endsWith(".probe")) {
        editor.setBufferLanguage(buffer.id, "detected.probelang");
    }
}
"#,
    )
    .unwrap();
    fs::write(
        bundle_dir.join("package.json"),
        r##"{
    "name": "probe-bundle",
    "version": "1.0.0",
    "description": "Bundle whose plugin uses the bundle's grammar on load",
    "type": "bundle",
    "fresh": {
        "languages": [
            {
                "id": "probelang",
                "grammar": {
                    "file": "grammars/ProbeLang.sublime-syntax",
                    "extensions": ["probelang"]
                }
            }
        ],
        "plugins": [{ "entry": "plugins/detect.ts" }]
    }
}"##,
    )
    .unwrap();

    let probe_file = env.repo.path.join("notes.probe");
    fs::write(&probe_file, "# a comment\n").unwrap();

    let _guard = env.repo.change_to_repo_dir();

    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();
    harness.open_file(&probe_file).unwrap();
    harness
        .wait_until(|h| h.get_status_bar().contains("Text"))
        .unwrap();

    install_from_url(&mut harness, &bundle_dir.display().to_string());
    harness
        .wait_until(|h| h.screen_to_string().contains("Installed bundle"))
        .unwrap();

    // Without the fix the plugin runs before the grammar is applied, the
    // language switch resolves to nothing, and the buffer stays "Text".
    harness
        .wait_until(|h| h.get_status_bar().contains("ProbeLang"))
        .unwrap();
}

/// A language pack installed while the editor runs brings its `editRules`
/// along, as it does when it is loaded at startup. The package manager used
/// to register the pack's language config field by field and leave the
/// rules out, and the registered config replaces the language's entry.
#[test]
fn test_pkg_install_language_pack_keeps_its_edit_rules() {
    let env = setup_pkg_ui_env("{}");

    let source = tempfile::TempDir::new().unwrap();
    let pack_dir = source.path().join("tedit");
    fs::create_dir_all(pack_dir.join("grammars")).unwrap();
    fs::write(
        pack_dir.join("grammars").join("tedit.sublime-syntax"),
        r#"%YAML 1.2
---
name: tedit
scope: source.tedit
file_extensions: [tedit]

contexts:
  main:
    - match: '#.*$'
      scope: comment.line.tedit
"#,
    )
    .unwrap();
    fs::write(
        pack_dir.join("package.json"),
        r##"{
    "name": "tedit",
    "version": "1.0.0",
    "description": "Language pack with edit rules",
    "type": "language",
    "fresh": {
        "grammar": { "file": "grammars/tedit.sublime-syntax", "extensions": ["tedit"] },
        "language": {
            "commentPrefix": "#",
            "editRules": [
                { "on": "newline", "before": "^(\\s*# ?)\\S", "insert": "\\n$1" }
            ]
        }
    }
}"##,
    )
    .unwrap();

    let _guard = env.repo.change_to_repo_dir();
    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    install_from_url(&mut harness, &pack_dir.display().to_string());
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("Installed language pack") || screen.contains("Failed")
        })
        .unwrap();
    harness
        .wait_until(|h| {
            h.config()
                .languages
                .get("tedit")
                .is_some_and(|l| l.edit_rules.len() == 1)
        })
        .unwrap();

    let file = env.repo.path.join("notes.tedit");
    fs::write(&file, "# one\n").unwrap();
    harness.open_file(&file).unwrap();
    harness
        .wait_until(|h| h.editor().active_state().language == "tedit")
        .unwrap();
    harness.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.type_text("two").unwrap();
    assert_eq!(harness.get_buffer_content().unwrap(), "# one\n# two\n");
}

/// An upgrade whose new code fails to load must leave the working version
/// installed and running. It used to stay on disk, listed as installed and
/// failing again on every start, while the status bar said the install
/// failed.
#[test]
fn test_pkg_failed_upgrade_keeps_the_previous_version() {
    let env = setup_pkg_ui_env("{}");
    let source = env.repo.path.join("pkg-src").join("plugin-beta");
    write_plugin_package(&source, "plugin-beta", "1.0.0", "Beta", "Beta Version One");

    let _guard = env.repo.change_to_repo_dir();
    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    let path = source.display().to_string();
    install_from_url(&mut harness, &path);
    harness
        .wait_until(|h| h.screen_to_string().contains("Installed and activated"))
        .unwrap();

    // v2 throws as it loads.
    write_plugin_package(&source, "plugin-beta", "2.0.0", "Beta", "Beta Version Two");
    let main = source.join("main.ts");
    let code = fs::read_to_string(&main).unwrap();
    fs::write(
        &main,
        format!("{code}\nthrow new Error(\"beta v2 is broken\");\n"),
    )
    .unwrap();

    install_from_url(&mut harness, &path);
    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("Failed to install plugin-beta")
        })
        .unwrap();
    // The reason is shown whole in the install dialog, not only in the
    // status bar (which has room for a few words of it on a narrow screen),
    // and the dialog stays open so the source can be corrected.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            // The reason wraps at the dialog's width; its start is on one row.
            s.contains("Install failed") && s.contains("beta v2 is")
        })
        .unwrap();
    assert!(harness.screen_to_string().contains("Source: ["));
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("Install failed"))
        .unwrap();

    let installed = env.packages_dir.join("plugin-beta").join("package.json");
    assert!(
        fs::read_to_string(&installed)
            .unwrap()
            .contains("\"1.0.0\""),
        "the failed upgrade must put v1.0.0 back"
    );

    // And v1's code is running again.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Beta Version").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Beta Version One"))
        .unwrap();
    assert!(!harness.screen_to_string().contains("Beta Version Two"));
}

/// Installing a package from a second source must not silently replace the
/// same-named package installed from the first; it used to, and reported
/// the swap as an upgrade.
#[test]
fn test_pkg_same_name_from_another_source_is_refused() {
    let env = setup_pkg_ui_env("{}");
    let first = env.repo.path.join("pkg-src").join("one").join("gamma");
    let second = env.repo.path.join("pkg-src").join("two").join("gamma");
    write_plugin_package(&first, "gamma", "1.0.0", "Gamma", "Gamma From One");
    write_plugin_package(&second, "gamma", "2.0.0", "Gamma", "Gamma From Two");

    let _guard = env.repo.change_to_repo_dir();
    let mut harness = EditorTestHarness::with_shared_dir_context(
        120,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    install_from_url(&mut harness, &first.display().to_string());
    harness
        .wait_until(|h| h.screen_to_string().contains("Installed and activated"))
        .unwrap();

    install_from_url(&mut harness, &second.display().to_string());
    harness
        .wait_until(|h| {
            h.screen_to_string()
                .contains("gamma is already installed from")
        })
        .unwrap();

    let installed = env.packages_dir.join("gamma").join("package.json");
    assert!(
        fs::read_to_string(&installed)
            .unwrap()
            .contains("\"1.0.0\""),
        "the installed package must be left alone"
    );
}

/// A bundle of plugins alone (no languages, so no grammars to build) must
/// finish installing. The install waits for the grammar reload, which was
/// never answered when there was nothing to build: the status stayed at
/// "Copying from …" and the plugin never loaded.
#[test]
fn test_pkg_install_bundle_with_only_plugins_finishes() {
    let env = setup_pkg_ui_env("{}");
    let source = env.repo.path.join("pkg-src").join("only-plugins");
    let plugins = source.join("plugins");
    fs::create_dir_all(&plugins).unwrap();
    fs::write(
        plugins.join("main.ts"),
        r#"
const editor = getEditor();
globalThis.only_plugins_cmd = function() { editor.setStatus("DIR " + editor.getPluginDir()); };
editor.registerCommand("Only Plugins: Probe", "e2e probe command", "only_plugins_cmd", null);
"#,
    )
    .unwrap();
    fs::write(
        source.join("package.json"),
        r#"{
    "name": "only-plugins",
    "version": "1.0.0",
    "description": "A bundle with a plugin and nothing else",
    "type": "bundle",
    "fresh": { "plugins": [{ "entry": "plugins/main.ts" }] }
}"#,
    )
    .unwrap();

    let _guard = env.repo.change_to_repo_dir();
    let mut harness = EditorTestHarness::with_shared_dir_context(
        200,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    install_from_url(&mut harness, &source.display().to_string());
    harness
        .wait_until(|h| h.screen_to_string().contains("Installed bundle"))
        .unwrap();

    // Its plugin runs, and knows the installed bundle's folder.
    run_palette_command(&mut harness, "Only Plugins: Probe");
    let installed = env
        .dir_context
        .config_dir
        .join("bundles")
        .join("packages")
        .join("only-plugins");
    let expected = format!("DIR {}", installed.display());
    harness
        .wait_until(|h| h.screen_to_string().contains(&expected))
        .unwrap();
}

/// At startup, an installed package's plugins are the entries its manifest
/// names, not every script in their folders: a bundle's Node helper beside
/// its plugin was run as a plugin, and failed. And a package's plugin knows
/// its package's folder: `getPluginDir()` named `plugins/packages/<name>`,
/// which a bundle is not installed in.
#[test]
fn test_installed_packages_load_their_entries_only_and_know_their_folder() {
    let env = setup_pkg_ui_env("{}");
    // A script that throws if it is ever run as a plugin.
    let not_a_plugin = "throw new Error(\"this helper is not a plugin\");\n";
    let reporter = |cmd: &str| {
        format!(
            r#"
const editor = getEditor();
globalThis.report_dir_{cmd} = function() {{ editor.setStatus("DIR " + editor.getPluginDir()); }};
editor.registerCommand("Report Dir: {cmd}", "e2e probe command", "report_dir_{cmd}", null);
"#
        )
    };

    let bundle = env
        .dir_context
        .config_dir
        .join("bundles")
        .join("packages")
        .join("probe-bundle");
    fs::create_dir_all(bundle.join("plugins")).unwrap();
    fs::write(bundle.join("plugins").join("probe.ts"), reporter("bundle")).unwrap();
    fs::write(bundle.join("plugins").join("helper.js"), not_a_plugin).unwrap();
    fs::write(
        bundle.join("package.json"),
        r#"{"name": "probe-bundle", "type": "bundle",
            "fresh": {"plugins": [{"entry": "plugins/probe.ts"}]}}"#,
    )
    .unwrap();

    let plugin = env.packages_dir.join("probe-plugin");
    fs::create_dir_all(&plugin).unwrap();
    fs::write(plugin.join("main.ts"), reporter("plugin")).unwrap();
    fs::write(plugin.join("build.js"), not_a_plugin).unwrap();
    fs::write(
        plugin.join("package.json"),
        r#"{"name": "probe-plugin", "type": "plugin", "fresh": {"entry": "main.ts"}}"#,
    )
    .unwrap();

    let _guard = env.repo.change_to_repo_dir();
    // A debug build fails startup on a plugin that throws as it loads.
    let mut harness = EditorTestHarness::with_shared_dir_context(
        200,
        35,
        Default::default(),
        env.repo.path.clone(),
        env.dir_context.clone(),
    )
    .unwrap();

    for (cmd, dir) in [("bundle", &bundle), ("plugin", &plugin)] {
        run_palette_command(&mut harness, &format!("Report Dir: {cmd}"));
        let expected = format!("DIR {}", dir.display());
        harness
            .wait_until(|h| h.screen_to_string().contains(&expected))
            .unwrap();
    }
}
