//! E2E tests for the "Load Plugin from Buffer" feature.
//!
//! Tests that a user can open a TypeScript file containing plugin code,
//! trigger the LoadPluginFromBuffer action, and have the plugin execute
//! with its commands registered. Also tests hot-reload (load twice)
//! cleans up old state properly.

use crate::common::harness::EditorTestHarness;
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};

/// Loading a plugin from the current buffer runs it and registers its command.
///
/// The commands' names here are put together in the source, so a name on
/// screen twice is the palette's query and a row of its list, not the open
/// source.
#[test]
fn test_load_plugin_from_buffer_registers_command() {
    init_tracing_from_env();

    let mut harness = EditorTestHarness::with_temp_project(200, 30).unwrap();
    let plugin_source = r#"
const editor = getEditor();
editor.registerCommand(
    "Buffer Plugin " + "Hello",
    "Say hello from a buffer plugin",
    "buffer_plugin_hello",
    null
);
editor.setStatus("buffer-plugin loaded ok");
"#;
    harness
        .load_plugin_from_buffer("my_plugin.ts", plugin_source, "buffer-plugin loaded ok")
        .unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Buffer Plugin Hello").unwrap();
    harness
        .wait_for_palette_command("Buffer Plugin Hello")
        .unwrap();
}

/// Test that loading a plugin from buffer twice (hot-reload) cleans up the
/// old plugin's registered command and replaces it with the new one.
#[test]
fn test_load_plugin_from_buffer_hot_reload_cleanup() {
    init_tracing_from_env();

    let mut harness = EditorTestHarness::with_temp_project(200, 30).unwrap();
    let source = |first: &str, second: &str, version: &str| {
        format!(
            r#"
const editor = getEditor();
editor.registerCommand("{first} " + "{second}", "Of plugin {version}", "hot_reload_{version}", null);
editor.setStatus("plugin {version} running");
"#
        )
    };
    let plugin_file = harness
        .load_plugin_from_buffer(
            "reload_test.ts",
            &source("Alpha Zebra", "Xylophone", "v1"),
            "plugin v1 running",
        )
        .unwrap();

    // The first version's command is in the palette.
    let open_palette = |harness: &mut EditorTestHarness, query: &str| {
        harness
            .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
            .unwrap();
        harness.wait_for_prompt().unwrap();
        harness.type_text(query).unwrap();
    };
    let close_palette = |harness: &mut EditorTestHarness| {
        harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
        harness.wait_for_prompt_closed().unwrap();
    };
    open_palette(&mut harness, "Alpha Zebra Xylophone");
    harness
        .wait_for_palette_command("Alpha Zebra Xylophone")
        .unwrap();
    close_palette(&mut harness);

    // The second version, with another command, read into the buffer.
    std::fs::write(&plugin_file, source("Beta Mango", "Pineapple", "v2")).unwrap();
    harness.run_palette_command("Revert File").unwrap();
    harness.wait_for_screen_contains("Beta Mango").unwrap();

    // Loaded over the first (same filename, same plugin name).
    harness
        .run_palette_command("Load Plugin from Buffer")
        .unwrap();
    harness.wait_for_status_bar("plugin v2 running").unwrap();
    harness.assert_no_plugin_errors();

    open_palette(&mut harness, "Beta Mango Pineapple");
    harness
        .wait_for_palette_command("Beta Mango Pineapple")
        .unwrap();
    close_palette(&mut harness);

    // The old command is gone: its name is on screen once, as the query. The
    // new one was listed above, so the palette has the plugin as it is now.
    open_palette(&mut harness, "Alpha Zebra Xylophone");
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert_eq!(
        screen.matches("Alpha Zebra Xylophone").count(),
        1,
        "Old command should be cleaned up after hot-reload. Screen:\n{screen}"
    );
}

/// A saved plugin file is loaded from disk, so its relative imports are
/// bundled (loading the buffer text alone left them undefined).
#[test]
fn test_load_plugin_from_buffer_bundles_imports() {
    init_tracing_from_env();

    let mut harness = EditorTestHarness::with_temp_project(200, 30).unwrap();
    let project_dir = harness.project_dir().unwrap();
    write_plugin_project_tsconfig(&project_dir);
    std::fs::create_dir_all(project_dir.join("lib")).unwrap();
    std::fs::write(
        project_dir.join("lib").join("names.ts"),
        "export const COMMAND_NAME = \"Imported Kiwi Command\";\n",
    )
    .unwrap();
    let plugin_file = project_dir.join("importer.ts");
    std::fs::write(
        &plugin_file,
        r#"import { COMMAND_NAME } from "./lib/names.ts";
const editor = getEditor();
editor.registerCommand(COMMAND_NAME, "Registered with an imported name", "importer_run", null);
"#,
    )
    .unwrap();
    harness.open_file(&plugin_file).unwrap();
    harness.render().unwrap();

    harness
        .run_palette_command("Load Plugin from Buffer")
        .unwrap();
    harness
        .wait_for_screen_contains("Plugin 'importer' loaded from importer.ts")
        .unwrap();

    // Loading again reloads the running copy instead of failing with
    // "already registered".
    harness
        .run_palette_command("Load Plugin from Buffer")
        .unwrap();
    harness
        .wait_for_screen_contains("Plugin 'importer' reloaded from importer.ts")
        .unwrap();
    harness.assert_no_plugin_errors();

    // The imported name is what got registered.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Imported Kiwi Command").unwrap();
    harness
        .wait_for_palette_command("Imported Kiwi Command")
        .unwrap();
}

/// A saved plugin with imports that fails to parse reports the failure,
/// instead of a "loaded" status with nothing registered.
#[test]
fn test_load_plugin_from_buffer_reports_bundling_errors() {
    init_tracing_from_env();

    let mut harness = EditorTestHarness::with_temp_project(200, 30).unwrap();
    let project_dir = harness.project_dir().unwrap();
    write_plugin_project_tsconfig(&project_dir);
    std::fs::create_dir_all(project_dir.join("lib")).unwrap();
    std::fs::write(
        project_dir.join("lib").join("names.ts"),
        "export const X = 1;\n",
    )
    .unwrap();
    let plugin_file = project_dir.join("broken.ts");
    std::fs::write(
        &plugin_file,
        "import { X } from \"./lib/names.ts\";\nconst = X;\n",
    )
    .unwrap();
    harness.open_file(&plugin_file).unwrap();
    harness.render().unwrap();

    harness
        .run_palette_command("Load Plugin from Buffer")
        .unwrap();
    harness
        .wait_for_screen_contains("Failed to load plugin")
        .unwrap();
}

/// A plugin project as `fresh --cmd init plugin` makes it: with its own
/// tsconfig.json, so loading doesn't start the scratch TypeScript workspace.
/// Without one, a machine lacking typescript-language-server shows "not
/// found" in the status bar, over the load result these tests wait for.
fn write_plugin_project_tsconfig(project_dir: &std::path::Path) {
    std::fs::write(project_dir.join("tsconfig.json"), "{}\n").unwrap();
}
