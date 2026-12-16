//! E2E tests for turning pictures off in composed documents: the
//! `pictures` setting of compose mode's plugin, and "Markdown: Toggle
//! Pictures" for one document.
//!
//! The document has an image on a line of its own (`red.png`, read by the
//! editor itself) and a `dot` block whose tools are two stubs: the first
//! draws a red picture, the second prints `TEXT DRAWN`. The test screen has
//! no kitty graphics, so a picture comes out as half blocks, `▀` red over
//! red, which is what `picture_rows` counts; and the block's text drawing
//! shows its picture tool was passed over (CONTRIBUTING.md Testing §2, §3).
#![cfg(unix)]

use super::typst_compose::{picture_rows, RED_PNG};
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crate::common::tracing::init_tracing_from_env;
use fresh::config::{Config, PluginConfig};

const DOC: &str = "# Doc\n\n![red](red.png)\n\n```dot\na -> b\n```\n\nTail.\n";

/// An executable script `name` in `dir`, running `body`.
fn script(dir: &std::path::Path, name: &str, body: &str) -> String {
    use std::os::unix::fs::PermissionsExt;
    let path = dir.join(name);
    std::fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path.to_string_lossy().into_owned()
}

/// `DOC` (and `red.png`) composed in a trusted folder, with the `dot`
/// block's two stub tools and `settings` over them.
fn composed(settings: serde_json::Value) -> (EditorTestHarness, tempfile::TempDir) {
    init_tracing_from_env();
    let temp_dir = tempfile::TempDir::new().unwrap();
    let root = temp_dir.path().join("project");
    std::fs::create_dir(&root).unwrap();
    let plugins_dir = root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let tools = temp_dir.path().join("tools");
    std::fs::create_dir(&tools).unwrap();
    let picture = script(
        &tools,
        "picture-stub",
        &format!("printf '{RED_PNG}' > \"$2\""),
    );
    let text = script(&tools, "text-stub", "echo 'TEXT DRAWN'");
    script(&root, "make-png", &format!("printf '{RED_PNG}' > red.png"));
    let made = std::process::Command::new("sh")
        .arg("make-png")
        .current_dir(&root)
        .status()
        .unwrap();
    assert!(made.success());

    let mut all = serde_json::json!({
        "renderer_tools": {
            "dot-picture": { "command": picture, "args": ["{file}", "{out}"], "output": "png" },
            "dot-text": { "command": text, "args": ["{file}"] },
        },
        "renderer_languages": { "dot": { "tools": ["dot-picture", "dot-text"] } },
    });
    for (k, v) in settings.as_object().unwrap() {
        all[k] = v.clone();
    }
    let mut config = Config::default();
    config.plugins.insert(
        "markdown_compose".to_string(),
        PluginConfig {
            enabled: true,
            path: None,
            settings: all,
        },
    );
    let mut h = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new()
            .with_working_dir(root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry()
            .with_config(config),
    )
    .unwrap();
    h.editor_mut()
        .dispatch_action_for_tests(fresh::input::keybindings::Action::WorkspaceTrustTrust);
    let path = root.join("doc.md");
    std::fs::write(&path, DOC).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.md").unwrap();
    run(&mut h, "Markdown: Toggle Compose");
    (h, temp_dir)
}

fn run(h: &mut EditorTestHarness, command: &str) {
    h.run_palette_command(command).unwrap();
    h.wait_for_prompt_closed().unwrap();
}

fn screen_has(h: &EditorTestHarness, text: &str) -> bool {
    h.screen_to_string().contains(text)
}

/// Both the image and the block drawn as pictures: neither named, and the
/// block neither drawn as text nor left as code.
fn pictures_drawn(h: &EditorTestHarness) -> bool {
    picture_rows(h) > 0
        && !screen_has(h, "Image: red")
        && !screen_has(h, "TEXT DRAWN")
        && !screen_has(h, "a -> b")
}

/// No picture: the image's line names it, the block is drawn as text.
fn no_pictures(h: &EditorTestHarness) -> bool {
    picture_rows(h) == 0 && screen_has(h, "Image: red") && screen_has(h, "TEXT DRAWN")
}

/// "Markdown: Toggle Pictures" turns a document's pictures off, the image
/// named and the block drawn by its text tool, and on again.
#[test]
fn pictures_can_be_turned_off_and_on_in_a_document() {
    let (mut h, _tmp) = composed(serde_json::json!({}));
    h.wait_until(pictures_drawn).unwrap();

    run(&mut h, "Markdown: Toggle Pictures");
    h.wait_until(|h| no_pictures(h) && h.get_status_bar().contains("Pictures off"))
        .unwrap();

    run(&mut h, "Markdown: Toggle Pictures");
    h.wait_until(|h| pictures_drawn(h) && h.get_status_bar().contains("Pictures on"))
        .unwrap();
}

/// The `pictures` setting: "never" draws none, and "pixels" none where the
/// terminal draws half blocks, as the test screen does. The toggle then
/// says the setting keeps them off.
#[test]
fn the_setting_keeps_pictures_off() {
    for setting in ["never", "pixels"] {
        let (mut h, _tmp) = composed(serde_json::json!({ "pictures": setting }));
        h.wait_until(no_pictures).unwrap();
        run(&mut h, "Markdown: Toggle Pictures");
        // "Pictures are off in Settings…", cut short on the status bar.
        h.wait_until(|h| h.get_status_bar().contains("Pictures are of"))
            .unwrap();
        assert!(no_pictures(&h), "{setting}: {}", h.screen_to_string());
    }
}

/// The setting changed while a document is composed (as saving Settings
/// does): its pictures go at once under "never", and come back under
/// "always".
#[test]
fn changing_the_setting_redraws_open_documents() {
    let (mut h, _tmp) = composed(serde_json::json!({}));
    h.wait_until(pictures_drawn).unwrap();

    for (setting, drawn) in [("never", false), ("always", true)] {
        let mut config = h.editor().config_for_tests().clone();
        config.plugins.get_mut("markdown_compose").unwrap().settings["pictures"] =
            serde_json::json!(setting);
        h.editor_mut().set_config(config);
        h.editor_mut().fire_config_changed_hook();
        if drawn {
            h.wait_until(pictures_drawn).unwrap();
        } else {
            h.wait_until(no_pictures).unwrap();
        }
    }
}
