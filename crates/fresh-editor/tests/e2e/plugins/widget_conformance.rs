//! The widget conformance suite, run in the terminal editor.
//!
//! Each fixture in `tests/widget_conformance/*.json` is a widget spec, a
//! series of steps (a `widgetMutate` mutation or a `widgetCommand` action,
//! as any plugin sends them), and the `widget_event`s the plugin must hear
//! as a result, `[widget_key, event_type, payload]`. The web client runs
//! the same fixtures against its own widget runtime
//! (`web-client/app/test/widget_conformance.test.mjs`), so the two answer a
//! plugin alike while each draws and takes input its own way
//! (docs/internal/shared-plugin-code-design.md §11).
//!
//! The terminal is the reference: with `FRESH_CONFORMANCE_RECORD=1` this
//! test writes what the terminal sends into each fixture's `events`, to
//! review and commit; without it, every fixture must match.

use crate::common::harness::{copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use std::fs;
use std::path::PathBuf;

fn fixtures_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/widget_conformance")
}

/// The fixtures, by file, in name order.
fn fixtures() -> Vec<(PathBuf, serde_json::Value)> {
    let mut out: Vec<_> = fs::read_dir(fixtures_dir())
        .expect("read tests/widget_conformance")
        .filter_map(|e| e.ok().map(|e| e.path()))
        .filter(|p| p.extension().is_some_and(|x| x == "json"))
        .map(|p| {
            let text = fs::read_to_string(&p).unwrap();
            let v: serde_json::Value =
                serde_json::from_str(&text).unwrap_or_else(|e| panic!("{}: {e}", p.display()));
            (p, v)
        })
        .collect();
    out.sort_by(|a, b| a.0.cmp(&b.0));
    out
}

#[test]
fn widget_conformance_fixtures_in_the_terminal() {
    let fixtures = fixtures();
    assert!(
        !fixtures.is_empty(),
        "no fixtures in tests/widget_conformance"
    );

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    let plugins_dir = project_root.join("plugins");
    fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    fs::write(
        plugins_dir.join("test_widget_conformance.ts"),
        include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/plugins/test_widget_conformance.ts"
        )),
    )
    .unwrap();
    let all: Vec<&serde_json::Value> = fixtures.iter().map(|(_, v)| v).collect();
    fs::write(
        project_root.join("conformance_fixtures.json"),
        serde_json::to_string(&all).unwrap(),
    )
    .unwrap();

    let mut h = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    h.render().unwrap();
    h.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    h.wait_for_prompt().unwrap();
    h.type_text("TestConf: Run").unwrap();
    h.render().unwrap();
    h.send_key(KeyCode::Enter, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| h.screen_to_string().contains("CONFORMANCE DONE"))
        .unwrap();

    let results: serde_json::Value = serde_json::from_str(
        &fs::read_to_string(project_root.join("conformance_results.json"))
            .expect("the plugin wrote its results"),
    )
    .unwrap();

    let record = std::env::var_os("FRESH_CONFORMANCE_RECORD").is_some_and(|v| v == "1");
    let mut mismatches = Vec::new();
    for (path, fixture) in &fixtures {
        let name = fixture["name"].as_str().expect("a fixture has a name");
        let got = &results[name];
        if record {
            let mut f = fixture.clone();
            f["events"] = got.clone();
            fs::write(path, serde_json::to_string_pretty(&f).unwrap() + "\n").unwrap();
            continue;
        }
        if &fixture["events"] != got {
            mismatches.push(format!(
                "{name}:\n  expected {}\n  terminal {}",
                fixture["events"], got
            ));
        }
    }
    assert!(
        mismatches.is_empty(),
        "the terminal answers fixtures differently (FRESH_CONFORMANCE_RECORD=1 \
         records what it sends):\n{}",
        mismatches.join("\n")
    );
}
