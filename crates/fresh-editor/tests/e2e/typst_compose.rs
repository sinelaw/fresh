//! E2E tests for compose mode on a Typst document (`.typ`): its markup laid
//! out as Markdown's is, the cursor revealing what it is on (and only that),
//! and its figures drawn by the `typst` renderer tool — here a stub script
//! standing in for `typst`, which draws a red picture whatever it is given
//! and keeps what it was given, so a test can read the text a figure is
//! drawn from: the document's prelude and the counters that number it.
//!
//! The test screen has no kitty graphics, so a picture comes out as half
//! blocks, `▀` red over red, which is what the picture checks look for
//! (CONTRIBUTING.md Testing §2, §3).
#![cfg(unix)]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, PluginConfig};

/// A Typst document in compose mode's plugin, with its settings; the
/// project's root, where the document is written, is returned too.
fn harness(
    settings: serde_json::Value,
) -> (EditorTestHarness, tempfile::TempDir, std::path::PathBuf) {
    init_tracing_from_env();
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project");
    std::fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    copy_plugin(&plugins_dir, "markdown_compose");
    copy_plugin_lib(&plugins_dir);
    let mut config = Config::default();
    config.plugins.insert(
        "markdown_compose".to_string(),
        PluginConfig {
            enabled: true,
            path: None,
            settings,
        },
    );
    let h = EditorTestHarness::create(
        100,
        30,
        HarnessOptions::new()
            .with_working_dir(project_root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry()
            .with_config(config),
    )
    .unwrap();
    (h, temp_dir, project_root)
}

/// Open `text` as `doc.typ` and turn compose mode on.
fn compose(h: &mut EditorTestHarness, root: &std::path::Path, text: &str) {
    let path = root.join("doc.typ");
    std::fs::write(&path, text).unwrap();
    h.open_file(&path).unwrap();
    h.wait_for_screen_contains("doc.typ").unwrap();
    h.run_palette_command("Markdown: Rendered View").unwrap();
    h.wait_for_prompt_closed().unwrap();
}

fn screen_has(h: &EditorTestHarness, text: &str) -> bool {
    h.screen_to_string().contains(text)
}

/// The text area's rows (the status bar left out): what the document shows.
fn text_rows(h: &EditorTestHarness) -> String {
    let screen = h.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();
    lines[..lines.len().saturating_sub(2)].join("\n")
}

/// Typst's markup, laid out: a heading without its `=`s, strong and
/// emphasised text without their markers, a list item with a bullet.
#[test]
fn typst_markup_is_laid_out() {
    let (mut h, _tmp, root) = harness(serde_json::json!({}));
    compose(
        &mut h,
        &root,
        "= Title\n\nSome *strong* and _emphasised_ text.\n\n- an item\n\nTail.\n",
    );
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| {
        let rows = text_rows(h);
        rows.contains("Title")
            && !rows.contains("= Title")
            && rows.contains("Some strong and emphasised text.")
            && rows.contains("• an item")
    })
    .unwrap();
}

/// The cursor shows the markup of the line it is on, and of no other: at
/// the start of the line under a heading the heading keeps its `=` hidden,
/// and on the empty line after the document's last line, so does that line.
#[test]
fn the_cursor_reveals_only_the_line_it_is_on() {
    let (mut h, _tmp, root) = harness(serde_json::json!({}));
    compose(&mut h, &root, "= Title\nbody line\n= Last\n");

    // On the heading: its `=` shows, to edit.
    h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| text_rows(h).contains("= Title")).unwrap();

    // At the start of the next line: hidden again.
    h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    h.wait_until(|h| {
        h.screen_to_string().contains("Ln 2, Col 1") && !text_rows(h).contains("= Title")
    })
    .unwrap();

    // On the empty line after the last: the last heading stays laid out.
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| {
        let rows = text_rows(h);
        h.screen_to_string().contains("Ln 4, Col 1")
            && rows.contains("Last")
            && !rows.contains("= Last")
            && !rows.contains("= Title")
    })
    .unwrap();
}

/// A 40×40 px red PNG.
pub(super) const RED_PNG: &str = "\\211\\120\\116\\107\\015\\012\\032\\012\\000\\000\\000\\015\\111\\110\\104\\122\\000\\000\\000\\050\\000\\000\\000\\050\\010\\002\\000\\000\\000\\003\\234\\057\\072\\000\\000\\000\\054\\111\\104\\101\\124\\170\\332\\355\\315\\261\\011\\000\\000\\010\\300\\260\\376\\377\\264\\076\\041\\270\\004\\262\\247\\251\\027\\211\\305\\142\\261\\130\\054\\026\\213\\305\\142\\261\\130\\054\\026\\213\\305\\167\\026\\252\\365\\072\\033\\335\\225\\063\\373\\000\\000\\000\\000\\111\\105\\116\\104\\256\\102\\140\\202";

/// A stand-in for `typst compile {file} {out}`: writes the red PNG to its
/// second argument, and keeps, in a `run-*` file beside itself, the
/// directory it ran in, its two arguments and the text it was given.
fn typst_stub(dir: &std::path::Path) -> String {
    use std::os::unix::fs::PermissionsExt;
    let path = dir.join("typst-stub");
    std::fs::write(
        &path,
        format!(
            "#!/bin/sh\nrun=$(mktemp \"$(dirname \"$0\")/run-XXXXXX\")\n\
             {{ printf 'dir=%s\\nfile=%s\\nout=%s\\n---\\n' \"$(pwd)\" \"$1\" \"$2\"; cat \"$1\"; }} > \"$run\"\n\
             printf '{RED_PNG}' > \"$2\"\n"
        ),
    )
    .unwrap();
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path.to_string_lossy().into_owned()
}

/// One run of the stub: where it ran, its `{file}` and `{out}`, and the
/// text it was given.
struct Run {
    dir: String,
    file: String,
    out: String,
    input: String,
}

fn runs(tools: &std::path::Path) -> Vec<Run> {
    let mut runs = Vec::new();
    for entry in std::fs::read_dir(tools).unwrap().flatten() {
        if !entry.file_name().to_string_lossy().starts_with("run-") {
            continue;
        }
        let text = std::fs::read_to_string(entry.path()).unwrap_or_default();
        let Some((head, input)) = text.split_once("---\n") else {
            continue;
        };
        let field = |name: &str| {
            head.lines()
                .find_map(|l| l.strip_prefix(&format!("{name}=")))
                .unwrap_or_default()
                .to_string()
        };
        runs.push(Run {
            dir: field("dir"),
            file: field("file"),
            out: field("out"),
            input: input.to_string(),
        });
    }
    runs
}

/// The screen rows showing the red picture.
pub(super) fn picture_rows(h: &EditorTestHarness) -> usize {
    let red = ratatui::style::Color::Rgb(255, 0, 0);
    let buf = h.buffer();
    (buf.area.top()..buf.area.bottom())
        .filter(|&y| {
            (buf.area.left()..buf.area.right()).any(|x| {
                let c = &buf[(x, y)];
                c.symbol() == "▀" && c.fg == red && c.bg == red
            })
        })
        .count()
}

/// Each figure is drawn on its own, by a run of the tool in a directory of
/// its own, under a name of its own, removed once its picture is read; and
/// it is given what numbers it as the document does — the second figure is
/// told one image figure comes before it, so it is Figure 2, not Figure 1.
#[test]
fn typst_figures_are_drawn_each_in_its_own_run_and_numbered_as_in_the_document() {
    let tools = tempfile::TempDir::new().unwrap();
    let stub = typst_stub(tools.path());
    let (mut h, _tmp, root) = harness(serde_json::json!({
        "renderer_tools": {
            "typst": {
                "command": stub,
                "args": ["{file}", "{out}"],
                "output": "png",
                "template": ["{prelude}", "{source}"],
            }
        }
    }));
    compose(
        &mut h,
        &root,
        "= Pictures\n#let accent = 1\n\n#figure(rect(), caption: [First, of no kind: odd])\n\nBetween.\n\n#figure(rect(), caption: [Second])\n\nTail.\n",
    );
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| {
        runs(tools.path()).len() >= 2
            && !screen_has(h, "caption: [First")
            && !screen_has(h, "caption: [Second]")
            && picture_rows(h) > 0
    })
    .unwrap();

    let runs = runs(tools.path());
    let first = runs
        .iter()
        .find(|r| r.input.contains("caption: [First"))
        .expect("the first figure was drawn");
    let second = runs
        .iter()
        .find(|r| r.input.contains("caption: [Second]"))
        .expect("the second figure was drawn");

    // The document's definitions come with each; the counters only with
    // the figure that has one before it.
    for r in [first, second] {
        assert!(
            r.input.contains("#let accent = 1"),
            "no prelude in:\n{}",
            r.input
        );
    }
    assert!(!first.input.contains("#counter("), "{}", first.input);
    assert!(
        second
            .input
            .contains("#counter(figure.where(kind: image)).update(1)"),
        "the second figure is not numbered after the first:\n{}",
        second.input
    );
    // A caption's words are no `kind:` of the figure's.
    assert!(!second.input.contains("kind: odd"), "{}", second.input);

    // Its own directory and name: `{file}` and `{out}` share a name, which
    // no other run has, and the directory is gone once the picture is in.
    assert_ne!(first.dir, second.dir);
    for r in [first, second] {
        let stem = r.out.strip_suffix(".png").expect("{out} is a PNG");
        assert_ne!(stem, "out");
        assert_eq!(r.file, format!("{stem}.typst"));
    }
    assert_ne!(first.out, second.out);
    h.wait_until(|_| {
        !std::path::Path::new(&first.dir).exists() && !std::path::Path::new(&second.dir).exists()
    })
    .unwrap();
}

/// No figure or formula is drawn until the user trusts the folder: they
/// stay as their source, and one notice, a popup in the bottom right
/// corner rather than one under each, names the program that waits.
/// Choosing to trust the folder draws them, and the notice goes.
#[test]
fn typst_figures_wait_until_the_user_trusts_the_folder() {
    let tools = tempfile::TempDir::new().unwrap();
    let stub = typst_stub(tools.path());
    let (mut h, _tmp, root) = harness(serde_json::json!({
        "renderer_tools": {
            "typst": {
                "command": stub,
                "args": ["{file}", "{out}"],
                "output": "png",
                "template": ["{source}"],
            }
        }
    }));
    h.editor()
        .authority()
        .workspace_trust
        .set_level_transient(fresh::services::workspace_trust::TrustLevel::Restricted);
    compose(
        &mut h,
        &root,
        "= Pictures\n\n#figure(rect(), caption: [Waiting])\n\n#figure(rect(), caption: [Also])\n\nTail.\n",
    );
    // Its first line: the popup wraps the rest.
    let notice = "Not run until you trust this folder";
    h.wait_until(|h| {
        screen_has(h, "caption: [Waiting]")
            && screen_has(h, "caption: [Also]")
            && screen_has(h, notice)
            && screen_has(h, "typst-stub")
    })
    .unwrap();
    let screen = h.screen_to_string();
    assert_eq!(screen.matches(notice).count(), 1, "{screen}");
    // Below the document, not above its first line.
    let row = |text: &str| h.find_text_on_screen(text).unwrap().1;
    assert!(row(notice) > row("Tail."), "{screen}");
    assert!(runs(tools.path()).is_empty(), "a tool ran before trust");
    assert_eq!(picture_rows(&h), 0);

    h.editor_mut()
        .dispatch_action_for_tests(fresh::input::keybindings::Action::WorkspaceTrustTrust);
    h.send_key(KeyCode::End, KeyModifiers::CONTROL).unwrap();
    h.wait_until(|h| {
        picture_rows(h) > 0 && !screen_has(h, "caption: [Waiting]") && !screen_has(h, notice)
    })
    .unwrap();
}
