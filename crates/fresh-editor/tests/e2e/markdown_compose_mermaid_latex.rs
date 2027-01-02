//! E2E tests for Mermaid diagrams and LaTeX math in compose mode.
//!
//! Compose does not draw either itself: it finds them and draws what the
//! command its `renderers` map names for the block's language prints. These
//! tests stand stub scripts in for the tools, so what the screen shows is
//! known exactly — `M<formula>` for math, `DIAGRAM<first line>` for a
//! diagram — and check that compose finds every delimiter, frames the tool's
//! rows in place of the source, shows the source again while the cursor is in
//! the block, leaves the source alone where there is no tool (or it fails),
//! and draws only in compose panes.
//!
//! The stubs are shell scripts, so the tests that need one run on Unix. Each
//! check looks for text only the drawing produces and waits for the screen it
//! expects (CONTRIBUTING.md Testing §2, §3).

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness, HarnessOptions};
use crate::common::tracing::init_tracing_from_env;
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::config::{Config, PluginConfig};

const WIDTH: u16 = 140;

/// The plugin's settings as given.
fn compose_config(settings: serde_json::Value) -> Config {
    let mut config = Config::default();
    config.plugins.insert(
        "markdown_compose".to_string(),
        PluginConfig {
            enabled: true,
            path: None,
            settings,
        },
    );
    config
}

/// The old `renderers` map given: it replaces the languages drawn by default
/// (as it did when it was the only setting), so a machine with `termaid` or
/// `utftex` installed behaves like one without.
fn harness_with_renderers(
    md: &str,
    renderers: serde_json::Value,
) -> (EditorTestHarness, tempfile::TempDir) {
    harness_with_settings(md, serde_json::json!({ "renderers": renderers }))
}

fn harness_with_settings(
    md: &str,
    settings: serde_json::Value,
) -> (EditorTestHarness, tempfile::TempDir) {
    harness_with_plugins(md, &["markdown_compose"], settings)
}

fn harness_with_plugins(
    md: &str,
    plugins: &[&str],
    settings: serde_json::Value,
) -> (EditorTestHarness, tempfile::TempDir) {
    init_tracing_from_env();

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project");
    std::fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    std::fs::create_dir(&plugins_dir).unwrap();
    for plugin in plugins {
        copy_plugin(&plugins_dir, plugin);
    }
    copy_plugin_lib(&plugins_dir);

    let md_path = project_root.join("test.md");
    std::fs::write(&md_path, md).unwrap();

    let mut harness = EditorTestHarness::create(
        WIDTH,
        35,
        HarnessOptions::new()
            .with_working_dir(project_root.clone())
            .without_empty_plugins_dir()
            .with_full_grammar_registry()
            .with_config(compose_config(settings)),
    )
    .unwrap();

    harness.open_file(&md_path).unwrap();
    harness.wait_for_screen_contains("test.md").unwrap();
    (harness, temp_dir)
}

fn run(h: &mut EditorTestHarness, command: &str) {
    // Enter only once the palette lists the command: its list follows the
    // typing a step behind, and Enter before then runs whatever was first.
    h.run_palette_command(command).unwrap();
    h.wait_for_prompt_closed().unwrap();
}

fn screen_has(h: &EditorTestHarness, text: &str) -> bool {
    h.screen_to_string().contains(text)
}

/// With no tool, a diagram is shown as code, and math is written as text:
/// the inline formula in the line, display math in a frame titled only
/// "math" (no program drew it), a fraction on one line. A formula that
/// can't be written so (an environment) is shown as written.
#[test]
fn without_a_tool_math_is_text_and_diagrams_show_their_source() {
    let md = "# Title\n\nSee $\\alpha^2$ here.\n\n$$E = \\frac{m}{2} c^2$$\n\n$$\\begin{aligned} a \\end{aligned}$$\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
    let (mut h, _tmp) = harness_with_renderers(
        md,
        serde_json::json!({
            "math": { "command": "fresh-test-no-such-renderer", "args": ["{source}"] },
            "mermaid": { "command": "fresh-test-no-such-renderer", "args": ["{file}"] },
        }),
    );
    run(&mut h, "Markdown: Rendered View");
    h.wait_until(|h| {
        screen_has(h, "See α² here.")
            && screen_has(h, "E = m/2\u{2009}c²")
            && screen_has(h, "── math ─")
            && screen_has(h, "$$\\begin{aligned} a \\end{aligned}$$")
            && screen_has(h, "graph TD")
            && screen_has(h, "A --> B")
            && !screen_has(h, "math ·")
            && !screen_has(h, "$$E")
    })
    .unwrap();
}

/// With no tool, inline math of only letters, digits and signs with
/// superscripts and subscripts is written with Unicode's script characters;
/// a script character Unicode has no form for keeps the formula as written.
#[test]
fn without_a_tool_scripts_are_written_with_unicode() {
    let md = "# Title\n\n| Bar | Harmony |\n|---|---|\n| 2 | $V^4_3$ |\n\nTerm $x^{n+1}$, $a_i$, not $x^q$.\n";
    let (mut h, _tmp) = harness_with_renderers(
        md,
        serde_json::json!({
            "math": { "command": "fresh-test-no-such-renderer", "args": ["{source}"] },
        }),
    );
    run(&mut h, "Markdown: Rendered View");
    h.wait_until(|h| {
        screen_has(h, "V⁴₃")
            && screen_has(h, "Term xⁿ⁺¹, aᵢ, not $x^q$.")
            && !screen_has(h, "$V^4_3$")
    })
    .unwrap();
}

/// Click the middle of `text` where the screen shows it.
fn click_text(h: &mut EditorTestHarness, text: &str) {
    let (col, row) = h
        .find_text_on_screen(text)
        .unwrap_or_else(|| panic!("{text:?} not on screen:\n{}", h.screen_to_string()));
    h.mouse_click(col + 2, row).unwrap();
}

/// Where the screen shows `text`, which must be on it.
fn at(h: &EditorTestHarness, text: &str) -> (u16, u16) {
    h.find_text_on_screen(text)
        .unwrap_or_else(|| panic!("{text:?} not on screen:\n{}", h.screen_to_string()))
}

/// A program that isn't installed is named in one popup, in the bottom
/// right corner (wherever the document is scrolled to), with the languages
/// shown as written for want of it, and its "Install help…" button says
/// what to do: a program Fresh knows nothing about is to be put on the
/// PATH, or given by its full path.
#[test]
fn a_missing_program_is_named_in_a_popup_with_install_help() {
    let md =
        "# Title\n\n```mermaid\ngraph TD\n    A --> B\n```\n\n```mermaid\ngraph LR\n```\n\nTail.\n";
    let (mut h, _tmp) = harness_with_renderers(
        md,
        serde_json::json!({
            "mermaid": { "command": "fresh-test-no-such-renderer", "args": ["{file}"] },
        }),
    );
    run(&mut h, "Markdown: Rendered View");
    h.wait_until(|h| {
        screen_has(h, "Not installed, so these blocks aren't")
            && screen_has(h, "Install help…")
            // The title names the program, cut to the popup's width; the
            // install help names it whole (below).
            && screen_has(h, "┌fresh-test-no-such-")
            && screen_has(h, "A --> B")
    })
    .unwrap();
    let screen = h.screen_to_string();
    assert_eq!(screen.matches("Install help…").count(), 1, "{screen}");
    // Below the document, on the right: not above its first line.
    let (col, row) = at(&h, "Install help…");
    assert!(row > at(&h, "Tail.").1, "{screen}");
    assert!(col > at(&h, "Tail.").0, "{screen}");

    click_text(&mut h, "Install help…");
    h.wait_until(|h| screen_has(h, "fresh-test-no-such-renderer - not on your PATH"))
        .unwrap();
    click_text(&mut h, "fresh-test-no-such-renderer - not on your PATH");
    h.wait_until(|h| h.get_status_bar().contains("isn't a program Fresh knows"))
        .unwrap();
}

/// The popup comes up by itself, so it leaves the keyboard where it was:
/// what is typed goes into the document, and the palette opens, with the
/// popup still up.
#[test]
fn the_notice_leaves_the_keyboard_to_the_document() {
    let md = "Title\n\n```mermaid\ngraph TD\n```\n";
    let (mut h, _tmp) = harness_with_renderers(
        md,
        serde_json::json!({
            "mermaid": { "command": "fresh-test-no-such-renderer", "args": ["{file}"] },
        }),
    );
    run(&mut h, "Markdown: Rendered View");
    h.wait_until(|h| screen_has(h, "Install help…")).unwrap();
    h.type_text("Typed ").unwrap();
    h.wait_until(|h| screen_has(h, "Typed Title") && screen_has(h, "Install help…"))
        .unwrap();
    run(&mut h, "Markdown: Install Help for Renderers");
    h.wait_until(|h| screen_has(h, "fresh-test-no-such-renderer - not on your PATH"))
        .unwrap();
}

/// The programs the built-in tools run are asked whether they are installed
/// as soon as a document uses them, so the popup names one before its
/// block is scrolled to; the help shows each program's official site, and
/// copies the link when chosen, and the command that probably installs it
/// here, which it types into a new terminal without running it. "Don't show" stops the popup naming them,
/// and the help from the palette brings it back.
#[test]
fn install_help_lists_the_built_in_programs_and_copies_their_commands() {
    let filler: String = (1..=80).map(|i| format!("Line {i}.\n\n")).collect();
    let md = format!(
        "# Title\n\n{filler}```mermaid\ngraph TD\n    A --> B\n```\n\n```typst\n$ x $\n```\n"
    );
    let (mut h, _tmp) = harness_with_settings(
        &md,
        serde_json::json!({
            "renderer_tools": {
                "termaid": { "command": "/fresh-test-no-such-dir/termaid", "args": ["{file}"] },
                "typst": {
                    "command": "/fresh-test-no-such-dir/typst",
                    "args": ["compile", "{file}", "{out}"],
                    "output": "png",
                },
            },
        }),
    );
    run(&mut h, "Markdown: Rendered View");
    h.wait_until(|h| screen_has(h, "termaid, typst") && screen_has(h, "Install help…"))
        .unwrap();
    // Neither block is on screen: what is missing was found by asking.
    assert!(!screen_has(&h, "graph TD"), "{}", h.screen_to_string());

    click_text(&mut h, "Install help…");
    let termaid = "termaid - Copy URL: https://github.com/fasouto/termaid";
    h.wait_until(|h| {
        screen_has(h, termaid) && screen_has(h, "typst - Copy URL: https://github.com/typst/typst")
    })
    .unwrap();
    click_text(&mut h, termaid);
    h.wait_until(|h| {
        h.get_status_bar()
            .contains("Copied: https://github.com/fasouto/termaid")
    })
    .unwrap();

    // No more notice for these programs; the palette's help still lists
    // them, and brings the notice back.
    run(&mut h, "Markdown: Install Help for Renderers");
    h.wait_until(|h| screen_has(h, "Don't show the notice for termaid, typst"))
        .unwrap();
    click_text(&mut h, "Don't show the notice for termaid, typst");
    run(&mut h, "Markdown: Install Help for Renderers");
    h.wait_until(|h| screen_has(h, "Show the notice for termaid, typst again"))
        .unwrap();
    click_text(&mut h, "Show the notice for termaid, typst again");
    h.wait_until(|h| screen_has(h, "termaid, typst") && screen_has(h, "Install help…"))
        .unwrap();

    // Under the site, the command that probably installs termaid on this
    // computer, a guess: Homebrew's formula on macOS, PyPI's package through
    // pipx on Linux and Windows. Choosing it types the command into a new
    // terminal, without running it.
    let maybe = if cfg!(target_os = "macos") {
        Some("brew install termaid")
    } else if cfg!(any(target_os = "linux", windows)) {
        Some("pipx install termaid")
    } else {
        None
    };
    if let Some(command) = maybe {
        run(&mut h, "Markdown: Install Help for Renderers");
        let row = format!("termaid - Maybe: {command}");
        h.wait_until(|h| screen_has(h, &row)).unwrap();
        click_text(&mut h, &row);
        // The command is in the terminal: at the end of a line of its pane,
        // not only in the status bar, which names it too.
        let in_terminal = |h: &EditorTestHarness| {
            let screen = h.screen_to_string();
            let rows: Vec<&str> = screen.lines().collect();
            rows[..rows.len().saturating_sub(1)]
                .iter()
                .any(|r| r.trim_end().ends_with(command))
        };
        h.wait_until(|h| {
            h.get_status_bar()
                .contains("Typed into a new terminal, not run")
                && !screen_has(h, &row)
                && in_terminal(h)
        })
        .unwrap();
        // Typed, not run: a moment later the command still ends its line,
        // with nothing printed under it.
        std::thread::sleep(std::time::Duration::from_millis(500));
        h.render().unwrap();
        assert!(in_terminal(&h), "{}", h.screen_to_string());
        assert!(
            !screen_has(&h, "command not found") && !screen_has(&h, "pipx: not found"),
            "{}",
            h.screen_to_string()
        );
    }
}

/// Check Spelling without Harper installed offers the same help as the
/// renderers': its site, and the command that probably installs it here,
/// typed into a new terminal without running it.
#[test]
fn check_spelling_offers_harpers_install_command_for_this_system() {
    let on_path = std::env::var_os("PATH").is_some_and(|path| {
        std::env::split_paths(&path)
            .any(|dir| dir.join("harper-ls").is_file() || dir.join("harper-ls.exe").is_file())
    });
    if on_path {
        eprintln!("skipped: harper-ls is installed, so there is no install help to show");
        return;
    }
    // What a system's row can say: one command, but on Linux it depends on
    // the distribution.
    let commands: &[&str] = if cfg!(target_os = "macos") {
        &["brew install harper"]
    } else if cfg!(windows) {
        &["scoop install harper"]
    } else if cfg!(target_os = "linux") {
        &[
            "cargo install harper-ls --locked",
            "sudo pacman -S harper",
            "nix-env -iA nixos.harper",
        ]
    } else {
        return;
    };
    let (mut h, _tmp) = harness_with_plugins(
        "Title\n",
        &["markdown_compose", "spell_check"],
        serde_json::json!({}),
    );
    run(&mut h, "Check Spelling");
    h.wait_until(|h| screen_has(h, "harper-ls - Maybe: "))
        .unwrap();
    assert!(
        screen_has(&h, "harper-ls - Copy URL: https://writewithharper.com/docs"),
        "{}",
        h.screen_to_string()
    );
    let command = *commands
        .iter()
        .find(|c| screen_has(&h, &format!("harper-ls - Maybe: {c}")))
        .unwrap_or_else(|| panic!("no command of ours:\n{}", h.screen_to_string()));
    click_text(&mut h, &format!("harper-ls - Maybe: {command}"));
    // At the end of a line of the terminal's pane, not only in the status
    // bar, which names it too.
    h.wait_until(|h| {
        let screen = h.screen_to_string();
        let rows: Vec<&str> = screen.lines().collect();
        h.get_status_bar()
            .contains("Typed into a new terminal, not run")
            && !screen_has(h, "harper-ls - Maybe: ")
            && rows[..rows.len().saturating_sub(1)]
                .iter()
                .any(|r| r.trim_end().ends_with(command))
    })
    .unwrap();
}

/// The popup has buttons that put it away: "Don't show again" stops it
/// naming those programs (the help can bring it back), and "Dismiss"
/// closes it.
#[test]
fn the_install_notice_can_be_put_away() {
    let md = "# Title\n\n```mermaid\ngraph TD\n```\n\n```dot\na\n```\n";
    let (mut h, _tmp) = harness_with_renderers(
        md,
        serde_json::json!({
            "mermaid": { "command": "fresh-test-no-such-renderer", "args": ["{file}"] },
            "dot": { "command": "fresh-test-no-such-dot", "args": ["{file}"] },
        }),
    );
    run(&mut h, "Markdown: Rendered View");
    // Both programs found missing: "Don't show again" answers the notice
    // the user read, so pressed while it named only one, the other would
    // be named next.
    h.wait_until(|h| screen_has(h, "mermaid, dot.") && screen_has(h, "Don't show again"))
        .unwrap();
    click_text(&mut h, "Don't show again");
    h.wait_until(|h| !screen_has(h, "Install help…") && screen_has(h, "graph TD"))
        .unwrap();

    // Shown again from the help, then dismissed.
    run(&mut h, "Markdown: Install Help for Renderers");
    h.wait_until(|h| screen_has(h, "Show the notice for"))
        .unwrap();
    click_text(&mut h, "Show the notice for");
    h.wait_until(|h| screen_has(h, "Install help…")).unwrap();
    click_text(&mut h, "Dismiss");
    h.wait_until(|h| !screen_has(h, "Install help…") && screen_has(h, "graph TD"))
        .unwrap();
}

#[cfg(unix)]
mod with_stub_tools {
    use super::*;

    /// A stand-in renderer: a script written into `dir`.
    fn stub(dir: &std::path::Path, name: &str, body: &str) -> String {
        use std::os::unix::fs::PermissionsExt;
        let path = dir.join(name);
        std::fs::write(&path, format!("#!/bin/sh\n{body}\n")).unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
        path.to_string_lossy().into_owned()
    }

    /// The default table with both stubs in it, at the arguments the
    /// defaults pass: math `--line-width {width} -- {source}` (also for
    /// `latex`), Mermaid `{file} --width {width}`.
    /// Math prints `M<formula>` (a formula over several lines on one row),
    /// with a row above and below when it holds a `\frac`, as a 2-D layout
    /// would. Mermaid prints its first line and a row count, and fails on a
    /// `gantt`, as a tool does on a diagram type it does not know.
    fn stubs(dir: &std::path::Path) -> serde_json::Value {
        let math = stub(
            dir,
            "stub-math",
            r#"for a; do last=$a; done
f=$(printf '%s' "$last" | tr '\n' ' ')
case "$f" in *'\frac'*) printf 'FRAC TOP\nM<%s>\nFRAC BOTTOM\n' "$f" ;; *) printf 'M<%s>\n' "$f" ;; esac"#,
        );
        let mermaid = stub(
            dir,
            "stub-mermaid",
            r#"grep -q gantt "$1" && exit 3
printf 'DIAGRAM<%s>\nDIAGRAM %s lines\n' "$(head -n 1 "$1")" "$(wc -l < "$1" | tr -d ' ')""#,
        );
        serde_json::json!({
            "math": { "command": math, "args": ["--line-width", "{width}", "--", "{source}"] },
            "latex": { "command": math, "args": ["--line-width", "{width}", "--", "{source}"] },
            "mermaid": { "command": mermaid, "args": ["{file}", "--width", "{width}"] },
        })
    }

    fn compose_with_stubs(md: &str) -> (EditorTestHarness, tempfile::TempDir, tempfile::TempDir) {
        let tools = tempfile::TempDir::new().unwrap();
        let (mut h, tmp) = harness_with_renderers(md, stubs(tools.path()));
        run(&mut h, "Markdown: Rendered View");
        (h, tmp, tools)
    }

    /// Inline math in every delimiter — `$…$`, `\(…\)`, GitLab's $`…`$ —
    /// is replaced by the tool's drawing when that is one row. A formula the
    /// tool draws on several rows is written as text on one (`a/b`).
    #[test]
    fn inline_math_is_drawn_by_the_tool_when_it_is_one_row() {
        let md = "# Title\n\nA $x^2$, b \\(\\pi r\\), c $`\\beta_1`$, d $\\frac{a}{b}$.\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "A M<x^2>, b M<\\pi r>, c M<\\beta_1>, d a/b."))
            .unwrap();
    }

    /// Prices are not math, so the tool never sees them.
    #[test]
    fn prices_stay_text() {
        let md =
            "# Title\n\nPlans cost $10 (basic) and $20 (pro), or $5-$10. Also $x^2$.\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| {
            screen_has(h, "M<x^2>") && screen_has(h, "$10 (basic) and $20 (pro), or $5-$10.")
        })
        .unwrap();
    }

    /// `\[citation\]` followed by text is markdown's escaped bracket.
    #[test]
    fn an_escaped_bracket_in_prose_is_not_math() {
        let md = "# Title\n\n\\[citation needed\\] and $\\alpha$.\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "M<\\alpha>.") && !screen_has(h, "math ·"))
            .unwrap();
    }

    /// Display math on one line, `$$…$$` and `\[…\]`, is drawn in a frame
    /// named after the tool, in as many rows as the tool prints.
    #[test]
    fn one_line_display_math_is_drawn_in_a_frame() {
        let md = "# Title\n\n$$E = mc^2$$\n\n\\[ \\frac{\\rho}{\\varepsilon_0} \\]\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| {
            screen_has(h, "math · stub-math")
                && screen_has(h, "M<E = mc^2>")
                && screen_has(h, "FRAC TOP")
                && screen_has(h, "M<\\frac{\\rho}{\\varepsilon_0}>")
                && screen_has(h, "FRAC BOTTOM")
                && !screen_has(h, "$$")
                && !screen_has(h, "\\[")
        })
        .unwrap();
    }

    /// A `$$` or `\[` block over several lines is one formula for the tool,
    /// including a formula written on the opening line.
    #[test]
    fn multiline_display_math_is_one_formula() {
        let md = "# Title\n\n$$ a =\n\\frac{1}{2}\n$$\n\n\\[\n\\alpha^2\n\\]\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| {
            screen_has(h, "M<a = \\frac{1}{2}>")
                && screen_has(h, "FRAC BOTTOM")
                && screen_has(h, "M<\\alpha^2>")
                && !screen_has(h, "$$")
                && !screen_has(h, "\\[")
        })
        .unwrap();
    }

    /// A ```latex fence is drawn by its entry in the map.
    #[test]
    fn a_fenced_latex_block_is_drawn_in_a_latex_frame() {
        let md = "# Title\n\nIntro.\n\n```latex\n\\alpha + \\beta\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| {
            screen_has(h, "latex · stub-math")
                && screen_has(h, "M<\\alpha + \\beta>")
                && !screen_has(h, "```")
        })
        .unwrap();
    }

    /// `$$` in an ordinary code block is code.
    #[test]
    fn display_math_delimiters_in_a_code_block_are_code() {
        let md = "# Title\n\n```markdown\n$$\nE = mc^2\n$$\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "E = mc^2") && !screen_has(h, "M<"))
            .unwrap();
    }

    /// A `$$` that is never closed ends at the next blank line; the prose
    /// after it stays prose.
    #[test]
    fn an_unclosed_display_math_block_does_not_swallow_the_document() {
        let md = "# Title\n\n$$\nx^2\n\nSome *prose* here.\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "Some prose here.") && !screen_has(h, "math ·"))
            .unwrap();
    }

    /// The cursor moving past a one-line `$$…$$` leaves it drawn with its
    /// whole frame.
    #[test]
    fn the_cursor_after_a_one_line_block_leaves_it_drawn() {
        let md = "# Title\n\n$$E = mc^2$$\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "M<E = mc^2>")).unwrap();
        for _ in 0..3 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        h.wait_until(|h| {
            screen_has(h, "M<E = mc^2>")
                && screen_has(h, "── math · stub-math ──")
                && screen_has(h, "└──")
        })
        .unwrap();
    }

    /// A Mermaid block is drawn from the tool's output, in a frame named
    /// after it, in place of its source.
    #[test]
    fn a_mermaid_block_is_drawn_by_the_tool() {
        let md = "# Title\n\nIntro.\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| {
            screen_has(h, "mermaid · stub-mermaid")
                && screen_has(h, "DIAGRAM<graph TD>")
                && !screen_has(h, "A --> B")
        })
        .unwrap();
    }

    /// A diagram the tool cannot draw stays a code block.
    #[test]
    fn a_diagram_the_tool_fails_on_stays_code() {
        let md = "# Title\n\n```mermaid\ngantt\n    title Plan\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "title Plan") && !screen_has(h, "DIAGRAM"))
            .unwrap();
    }

    /// The cursor in a diagram's block shows its source for editing; leaving
    /// the block draws the diagram again.
    #[test]
    fn the_cursor_in_a_diagram_shows_its_source() {
        let md = "# Title\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "DIAGRAM<graph TD>") && !screen_has(h, "A --> B"))
            .unwrap();

        for _ in 0..3 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.wait_until(|h| screen_has(h, "```mermaid") && screen_has(h, "A --> B"))
            .unwrap();

        h.send_key(KeyCode::Home, KeyModifiers::CONTROL).unwrap();
        h.wait_until(|h| screen_has(h, "DIAGRAM<graph TD>") && !screen_has(h, "A --> B"))
            .unwrap();
    }

    /// In the Source/Compose dual mode the drawings are in the composed
    /// panel only: the source panel shows the Markdown as written.
    #[test]
    fn dual_mode_draws_in_the_composed_panel_only() {
        let md = "# Doc\n\nSee $x^2$ here.\n\n$$\\frac{a}{b}$$\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
        let tools = tempfile::TempDir::new().unwrap();
        let (mut h, _tmp) = harness_with_renderers(md, stubs(tools.path()));
        run(&mut h, "Markdown: Source and Rendered Side by Side");

        let mid = WIDTH as usize / 2;
        h.wait_until(|h| {
            let (mut left, mut right) = (String::new(), String::new());
            for row in 0..35 {
                let chars: Vec<char> = h.screen_row_text(row).chars().collect();
                left.extend(chars.iter().take(mid - 3));
                left.push('\n');
                right.extend(chars.iter().skip(mid + 3));
                right.push('\n');
            }
            left.contains("$x^2$")
                && left.contains("```mermaid")
                && !left.contains("DIAGRAM")
                // A drawing's extra rows are virtual lines: compose panes only.
                && !left.contains("FRAC")
                && right.contains("FRAC BOTTOM")
                && right.contains("M<x^2>")
                && right.contains("DIAGRAM<graph TD>")
                && !right.contains("```mermaid")
        })
        .unwrap();
    }

    /// Any language can have a renderer: a ```dot block drawn by the command
    /// named for `dot`, with `{lang}` and the file named after it.
    #[test]
    fn any_language_can_have_a_renderer() {
        let tools = tempfile::TempDir::new().unwrap();
        let dot = stub(
            tools.path(),
            "stub-dot",
            r#"case "$2" in *.dot) printf 'GRAPH<%s> from %s\n' "$(head -n 1 "$2")" "$1" ;; *) exit 1 ;; esac"#,
        );
        let md = "# Title\n\n```dot\ndigraph { a -> b }\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_renderers(
            md,
            serde_json::json!({ "dot": { "command": dot, "args": ["{lang}", "{file}"] } }),
        );
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| {
            screen_has(h, "dot · stub-dot")
                && screen_has(h, "GRAPH<digraph { a -> b }> from dot")
                && !screen_has(h, "```dot")
        })
        .unwrap();
    }

    /// A language's tools are tried in order, and each that can't draw the
    /// block is passed over for the next: one whose program is missing, one
    /// requiring something no terminal has, and one that fails on the block.
    /// The one that draws it gets the block's text in its template, in the
    /// file its second command (`then`) reads, and what that prints is drawn.
    #[test]
    fn a_language_falls_back_through_its_tools_in_order() {
        let tools = tempfile::TempDir::new().unwrap();
        let fails = stub(tools.path(), "stub-fails", "exit 2");
        let prep = stub(tools.path(), "stub-prep", "exit 0");
        let echo = stub(
            tools.path(),
            "stub-echo",
            r#"printf 'DREW<%s>\n' "$(tr '\n' ' ' < "$1")""#,
        );
        let md = "# Title\n\n```dot\na -> b\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_settings(
            md,
            serde_json::json!({
                "renderer_tools": {
                    "missing": { "command": "fresh-test-no-such-renderer", "args": ["{file}"] },
                    "unmet": { "command": echo, "args": ["{file}"], "requires": ["telepathy"] },
                    "fails": { "command": fails, "args": ["{file}"] },
                    "draws": {
                        "command": prep,
                        "args": [],
                        "then": [echo, "{file}"],
                        "template": ["[", "{source}", "]"],
                    },
                },
                "renderer_languages": {
                    "dot": { "tools": ["missing", "unmet", "fails", "draws"] },
                },
            }),
        );
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| {
            screen_has(h, "dot · stub-prep")
                && screen_has(h, "DREW<[ a -> b ] >")
                && !screen_has(h, "```dot")
        })
        .unwrap();
    }

    /// The settings for a `proof` language checked by a stub: it fails,
    /// naming line 2 of its file, when the block holds `sorry`, and otherwise
    /// passes and prints a result.
    fn check_settings(dir: &std::path::Path) -> serde_json::Value {
        let check = stub(
            dir,
            "stub-check",
            r#"if grep -q sorry "$1"; then printf '%s:2:4: error: unfinished\n' "$1"; exit 1; fi
printf 'RESULT 42\n'"#,
        );
        serde_json::json!({
            "renderer_tools": { "checker": { "command": check, "args": ["{file}"], "output": "check" } },
            "renderer_languages": { "proof": { "tools": ["checker"] } },
        })
    }

    /// A check tool leaves its block as code and reports under it. Failing is
    /// its verdict, not a tool that broke; a message about its file names
    /// the line of the document (the block's second line is line 5).
    #[test]
    fn a_failing_check_reports_under_its_block() {
        let tools = tempfile::TempDir::new().unwrap();
        let md = "# Title\n\n```proof\ntheorem t :\n  by sorry\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_settings(md, check_settings(tools.path()));
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| {
            screen_has(h, "theorem t :")
                && screen_has(h, "line 5: error: unfinished")
                && screen_has(h, "✗ stub-check found problems")
        })
        .unwrap();
    }

    /// A passing check shows what the tool printed, and a check mark.
    #[test]
    fn a_passing_check_shows_its_output_and_a_check_mark() {
        let tools = tempfile::TempDir::new().unwrap();
        let md = "# Title\n\n```proof\ntheorem t :\n  by done\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_settings(md, check_settings(tools.path()));
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| {
            screen_has(h, "by done")
                && screen_has(h, "RESULT 42")
                && screen_has(h, "✓ stub-check: no problems")
        })
        .unwrap();
    }

    /// Editing a checked block keeps its report up, and once typing pauses
    /// the block's new text is checked, with the cursor still in it.
    #[test]
    fn a_check_runs_again_while_its_block_is_edited() {
        let tools = tempfile::TempDir::new().unwrap();
        let md = "# Title\n\n```proof\ntheorem t :\n  by sorry\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_settings(md, check_settings(tools.path()));
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| screen_has(h, "✗ stub-check found problems"))
            .unwrap();

        for _ in 0..4 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        h.send_key(KeyCode::Backspace, KeyModifiers::NONE).unwrap();
        h.wait_until(|h| screen_has(h, "by sorr") && screen_has(h, "line 5: error: unfinished"))
            .unwrap();

        for _ in 0..4 {
            h.send_key(KeyCode::Backspace, KeyModifiers::NONE).unwrap();
        }
        h.type_text("done").unwrap();
        h.wait_until(|h| {
            screen_has(h, "by done")
                && screen_has(h, "RESULT 42")
                && screen_has(h, "✓ stub-check: no problems")
        })
        .unwrap();
    }

    /// No tool runs until the user trusts the folder: a block's text is the
    /// document's to write. In a folder nobody has decided about
    /// the block is code, and one popup, in
    /// the bottom right corner, names the tool with a button that opens
    /// Workspace Trust — and choosing to trust it draws the block.
    #[test]
    fn tools_wait_until_the_user_trusts_the_folder() {
        let tools = tempfile::TempDir::new().unwrap();
        let md = "# Title\n\n```mermaid\ngraph TD\n    A --> B\n```\n\n```mermaid\ngraph LR\n```\n\nSee $x^2$.\n";
        let (mut h, _tmp) = harness_with_renderers(md, stubs(tools.path()));
        h.editor()
            .authority()
            .workspace_trust
            .set_level_transient(fresh::services::workspace_trust::TrustLevel::Restricted);
        run(&mut h, "Markdown: Rendered View");
        // Its first line: the popup wraps the rest.
        let notice = "Not run until you trust this folder";
        h.wait_until(|h| {
            screen_has(h, "A --> B")
                && screen_has(h, notice)
                && screen_has(h, "stub-mermaid")
                // Drawn with Unicode scripts, which need no tool.
                && screen_has(h, "See x².")
                && !screen_has(h, "M<")
                && !screen_has(h, "DIAGRAM")
        })
        .unwrap();
        // One notice for both blocks, below the document.
        let screen = h.screen_to_string();
        assert_eq!(screen.matches(notice).count(), 1, "{screen}");
        assert!(at(&h, notice).1 > at(&h, "See x².").1, "{screen}");

        click_text(&mut h, "Workspace Trust…");
        h.wait_until(|h| screen_has(h, "Trust this project?"))
            .unwrap();
        h.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
        h.wait_until(|h| !screen_has(h, notice) && screen_has(h, "A --> B"))
            .unwrap();

        h.editor_mut()
            .dispatch_action_for_tests(fresh::input::keybindings::Action::WorkspaceTrustTrust);
        h.wait_until(|h| {
            screen_has(h, "DIAGRAM<graph TD>")
                && screen_has(h, "See M<x^2>.")
                && !screen_has(h, notice)
        })
        .unwrap();
    }

    /// An empty list of tools shows a language as code, while the languages
    /// drawn by default stay drawn.
    #[test]
    fn an_empty_list_of_tools_shows_a_language_as_code() {
        let tools = tempfile::TempDir::new().unwrap();
        let math = stub(
            tools.path(),
            "stub-math",
            r#"for a; do last=$a; done; printf 'M<%s>\n' "$last""#,
        );
        let md = "# Title\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nSee $x^2$.\n";
        let (mut h, _tmp) = harness_with_settings(
            md,
            serde_json::json!({
                "renderer_tools": { "utftex": { "command": math, "args": ["--", "{source}"] } },
                "renderer_languages": { "mermaid": { "tools": [] } },
            }),
        );
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| screen_has(h, "M<x^2>") && screen_has(h, "A --> B"))
            .unwrap();
    }

    /// An entry with an empty command turns a language off: the block is code.
    #[test]
    fn an_entry_with_no_command_turns_a_language_off() {
        let tools = tempfile::TempDir::new().unwrap();
        let mut table = stubs(tools.path());
        table["mermaid"] = serde_json::json!({ "command": "", "args": [] });
        let md = "# Title\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nSee $x^2$.\n";
        let (mut h, _tmp) = harness_with_renderers(md, table);
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| {
            screen_has(h, "M<x^2>") && screen_has(h, "A --> B") && !screen_has(h, "DIAGRAM")
        })
        .unwrap();
    }

    /// `{source}` is passed as written: `$` sequences in it are not patterns,
    /// and a formula starting with `-` comes after `--`, so it is not read as
    /// an option.
    #[test]
    fn source_text_is_passed_as_written() {
        let md = "# Title\n\n$$x $& y$$\n\n$$-x$$\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "M<x $& y>") && screen_has(h, "M<-x>"))
            .unwrap();
    }

    /// A blank line inside a block has no text to put a row of the drawing
    /// over: the row is drawn at its line break instead, and a source line
    /// past the drawing's last row is an empty, framed row.
    #[test]
    fn a_blank_line_in_a_block_gets_its_row_of_the_drawing() {
        let md = "# Title\n\n```mermaid\ngraph TD\n\n    A --> B\n    B --> C\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| {
            let s = h.screen_to_string();
            let rows: Vec<&str> = s.lines().collect();
            let second = rows.iter().position(|r| r.contains("DIAGRAM 3 lines"));
            // The two rows are on consecutive screen rows, and the extra
            // source line under them is a framed row, not bare text.
            matches!(second, Some(i) if rows[i - 1].contains("DIAGRAM<graph TD>")
                && rows[i + 1].trim_end().ends_with('│')
                && !rows[i + 1].contains("B --> C"))
        })
        .unwrap();
    }

    /// The cursor on the line after a drawn block, at its start, is outside
    /// the block: the drawing stays.
    #[test]
    fn the_cursor_just_after_a_block_leaves_it_drawn() {
        let md = "# Title\n\n```mermaid\ngraph TD\n    A --> B\n```\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "DIAGRAM<graph TD>"))
            .unwrap();
        // Down to the start of "Tail.", right under the closing fence.
        for _ in 0..6 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
        h.wait_until(|h| screen_has(h, "DIAGRAM<graph TD>") && !screen_has(h, "A --> B"))
            .unwrap();
    }

    /// Text typed above a drawn block moves it; moving the cursor into the
    /// block afterwards still shows its source.
    #[test]
    fn a_block_moved_by_an_edit_above_still_shows_its_source_at_the_cursor() {
        let md = "# Title\n\nIntro.\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
        let (mut h, _tmp, _tools) = compose_with_stubs(md);
        h.wait_until(|h| screen_has(h, "DIAGRAM<graph TD>"))
            .unwrap();
        for _ in 0..2 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.send_key(KeyCode::End, KeyModifiers::NONE).unwrap();
        // Longer than the whole block, so its old range is behind the cursor.
        h.type_text(&" more".repeat(12)).unwrap();
        h.wait_until(|h| screen_has(h, "more more")).unwrap();
        h.send_key(KeyCode::Home, KeyModifiers::NONE).unwrap();
        for _ in 0..3 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.wait_until(|h| screen_has(h, "A --> B") && screen_has(h, "```mermaid"))
            .unwrap();
    }

    /// In dual mode, moving the cursor through a block in the source pane
    /// leaves the compose pane's drawing whole: only a composed pane's own
    /// cursor shows a block's source.
    #[test]
    fn the_source_panes_cursor_does_not_change_the_compose_pane() {
        let tools = tempfile::TempDir::new().unwrap();
        let tall = stub(
            tools.path(),
            "stub-tall",
            r#"printf 'ROW 1\nROW 2\nROW 3\nROW 4\nROW 5\nROW 6\n'"#,
        );
        let md = "# Doc\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_renderers(
            md,
            serde_json::json!({ "mermaid": { "command": tall, "args": ["{file}"] } }),
        );
        run(&mut h, "Markdown: Source and Rendered Side by Side");
        h.wait_until(|h| screen_has(h, "ROW 6")).unwrap();
        // Into the block, in the source pane (the one in focus).
        for _ in 0..3 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.wait_until(|h| {
            screen_has(h, "ROW 1") && screen_has(h, "ROW 6") && screen_has(h, "A --> B")
        })
        .unwrap();
    }

    /// A renderer that could not be run is tried again when the buffer next
    /// enters preview: installing it, then turning compose off and on again,
    /// draws the block without restarting the editor, and the notice naming
    /// it goes.
    #[test]
    fn a_renderer_installed_later_is_used_when_preview_is_entered_again() {
        let tools = tempfile::TempDir::new().unwrap();
        let later = tools.path().join("installed-later");
        let md = "# Doc\n\n```mermaid\ngraph TD\n    A --> B\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_renderers(
            md,
            serde_json::json!({ "mermaid": { "command": later.to_string_lossy(), "args": ["{file}"] } }),
        );
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| screen_has(h, "A --> B") && screen_has(h, "Not installed"))
            .unwrap();
        // "Install" it.
        stub(tools.path(), "installed-later", r#"printf 'NOW DRAWN\n'"#);
        run(&mut h, "Markdown: Rendered View");
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| screen_has(h, "NOW DRAWN") && !screen_has(h, "Install help…"))
            .unwrap();
    }

    /// A tool that prints colour: its escape codes are not drawn and take no
    /// columns — every row of the frame keeps its right rail in line with
    /// the top corner — and the colours they name are drawn: on a row in
    /// place of a source line, and on one past the block's last line (a
    /// virtual line). Other escape codes (a window title here) are dropped.
    #[test]
    fn a_tools_colours_are_drawn_and_its_escape_codes_take_no_columns() {
        use ratatui::style::{Color, Modifier};
        let tools = tempfile::TempDir::new().unwrap();
        let colour = stub(
            tools.path(),
            "stub-colour",
            r#"printf '\033[31mRED\033[0m plain\n'
printf '\033]0;a title\007\033[1;38;2;0;200;0mGREEN\033[22;39m after\n'
printf '\033[44mBLUE\033[49m\n'"#,
        );
        let md = "# Doc\n\n```dot\na\nb\n```\n\nTail.\n";
        let (mut h, _tmp) = harness_with_renderers(
            md,
            serde_json::json!({ "dot": { "command": colour, "args": ["{file}"] } }),
        );
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| {
            screen_has(h, "RED plain") && screen_has(h, "GREEN after") && screen_has(h, "BLUE")
        })
        .unwrap();

        let screen = h.screen_to_string();
        assert!(
            !screen.contains("[31m") && !screen.contains('\u{1b}') && !screen.contains("a title"),
            "escape codes drawn as text:\n{screen}"
        );
        // The right rail of every drawn row sits under the frame's corner.
        let (_, top) = h.find_text_on_screen("dot · stub-colour").unwrap();
        let corner = |row: &str| row.chars().position(|c| c == '┐');
        let rail = |row: &str| {
            row.chars()
                .collect::<Vec<_>>()
                .iter()
                .rposition(|&c| c == '│')
        };
        let rows: Vec<&str> = screen.lines().collect();
        let corner_col = corner(rows[top as usize]).expect("frame top");
        for text in ["RED plain", "GREEN after", "BLUE"] {
            let row = rows.iter().find(|r| r.contains(text)).unwrap();
            assert_eq!(
                rail(row),
                Some(corner_col),
                "rail out of line on {row:?}\n{screen}"
            );
        }

        let (x, y) = h.find_text_on_screen("RED plain").unwrap();
        assert_eq!(h.get_cell_style(x, y).unwrap().fg, Some(Color::Red));
        assert_ne!(
            h.get_cell_style(x + 4, y).unwrap().fg,
            Some(Color::Red),
            "colour reset"
        );

        let (x, y) = h.find_text_on_screen("GREEN after").unwrap();
        let green = h.get_cell_style(x, y).unwrap();
        assert_eq!(green.fg, Some(Color::Rgb(0, 200, 0)));
        assert!(green.add_modifier.contains(Modifier::BOLD));
        let after = h.get_cell_style(x + 6, y).unwrap();
        assert_ne!(after.fg, Some(Color::Rgb(0, 200, 0)));
        assert!(!after.add_modifier.contains(Modifier::BOLD));

        // The third row is past the block's two lines: a virtual line.
        let (x, y) = h.find_text_on_screen("BLUE").unwrap();
        assert_eq!(h.get_cell_style(x, y).unwrap().bg, Some(Color::Blue));
    }

    /// In dual mode the wheel over the preview scrolls it a row a notch,
    /// through a drawing as through text, and the frames that follow leave it
    /// there. The drawing's rows, framed to the narrow preview, used to count
    /// as two rows each in the preview's row index (wrapped at the source
    /// pane's gutter-narrowed width) while the preview drew one, so a notch
    /// through them moved nothing on screen. And a preview scrolled between
    /// two of the source's positions was pulled back to one of them by the
    /// second frame after the notch, when the focused source pane drove the
    /// sync again though neither pane had moved.
    #[test]
    fn the_wheel_scrolls_a_dual_preview_a_row_a_notch_through_a_drawing() {
        let tools = tempfile::TempDir::new().unwrap();
        let tall = stub(
            tools.path(),
            "stub-tall",
            r#"for i in 1 2 3 4 5 6 7 8; do printf 'ROW %s\n' $i; done"#,
        );
        let mut md = String::from("# Doc\n\nBefore.\n\n```mermaid\ngraph TD\n    A --> B\n```\n\n");
        for i in 0..60 {
            md.push_str(&format!("After {i}\n\n"));
        }
        let (mut h, _tmp) = harness_with_renderers(
            &md,
            serde_json::json!({ "mermaid": { "command": tall, "args": ["{file}"] } }),
        );
        h.editor_mut().config_mut().editor.mouse_wheel_scroll_lines = 1;
        run(&mut h, "Markdown: Source and Rendered Side by Side");
        h.wait_until(|h| screen_has(h, "ROW 8")).unwrap();

        // The preview is the right half; its first text row is screen row 2.
        let half = (WIDTH / 2) as usize;
        let preview_top = |h: &EditorTestHarness| -> String {
            let screen = h.screen_to_string();
            let row: String = screen.lines().nth(2).unwrap().chars().skip(half).collect();
            row.replace(['▌', '│'], " ").trim().to_string()
        };
        let mut tops = Vec::new();
        for _ in 0..16 {
            h.mouse_scroll_down(WIDTH - 20, 15).unwrap();
            // Frames with nothing new to draw, as a redraw or an idle tick
            // brings: they must not move either pane.
            for _ in 0..3 {
                h.render().unwrap();
            }
            tops.push(preview_top(&h));
        }
        let drawing: Vec<&str> = tops
            .iter()
            .map(String::as_str)
            .filter(|t| t.starts_with("ROW "))
            .collect();
        assert_eq!(
            drawing,
            (1..=8).map(|i| format!("ROW {i}")).collect::<Vec<_>>(),
            "each notch should bring the next row of the drawing to the top: {tops:?}"
        );
    }

    /// In dual mode, a drawing that arrives inside the window — the tool
    /// answering after the panes were synced — lines the preview up with the
    /// source again on the frames that follow, as the source's scroll would
    /// have. Once leaving the pair alone on a frame where neither pane moved,
    /// the sync kept the preview where the old layout put it: a wheel notch and
    /// a notch back then moved it somewhere else, not back to where it stood.
    #[test]
    fn a_drawing_arriving_in_a_dual_view_lines_the_panes_up_again() {
        // The tool draws only once the test says so — by creating `go` — so
        // the drawing lands after the panes have been placed and synced, as a
        // slow tool's does, with no clock in the test.
        let tools = tempfile::TempDir::new().unwrap();
        let go = tools.path().join("go");
        let slow = stub(
            tools.path(),
            "stub-slow",
            r#"while [ ! -e "$2" ]; do sleep 0.05; done
for i in $(seq 1 14); do printf 'ROW %s\n' $i; done"#,
        );
        let mut md = String::from("# Doc\n\n");
        for i in 0..40 {
            md.push_str(&format!("Pre {i}\n\n"));
        }
        md.push_str("```mermaid\ngraph TD\n    A --> B\n```\n\n");
        for i in 0..40 {
            md.push_str(&format!("After {i}\n\n"));
        }
        let (mut h, _tmp) = harness_with_renderers(
            &md,
            serde_json::json!({
                "mermaid": { "command": slow, "args": ["{file}", go.to_string_lossy()] }
            }),
        );
        // A notch a line, delivered whole: a notch of several lines is walked
        // out over the following frames by the clock, so where the panes
        // stood when the screen was read would depend on the machine's speed.
        h.editor_mut().config_mut().editor.mouse_wheel_scroll_lines = 1;
        run(&mut h, "Markdown: Source and Rendered Side by Side");
        h.wait_until(|h| screen_has(h, "Pre 0")).unwrap();

        // Wheel the source until the block's fence is in its upper part.
        let half = (WIDTH / 2) as usize;
        let left_row_of = |h: &EditorTestHarness, text: &str| -> Option<usize> {
            h.screen_to_string()
                .lines()
                .position(|l| l.chars().take(half).collect::<String>().contains(text))
        };
        for _ in 0..120 {
            if left_row_of(&h, "```mermaid").is_some_and(|r| (4..12).contains(&r)) {
                break;
            }
            h.mouse_scroll_down(10, 15).unwrap();
        }
        assert!(left_row_of(&h, "```mermaid").is_some_and(|r| (4..12).contains(&r)));
        assert!(
            !screen_has(&h, "ROW 1"),
            "the drawing must not be in before the panes are placed"
        );
        // Now the drawing arrives, taller than the source block.
        std::fs::write(&go, "").unwrap();
        h.wait_until(|h| screen_has(h, "ROW 14")).unwrap();
        for _ in 0..3 {
            h.render().unwrap();
        }
        let before = h.screen_to_string();

        h.mouse_scroll_down(10, 15).unwrap();
        h.mouse_scroll_up(10, 15).unwrap();
        for _ in 0..3 {
            h.render().unwrap();
        }
        assert_eq!(
            h.screen_to_string(),
            before,
            "a notch down and back up should leave both panes where they were"
        );
    }

    /// A compose pane wide enough to keep a desk margin draws its gutter in
    /// the margin, not across the text: the wheel steps a row a notch through
    /// a drawing there as well, the row index counting the page's own width.
    #[test]
    fn the_wheel_scrolls_a_wide_compose_pane_a_row_a_notch_through_a_drawing() {
        let tools = tempfile::TempDir::new().unwrap();
        let tall = stub(
            tools.path(),
            "stub-tall",
            r#"for i in 1 2 3 4 5 6 7 8; do printf 'ROW %s\n' $i; done"#,
        );
        let mut md = String::from("# Doc\n\nBefore.\n\n```mermaid\ngraph TD\n    A --> B\n```\n\n");
        for i in 0..60 {
            md.push_str(&format!("After {i}\n\n"));
        }
        let (mut h, _tmp) = harness_with_renderers(
            &md,
            serde_json::json!({ "mermaid": { "command": tall, "args": ["{file}"] } }),
        );
        h.editor_mut().config_mut().editor.mouse_wheel_scroll_lines = 1;
        run(&mut h, "Markdown: Rendered View");
        h.wait_until(|h| screen_has(h, "ROW 8")).unwrap();
        let top = |h: &EditorTestHarness| -> String {
            let screen = h.screen_to_string();
            let row = screen.lines().nth(2).unwrap().to_string();
            row.replace(['▌', '│'], " ").trim().to_string()
        };
        let mut tops = Vec::new();
        for _ in 0..16 {
            h.mouse_scroll_down(WIDTH / 2, 15).unwrap();
            for _ in 0..3 {
                h.render().unwrap();
            }
            tops.push(top(&h));
        }
        let drawing: Vec<&str> = tops
            .iter()
            .map(String::as_str)
            .filter(|t| t.starts_with("ROW "))
            .collect();
        assert_eq!(
            drawing,
            (1..=8).map(|i| format!("ROW {i}")).collect::<Vec<_>>(),
            "each notch should bring the next row of the drawing to the top: {tops:?}"
        );
    }

    /// In dual mode the wheel scrolls the pane under the pointer: over the
    /// source, a line a notch (the preview following it), whichever pane has
    /// the keyboard.
    #[test]
    fn the_wheel_over_a_dual_views_source_scrolls_the_source() {
        let tools = tempfile::TempDir::new().unwrap();
        let tall = stub(
            tools.path(),
            "stub-tall",
            r#"for i in 1 2 3 4 5 6 7 8; do printf 'ROW %s\n' $i; done"#,
        );
        let mut md = String::from("# Doc\n\nBefore.\n\n```mermaid\ngraph TD\n    A --> B\n```\n\n");
        for i in 0..60 {
            md.push_str(&format!("After {i}\n\n"));
        }
        let (mut h, _tmp) = harness_with_renderers(
            &md,
            serde_json::json!({ "mermaid": { "command": tall, "args": ["{file}"] } }),
        );
        h.editor_mut().config_mut().editor.mouse_wheel_scroll_lines = 1;
        run(&mut h, "Markdown: Source and Rendered Side by Side");
        h.wait_until(|h| screen_has(h, "ROW 8")).unwrap();
        // The source's top line, read off its gutter.
        let half = (WIDTH / 2) as usize;
        let source_top = |h: &EditorTestHarness| -> usize {
            let screen = h.screen_to_string();
            let row: String = screen.lines().nth(2).unwrap().chars().take(half).collect();
            // The number before the gutter's `│`; a fold arrow may sit by it.
            let gutter = row.split('│').next().unwrap();
            gutter
                .chars()
                .filter(char::is_ascii_digit)
                .collect::<String>()
                .parse()
                .unwrap_or_else(|_| panic!("no line number in {row:?}"))
        };
        let start = source_top(&h);
        for notch in 1..=20 {
            h.mouse_scroll_down(10, 15).unwrap();
            for _ in 0..3 {
                h.render().unwrap();
            }
            assert_eq!(
                source_top(&h),
                start + notch,
                "notch {notch} over the source"
            );
        }
        for notch in 1..=20 {
            h.mouse_scroll_up(10, 15).unwrap();
            for _ in 0..3 {
                h.render().unwrap();
            }
            assert_eq!(
                source_top(&h),
                start + 20 - notch,
                "notch {notch} up over the source"
            );
        }
    }

    /// After the wheel scrolled the preview, the source still follows its
    /// cursor: arrowing down past the bottom of the source scrolls it, and the
    /// preview with it. The preview leads the sync while it is the pane the
    /// user last scrolled, but a cursor the source must keep on screen moves
    /// the source, and the source leads again.
    #[test]
    fn the_source_follows_its_cursor_after_the_wheel_scrolled_the_preview() {
        let tools = tempfile::TempDir::new().unwrap();
        let tall = stub(
            tools.path(),
            "stub-tall",
            r#"for i in 1 2 3 4 5 6 7 8; do printf 'ROW %s\n' $i; done"#,
        );
        let mut md = String::from("# Doc\n\nBefore.\n\n```mermaid\ngraph TD\n    A --> B\n```\n\n");
        for i in 0..60 {
            md.push_str(&format!("After {i}\n\n"));
        }
        let (mut h, _tmp) = harness_with_renderers(
            &md,
            serde_json::json!({ "mermaid": { "command": tall, "args": ["{file}"] } }),
        );
        h.editor_mut().config_mut().editor.mouse_wheel_scroll_lines = 1;
        run(&mut h, "Markdown: Source and Rendered Side by Side");
        h.wait_until(|h| screen_has(h, "ROW 8")).unwrap();
        for _ in 0..5 {
            h.mouse_scroll_down(WIDTH - 20, 15).unwrap();
        }
        // Down through the source, the pane with the keyboard, well past
        // the bottom of its window.
        for _ in 0..80 {
            h.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        }
        h.render().unwrap();
        // The cursor is on line 81, between `After 35` and `After 36`; the
        // source shows it.
        let half = (WIDTH / 2) as usize;
        let screen = h.screen_to_string();
        let source_shows = screen.lines().any(|l| {
            l.chars()
                .take(half)
                .collect::<String>()
                .contains("After 36")
        });
        assert!(
            source_shows,
            "the source should show its cursor's line:\n{screen}"
        );
    }
}
