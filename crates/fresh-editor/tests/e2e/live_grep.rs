use crate::common::fixtures::TestFixture;
use crate::common::git_test_helper::git_command;
use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use fresh::input::commands::Suggestion;
use fresh::input::keybindings::Action;
use fresh::model::filesystem::Canonical;
use fresh::view::prompt::PromptType;
use std::fs;

/// End-to-end coverage of the git-grep provider path: in a real git
/// working tree the registry should select git-grep (priority 0),
/// shell out, parse the column-aware output, and surface results in
/// the floating overlay's title and result list.
#[test]
fn test_live_grep_git_grep_flow_finds_match_in_repo() {
    let git_check = std::process::Command::new("git").arg("--version").output();
    if git_check.is_err() || !git_check.as_ref().unwrap().status.success() {
        eprintln!("Skipping test: `git` is not installed or not in PATH");
        return;
    }

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();

    // Initialise a real git repo so `git rev-parse --is-inside-work-tree`
    // succeeds and `isAvailable` returns true for git-grep.
    let run_git = |args: &[&str]| {
        let out = git_command(&project_root).args(args).output().unwrap();
        assert!(
            out.status.success(),
            "git {:?} failed: {}",
            args,
            String::from_utf8_lossy(&out.stderr)
        );
    };
    run_git(&["init", "--quiet", "-b", "main"]);

    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let unique = "GIT_GREP_TOKEN_8a2e";
    let target_path = project_root.join("target.rs");
    fs::write(&target_path, format!("// {unique}\nfn target() {{}}\n")).unwrap();
    // git-grep only reports tracked files, so add + commit.
    run_git(&["add", "target.rs"]);
    run_git(&["commit", "--quiet", "-m", "seed"]);

    let start_file = project_root.join("start.txt");
    fs::write(&start_file, "start\n").unwrap();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();

    harness.open_file(&start_file).unwrap();
    harness.render().unwrap();

    // Open palette → invoke "Live Grep".
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    harness.type_text(unique).unwrap();

    // Two assertions in the rendered overlay:
    //   1. the result list contains target.rs (proves git-grep ran
    //      and parseGrepOutput parsed its `path:line:col:content`
    //      output).
    //   2. the overlay title carries the active provider name
    //      (proves git-grep — not a fallback — was selected).
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("target.rs") && s.contains("git-grep")
        })
        .unwrap();

    // No "⚠" — the error sentinel pushed by the Finder catch when
    // a provider throws. Its absence is the post-fix invariant.
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains('⚠'),
        "overlay must not show an error indicator on a successful search; got:\n{}",
        screen
    );

    // Pressing Enter should open the matched file at the unique line.
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains(unique))
        .unwrap();
    let content = harness.get_buffer_content().unwrap();
    assert!(
        content.contains(unique),
        "buffer must contain the matched marker after Enter; got: {content}"
    );
}

/// `file_explorer.custom_ignore_patterns` is the one list of what to leave
/// out, so Live Grep honours it like the file explorer and Quick Open do: a
/// tracked file under an ignored directory is not a result, while its
/// sibling outside it is.
#[test]
fn test_live_grep_leaves_out_custom_ignore_patterns() {
    let git_check = std::process::Command::new("git").arg("--version").output();
    if git_check.is_err() || !git_check.as_ref().unwrap().status.success() {
        eprintln!("Skipping test: `git` is not installed or not in PATH");
        return;
    }

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let run_git = |args: &[&str]| {
        let out = git_command(&project_root).args(args).output().unwrap();
        assert!(
            out.status.success(),
            "git {:?} failed: {}",
            args,
            String::from_utf8_lossy(&out.stderr)
        );
    };
    run_git(&["init", "--quiet", "-b", "main"]);

    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let unique = "CUSTOM_IGNORE_TOKEN_5c1d";
    fs::write(project_root.join("kept.rs"), format!("// {unique}\n")).unwrap();
    fs::create_dir(project_root.join("generated")).unwrap();
    fs::write(
        project_root.join("generated/dropped.rs"),
        format!("// {unique}\n"),
    )
    .unwrap();
    run_git(&["add", "kept.rs", "generated/dropped.rs"]);
    run_git(&["commit", "--quiet", "-m", "seed"]);

    let start_file = project_root.join("start.txt");
    fs::write(&start_file, "start\n").unwrap();

    let mut config = fresh::config::Config::default();
    config.file_explorer.custom_ignore_patterns = vec!["generated/".to_string()];
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(140, 30, config, project_root.clone())
            .unwrap();
    harness.open_file(&start_file).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    harness.type_text(unique).unwrap();

    // One provider call returns every file hit at once, so once `kept.rs`
    // is listed the ignored file would be too, were it searched.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("kept.rs") && s.contains("git-grep")
        })
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("dropped.rs"),
        "a file under a custom_ignore_patterns directory must not be a result; got:\n{screen}"
    );
}

/// The Buffers scope must find matches in *open* buffers, including
/// unmodified ones, when it is the only file-backed scope active. The
/// buffer scan is otherwise restricted to modified buffers (the disk grep
/// covers saved ones) — but with Files off, that restriction left a
/// buffers-only search finding nothing for content plainly in an open
/// buffer. This drives the real plugin path (no subprocess: the buffer
/// scan is `listBuffers` and the editor's `searchBuffer`).
#[test]
fn test_live_grep_buffers_scope_finds_unmodified_open_buffer() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();

    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let token = "BUF_SCOPE_TOKEN_7c1d";
    let target = project_root.join("notes.txt");
    fs::write(&target, format!("alpha\n{token} here\nomega\n")).unwrap();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    // Open the file but make no edits — it's an *unmodified* buffer.
    harness.open_file(&target).unwrap();
    harness.render().unwrap();

    // Open palette → invoke "Live Grep".
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep (Find").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();

    // Narrow to Buffers only: turn off Files (Alt+L) and Terminals (Alt+T),
    // leaving the default-on Buffers scope as the sole file-backed source.
    harness
        .send_key(KeyCode::Char('l'), KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    harness.type_text(token).unwrap();

    // The unmodified open buffer must surface in the result list. Assert on
    // the `path:line` tail (`notes.txt:2`) — the result label is
    // left-truncated when the (temp-dir) path is long, so the leading
    // `[buf]` source badge can scroll off-screen; the trailing
    // `<file>:<line>` stays visible and only ever appears in a result row.
    harness
        .wait_until(|h| h.screen_to_string().contains("notes.txt:2"))
        .unwrap();
}

/// Universal Search folds case by default, and its **Case** toggle is how
/// you say otherwise (issue #3212).
///
/// The overlay used to decide this by smart-case — case-insensitive unless
/// the query carried an uppercase letter — which is an unreachable setting:
/// searching `Foo` could never find `foo`. Here the query is capitalised and
/// the file spells the token in lower case, so the old rule would have found
/// nothing. Drives the Buffers scope, which the editor searches (no rg/grep
/// subprocess) and so is deterministic on any host.
#[test]
fn live_grep_folds_case_until_the_case_toggle_says_otherwise() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();

    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let target = project_root.join("notes.txt");
    fs::write(&target, "alpha\ncasetoken_9f1 here\ngamma\n").unwrap();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.open_file(&target).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep (Find").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();

    // The toolbar offers the toggle, and it starts off.
    let toolbar = harness.screen_to_string();
    assert!(
        toolbar.contains("[ ] Case"),
        "the Match row should offer an unchecked Case toggle; got:\n{toolbar}"
    );

    // Buffers only: drop Files (Alt+L) and Terminals (Alt+T).
    harness
        .send_key(KeyCode::Char('l'), KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    // A capitalised query finds the lowercase token, which smart-case
    // could not.
    harness.type_text("CaseToken_9f1").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("notes.txt:2"))
        .unwrap();

    // Alt+C turns matching case-sensitive, and the row goes away.
    //
    // Checked is `[v]` here, not `[x]`: this is a plugin widget toolbar
    // (`lib/widgets.ts`'s `toggle`), not the core search-options row the
    // find prompt draws. Waiting on the wrong glyph is a hang, not a
    // failure — the wait just never resolves.
    harness
        .send_key(KeyCode::Char('c'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains("[v] Case") && !screen.contains("notes.txt:2")
        })
        .unwrap();
}

/// The Live Grep preview pane must paint every occurrence of the query
/// using the search-match highlight colours, not merely park the (hidden)
/// cursor on it. Drives the deterministic Buffers scope (pure JS, no
/// subprocess) and asserts the previewed match's cells carry
/// `theme.search_match_bg`.
#[test]
fn test_live_grep_preview_highlights_query_matches() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();

    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let token = "HILITE_TOKEN_4f9b";
    let target = project_root.join("notes.txt");
    // Put the token a few lines in so the preview has surrounding context.
    fs::write(
        &target,
        format!("alpha\nbeta\ngamma\n{token} here\ndelta\nepsilon\n"),
    )
    .unwrap();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.open_file(&target).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep (Find").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();

    // Buffers only: drop Files (Alt+L) and Terminals (Alt+T).
    harness
        .send_key(KeyCode::Char('l'), KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness.render().unwrap();

    harness.type_text(token).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("notes.txt:4"))
        .unwrap();
    // Let the preview pane resize + center over a couple of frames.
    harness.render().unwrap();
    harness.render().unwrap();

    let search_bg = harness.editor().theme().search_match_bg;

    // Count screen cells whose glyph is a token character AND whose
    // background is the search-match colour. Only the preview highlight
    // paints that background, so any run of them is the highlighted match.
    let mut highlighted = 0usize;
    for y in 0..30u16 {
        for x in 0..140u16 {
            let symbol = harness.get_cell(x, y);
            let bg = harness.get_cell_style(x, y).and_then(|s| s.bg);
            if let Some(sym) = symbol {
                let is_token_char = sym
                    .chars()
                    .next()
                    .is_some_and(|c| c.is_ascii_alphanumeric() || c == '_');
                if is_token_char && bg == Some(search_bg) {
                    highlighted += 1;
                }
            }
        }
    }

    // Most of the token's cells must carry the highlight. (Not an exact
    // `== token.len()`: the cell under the preview's parked cursor can
    // render with the cursor style instead, and a glyph may clip at the
    // pane edge — neither changes that the match is clearly highlighted.)
    assert!(
        highlighted * 4 >= token.len() * 3,
        "preview should highlight the matched query with search_match_bg \
         (found {highlighted} highlighted token cells, expected >= {})",
        token.len()
    );
}

/// Opening a match (Enter in Live Grep → `openFile` → `goto_line_col` →
/// `Event::Recenter`) must scroll the visited buffer so the match is on
/// screen. In a wrapped document the recenter walked back `height/2`
/// *logical* lines, but each wraps into several visual rows, so the match
/// landed far below the viewport — invisible. This drives the exact
/// `goto_line_col` path the Enter handler uses; the unique token on the
/// target line must be visible after the jump.
#[test]
fn test_goto_match_in_wrapped_doc_keeps_match_visible() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();

    // Lines long enough to wrap several times at width 100, stacked above
    // the target so logical-line centering badly under-scrolls.
    let long = "lorem ipsum dolor sit amet ".repeat(12); // ~324 chars
    let token = "RECENTER_TARGET_z9";
    let mut content = String::new();
    for _ in 0..30 {
        content.push_str(&long);
        content.push('\n');
    }
    let target_line = 18; // 1-indexed; well inside the wrapped block
    let mut lines: Vec<String> = content.lines().map(|s| s.to_string()).collect();
    lines[target_line - 1] = format!("{token} on the target line");
    let file_body = lines.join("\n");

    let target = project_root.join("wrapped.txt");
    fs::write(&target, &file_body).unwrap();

    // Default config keeps line_wrap on (the condition for the bug).
    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.open_file(&target).unwrap();
    harness.render().unwrap();

    // Exactly what the Live Grep Enter handler does for a result.
    harness.editor_mut().goto_line_col(target_line, Some(1));
    harness.render().unwrap();

    assert!(
        harness.screen_to_string().contains(token),
        "after jumping to a match in a wrapped document the match must be \
         visible; screen was:\n{}",
        harness.screen_to_string()
    );
}

/// Test Live Grep plugin - basic search and preview functionality
#[test]
#[ignore = "flaky test - times out intermittently"]
fn test_live_grep_basic_search() {
    // Create a temporary project directory
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();

    // Create plugins directory and copy the live_grep plugin
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();

    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    // Create test files with searchable content
    let file1_content = "fn main() {\n    println!(\"Hello, world!\");\n}\n";
    let file2_content = "fn helper() {\n    println!(\"Helper function\");\n}\n";
    let file3_content = "// This file contains UNIQUE_MARKER for testing\nlet x = 42;\n";

    fs::write(project_root.join("main.rs"), file1_content).unwrap();
    fs::write(project_root.join("helper.rs"), file2_content).unwrap();
    fs::write(project_root.join("test.rs"), file3_content).unwrap();

    // Create a file to open initially
    let fixture = TestFixture::new("initial.txt", "Initial file content\n").unwrap();

    // Create harness with the project directory (so plugins load)
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(100, 30, Default::default(), project_root)
            .unwrap();

    // Open the initial file
    harness.open_file(&fixture.path).unwrap();
    harness.render().unwrap();

    // Open command palette and find Live Grep
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();

    harness.type_text("Live Grep").unwrap();

    // Wait for Live Grep to appear in palette (plugin loaded)
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("Live Grep") || s.contains("Find in Files")
        })
        .unwrap();

    // Execute the command
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Now we should be in the live grep prompt
    // Type a search query
    harness.type_text("UNIQUE_MARKER").unwrap();

    // Wait for search results to appear
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("test.rs") || s.contains("UNIQUE_MARKER")
        })
        .unwrap();

    // Press Escape to cancel
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    // Verify we're back to normal state
    let final_screen = harness.screen_to_string();
    assert!(
        final_screen.contains("Initial file content")
            || final_screen.contains("Live grep cancelled"),
        "Should return to normal state after ESC. Got:\n{}",
        final_screen
    );
}

/// Test Live Grep - selecting a result opens the file
#[test]
#[ignore = "flaky test - times out intermittently"]
fn test_live_grep_select_result() {
    // Create harness with temp project directory
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(100, 30, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create plugins directory and copy the live_grep plugin
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();

    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    // Create a test file with unique content
    let target_content = "// TARGET_FILE\nfn target_function() {\n    let result = 123;\n}\n";
    fs::write(project_root.join("target.rs"), target_content).unwrap();

    // Create initial file in project dir
    let start_file = project_root.join("start.txt");
    fs::write(&start_file, "Starting point\n").unwrap();

    harness.open_file(&start_file).unwrap();
    harness.render().unwrap();

    // Start Live Grep via command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();

    // Wait for Live Grep command to appear (plugin loaded)
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Search for the target
    harness.type_text("TARGET_FILE").unwrap();

    // Wait for results to appear
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("target.rs") || s.contains("TARGET_FILE")
        })
        .unwrap();

    // Press Enter to select the result
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for target file to open
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("TARGET_FILE") || s.contains("target_function")
        })
        .unwrap();
}

/// Test Live Grep - preview split appears and closes on ESC
#[test]
#[ignore = "flaky test - times out intermittently"]
fn test_live_grep_preview_split() {
    // Create harness with temp project directory
    let mut harness =
        EditorTestHarness::with_temp_project_and_config(120, 30, Default::default()).unwrap();
    let project_root = harness.project_dir().unwrap();

    // Create plugins directory and copy the live_grep plugin
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();

    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    // Create a test file with content to search
    let search_content = "PREVIEW_TEST_CONTENT\nLine 2\nLine 3\nLine 4\nLine 5\n";
    fs::write(project_root.join("preview_test.txt"), search_content).unwrap();

    // Create initial file in project dir
    let main_file = project_root.join("main.txt");
    fs::write(&main_file, "Main file\n").unwrap();

    harness.open_file(&main_file).unwrap();
    harness.render().unwrap();

    // Start Live Grep via command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();

    // Wait for Live Grep command to appear (plugin loaded)
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Search for content
    harness.type_text("PREVIEW_TEST").unwrap();

    // Wait for preview split to appear
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("*Preview*") || s.contains("PREVIEW_TEST_CONTENT")
        })
        .unwrap();

    // Press ESC to cancel
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();

    // Wait for preview split to close
    harness
        .wait_until(|h| !h.screen_to_string().contains("*Preview*"))
        .unwrap();
}

/// Test Live Grep - input is preserved when navigating results
#[test]
fn test_live_grep_input_preserved() {
    // Create a temporary project directory
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();

    // Create plugins directory and copy the live_grep plugin
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();

    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    // Create multiple files with matching content
    for i in 1..=5 {
        let content = format!("MULTI_MATCH line in file {}\n", i);
        fs::write(project_root.join(format!("file{}.txt", i)), content).unwrap();
    }

    // Create initial file
    let fixture = TestFixture::new("start.txt", "Start\n").unwrap();

    // Create harness
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(100, 30, Default::default(), project_root)
            .unwrap();

    harness.open_file(&fixture.path).unwrap();
    harness.render().unwrap();

    // Start Live Grep via command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();

    // Wait for Live Grep command to appear (plugin loaded)
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Type search query
    harness.type_text("MULTI_MATCH").unwrap();

    // Wait for results to appear
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("file1.txt") || s.contains("MULTI_MATCH")
        })
        .unwrap();

    // Navigate down through results
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();

    let screen_after_nav = harness.screen_to_string();
    println!("Screen after navigation:\n{}", screen_after_nav);

    // The prompt should still show "MULTI_MATCH" (input preserved)
    // This verifies our fix that plugin prompts don't overwrite input on navigation
    assert!(
        screen_after_nav.contains("MULTI_MATCH"),
        "Search input should be preserved when navigating results. Got:\n{}",
        screen_after_nav
    );

    // Clean up
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
}

/// Test Live Grep searches in the working directory, not the process current directory
///
/// This test verifies that when the editor's working directory is set to a path
/// different from the process's current directory, Live Grep searches in the
/// working directory (where the user's project is) rather than where fresh was launched.
#[test]
fn test_live_grep_uses_working_dir() {
    // Check if ripgrep is available (required by live_grep plugin)
    let rg_check = std::process::Command::new("rg").arg("--version").output();

    if rg_check.is_err() || !rg_check.as_ref().unwrap().status.success() {
        eprintln!("Skipping test: ripgrep (rg) is not installed or not in PATH");
        eprintln!("Live Grep plugin requires ripgrep to function");
        return;
    }

    // Create a temporary project directory - this will be our working_dir
    // It is intentionally different from std::env::current_dir()
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();

    // Create plugins directory and copy the live_grep plugin
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();

    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    // Create a test file with a unique marker that only exists in our temp project
    // This marker should NOT exist in the fresh repo's actual directory
    let unique_marker = "WORKDIR_TEST_UNIQUE_7f3a9b2c";
    let test_content = format!(
        "// This file contains {}\n// It should be found by live grep\nlet x = 42;\n",
        unique_marker
    );
    fs::write(project_root.join("workdir_test.rs"), test_content).unwrap();

    // Create initial file in project dir
    let start_file = project_root.join("start.txt");
    fs::write(&start_file, "Starting point for workdir test\n").unwrap();

    // Create harness with working_dir set to project_root
    // This is the key: working_dir != current_dir()
    let mut harness =
        EditorTestHarness::with_config_and_working_dir(100, 30, Default::default(), project_root)
            .unwrap();

    harness.open_file(&start_file).unwrap();
    harness.render().unwrap();

    // Start Live Grep via command palette
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();

    // Wait for Live Grep command to appear (plugin loaded)
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();

    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();

    // Search for our unique marker
    harness.type_text(unique_marker).unwrap();

    // Wait for results - should find our file in the working directory
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("workdir_test.rs")
        })
        .unwrap();

    // Verify the result is from our working directory
    harness.assert_screen_contains("workdir_test.rs");

    // Press Enter to open the file at the match location
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Wait for the file to open - look for the unique marker in the screen
    // (it will appear in the editor content area once the file is loaded)
    harness
        .wait_until(|h| {
            let screen = h.screen_to_string();
            screen.contains(unique_marker)
        })
        .unwrap();

    // Verify the buffer content is from our working directory
    let content = harness.get_buffer_content().unwrap();
    assert!(
        content.contains(unique_marker),
        "Buffer should contain the unique marker from working_dir. Got: {}",
        content
    );

    // Verify we're on line 1 (where the marker is)
    // The status bar format is "Ln X, Col Y" (1-indexed)
    let status_bar = harness.get_status_bar();
    assert!(
        status_bar.contains("Ln 1"),
        "Cursor should be on line 1 (the match line). Status bar: {}",
        status_bar
    );
}

/// Resume runs the *same* flow as a fresh Live Grep (via the plugin's
/// `resume_live_grep`), seeded with the last query — it no longer builds a
/// bespoke core overlay. In this minimal harness no plugins are loaded, so
/// Resume opens no prompt; that absence is the regression guard against the
/// old core path.
#[test]
fn test_resume_live_grep_routes_through_plugin() {
    let mut harness = EditorTestHarness::new(80, 24).unwrap();

    harness
        .editor_mut()
        .dispatch_action_for_tests(Action::ResumeLiveGrep);
    assert_eq!(
        harness.editor().prompt_input(),
        None,
        "Resume must route through the plugin flow, not open a core overlay \
         (no plugins loaded here, so no prompt opens)"
    );
}

/// Regression test: opening the Utility Dock when a side-by-side
/// (vertical) split already exists must place the dock as a sibling
/// of the *root*, so it spans the full width below both panes — not
/// nested under whichever pane was focused.
///
/// Pre-fix the dock-creation site used `split_active_positioned`,
/// which split the active leaf and produced a tree like
/// `Vertical(left, Horizontal(right, dock))` — visually the dock
/// appeared only under the right pane. Post-fix, `split_root_positioned`
/// produces `Horizontal(Vertical(left, right), dock)` so the dock
/// spans the full editor width.
#[test]
fn test_open_terminal_in_dock_spans_full_width_with_existing_vsplit() {
    use fresh::view::split::SplitNode;
    use fresh_core::SplitDirection;

    let mut harness = EditorTestHarness::new(120, 40).unwrap();
    // Set up: vertical (side-by-side) split.
    harness.editor_mut().split_pane_vertical();
    {
        let sm = harness.editor().split_manager_for_tests();
        assert!(
            matches!(
                sm.root(),
                SplitNode::Split {
                    direction: SplitDirection::Vertical,
                    ..
                }
            ),
            "precondition: root must be a Vertical Split, got {:?}",
            sm.root()
        );
        assert_eq!(sm.root().count_leaves(), 2);
    }

    // Act: open the dock. Action::OpenTerminalInDock spawns a
    // terminal after creating the dock leaf; the terminal spawn is
    // best-effort in the harness but the split-tree mutation runs
    // synchronously before it, which is what we care about here.
    harness
        .editor_mut()
        .dispatch_action_for_tests(Action::OpenTerminalInDock);

    // Assert: root is now a Horizontal Split whose first child is
    // the original Vertical split (the two side-by-side editor
    // panes) and whose second child is the dock leaf.
    let sm = harness.editor().split_manager_for_tests();
    match sm.root() {
        SplitNode::Split {
            direction: SplitDirection::Horizontal,
            first,
            ..
        } => {
            assert!(
                matches!(
                    first.as_ref(),
                    SplitNode::Split {
                        direction: SplitDirection::Vertical,
                        ..
                    }
                ),
                "first child of root must be the original Vertical split — pre-fix \
                 the dock got nested under the active pane, leaving the root as the \
                 original Vertical and the dock as a child of one of its leaves. Got {:?}",
                first
            );
        }
        other => panic!(
            "root must be a Horizontal Split after dock creation, got {:?}",
            other
        ),
    }
    assert_eq!(
        sm.root().count_leaves(),
        3,
        "expected 3 leaves (left, right, dock); got tree: {:?}",
        sm.root()
    );
}

/// Regression test: a freshly-created Utility Dock must contain only
/// the buffer that triggered its creation (the terminal). Pre-fix
/// the dock was seeded with the user's previously-active buffer as a
/// placeholder, and `open_terminal()` then added the terminal as a
/// second tab — leaving a phantom tab for whatever the user had been
/// editing alongside the terminal in the dock.
#[test]
fn test_open_terminal_in_dock_has_only_terminal_tab() {
    use fresh::view::split::SplitRole;

    let mut harness = EditorTestHarness::new(120, 40).unwrap();
    let initial_buffer = harness.editor().active_buffer();

    harness
        .editor_mut()
        .dispatch_action_for_tests(Action::OpenTerminalInDock);

    let sm = harness.editor().split_manager_for_tests();
    let dock_leaf = sm
        .find_leaf_by_role(SplitRole::UtilityDock)
        .expect("dock leaf must be created by OpenTerminalInDock");
    let view_state = harness
        .editor()
        .split_view_state_for_tests(dock_leaf)
        .expect("dock leaf must have a SplitViewState");
    let tabs: Vec<_> = view_state.buffer_tab_ids_vec();

    assert_eq!(
        tabs.len(),
        1,
        "fresh dock must contain exactly one tab (the terminal); got {:?}",
        tabs
    );
    assert_ne!(
        tabs[0], initial_buffer,
        "the single tab must NOT be the user's previously-active buffer — \
         pre-fix the dock was seeded with that buffer as a placeholder."
    );
    // The lone tab is the terminal: the leaf's buffer_id and the
    // editor's active_buffer should both point at it (open_terminal
    // sets terminal mode and makes the terminal active).
    let leaf_buffer = sm.get_buffer_id(dock_leaf.into()).expect("leaf has buffer");
    assert_eq!(tabs[0], leaf_buffer);
}

// ===================================================================
// Floating-overlay preview / input bug reproductions
//
// These exercise the centred Live Grep overlay (issue #1796): the
// filter input box and the right-hand preview pane.
//
// They deliberately do NOT drive the async grep backend (ripgrep / git
// grep): the live search path is debounced + spawns a subprocess and is
// known to time out intermittently under the test harness (see the
// `#[ignore = "flaky test"]` tags on the search-driven tests above).
// Instead they open the overlay and seed the result list directly — the
// same pattern the Resume tests use — then drive real keyboard events
// and assert only on rendered screen output. This keeps the preview /
// input behaviour under test deterministic and decoupled from grep.
// ===================================================================

/// Open the editor in a fresh temp project containing `files`, then
/// launch the Live Grep floating overlay (issue #1796). The overlay is
/// wide enough (200 cols) that the right-hand preview pane is shown.
/// Returns the harness plus the `TempDir` guard — keep it alive.
fn open_live_grep_overlay(
    files: &[(&str, &str)],
    config: fresh::config::Config,
) -> (EditorTestHarness, tempfile::TempDir) {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    for (name, content) in files {
        fs::write(project_root.join(name), content).unwrap();
    }
    let start_file = project_root.join("start.txt");
    fs::write(&start_file, "start\n").unwrap();

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(200, 44, config, project_root).unwrap();
    harness.open_file(&start_file).unwrap();
    harness.render().unwrap();

    harness
        .editor_mut()
        .start_prompt("Live grep: ".to_string(), PromptType::LiveGrep);
    // The `floatingOverlay` flag is what triggers the preview-pane layout
    // and `prepare_overlay_preview`; the plugin sets it at runtime, so we
    // set it directly here.
    harness.editor_mut().prompt_mut().unwrap().overlay = true;
    harness.render().unwrap();

    (harness, temp_dir)
}

/// Seed the overlay's result list with `labels` (each a parseable
/// `path:line` string, resolved against the working dir) and select
/// `selected`. Mirrors the streamed-results shape the Finder produces.
fn seed_overlay_results(harness: &mut EditorTestHarness, labels: &[&str], selected: Option<usize>) {
    let prompt = harness.editor_mut().prompt_mut().unwrap();
    prompt.suggestions = labels
        .iter()
        .map(|l| Suggestion::new(l.to_string(), l.to_string()))
        .collect::<Vec<_>>()
        .into();
    prompt.select_suggestion(selected);
}

/// Issue #1: undo/redo must operate on the filter input box, not the
/// underlying buffer. Pre-fix, Ctrl+Z/Ctrl+Y returned `Ignored` from the
/// prompt input handler and fell through to the global buffer
/// undo/redo, so the typed query was never reverted/restored.
#[test]
fn test_live_grep_input_undo_redo() {
    let (mut harness, _tmp) = open_live_grep_overlay(&[], Default::default());

    harness.type_text("ZQXJV").unwrap();
    harness.render().unwrap();
    assert!(
        harness.screen_to_string().contains("Live grep: [ZQXJV"),
        "input box should show the typed query; got:\n{}",
        harness.screen_to_string()
    );

    // Undo must revert the typed input.
    harness
        .send_key(KeyCode::Char('z'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    assert!(
        !harness.screen_to_string().contains("ZQXJV"),
        "Ctrl+Z must undo the input edit; pre-fix it fell through to the \
         buffer's undo and left the query untouched. Screen:\n{}",
        harness.screen_to_string()
    );

    // Redo must restore it.
    harness
        .send_key(KeyCode::Char('y'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    assert!(
        harness.screen_to_string().contains("ZQXJV"),
        "Ctrl+Y must redo the input edit. Screen:\n{}",
        harness.screen_to_string()
    );
}

/// Issue #2: when the query stops matching anything (result list goes
/// empty), the preview pane must clear too. Pre-fix,
/// `prepare_overlay_preview` early-returned without dropping the stale
/// `overlay_preview_state`, so the previous match's file content kept
/// rendering in the preview.
#[test]
fn test_live_grep_preview_clears_when_no_matches() {
    // PREVIEWMARKERAAA sits on a context line, so it only ever appears in
    // the preview pane — the result-list label is the parseable
    // `path:line`, never the file's contents.
    let files = &[("aaa.txt", "PREVIEWMARKERAAA\nmatch line here\n")];
    let (mut harness, _tmp) = open_live_grep_overlay(files, Default::default());

    seed_overlay_results(&mut harness, &["aaa.txt:2"], Some(0));
    harness.render().unwrap();
    assert!(
        harness.screen_to_string().contains("PREVIEWMARKERAAA"),
        "preview should show the selected file's context; got:\n{}",
        harness.screen_to_string()
    );

    // Query now matches nothing: the result list clears.
    seed_overlay_results(&mut harness, &[], None);
    harness.render().unwrap();
    assert!(
        !harness.screen_to_string().contains("PREVIEWMARKERAAA"),
        "preview must clear when there are no results; pre-fix the stale \
         match content kept rendering. Screen:\n{}",
        harness.screen_to_string()
    );
}

/// Issue #3: navigating between results in *different* files must update
/// the preview to the newly-selected file. Pre-fix, the buffer switch
/// updated the preview view-state but not `OverlayPreviewState.buffer_id`,
/// so the renderer drew the previous file's text at the new file's scroll
/// offset (wrong content, or blank past EOF).
#[test]
fn test_live_grep_preview_follows_selection_across_files() {
    // Each file has a unique context marker on line 1; the marker only
    // appears in the preview pane.
    let files = &[
        ("aaa.txt", "PREVIEWMARKERAAA\nmatch in aaa\n"),
        ("bbb.txt", "PREVIEWMARKERBBB\nmatch in bbb\n"),
    ];
    let (mut harness, _tmp) = open_live_grep_overlay(files, Default::default());

    seed_overlay_results(&mut harness, &["aaa.txt:2", "bbb.txt:2"], Some(0));
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("PREVIEWMARKERAAA") && !screen.contains("PREVIEWMARKERBBB"),
        "preview should start on aaa.txt; got:\n{screen}"
    );

    // Arrow-key down to the second result (bbb.txt).
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    assert!(
        harness.screen_to_string().contains("PREVIEWMARKERBBB"),
        "preview must follow the selection to bbb.txt; pre-fix it rendered \
         aaa.txt's buffer at bbb.txt's scroll offset (wrong content or \
         blank). Screen:\n{}",
        harness.screen_to_string()
    );
}

/// Issue #4: the preview must wrap long lines so the full match context
/// is visible, rather than horizontally scrolling and pushing earlier
/// parts of the line off-screen. A marker near the middle of a very long
/// line and the token near its end must both be visible at once. The
/// global `line_wrap` is disabled so the bug is exercised: the preview
/// must wrap regardless, since it has no horizontal scroll affordance.
#[test]
fn test_live_grep_preview_wraps_long_lines() {
    // One very long line: padding, MIDMARKERWORD (~col 70), more padding,
    // ENDMATCHWORD (~col 185). Both markers are far past the preview's
    // visible width, so only wrapping can show them together.
    let long_line = format!(
        "{} MIDMARKERWORD {} ENDMATCHWORD\n",
        "x".repeat(70),
        "y".repeat(100)
    );
    let files = &[("long.txt", long_line.as_str())];
    let mut config = fresh::config::Config::default();
    config.editor.line_wrap = false;
    let (mut harness, _tmp) = open_live_grep_overlay(files, config);

    seed_overlay_results(&mut harness, &["long.txt:1"], Some(0));
    harness.render().unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("MIDMARKERWORD") && screen.contains("ENDMATCHWORD"),
        "preview must wrap the long match line so both the mid-line marker \
         and the end token are visible; without wrapping the start scrolls \
         off. Screen:\n{screen}"
    );
}

/// A result in no file (a line on a terminal's screen) carries its index as
/// its `value`: nothing is previewed for it, rather than its label being
/// parsed as a path, which opened a buffer for a file that isn't there
/// (issue #3645). The label here does name a real file, so a fallback to it
/// would show that file's marker.
#[test]
fn test_live_grep_previews_nothing_for_a_result_in_no_file() {
    let files = &[("scrollback.txt", "TERMPREVIEWMARKER\nmatch line here\n")];
    let (mut harness, _tmp) = open_live_grep_overlay(files, Default::default());
    {
        let prompt = harness.editor_mut().prompt_mut().unwrap();
        prompt.suggestions =
            vec![Suggestion::new("0", "scrollback.txt:1".to_string()).with_value("0".to_string())]
                .into();
        prompt.select_suggestion(Some(0));
    }
    harness.render().unwrap();
    assert!(
        !harness.screen_to_string().contains("TERMPREVIEWMARKER"),
        "a result whose value is no location must preview nothing. Screen:\n{}",
        harness.screen_to_string()
    );
}

/// Issue #5: non-file scopes (terminals, diagnostics, buffers) carry a
/// source badge in the result-list label — e.g. `[term] …` — which makes
/// the label unparseable as a `path:line:col`. The authoritative location
/// lives in the suggestion's `value`. The overlay preview must use `value`,
/// not the user-facing label; pre-fix it parsed the badge-prefixed label,
/// resolved a bogus path, and rendered an empty preview for terminal-only
/// results.
#[test]
fn test_live_grep_preview_uses_value_not_badged_label() {
    // The real backing file the preview should load. Its context marker
    // only ever appears in the preview pane.
    let files = &[("scrollback.txt", "TERMPREVIEWMARKER\nmatch line here\n")];
    let (mut harness, _tmp) = open_live_grep_overlay(files, Default::default());

    // Mirror a terminal-scope suggestion: the label is badge-prefixed (so
    // parsing it as a path fails / points nowhere), while `value` holds the
    // authoritative relative path:line:col.
    {
        let prompt = harness.editor_mut().prompt_mut().unwrap();
        prompt.suggestions = vec![Suggestion::new(
            "term:scrollback.txt:2:1",
            "[term] not-a-real-file.txt:1".to_string(),
        )
        .with_value("scrollback.txt:2:1".to_string())]
        .into();
        prompt.select_suggestion(Some(0));
    }
    harness.render().unwrap();

    assert!(
        harness.screen_to_string().contains("TERMPREVIEWMARKER"),
        "preview must load the file named by the suggestion's `value`, not \
         the badge-prefixed label; pre-fix it parsed `[term] …` into a bogus \
         path and rendered an empty preview. Screen:\n{}",
        harness.screen_to_string()
    );
}

/// The floating-overlay search prompt must be **mouse-modal**: clicks on its
/// chrome (input row, toolbar, separator, empty body) — and right-clicks and
/// double-clicks — must never reach the buffer behind it and move its cursor.
/// Regression guard for the §12 full-width header band (which sits over the
/// buffer) and the toolbar controls.
#[test]
fn test_live_grep_overlay_is_mouse_modal() {
    use crossterm::event::{MouseButton, MouseEvent, MouseEventKind};

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    // A tall, multi-line file so a leaked click would visibly move the cursor.
    let file = project_root.join("buf.txt");
    let body = (0..40)
        .map(|i| format!("line {i} with some words here"))
        .collect::<Vec<_>>()
        .join("\n");
    fs::write(&file, body).unwrap();

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(100, 30, Default::default(), project_root)
            .unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    // Buffer cursor starts at offset 0.
    let before = harness.cursor_position();
    assert_eq!(before, 0);

    // Open the Live Grep overlay via the command palette.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    assert!(
        harness.screen_to_string().contains("Search "),
        "Live Grep overlay should be open; screen:\n{}",
        harness.screen_to_string()
    );

    // Overlay is 80%×80% centred in 100×30 → x∈[10,90), y∈[3,27). Click on the
    // input row (y=3), the toolbar row (y=4), the separator (y=5) and the body
    // (y=15) — all over the buffer behind the overlay.
    let click = |h: &mut EditorTestHarness, col: u16, row: u16| {
        h.mouse_click(col, row).unwrap();
    };
    for (col, row) in [(50u16, 3u16), (50, 4), (50, 5), (40, 15)] {
        click(&mut harness, col, row);
        assert_eq!(
            harness.cursor_position(),
            before,
            "left-click at ({col},{row}) leaked to the buffer and moved its cursor"
        );
    }

    // Right-click (would otherwise open a context menu / theme popup).
    harness
        .send_mouse(MouseEvent {
            kind: MouseEventKind::Down(MouseButton::Right),
            column: 50,
            row: 4,
            modifiers: KeyModifiers::empty(),
        })
        .unwrap();
    assert_eq!(
        harness.cursor_position(),
        before,
        "right-click leaked to the buffer"
    );

    // Double-click (two rapid left presses at the same spot).
    for _ in 0..2 {
        harness
            .send_mouse(MouseEvent {
                kind: MouseEventKind::Down(MouseButton::Left),
                column: 40,
                row: 15,
                modifiers: KeyModifiers::empty(),
            })
            .unwrap();
    }
    assert_eq!(
        harness.cursor_position(),
        before,
        "double-click leaked to the buffer"
    );

    // The overlay stays up through all of it (no stray dismissal).
    assert!(
        harness.screen_to_string().contains("Search "),
        "overlay should still be open after the clicks"
    );
}

/// **The overlay toolbar is on the prompt's ring.** Tab moves the keyboard
/// from the query input onto the first scope toggle, Space flips it, and a
/// navigation key hands the keyboard back to the input along with itself —
/// the ring `handle_overlay_toolbar_key` used to walk by hand, now the tree's
/// one ring confined to the card (`prompt::keys_layer`, `overlay_prompt`).
///
/// Observed on the `Files` toggle's rendered background: it gains the focus
/// highlight when tabbed to, and reverts once Down moves the keyboard back
/// to the input.
#[test]
fn test_live_grep_toolbar_is_on_the_prompts_ring() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");
    let file = project_root.join("buf.txt");
    fs::write(&file, "hello world\n").unwrap();

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(120, 30, Default::default(), project_root)
            .unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    // The plugin sets the toolbar after the prompt opens; wait for the
    // described band to show its first row.
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();

    // The `Files` toggle is the first control on the ring. Sample its label
    // cell: the focus highlight covers the whole control.
    let (col, row) = harness
        .find_text_on_screen("Files")
        .expect("the Files toggle is in the toolbar");
    let files_bg = move |h: &EditorTestHarness| h.get_cell_style(col, row).and_then(|s| s.bg);
    let unfocused = files_bg(&harness);
    assert!(
        harness.screen_to_string().contains("[v] Files"),
        "files scope starts enabled; screen:\n{}",
        harness.screen_to_string()
    );

    // Tab: input → first toggle.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| files_bg(h) != unfocused)
        .expect("Tab focuses the Files toggle");

    // Space on the focused toggle flips it; the plugin re-emits the toolbar
    // with the new state, and the control keeps the keyboard.
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("[ ] Files"))
        .expect("Space unchecks the toggle");
    assert!(
        files_bg(&harness) != unfocused,
        "the toggle keeps the keyboard after Space"
    );

    // Down is the results' key: the keyboard goes back to the input with it,
    // and the toggle's highlight goes.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| files_bg(h) == unfocused)
        .expect("Down hands the keyboard back to the input");

    // And typing edits the query.
    harness.type_text("hel").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("[hel"))
        .expect("typing after Down edits the query");
}

/// The provider dropdown in the toolbar: while its option list is up the
/// arrows stay with the list (rather than stepping the results, which is
/// what they do on any other toolbar control), and Esc closes only the list
/// — the overlay stays open until a second Esc.
#[test]
fn test_live_grep_provider_dropdown_keeps_its_keys_while_open() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");
    let file = project_root.join("buf.txt");
    fs::write(&file, "hello world\n").unwrap();

    let mut harness =
        EditorTestHarness::with_config_and_working_dir(120, 30, Default::default(), project_root)
            .unwrap();
    harness.open_file(&file).unwrap();
    harness.render().unwrap();

    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.render().unwrap();
    harness.type_text("Live Grep").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| {
            h.screen_to_string().contains("Provider ") && h.screen_to_string().contains("▼]")
        })
        .expect("the provider dropdown is in the toolbar");

    // Shift+Tab from the input walks the ring backwards onto its last
    // control, the dropdown; Enter opens the list.
    harness
        .send_key(KeyCode::BackTab, KeyModifiers::SHIFT)
        .unwrap();
    harness.render().unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("▲]"))
        .expect("Enter opens the provider list");

    // Down moves within the list; it does not hand the keyboard back to the
    // input (which would close the list).
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    assert!(
        harness.screen_to_string().contains("▲]"),
        "Down keeps the list open; screen:\n{}",
        harness.screen_to_string()
    );

    // Esc closes the list and nothing else.
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("▼]"))
        .expect("Esc closes the provider list");
    assert!(
        harness.screen_to_string().contains("Scope "),
        "the overlay stays open after the first Esc; screen:\n{}",
        harness.screen_to_string()
    );
}

/// Seed `n` results named `r000.txt:1` … and select the first.
fn seed_many_results(harness: &mut EditorTestHarness, n: usize) {
    let labels: Vec<String> = (0..n).map(|i| format!("r{i:03}.txt:1")).collect();
    let labels: Vec<&str> = labels.iter().map(String::as_str).collect();
    seed_overlay_results(harness, &labels, Some(0));
    harness.render().unwrap();
}

/// The results on screen, by index, top to bottom.
fn results_on_screen(harness: &EditorTestHarness) -> Vec<usize> {
    harness
        .screen_to_string()
        .lines()
        .filter_map(|l| {
            let at = l.find(" r")? + 2;
            l.get(at..at + 3)?.parse().ok()
        })
        .collect()
}

fn selected_result(harness: &EditorTestHarness) -> Option<usize> {
    harness
        .editor()
        .active_window()
        .prompt
        .as_ref()
        .and_then(|p| p.selected_suggestion())
}

/// **PageDown in Live Grep moves by the results on screen.** It moved a
/// fixed ten rows, whatever the results band's height; the list records the
/// window its layout placed, and a page is that.
#[test]
fn test_live_grep_page_down_moves_by_the_results_window() {
    let (mut harness, _tmp) = open_live_grep_overlay(&[], Default::default());
    seed_many_results(&mut harness, 200);
    let rows = results_on_screen(&harness).len();
    assert!(
        rows > 10,
        "the band shows more than ten results:\n{}",
        harness.screen_to_string()
    );

    harness
        .send_key(KeyCode::PageDown, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(selected_result(&harness), Some(rows));
    assert!(
        results_on_screen(&harness).contains(&rows),
        "the window follows the selection:\n{}",
        harness.screen_to_string()
    );
    harness
        .send_key(KeyCode::PageUp, KeyModifiers::NONE)
        .unwrap();
    harness.render().unwrap();
    assert_eq!(selected_result(&harness), Some(0));
}

/// **The results window follows its selection inside the list, and a wheel
/// scroll stays.** Moving the selection past the band's last row scrolls
/// the window by one row; a wheel scroll afterwards moves the window away
/// from the selection and later frames, including more results streaming
/// in, leave it there until the keyboard moves the selection again
/// (issue #2119).
#[test]
fn test_live_grep_results_window_follows_selection_and_keeps_the_wheel() {
    use crossterm::event::{MouseEvent, MouseEventKind};
    let (mut harness, _tmp) = open_live_grep_overlay(&[], Default::default());
    seed_many_results(&mut harness, 100);
    let rows = results_on_screen(&harness).len();

    for _ in 0..rows {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness.render().unwrap();
    let shown = results_on_screen(&harness);
    assert_eq!(selected_result(&harness), Some(rows));
    assert_eq!(
        (shown.first().copied(), shown.last().copied()),
        (Some(1), Some(rows)),
        "the window moved one row to show the selection:\n{}",
        harness.screen_to_string()
    );

    // Wheel down over the results, past the selection.
    let screen = harness.screen_to_string();
    let (row, line) = screen
        .lines()
        .enumerate()
        .find(|(_, l)| l.contains(&format!(" r{:03}.txt", rows / 2)))
        .expect("a result on screen");
    let column = line.find(" r").unwrap() as u16 + 2;
    for _ in 0..20 {
        harness
            .send_mouse(MouseEvent {
                kind: MouseEventKind::ScrollDown,
                column,
                row: row as u16,
                modifiers: KeyModifiers::NONE,
            })
            .unwrap();
    }
    // The config passed above keeps animations on, so each notch's lines
    // are walked out by the wall clock across later frames. Let the walk
    // finish before recording the window, or a slow runner's later frames
    // still carry wheel lines and move it.
    harness
        .wait_until(|h| !h.editor().has_pending_wheel_scroll())
        .unwrap();
    let wheeled = results_on_screen(&harness);
    assert!(
        !wheeled.contains(&rows),
        "the wheel moved the window off the selection:\n{}",
        harness.screen_to_string()
    );

    // More results stream in; the selection stays on its result.
    let labels: Vec<String> = (0..120).map(|i| format!("r{i:03}.txt:1")).collect();
    let prompt = harness.editor_mut().prompt_mut().unwrap();
    prompt.suggestions = labels
        .iter()
        .map(|l| Suggestion::new(l.clone(), l.clone()))
        .collect::<Vec<_>>()
        .into();
    harness.render().unwrap();
    harness.render().unwrap();
    assert_eq!(selected_result(&harness), Some(rows));
    assert_eq!(
        results_on_screen(&harness),
        wheeled,
        "later frames leave the wheel's window:\n{}",
        harness.screen_to_string()
    );

    // The keyboard brings it back.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness.render().unwrap();
    assert!(
        results_on_screen(&harness).contains(&(rows + 1)),
        "{}",
        harness.screen_to_string()
    );
}

/// The Terminals scope finds text still on a terminal's screen, not only
/// lines that have scrolled into its history, and finds it without writing:
/// the terminal stays in terminal mode, and its backing file stays as the
/// read loop left it (issue #3645).
#[test]
#[cfg_attr(target_os = "windows", ignore)] // `printf` in a Unix shell
fn live_grep_finds_text_still_on_a_terminal_screen() {
    use portable_pty::{native_pty_system, PtySize};
    let pty = native_pty_system().openpty(PtySize {
        rows: 1,
        cols: 1,
        pixel_width: 0,
        pixel_height: 0,
    });
    if pty.is_err() {
        eprintln!("Skipping test: PTY not available in this environment");
        return;
    }

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.editor_mut().open_terminal();
    // `\132` (octal) is `Z`: the marker is only ever on screen as output, never as
    // the typed command
    harness
        .editor_mut()
        .active_window_mut()
        .send_terminal_input(b"printf '\\132EBRA_3645\\n'\n");
    harness
        .wait_until(|h| h.screen_to_string().contains("ZEBRA_3645"))
        .unwrap();

    harness
        .run_palette_command("Live Grep (Find in Files)")
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();
    harness.type_text("ZEBRA_3645").unwrap();

    // A Terminals result row for the screen's line
    harness
        .wait_until(|h| h.screen_to_string().contains("[term] "))
        .unwrap();

    // The search read the screen; it wrote no file
    let terminals = harness
        .editor()
        .dir_context()
        .terminal_dir_for(&project_root);
    for entry in fs::read_dir(&terminals).unwrap().flatten() {
        let path = entry.path();
        if path.extension().is_some_and(|e| e == "txt") {
            let text = fs::read_to_string(&path).unwrap();
            assert!(
                !text.contains("ZEBRA_3645"),
                "{} holds the screen after a search: {text:?}",
                path.display()
            );
        }
    }
}

/// A Terminals hit from a terminal's history (its backing file, not its
/// screen) is listed under the terminal's name, like a hit on its screen,
/// rather than under the backing file's path.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // `printf`/`seq` in a Unix shell
fn live_grep_names_a_terminal_history_hit_after_its_terminal() {
    use portable_pty::{native_pty_system, PtySize};
    let pty = native_pty_system().openpty(PtySize {
        rows: 1,
        cols: 1,
        pixel_width: 0,
        pixel_height: 0,
    });
    if pty.is_err() {
        eprintln!("Skipping test: PTY not available in this environment");
        return;
    }

    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.editor_mut().open_terminal();
    // The marker, then enough lines to push it off the screen into history
    harness
        .editor_mut()
        .active_window_mut()
        .send_terminal_input(b"printf '\\132EBRA_HISTORY\\n'; seq 1000 1100\n");
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("1100") && !s.contains("ZEBRA_HISTORY")
        })
        .unwrap();

    harness
        .run_palette_command("Live Grep (Find in Files)")
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();
    harness.type_text("ZEBRA_HISTORY").unwrap();
    // One result, the history line
    harness
        .wait_until(|h| h.screen_to_string().contains("] 1 / 1"))
        .unwrap();
    let screen = harness.screen_to_string();
    assert!(
        screen.contains("[term] ") && !screen.contains("fresh-terminal-"),
        "the row names the terminal, not its backing file:\n{screen}"
    );
}

/// Keys typed straight after the key that opens Live Grep belong to its
/// prompt. The plugin opens the prompt a round trip after Alt+/, and the
/// first letter of a quickly typed search used to land in the buffer in
/// between ("needle" searched for "eedle", and the file gained an "n"). They
/// now wait for the prompt (`plugin_key_hold`).
#[test]
fn test_keys_typed_right_after_alt_slash_go_to_the_live_grep_prompt() {
    let temp_dir = tempfile::TempDir::new().unwrap();
    let project_root = temp_dir.path().canonical().unwrap().join("project_root");
    fs::create_dir(&project_root).unwrap();
    let plugins_dir = project_root.join("plugins");
    fs::create_dir(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "live_grep");
    let start_file = project_root.join("start.txt");
    fs::write(&start_file, "start\n").unwrap();

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        140,
        30,
        Default::default(),
        project_root.clone(),
    )
    .unwrap();
    harness.open_file(&start_file).unwrap();
    harness.render().unwrap();

    // Make sure the plugin is loaded: open Live Grep once from the palette
    // and wait for its own prompt (its scope toolbar), which only a loaded
    // plugin draws — the typed query alone would match "Live Grep" at once.
    // Then close it again.
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.type_text("Live Grep").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Live Grep"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Scope "))
        .unwrap();
    harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.editor().prompt_input().is_none())
        .unwrap();

    // Alt+/ and the search, with nothing in between to let the plugin run.
    harness
        .send_key(KeyCode::Char('/'), KeyModifiers::ALT)
        .unwrap();
    harness.type_text("needle").unwrap();

    harness
        .wait_until(|h| h.editor().prompt_input() == Some("needle"))
        .unwrap();
    assert_eq!(
        harness.get_buffer_content().unwrap(),
        "start\n",
        "no key typed for the search landed in the buffer"
    );
}
