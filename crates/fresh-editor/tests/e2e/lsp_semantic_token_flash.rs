//! Issue #3933: after any edit to a line, text the LSP had coloured through
//! semantic tokens fell back to the language grammar's colour and stayed there
//! for the whole duration of the in-flight `semanticTokens` round trip.
//!
//! The semantic overlays themselves survive an edit — their markers shift with
//! the text — so this is a *painting* bug. The per-cell semantic lookup is a
//! monotonic sweep over one slice of spans (one cursor for the whole render,
//! only ever moving forward), and the slice was handed to it in overlay-storage
//! order rather than document order. Any removal from another namespace on the
//! same buffer swap-removes a slot and pulls the last semantic overlay down
//! into it; the sweep then walks past the earlier tokens and they silently fall
//! back to the grammar colour until the next response rebuilds the namespace in
//! document order.
//!
//! This test drives that with the editor's own occurrence highlighting, which
//! is the churn the original report runs into: an edit drops the cursor-word
//! highlight (VSCode's rule), and that removal is what shuffles the storage
//! underneath the semantic tokens.
//!
//! Everything asserted here is a rendered cell colour, and the fake server
//! *holds* its answer until the test releases it, so "while the response is in
//! flight" is a state the test enters deliberately rather than a race it has to
//! win against a timer.

use crate::common::harness::EditorTestHarness;
use crossterm::event::{KeyCode, KeyModifiers};
use ratatui::style::Color;

/// Three `gamma` occurrences the fake server reports as `keyword` tokens.
/// `delta` is left to the grammar and is the control: it is what an identifier
/// looks like with no semantic token on it. `third` is the word the cursor
/// parks on, so the editor's occurrence highlighting puts overlays on the
/// buffer *before* any semantic overlay exists.
const SOURCE: &str = "fn main() {\n    let gamma = 1;\n    let delta = 2;\n    let total = gamma + delta;\n    let third = gamma;\n    let anchor = third;\n}\n";

/// Lines carrying a semantically-coloured `gamma`, as rendered.
const TOKEN_LINES: [&str; 3] = [
    "let gamma = 1;",
    "let total = gamma + delta;",
    "let third = gamma;",
];
/// The grammar-only control line.
const CONTROL_LINE: &str = "let delta = 2;";
/// Fake server that:
/// - advertises full-document semantic tokens only, so there is exactly one
///   request kind and the test never races a second one,
/// - reports all three `gamma` occurrences as `keyword`,
/// - **holds** every `semanticTokens/full` answer for as long as `$HOLD_FILE`
///   exists. Answers go out from a background subshell (serialised on a lock
///   directory) so that holding one does not stop the server reading the next
///   message, exactly as a real server behaves.
fn create_server_script(dir: &std::path::Path) -> std::path::PathBuf {
    let script = r##"#!/bin/bash

HOLD_FILE="$1"
LOCK_DIR="$HOLD_FILE.lock"
rmdir "$LOCK_DIR" 2>/dev/null

read_message() {
    local content_length=0
    while IFS=: read -r key value; do
        key=$(echo "$key" | tr -d '\r\n')
        value=$(echo "$value" | tr -d '\r\n ')
        if [ "$key" = "Content-Length" ]; then
            content_length=$value
        fi
        if [ -z "$key" ]; then
            break
        fi
    done
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    while ! mkdir "$LOCK_DIR" 2>/dev/null; do sleep 0.01; done
    printf "Content-Length: $length\r\n\r\n%s" "$message"
    rmdir "$LOCK_DIR"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | head -1 | cut -d':' -f2)

    case "$method" in
        "initialize")
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":{"capabilities":{"textDocumentSync":1,"semanticTokensProvider":{"legend":{"tokenTypes":["keyword","function","variable"],"tokenModifiers":[]},"full":true}}}}'
            ;;
        "initialized")
            ;;
        "textDocument/semanticTokens/full")
            (
                while [ -f "$HOLD_FILE" ]; do sleep 0.05; done
                send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":{"resultId":"'"$msg_id"'","data":[1,8,5,0,0,2,16,5,0,0,1,16,5,0,0]}}'
            ) &
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":null}'
            break
            ;;
        *)
            if [ -n "$method" ] && [ -n "$msg_id" ]; then
                send_message '{"jsonrpc":"2.0","id":'"$msg_id"',"result":null}'
            fi
            ;;
    esac
done
"##;

    let script_path = dir.join("fake_semantic_flash_server.sh");
    std::fs::write(&script_path, script).expect("write fake server script");

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)
            .expect("script metadata")
            .permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms).expect("set script permissions");
    }

    script_path
}

/// The rendered cell for the first character of `token` on the row that
/// carries `line`. Rendered output only — no model, view or context state.
fn token_style(
    harness: &EditorTestHarness,
    line: &str,
    token: &str,
) -> Option<ratatui::style::Style> {
    let (col, row) = harness.find_text_on_screen(line)?;
    let offset = line.find(token).expect("token is part of the line") as u16;
    harness.get_cell_style(col + offset, row)
}

fn token_fg(harness: &EditorTestHarness, line: &str, token: &str) -> Option<Color> {
    token_style(harness, line, token).and_then(|style| style.fg)
}

/// The three `gamma` foregrounds and the grammar-only `delta` foreground.
fn token_colours(harness: &EditorTestHarness) -> ([Option<Color>; 3], Option<Color>) {
    (
        [
            token_fg(harness, TOKEN_LINES[0], "gamma"),
            token_fg(harness, TOKEN_LINES[1], "gamma"),
            token_fg(harness, TOKEN_LINES[2], "gamma"),
        ],
        token_fg(harness, CONTROL_LINE, "delta"),
    )
}

/// True when every `gamma` carries the LSP's colour: they agree with each
/// other and differ from the grammar-only `delta`.
fn all_tokens_semantic(harness: &EditorTestHarness) -> bool {
    let (tokens, control) = token_colours(harness);
    tokens[0].is_some() && tokens.iter().all(|c| *c == tokens[0]) && tokens[0] != control
}

/// True once the editor's occurrence highlighting is painted: the other
/// `third` has picked up a background the `let` on its own row does not have.
/// Both cells are on the same row, so this cannot be satisfied by the
/// cursor-line wash.
fn cursor_word_highlighted(harness: &EditorTestHarness) -> bool {
    let highlighted = token_style(harness, TOKEN_LINES[2], "third").and_then(|s| s.bg);
    let plain = token_style(harness, TOKEN_LINES[2], "let").and_then(|s| s.bg);
    highlighted.is_some() && highlighted != plain
}

#[test]
#[cfg_attr(target_os = "windows", ignore)] // Bash-based fake LSP server
fn semantic_token_colour_survives_the_round_trip_after_an_edit() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let script_path = create_server_script(temp_dir.path());
    let hold_file = temp_dir.path().join("hold_semantic_tokens");
    let test_file = temp_dir.path().join("flash.rs");
    std::fs::write(&test_file, SOURCE)?;

    // Hold the first answer from the start, so the occurrence highlight is
    // provably on the buffer before any semantic overlay exists — which is
    // what puts it below them in overlay storage.
    std::fs::write(&hold_file, "")?;

    let mut config = fresh::config::Config::default();
    config.editor.enable_semantic_tokens_full = true;
    config.lsp.insert(
        "rust".to_string(),
        fresh::types::LspLanguageConfig::Multi(vec![fresh::services::lsp::LspServerConfig {
            command: script_path.to_string_lossy().to_string(),
            args: Some(vec![hold_file.to_string_lossy().to_string()]),
            enabled: true,
            auto_start: true,
            process_limits: fresh::services::process_limits::ProcessLimits::default(),
            initialization_options: None,
            env: Default::default(),
            language_id_overrides: Default::default(),
            root_markers: Default::default(),
            name: None,
            only_features: None,
            except_features: None,
        }]),
    );

    let mut harness = EditorTestHarness::with_config_and_working_dir(
        100,
        30,
        config,
        temp_dir.path().to_path_buf(),
    )?;

    harness.open_file(&test_file)?;
    harness.render()?;

    // 1. Park the cursor inside the last line's `third` and wait for the
    //    occurrence highlight to be painted. The token answer is still held,
    //    so nothing semantic exists on the buffer yet.
    for _ in 0..5 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE)?;
    }
    harness.send_key(KeyCode::End, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Left, KeyModifiers::NONE)?;
    harness.send_key(KeyCode::Left, KeyModifiers::NONE)?;
    harness.wait_until(cursor_word_highlighted)?;

    // 2. Release the answer and let the tokens paint.
    std::fs::remove_file(&hold_file)?;
    harness.wait_until(all_tokens_semantic)?;

    // 3. Hold the *next* answer, then type one character. The edit drops the
    //    occurrence highlight in its own frame, and until the test releases
    //    the hold nothing can repaint the tokens — so this frame is inside
    //    the round-trip window the issue describes.
    std::fs::write(&hold_file, "")?;
    harness.type_text("7")?;
    harness.render()?;

    let (tokens, control) = token_colours(&harness);
    assert!(
        all_tokens_semantic(&harness),
        "every `gamma` must keep the LSP colour while the semanticTokens \
         response is in flight; got {tokens:?} against grammar-only \
         delta={control:?}\nScreen:\n{}",
        harness.screen_to_string(),
    );

    // 4. The window closing must not be what makes this pass: the colours are
    //    already right, and the arriving answer leaves them right.
    std::fs::remove_file(&hold_file)?;
    harness.wait_until(all_tokens_semantic)?;

    Ok(())
}
