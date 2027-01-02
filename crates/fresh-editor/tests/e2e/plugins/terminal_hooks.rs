//! E2E tests for the `terminal_output` and `terminal_exit` plugin hooks.
//!
//! These hooks are the smallest core change in the Orchestrator design
//! (`docs/internal/orchestrator-sessions-design.md`). They let plugins
//! observe PTY lifecycle without a separate readback API: every PTY
//! data batch fires `terminal_output` with a snapshot of the cursor
//! row's text, and every PTY-process exit fires `terminal_exit` with
//! the (currently always `None`) exit code.

use crate::common::harness::EditorTestHarness;
use crate::common::tracing::init_tracing_from_env;
use portable_pty::{native_pty_system, PtySize};

fn harness_or_skip(width: u16, height: u16) -> Option<EditorTestHarness> {
    if native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_err()
    {
        eprintln!("Skipping terminal_hooks test: PTY unavailable in this environment");
        return None;
    }
    EditorTestHarness::with_temp_project(width, height).ok()
}

/// `terminal_output` fires with a `last_line` payload when a PTY
/// produces data. The plugin sets a status message of the form
/// `term-out:<last_line>` so we can observe the hook end-to-end via
/// the rendered status bar.
#[test]
fn test_terminal_output_hook_fires_with_last_line() {
    init_tracing_from_env();
    let Some(mut harness) = harness_or_skip(120, 24) else {
        return;
    };

    let plugin = r#"
const editor = getEditor();
editor.on("terminal_output", function(payload) {
    // Status bars are repainted every render — write a tagged
    // string the test asserts on. Truncate so it fits on screen.
    const last = String((payload && payload.last_line) || "");
    editor.setStatus("term-out:" + last.slice(-40));
});
editor.setStatus("plugin:ready");
"#;
    harness
        .load_plugin_from_buffer("terminal_output_observer.ts", plugin, "plugin:ready")
        .unwrap();

    // Spawn a terminal — the spawned shell will at minimum emit a
    // prompt, which fires at least one `terminal_output` event.
    harness.editor_mut().open_terminal();

    // Wait for the hook to fire (overwriting the status with
    // `term-out:`). Don't assert on the last_line content because
    // the user's shell prompt is environment-dependent.
    harness.wait_for_status_bar("term-out:").unwrap();

    harness.assert_no_plugin_errors();
}

/// `terminal_exit` fires once when the PTY process ends, with the
/// real exit code captured from `child.wait()`. The plugin records
/// the event by calling `setStatus("term-exit:<code>")`. Closing
/// the terminal via the editor's `close_terminal` action signals
/// the PTY to shut down — the killer sends SIGKILL/equivalent and
/// the wait-thread reaps the status.
///
/// We don't assert on a *specific* numeric code because PTY
/// shutdown semantics differ across platforms (SIGHUP, SIGTERM,
/// shell-specific exit codes). The contract is: the plugin sees
/// a *concrete* number, not the placeholder "none".
#[test]
fn test_terminal_exit_hook_fires_on_close() {
    init_tracing_from_env();
    let Some(mut harness) = harness_or_skip(120, 24) else {
        return;
    };

    let plugin = r#"
const editor = getEditor();
let started = false;
editor.on("terminal_output", function() {
    if (!started) editor.setStatus("term-started");
    started = true;
});
editor.on("terminal_exit", function(payload) {
    const code = payload && payload.exit_code;
    const codeStr = (code === null || code === undefined) ? "none" : String(code);
    editor.setStatus("term-exit:" + codeStr);
});
editor.setStatus("plugin:ready");
"#;
    harness
        .load_plugin_from_buffer("terminal_exit_observer.ts", plugin, "plugin:ready")
        .unwrap();

    harness.editor_mut().open_terminal();
    // The shell has started (it printed something), so close has something
    // to close.
    harness.wait_for_status_bar("term-started").unwrap();

    harness.editor_mut().close_terminal();

    harness.wait_for_status_bar("term-exit:").unwrap();

    // Now the wait-thread carries the real exit code through, so
    // "term-exit:none" indicates a regression in `child.wait()`
    // capture. Any concrete number is acceptable — PTY shutdown
    // semantics vary by platform.
    let screen = harness.screen_to_string();
    assert!(
        !screen.contains("term-exit:none"),
        "terminal_exit fired but exit_code was None — the wait-thread \
         capture regressed; screen:\n{screen}"
    );

    harness.assert_no_plugin_errors();
}
