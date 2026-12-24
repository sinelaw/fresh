//! Fake LSP server for E2E testing
//!
//! This module provides a simple fake LSP server that responds to LSP requests
//! with predefined responses. It's used for testing LSP features without requiring
//! a real language server.

use std::sync::mpsc;
use std::thread;

/// A fake LSP server process for testing
pub struct FakeLspServer {
    /// Handle to the server process
    handle: Option<thread::JoinHandle<()>>,
    /// Channel to stop the server
    stop_tx: mpsc::Sender<()>,
}

impl FakeLspServer {
    /// Spawn a new fake LSP server
    ///
    /// The server will listen on stdin/stdout and respond to LSP requests.
    /// It uses a Bash script that acts as a simple JSON-RPC server.
    pub fn spawn(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that acts as a fake LSP server
        // This script reads JSON-RPC messages and sends predefined responses
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        # Send initialize response
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"inlineCompletionProvider":{},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1,"semanticTokensProvider":{"legend":{"tokenTypes":["keyword","function","variable"],"tokenModifiers":["declaration","deprecated"]},"full":{"delta":true},"range":true}}}}'
        ;;
    "textDocument/hover")
        # Send hover response with range
        # Extract position from request
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        # Return hover with a range spanning 10 characters from the position
        end_char=$((char + 10))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"Test hover content"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/completion")
        # Send completion response with sample items
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[{"label":"test_function","kind":3,"detail":"fn test_function()","insertText":"test_function"},{"label":"test_variable","kind":6,"detail":"let test_variable","insertText":"test_variable"},{"label":"test_struct","kind":22,"detail":"struct TestStruct","insertText":"test_struct"}]}}'
        ;;
    "textDocument/inlineCompletion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"insertText":"hello_world"}]}'
        ;;
    "textDocument/definition")
        # Send definition response (points to line 0, col 0)
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":10}}}}'
        ;;
    "textDocument/semanticTokens/full")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"1","data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/semanticTokens/full/delta")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"2","edits":[{"start":0,"deleteCount":10,"data":[0,0,2,0,0,0,3,4,1,0]}]}}'
        ;;
    "textDocument/semanticTokens/range")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/didSave")
        # Send diagnostics after save
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"'$uri'","diagnostics":[{"range":{"start":{"line":0,"character":4},"end":{"line":0,"character":5}},"severity":1,"message":"Test error from fake LSP"}]}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/clangd.fileStatus","params":{"uri":"'$uri'","status":"ready"}}'
        ;;
    "textDocument/diagnostic")
        # Respond with empty diagnostics
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/switchSourceHeader")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        header="${uri%.*}.h"
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":"'"$header"'" }'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        // Note: This server doesn't actually start a process.
        // Instead, tests should use the script path to start the server themselves.
        // For now, we just return a handle that does nothing.

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Spawn a fake LSP server that registers completion *dynamically*, the
    /// way Eclipse LSP4J servers (jdtls, the Groovy/Kotlin servers, …) do.
    ///
    /// Two things make this a faithful jdtls stand-in:
    /// 1. The static `initialize` result advertises **no** `completionProvider`.
    /// 2. After `initialized`, it sends a `client/registerCapability` request
    ///    for `textDocument/completion` whose JSON-RPC id is a **string**
    ///    (`"dyn-reg-1"`) — LSP4J always uses string ids for the requests it
    ///    initiates.
    ///
    /// A client that types JSON-RPC ids as integers misparses that request as a
    /// notification (the `id` is dropped), never enables completion, and never
    /// acks the request — so completion stays dead (sinelaw/fresh#2340).
    pub fn spawn_with_dynamic_completion(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
    "initialize")
        # Deliberately NO completionProvider here — completion is registered
        # dynamically once the client signals `initialized` (see below).
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1}}}'
        ;;
    "initialized")
        # Server-to-client request with a STRING id, exactly like jdtls/LSP4J.
        send_message '{"jsonrpc":"2.0","id":"dyn-reg-1","method":"client/registerCapability","params":{"registrations":[{"id":"completion-reg","method":"textDocument/completion","registerOptions":{"triggerCharacters":["."]}}]}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[{"label":"dynamicCompletion","kind":3,"detail":"fn dynamicCompletion()","insertText":"dynamicCompletion"}]}}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    esac
done
"#;

        let script_path = Self::dynamic_completion_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Path to the dynamic-completion script.
    pub fn dynamic_completion_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_dynamic_completion.sh")
    }

    /// Spawn a fake LSP server that delays semantic token responses.
    pub fn spawn_with_semantic_tokens_delay(
        dir: &std::path::Path,
        delay_ms: u64,
    ) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();
        let delay_secs = (delay_ms as f64) / 1000.0;

        let script = format!(
            r#"#!/bin/bash

DELAY={delay}

# Function to read a message
read_message() {{
    local content_length=0
    while IFS= read -r line; do
        line="${{line//$'\r'/}}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${{line#Content-Length:}}"
                content_length="${{content_length// /}}"
                ;;
        esac
    done

    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}}

send_message() {{
    local message="$1"
    local length=${{#message}}
    echo -en "Content-Length: $length\r\n\r\n$message"
}}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"capabilities":{{"completionProvider":{{"triggerCharacters":[".",":",":"]}},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1,"semanticTokensProvider":{{"legend":{{"tokenTypes":["keyword","function","variable"],"tokenModifiers":["declaration","deprecated"]}},"full":{{"delta":true}},"range":true}}}}}}}}'
        ;;
    "textDocument/hover")
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"contents":{{"kind":"markdown","value":"Test hover content"}},"range":{{"start":{{"line":'$line',"character":'$char'}},"end":{{"line":'$line',"character":'$end_char'}}}}}}}}'
        ;;
    "textDocument/completion")
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"items":[{{"label":"test_function","kind":3,"detail":"fn test_function()","insertText":"test_function"}},{{"label":"test_variable","kind":6,"detail":"let test_variable","insertText":"test_variable"}},{{"label":"test_struct","kind":22,"detail":"struct TestStruct","insertText":"test_struct"}}]}}}}'
        ;;
    "textDocument/definition")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"uri":"'$uri'","range":{{"start":{{"line":0,"character":0}},"end":{{"line":0,"character":10}}}}}}}}'
        ;;
    "textDocument/semanticTokens/full")
        sleep $DELAY
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"resultId":"1","data":[0,0,2,0,0,0,3,4,1,0]}}}}'
        ;;
    "textDocument/semanticTokens/full/delta")
        sleep $DELAY
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"resultId":"2","edits":[{{"start":0,"deleteCount":10,"data":[0,0,2,0,0,0,3,4,1,0]}}]}}}}'
        ;;
    "textDocument/semanticTokens/range")
        sleep $DELAY
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"data":[0,0,2,0,0,0,3,4,1,0]}}}}'
        ;;
    "textDocument/didSave")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{{"uri":"'$uri'","diagnostics":[{{"range":{{"start":{{"line":0,"character":4}},"end":{{"line":0,"character":5}}}},"severity":1,"message":"Test error from fake LSP"}}]}}}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{{"jsonrpc":"2.0","method":"textDocument/clangd.fileStatus","params":{{"uri":"'$uri'","status":"ready"}}}}'
        ;;
    "textDocument/diagnostic")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"uri":"'$uri'","items":[],"resultId":null}}}}'
        ;;
    "textDocument/inlayHint")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":[]}}'
        ;;
    "shutdown")
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":null}}'
        break
        ;;
esac
done
"#,
            delay = delay_secs
        );

        let script_path = Self::semantic_tokens_delay_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Spawn a fake LSP server that supports range semantic tokens only.
    pub fn spawn_with_semantic_tokens_range_only(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1,"semanticTokensProvider":{"legend":{"tokenTypes":["keyword","function","variable"],"tokenModifiers":["declaration","deprecated"]},"full":false,"range":true}}}}'
        ;;
    "textDocument/hover")
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"Test hover content"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[{"label":"test_function","kind":3,"detail":"fn test_function()","insertText":"test_function"},{"label":"test_variable","kind":6,"detail":"let test_variable","insertText":"test_variable"},{"label":"test_struct","kind":22,"detail":"struct TestStruct","insertText":"test_struct"}]}}'
        ;;
    "textDocument/definition")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":10}}}}'
        ;;
    "textDocument/semanticTokens/full")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"full","data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/semanticTokens/full/delta")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"delta","edits":[{"start":0,"deleteCount":10,"data":[0,0,2,0,0,0,3,4,1,0]}]}}'
        ;;
    "textDocument/semanticTokens/range")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/didSave")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"'$uri'","diagnostics":[{"range":{"start":{"line":0,"character":4},"end":{"line":0,"character":5}},"severity":1,"message":"Test error from fake LSP"}]}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/clangd.fileStatus","params":{"uri":"'$uri'","status":"ready"}}'
        ;;
    "textDocument/diagnostic")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
esac
done
"#;

        let script_path = Self::semantic_tokens_range_only_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Path to the semantic tokens delay script.
    pub fn semantic_tokens_delay_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_semantic_tokens_delay.sh")
    }

    /// Path to the semantic tokens range-only script.
    pub fn semantic_tokens_range_only_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_semantic_tokens_range_only.sh")
    }

    /// Get the path to the fake LSP server script
    pub fn script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server.sh")
    }

    /// Spawn a blocking fake LSP server that never responds to requests
    ///
    /// This version simulates a completely stuck/unresponsive LSP server.
    /// It responds to the initialize request so the client thinks it's working,
    /// but then blocks forever on all other requests without responding.
    /// This is useful for testing that the editor UI remains responsive even
    /// when the LSP server is completely stuck.
    pub fn spawn_blocking(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that acts as a fake LSP server that blocks forever
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Send initialize response - this is the only thing that works
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"definitionProvider":true,"textDocumentSync":1}}}'
            ;;
        "shutdown")
            # Respond to shutdown so we can clean up
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
            break
            ;;
        *)
            # For ALL other requests (didSave, didOpen, didChange, completion, etc.)
            # we simply do NOTHING - no response, just block forever
            # This simulates a completely stuck LSP server
            ;;
    esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_blocking.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the blocking fake LSP server script
    pub fn blocking_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_blocking.sh")
    }

    /// Spawn a fake LSP server that generates many diagnostics
    ///
    /// This version responds to didChange notifications with a large number of diagnostics
    /// across many lines. This is useful for testing performance with many diagnostics.
    pub fn spawn_many_diagnostics(
        dir: &std::path::Path,
        diagnostic_count: usize,
    ) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Generate JSON for many diagnostics
        let mut diagnostics_json = String::from("[");
        for i in 0..diagnostic_count {
            if i > 0 {
                diagnostics_json.push(',');
            }
            // Spread diagnostics across different lines
            let line = i / 2; // 2 diagnostics per line
            let char_start = (i % 2) * 10;
            let char_end = char_start + 5;
            diagnostics_json.push_str(&format!(
                r#"{{"range":{{"start":{{"line":{},"character":{}}},"end":{{"line":{},"character":{}}}}},"severity":1,"message":"Error {} from fake LSP"}}"#,
                line, char_start, line, char_end, i
            ));
        }
        diagnostics_json.push(']');

        // Create a Bash script that sends many diagnostics on didChange
        let script = format!(
            r#"#!/bin/bash

# Function to read a message
read_message() {{
    local content_length=0
    while IFS= read -r line; do
        line="${{line//$'\r'/}}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${{line#Content-Length:}}"
                content_length="${{content_length// /}}"
                ;;
        esac
    done

    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}}

send_message() {{
    local message="$1"
    local length=${{#message}}
    echo -en "Content-Length: $length\r\n\r\n$message"
}}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Send initialize response
            send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"capabilities":{{"textDocumentSync":2}}}}}}'
            ;;
        "textDocument/didChange"|"textDocument/didOpen")
            # Send many diagnostics on every change
            uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
            send_message '{{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{{"uri":"'$uri'","diagnostics":{diagnostics}}}}}'
            ;;
        "shutdown")
            send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":null}}'
            break
            ;;
    esac
done
"#,
            diagnostics = diagnostics_json
        );

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_many_diags.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the many-diagnostics fake LSP server script
    pub fn many_diagnostics_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_many_diags.sh")
    }

    /// Spawn a fake LSP server that sends progress notifications
    ///
    /// This version sends progress notifications (begin, report, end) after initialization.
    /// This is useful for testing LSP progress display in the status bar.
    pub fn spawn_with_progress(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that sends progress notifications
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Send initialize response with workDoneProgress support
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1}}}'
            ;;
        "initialized")
            # After initialized notification, send progress notifications
            # Send progress begin
            send_message '{"jsonrpc":"2.0","method":"$/progress","params":{"token":"indexing-1","value":{"kind":"begin","title":"Indexing","message":"Loading workspace","percentage":0}}}'

            # Small delay to simulate work
            sleep 0.1

            # Send progress report (25%)
            send_message '{"jsonrpc":"2.0","method":"$/progress","params":{"token":"indexing-1","value":{"kind":"report","message":"Analyzing dependencies","percentage":25}}}'

            sleep 0.1

            # Send progress report (50%)
            send_message '{"jsonrpc":"2.0","method":"$/progress","params":{"token":"indexing-1","value":{"kind":"report","message":"Building index","percentage":50}}}'

            sleep 0.1

            # Send progress report (75%)
            send_message '{"jsonrpc":"2.0","method":"$/progress","params":{"token":"indexing-1","value":{"kind":"report","message":"Finalizing","percentage":75}}}'

            sleep 0.1

            # Send progress end
            send_message '{"jsonrpc":"2.0","method":"$/progress","params":{"token":"indexing-1","value":{"kind":"end","message":"Done"}}}'
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
            break
            ;;
    esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_progress.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the progress fake LSP server script
    pub fn progress_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_progress.sh")
    }

    /// Spawn a fake LSP server that crashes after initialization
    ///
    /// This version initializes successfully but then crashes (exits with non-zero)
    /// after receiving any subsequent request. This is useful for testing LSP server
    /// crash detection and auto-restart functionality.
    pub fn spawn_crashing(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that crashes after init
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Track whether we've initialized
initialized=0

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Send initialize response
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"completionProvider":{"triggerCharacters":["."]}}}}'
            ;;
        "initialized")
            initialized=1
            ;;
        "textDocument/didOpen"|"textDocument/didChange")
            # After receiving a document notification, crash!
            if [ $initialized -eq 1 ]; then
                # Exit with error to simulate crash
                exit 1
            fi
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
            break
            ;;
    esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_crashing.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the crashing fake LSP server script
    pub fn crashing_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_crashing.sh")
    }

    /// Spawn a fake LSP server that supports pull diagnostics (textDocument/diagnostic)
    ///
    /// This version responds to textDocument/diagnostic requests with diagnostic results.
    /// It also tracks result_id for incremental updates and returns "unchanged" responses
    /// when the same result_id is passed. This is useful for testing LSP 3.17+ pull
    /// diagnostics functionality.
    pub fn spawn_with_pull_diagnostics(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that supports pull diagnostics
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Track result_id for incremental updates
# Using a simple counter as the result_id
result_id_counter=1

# Store the last result_id we sent per URI (using a simple file-based approach)
last_result_id_file="/tmp/fake_lsp_result_ids"
echo "" > "$last_result_id_file"

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Send initialize response with diagnosticProvider capability
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"diagnosticProvider":{"interFileDependencies":false,"workspaceDiagnostics":false}}}}'
            ;;
        "initialized")
            # No response needed for notification
            ;;
        "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave")
            # No response for notifications - client will use pull diagnostics
            ;;
        "textDocument/diagnostic")
            # Handle pull diagnostics request
            uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
            prev_result_id=$(echo "$msg" | grep -o '"previousResultId":"[^"]*"' | cut -d'"' -f4)

            # Check if we have a stored result_id for this URI
            stored_id=$(grep "^$uri:" "$last_result_id_file" | cut -d':' -f2)

            # If previousResultId matches our stored id, return unchanged
            if [ -n "$prev_result_id" ] && [ "$prev_result_id" = "$stored_id" ]; then
                # Return unchanged response
                send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"kind":"unchanged","resultId":"'$stored_id'"}}'
            else
                # Return full diagnostics with new result_id
                new_result_id="result-$result_id_counter"
                result_id_counter=$((result_id_counter + 1))

                # Store the new result_id
                sed -i "/^$uri:/d" "$last_result_id_file" 2>/dev/null || true
                echo "$uri:$new_result_id" >> "$last_result_id_file"

                # Send full diagnostic response with a sample diagnostic
                send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"kind":"full","resultId":"'$new_result_id'","items":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":5}},"severity":2,"message":"Pull diagnostic warning from fake LSP"}]}}'
            fi
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
            # Clean up
            rm -f "$last_result_id_file"
            break
            ;;
    esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_pull_diag.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the pull diagnostics fake LSP server script
    pub fn pull_diagnostics_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_pull_diag.sh")
    }

    /// Spawn a fake LSP server that supports inlay hints (textDocument/inlayHint)
    ///
    /// This version responds to textDocument/inlayHint requests with sample hints.
    /// This is useful for testing LSP 3.17+ inlay hints functionality.
    pub fn spawn_with_inlay_hints(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that supports inlay hints
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
        "initialize")
            # Send initialize response with inlayHintProvider capability
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"inlayHintProvider":true}}}'
            ;;
        "initialized")
            # No response needed for notification
            ;;
        "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave")
            # No response for notifications
            ;;
        "textDocument/inlayHint")
            # Return sample inlay hints
            # Type hint at position (0, 5) - after "let x"
            # Parameter hint at position (1, 4) - before function argument
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"position":{"line":0,"character":5},"label":"i32","kind":1},{"position":{"line":1,"character":4},"label":"count","kind":2}]}'
            ;;
        "shutdown")
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
            break
            ;;
    esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_inlay_hints.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the inlay hints fake LSP server script
    pub fn inlay_hints_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_inlay_hints.sh")
    }

    /// Spawn a fake LSP server that logs all received methods to a file
    ///
    /// This variant logs each method name to a log file, which can be used
    /// to verify the order of LSP messages (e.g., that didOpen is sent before hover).
    pub fn spawn_with_logging(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that logs all methods to a file
        let script = r#"#!/bin/bash

# Log file path (passed as first argument, or default)
LOG_FILE="${1:-/tmp/fake_lsp_log.txt}"

# Clear log file at start
> "$LOG_FILE"

# Function to read a message
read_message() {
    local content_length=0
    while IFS= read -r line; do
        # Strip carriage return (LSP uses CRLF line endings)
        line="${line%$'\r'}"
        # Empty line marks end of headers
        if [ -z "$line" ]; then
            break
        fi
        # Parse "Key: Value" header
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    # Log the method to file
    if [ -n "$method" ]; then
        echo "$method" >> "$LOG_FILE"
    fi

case "$method" in
    "initialize")
        # Send initialize response
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"inlineCompletionProvider":{},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1}}}'
        ;;
    "textDocument/hover")
        # Send hover response with range
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"Test hover content"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[{"label":"test_function","kind":3,"detail":"fn test_function()","insertText":"test_function"}]}}'
        ;;
    "textDocument/inlineCompletion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"insertText":"hello_world"}]}'
        ;;
    "textDocument/definition")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":10}}}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave"|"textDocument/didClose"|"initialized")
        # Notifications - no response needed
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[]}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "$/cancelRequest")
        # Cancel notifications - no response needed
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        # Respond to any unhandled requests to prevent pending request buildup
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_logging.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the logging fake LSP server script
    pub fn logging_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_logging.sh")
    }

    /// Spawn a fake LSP server that mimics rust-analyzer's "flyimport"
    /// gating (sinelaw/fresh#2603), as observed against rust-analyzer 1.94.1:
    ///
    /// - The auto-import completion candidate (`HashMap`, carrying its
    ///   import path in `labelDetails` and delivering the `use` line lazily
    ///   through `completionItem/resolve`) is only offered when the client's
    ///   `initialize` capabilities declare
    ///   `completionItem.resolveSupport.properties` containing
    ///   `"additionalTextEdits"`. Otherwise the completion list is empty.
    /// - `completionProvider.resolveProvider` is only advertised as `true`
    ///   when the client can also resolve `"documentation"` lazily — even
    ///   though the import edit is still deferred to resolve. A client that
    ///   declares only `additionalTextEdits` therefore never resolves (it
    ///   respects `resolveProvider: false`) and silently loses the import.
    ///
    /// Like the logging server, it takes a log-file path as its first
    /// argument and appends every received method name to it, so tests can
    /// wait for `textDocument/didOpen` before requesting completion.
    pub fn spawn_flyimport(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

# Log file path (passed as first argument, or default)
LOG_FILE="${1:-/tmp/fake_lsp_flyimport_log.txt}"
> "$LOG_FILE"

# Function to read a message
read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Whether the client can lazily resolve additionalTextEdits
# (rust-analyzer gates flyimport candidates on this).
RESOLVE_ADDITIONAL_EDITS=0

# Main loop
while true; do
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    if [ -n "$method" ]; then
        echo "$method" >> "$LOG_FILE"
    fi

case "$method" in
    "initialize")
        if echo "$msg" | grep -q '"additionalTextEdits"'; then
            RESOLVE_ADDITIONAL_EDITS=1
        fi
        # Like rust-analyzer: resolveProvider is only advertised when the
        # client can lazily resolve documentation, even though the import
        # edit itself is deferred to resolve. Match "documentation" inside a
        # resolveSupport "properties" array specifically — the capability
        # payload also contains "documentation" as a semantic-token modifier.
        if echo "$msg" | grep -Eq '"properties":[^]]*"documentation"'; then
            RESOLVE_PROVIDER=true
        else
            RESOLVE_PROVIDER=false
        fi
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"resolveProvider":'$RESOLVE_PROVIDER',"triggerCharacters":["."]},"textDocumentSync":1}}}'
        ;;
    "textDocument/completion")
        if [ "$RESOLVE_ADDITIONAL_EDITS" = "1" ]; then
            # The flyimport candidate: bare label, import path in
            # labelDetails, additionalTextEdits deferred to resolve.
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use std::collections::HashMap)"}}]}}'
        else
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[]}}'
        fi
        ;;
    "completionItem/resolve")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use std::collections::HashMap)"},"additionalTextEdits":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":0}},"newText":"use std::collections::HashMap;\n"}]}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave"|"textDocument/didClose"|"initialized"|"$/cancelRequest")
        # Notifications - no response needed
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        # Respond to any unhandled requests to prevent pending request buildup
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::flyimport_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the flyimport fake LSP server script
    pub fn flyimport_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_flyimport.sh")
    }

    /// Get the default log file path used by the logging server
    pub fn default_log_path() -> std::path::PathBuf {
        std::path::PathBuf::from("/tmp/fake_lsp_log.txt")
    }

    /// Spawn a fake LSP server that offers **two candidates sharing one
    /// label** — exactly what an auto-import list looks like once
    /// unimported symbols are advertised (sinelaw/fresh#2603): every crate
    /// exporting a `HashMap` contributes a row labelled `HashMap`, and the
    /// rows differ only in the `use` line they bring along.
    ///
    /// The first row imports `wrong_crate::HashMap`, the second
    /// `std::collections::HashMap`, so a client that recovers the accepted
    /// item by *label* rather than by identity visibly inserts the wrong
    /// import (sinelaw/fresh#2952).
    ///
    /// Takes the log-file path as its first argument (every received method
    /// name is appended to it, so tests can wait for `textDocument/didOpen`)
    /// and the delivery mode as its second:
    ///
    /// - `"eager"` — both items carry their own `additionalTextEdits`.
    /// - `"resolve"` — neither does; the import arrives through
    ///   `completionItem/resolve`, keyed on the item's `data` field. This
    ///   is rust-analyzer's actual behaviour.
    pub fn spawn_duplicate_labels(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

LOG_FILE="${1:-/tmp/fake_lsp_duplicate_labels_log.txt}"
MODE="${2:-eager}"
> "$LOG_FILE"

read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

WRONG_EDIT='[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":0}},"newText":"use wrong_crate::HashMap;\n"}]'
RIGHT_EDIT='[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":0}},"newText":"use std::collections::HashMap;\n"}]'

while true; do
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    if [ -n "$method" ]; then
        echo "$method" >> "$LOG_FILE"
    fi

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"resolveProvider":true,"triggerCharacters":["."]},"textDocumentSync":1}}}'
        ;;
    "textDocument/completion")
        # Two candidates, same label, different imports. The wrong one is
        # deliberately first: accepting the second must not pick it up.
        if [ "$MODE" = "resolve" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use wrong_crate::HashMap)"},"data":"wrong_crate"},{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use std::collections::HashMap)"},"data":"std"}]}}'
        else
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use wrong_crate::HashMap)"},"data":"wrong_crate","additionalTextEdits":'"$WRONG_EDIT"'},{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use std::collections::HashMap)"},"data":"std","additionalTextEdits":'"$RIGHT_EDIT"'}]}}'
        fi
        ;;
    "completionItem/resolve")
        # Answer the item that was actually sent: the `data` tag is what
        # tells the two same-labelled candidates apart.
        echo "RESOLVE:$msg" >> "$LOG_FILE"
        if echo "$msg" | grep -q '"data":"wrong_crate"'; then
            EDIT="$WRONG_EDIT"
        else
            EDIT="$RIGHT_EDIT"
        fi
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"label":"HashMap","kind":22,"insertText":"HashMap","additionalTextEdits":'"$EDIT"'}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave"|"textDocument/didClose"|"initialized"|"$/cancelRequest")
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::duplicate_labels_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the duplicate-label fake LSP server script
    pub fn duplicate_labels_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_duplicate_labels.sh")
    }

    /// Write the script for a fake LSP server that offers **one
    /// `HashMap` candidate whose auto-import only it can produce**, and
    /// return the path. One script, run once per configured server: a
    /// language served by several servers at once (fresh supports that as
    /// a first-class list) merges all of their candidates into one popup.
    ///
    /// Takes the log-file path as its first argument and the server's own
    /// name as its second. The name is both the candidate's `data` handle
    /// and the crate in the `use` line the server answers
    /// `completionItem/resolve` with — so the import that lands names the
    /// server that was actually asked. A server can only mint its own
    /// import, which is the point: `data` is opaque and server-private, so
    /// resolving a candidate against a *different* server produces
    /// somebody else's `use` line (sinelaw/fresh#2952).
    ///
    /// The candidates carry no `additionalTextEdits`, so the import has to
    /// come from resolve — rust-analyzer's actual behaviour.
    pub fn write_per_server_import_script(
        dir: &std::path::Path,
    ) -> anyhow::Result<std::path::PathBuf> {
        let script = r#"#!/bin/bash

LOG_FILE="${1:-/tmp/fake_lsp_per_server_import_log.txt}"
NAME="${2:-server}"
> "$LOG_FILE"

read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    if [ -n "$method" ]; then
        echo "$method" >> "$LOG_FILE"
    fi

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"resolveProvider":true,"triggerCharacters":["."]},"textDocumentSync":1}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[{"label":"HashMap","kind":22,"insertText":"HashMap","labelDetails":{"detail":" (use '"$NAME"'::HashMap)"},"data":"'"$NAME"'"}]}}'
        ;;
    "completionItem/resolve")
        # This server knows one import and one only — its own. Handed a
        # candidate minted by a sibling server it cannot do better, which
        # is exactly why the request has to go to the right server.
        echo "RESOLVE:$msg" >> "$LOG_FILE"
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"label":"HashMap","kind":22,"insertText":"HashMap","additionalTextEdits":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":0}},"newText":"use '"$NAME"'::HashMap;\n"}]}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave"|"textDocument/didClose"|"initialized"|"$/cancelRequest")
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = dir.join("fake_lsp_server_per_server_import.sh");
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        Ok(script_path)
    }

    /// Spawn a fake LSP server that returns hover content WITHOUT a range
    ///
    /// This simulates LSP servers like pyrefly that don't return the hover range.
    /// Used to test that hover popup doesn't move/duplicate when LSP doesn't
    /// provide symbol range information.
    pub fn spawn_without_range(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Create a Bash script that acts as a fake LSP server WITHOUT hover range
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

    case "$method" in
    "initialize")
        # Send initialize response
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"hoverProvider":true,"textDocumentSync":1}}}'
        ;;
    "textDocument/hover")
        # Send hover response WITHOUT range (like pyrefly)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"Hover without range"}}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave")
        # Notifications - no response needed
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[]}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    esac
done
"#;

        // Write script to a temporary file
        let script_path = dir.join("fake_lsp_server_no_range.sh");
        std::fs::write(&script_path, script)?;

        // Make it executable
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            // Wait for stop signal
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the no-range fake LSP server script
    pub fn no_range_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_no_range.sh")
    }

    /// Spawn a fake LSP server that supports folding ranges.
    ///
    /// Based on the standard fake LSP script with `foldingRangeProvider` added
    /// to the capabilities and a handler for `textDocument/foldingRange` that
    /// returns a single range covering lines 10..30.
    pub fn spawn_with_folding_ranges(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Same as the standard script but with foldingRangeProvider in capabilities
        // and a textDocument/foldingRange handler.
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1,"foldingRangeProvider":true,"semanticTokensProvider":{"legend":{"tokenTypes":["keyword","function","variable"],"tokenModifiers":["declaration","deprecated"]},"full":{"delta":true},"range":true}}}}'
        ;;
    "textDocument/foldingRange")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"startLine":10,"endLine":30}]}'
        ;;
    "textDocument/hover")
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"Test hover content"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[{"label":"test_function","kind":3,"detail":"fn test_function()","insertText":"test_function"},{"label":"test_variable","kind":6,"detail":"let test_variable","insertText":"test_variable"},{"label":"test_struct","kind":22,"detail":"struct TestStruct","insertText":"test_struct"}]}}'
        ;;
    "textDocument/definition")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":10}}}}'
        ;;
    "textDocument/semanticTokens/full")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"1","data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/semanticTokens/full/delta")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"2","edits":[{"start":0,"deleteCount":10,"data":[0,0,2,0,0,0,3,4,1,0]}]}}'
        ;;
    "textDocument/semanticTokens/range")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/didSave")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"'$uri'","diagnostics":[{"range":{"start":{"line":0,"character":4},"end":{"line":0,"character":5}},"severity":1,"message":"Test error from fake LSP"}]}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/clangd.fileStatus","params":{"uri":"'$uri'","status":"ready"}}'
        ;;
    "textDocument/diagnostic")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
esac
done
"#;

        let script_path = Self::folding_ranges_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the folding ranges fake LSP server script
    pub fn folding_ranges_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_folding_ranges.sh")
    }

    /// Spawn a fake LSP server that echoes an environment variable in hover responses.
    ///
    /// The hover response will contain the value of the `FRESH_TEST_ENV_VAR`
    /// environment variable, allowing tests to verify that env vars are passed
    /// through to LSP server processes.
    ///
    /// Based on the standard fake LSP script but with the hover response
    /// modified to include the env var value.
    pub fn spawn_env_echo(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // Same as the standard script, but hover returns the env var value
        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Read env var value at startup
ENV_VAL="${FRESH_TEST_ENV_VAR:-unset}"

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        # Send initialize response
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1,"semanticTokensProvider":{"legend":{"tokenTypes":["keyword","function","variable"],"tokenModifiers":["declaration","deprecated"]},"full":{"delta":true},"range":true}}}}'
        ;;
    "textDocument/hover")
        # Send hover response including the env var value
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"env:'"$ENV_VAL"'"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[]}}'
        ;;
    "textDocument/definition")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":10}}}}'
        ;;
    "textDocument/semanticTokens/full")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"1","data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/semanticTokens/full/delta")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"resultId":"2","edits":[{"start":0,"deleteCount":10,"data":[0,0,2,0,0,0,3,4,1,0]}]}}'
        ;;
    "textDocument/semanticTokens/range")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"data":[0,0,2,0,0,0,3,4,1,0]}}'
        ;;
    "textDocument/didSave")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"'$uri'","diagnostics":[]}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/clangd.fileStatus","params":{"uri":"'$uri'","status":"ready"}}'
        ;;
    "textDocument/diagnostic")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
esac
done
"#;

        let script_path = Self::env_echo_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the env echo fake LSP server script
    pub fn env_echo_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_env_echo.sh")
    }

    /// Spawn a fake LSP server that does NOT support semantic tokens at all.
    /// Used to reproduce multi-LSP capability mismatch bugs.
    pub fn spawn_no_semantic_tokens(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        # No semanticTokensProvider in capabilities
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"definitionProvider":true,"hoverProvider":true,"textDocumentSync":1}}}'
        ;;
    "textDocument/hover")
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"No semantic tokens server"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[]}}'
        ;;
    "textDocument/didOpen")
        ;;
    "textDocument/didClose")
        ;;
    "textDocument/didChange")
        ;;
    "textDocument/didSave")
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
esac
done
"#;

        let script_path = Self::no_semantic_tokens_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Path to the no-semantic-tokens script.
    pub fn no_semantic_tokens_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_no_semantic_tokens.sh")
    }

    /// Spawn a fake LSP server that supports code actions.
    ///
    /// This variant advertises `codeActionProvider` capability and responds to
    /// `textDocument/codeAction` requests with sample code actions.
    pub fn spawn_with_code_actions(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    # Read headers
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done

    # Read content
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

# Function to send a message
send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

# Main loop
while true; do
    # Read incoming message
    msg=$(read_message)

    if [ -z "$msg" ]; then
        break
    fi

    # Extract method from JSON
    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"codeActionProvider":true}}}'
        ;;
    "textDocument/codeAction")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"title":"Extract function","kind":"refactor.extract","edit":{"changes":{}}},{"title":"Inline variable","kind":"refactor.inline","edit":{"changes":{}}},{"title":"Add missing import","kind":"quickfix","edit":{"changes":{"'$uri'":[{"range":{"start":{"line":0,"character":0},"end":{"line":0,"character":0}},"newText":"use std::io;\n"}]}}}]}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didClose"|"initialized")
        # Notifications — no response needed
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/foldingRange")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/documentSymbol")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "$/cancelRequest")
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        # Respond to any unknown request so the client doesn't block
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::code_actions_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the code actions fake LSP server script
    pub fn code_actions_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_code_actions.sh")
    }

    /// Spawn a second fake LSP server that returns different code actions.
    /// Used to test that code actions from multiple servers are merged into
    /// a single popup.
    pub fn spawn_with_code_actions_b(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

# Function to read a message
read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"codeActionProvider":true}}}'
        ;;
    "textDocument/codeAction")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"title":"Format imports","kind":"source.organizeImports","edit":{"changes":{}}},{"title":"Convert to arrow function","kind":"refactor.rewrite","edit":{"changes":{}}}]}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didClose"|"initialized")
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/foldingRange")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/documentSymbol")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "$/cancelRequest")
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::code_actions_b_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the second code actions fake LSP server script
    pub fn code_actions_b_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_code_actions_b.sh")
    }

    /// Spawn a fake LSP server that mimics clangd-style diagnostic-gated
    /// quickfixes: it publishes a diagnostic on `didOpen`, and only returns
    /// a code action when the `textDocument/codeAction` request carries a
    /// non-empty `context.diagnostics`. Used to regression-test
    /// sinelaw/fresh#2212.
    pub fn spawn_with_diagnostic_gated_code_actions(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"codeActionProvider":true}}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        # Publish a diagnostic at line 0, cols 4..5 (the "x" in "let x = ...").
        send_message '{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"'$uri'","diagnostics":[{"range":{"start":{"line":0,"character":4},"end":{"line":0,"character":5}},"severity":2,"message":"Unused variable (fix available)","source":"fake-lsp"}]}}'
        ;;
    "textDocument/codeAction")
        # Gate quickfix actions on context.diagnostics being non-empty,
        # mirroring clangd's behavior: empty context -> no fixes.
        if echo "$msg" | grep -q '"diagnostics":\[\]'; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        else
            uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[{"title":"Remove unused variable","kind":"quickfix","edit":{"changes":{"'$uri'":[{"range":{"start":{"line":0,"character":0},"end":{"line":1,"character":0}},"newText":""}]}}}]}'
        fi
        ;;
    "textDocument/didChange"|"textDocument/didClose"|"initialized")
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/foldingRange")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/documentSymbol")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "$/cancelRequest")
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::diagnostic_gated_code_actions_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the diagnostic-gated code actions fake LSP server script
    pub fn diagnostic_gated_code_actions_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_diag_gated_code_actions.sh")
    }

    /// Spawn a fake LSP server that returns completion items.
    /// Unlike the default `spawn()`, this does NOT declare semanticTokensProvider.
    pub fn spawn_with_completions_a(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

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
    if [ $content_length -gt 0 ]; then
        dd bs=1 count=$content_length 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":["."]},"textDocumentSync":1}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[{"label":"test_function","kind":3,"insertText":"test_function"},{"label":"test_variable","kind":6,"insertText":"test_variable"},{"label":"test_struct","kind":22,"insertText":"test_struct"}]}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didClose")
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/foldingRange")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/documentSymbol")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"error":{"code":-32601,"message":"Method not found"}}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::completions_a_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the completions A fake LSP server script
    pub fn completions_a_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_completions_a.sh")
    }

    /// Spawn a second fake LSP server that returns different completion items.
    /// Used to test that completions from multiple servers are merged into
    /// a single popup without stacking.
    pub fn spawn_with_completions_b(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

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
    if [ $content_length -gt 0 ]; then
        dd bs=1 count=$content_length 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"completionProvider":{"triggerCharacters":[".",":",":"]},"textDocumentSync":1}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[{"label":"test_helper","kind":3,"detail":"fn test_helper()","insertText":"test_helper"},{"label":"test_mock","kind":6,"detail":"let test_mock","insertText":"test_mock"}]}}'
        ;;
    "textDocument/didOpen")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","method":"textDocument/clangd.fileStatus","params":{"uri":"'$uri'","status":"ready"}}'
        ;;
    "textDocument/didChange"|"textDocument/didClose"|"textDocument/didSave")
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[],"resultId":null}}'
        ;;
    "textDocument/inlayHint")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/foldingRange")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "textDocument/documentSymbol")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":[]}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"error":{"code":-32601,"message":"Method not found"}}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::completions_b_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the second completions fake LSP server script
    pub fn completions_b_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_completions_b.sh")
    }

    /// Spawn a fake LSP server modelled on R languageserver 0.3.17:
    /// advertises `semanticTokensProvider`, `colorProvider`,
    /// `completionProvider` and `signatureHelpProvider` capabilities, but
    /// silently drops requests for `textDocument/semanticTokens/range`,
    /// `textDocument/semanticTokens/full` and `textDocument/documentColor`
    /// (no reply at all). Other requests — completion, completionItem
    /// resolve, signatureHelp, etc. — are answered normally.
    ///
    /// Used to reproduce sinelaw/fresh#1679: a misbehaving server must not
    /// be able to wedge other features by leaving one request unanswered.
    pub fn spawn_drops_semantic_tokens(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then
            break
        fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | head -1 | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"completionProvider":{"resolveProvider":true,"triggerCharacters":[".",":"]},"signatureHelpProvider":{"triggerCharacters":["(",","]},"hoverProvider":true,"definitionProvider":true,"colorProvider":true,"semanticTokensProvider":{"legend":{"tokenTypes":["keyword","function","variable"],"tokenModifiers":["declaration","deprecated"]},"full":{"delta":true},"range":true}}}}'
        ;;
    "textDocument/completion")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"isIncomplete":false,"items":[{"label":"median","kind":3,"detail":"function","insertText":"median"},{"label":"mean","kind":3,"detail":"function","insertText":"mean"}]}}'
        ;;
    "completionItem/resolve")
        # Echo the item back unchanged with extra documentation
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"label":"median","kind":3,"detail":"function","documentation":"Compute the median.","insertText":"median"}}'
        ;;
    "textDocument/signatureHelp")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"signatures":[{"label":"median(x, na.rm = FALSE)","documentation":"Compute the median.","parameters":[{"label":"x"},{"label":"na.rm"}]}],"activeSignature":0,"activeParameter":0}}'
        ;;
    "textDocument/hover")
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 6))
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"contents":{"kind":"markdown","value":"R hover content"},"range":{"start":{"line":'$line',"character":'$char'},"end":{"line":'$line',"character":'$end_char'}}}}'
        ;;
    "textDocument/definition")
        uri=$(echo "$msg" | grep -o '"uri":"[^"]*"' | head -1 | cut -d'"' -f4)
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"uri":"'$uri'","range":{"start":{"line":0,"character":0},"end":{"line":0,"character":6}}}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didSave"|"textDocument/didClose"|"initialized"|"$/cancelRequest")
        # Notifications: no response.
        ;;
    "textDocument/semanticTokens/range"|"textDocument/semanticTokens/full"|"textDocument/semanticTokens/full/delta"|"textDocument/documentColor")
        # Silently drop. This is the bug shape — server advertises the
        # capability but never answers, so the client must not block
        # later requests on this missing reply.
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        # Anything else: drop. We don't reply to unknown requests so we can
        # observe how the client handles a server that never answers.
        ;;
esac
done
"#;

        let script_path = Self::drops_semantic_tokens_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Path to the drops-semantic-tokens fake LSP server script.
    pub fn drops_semantic_tokens_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_drops_semantic_tokens.sh")
    }

    /// Spawn a fake LSP server that advertises `hoverProvider` but always
    /// returns `result: null` for `textDocument/hover` — like vtsls returning
    /// no hover for a Tailwind class. Used to regression-test sinelaw/fresh#2635,
    /// where a null hover from the first server suppressed a second server's
    /// hover.
    pub fn spawn_hover_null(dir: &std::path::Path) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        let script = r#"#!/bin/bash

read_message() {
    local content_length=0
    while IFS= read -r line; do
        line="${line%$'\r'}"
        if [ -z "$line" ]; then break; fi
        case "$line" in
            Content-Length:*)
                content_length="${line#Content-Length:}"
                content_length="${content_length// /}"
                ;;
        esac
    done
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}

send_message() {
    local message="$1"
    local length=${#message}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"capabilities":{"textDocumentSync":1,"hoverProvider":true}}}'
        ;;
    "textDocument/hover")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didClose"|"initialized")
        ;;
    "textDocument/diagnostic")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":{"items":[],"resultId":null}}'
        ;;
    "shutdown")
        send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{"jsonrpc":"2.0","id":'$msg_id',"result":null}'
        fi
        ;;
esac
done
"#;

        let script_path = Self::hover_null_script_path(dir);
        std::fs::write(&script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(&script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(&script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Get the path to the null-hover fake LSP server script.
    pub fn hover_null_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_hover_null.sh")
    }

    /// Spawn a fake LSP server that returns a distinctive hover body
    /// ("HoverAlpha content") WITH a range. Used together with
    /// `spawn_hover_null` / `spawn_hover_beta` to test hover merging across
    /// multiple servers.
    pub fn spawn_hover_alpha(dir: &std::path::Path) -> anyhow::Result<Self> {
        Self::spawn_hover_with_body(
            dir,
            &Self::hover_alpha_script_path(dir),
            "HoverAlpha content",
        )
    }

    /// Get the path to the "HoverAlpha" fake LSP server script.
    pub fn hover_alpha_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_hover_alpha.sh")
    }

    /// Spawn a fake LSP server that returns a distinctive hover body
    /// ("HoverBeta content") WITH a range.
    pub fn spawn_hover_beta(dir: &std::path::Path) -> anyhow::Result<Self> {
        Self::spawn_hover_with_body(dir, &Self::hover_beta_script_path(dir), "HoverBeta content")
    }

    /// Get the path to the "HoverBeta" fake LSP server script.
    pub fn hover_beta_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_hover_beta.sh")
    }

    /// Spawn a fake LSP server whose hover is a markdown link to `url`,
    /// shown as "OpenMeLink". `url` must hold no `"`, `'` or `\\` (it is
    /// placed in the script's JSON as is).
    pub fn spawn_hover_link(dir: &std::path::Path, url: &str) -> anyhow::Result<Self> {
        Self::spawn_hover_with_body(
            dir,
            &Self::hover_link_script_path(dir),
            &format!("See [OpenMeLink]({url}) here"),
        )
    }

    /// Get the path to the hover-link fake LSP server script.
    pub fn hover_link_script_path(dir: &std::path::Path) -> std::path::PathBuf {
        dir.join("fake_lsp_server_hover_link.sh")
    }

    /// Shared helper: write and spawn a fake LSP server whose
    /// `textDocument/hover` returns `body` (markdown) with a range spanning
    /// 10 characters from the requested position.
    fn spawn_hover_with_body(
        _dir: &std::path::Path,
        script_path: &std::path::Path,
        body: &str,
    ) -> anyhow::Result<Self> {
        let (stop_tx, stop_rx) = mpsc::channel();

        // `body` is embedded via a shell variable so we don't have to escape
        // it into the JSON template; the template itself uses no `{}` so no
        // format!-escaping is needed.
        let script = format!(
            r#"#!/bin/bash

HOVER_BODY="{body}"

read_message() {{
    local content_length=0
    while IFS= read -r line; do
        line="${{line%$'\r'}}"
        if [ -z "$line" ]; then break; fi
        case "$line" in
            Content-Length:*)
                content_length="${{line#Content-Length:}}"
                content_length="${{content_length// /}}"
                ;;
        esac
    done
    if [ "$content_length" -gt 0 ] 2>/dev/null; then
        dd bs=1 count="$content_length" 2>/dev/null
    fi
}}

send_message() {{
    local message="$1"
    local length=${{#message}}
    printf "Content-Length: %d\r\n\r\n%s" "$length" "$message"
}}

while true; do
    msg=$(read_message)
    if [ -z "$msg" ]; then break; fi

    method=$(echo "$msg" | grep -o '"method":"[^"]*"' | cut -d'"' -f4)
    msg_id=$(echo "$msg" | grep -o '"id":[0-9]*' | cut -d':' -f2)

case "$method" in
    "initialize")
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"capabilities":{{"textDocumentSync":1,"hoverProvider":true}}}}}}'
        ;;
    "textDocument/hover")
        line=$(echo "$msg" | grep -o '"line":[0-9]*' | head -1 | cut -d':' -f2)
        char=$(echo "$msg" | grep -o '"character":[0-9]*' | head -1 | cut -d':' -f2)
        end_char=$((char + 10))
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"contents":{{"kind":"markdown","value":"'"$HOVER_BODY"'"}},"range":{{"start":{{"line":'$line',"character":'$char'}},"end":{{"line":'$line',"character":'$end_char'}}}}}}}}'
        ;;
    "textDocument/didOpen"|"textDocument/didChange"|"textDocument/didClose"|"initialized")
        ;;
    "textDocument/diagnostic")
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":{{"items":[],"resultId":null}}}}'
        ;;
    "shutdown")
        send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":null}}'
        break
        ;;
    *)
        if [ -n "$msg_id" ]; then
            send_message '{{"jsonrpc":"2.0","id":'$msg_id',"result":null}}'
        fi
        ;;
esac
done
"#
        );

        std::fs::write(script_path, script)?;

        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let mut perms = std::fs::metadata(script_path)?.permissions();
            perms.set_mode(0o755);
            std::fs::set_permissions(script_path, perms)?;
        }

        let handle = Some(thread::spawn(move || {
            let _ = stop_rx.recv();
        }));

        Ok(Self { handle, stop_tx })
    }

    /// Stop the server
    pub fn stop(&mut self) {
        let _ = self.stop_tx.send(());
        if let Some(handle) = self.handle.take() {
            let _ = handle.join();
        }
    }
}

impl Drop for FakeLspServer {
    fn drop(&mut self) {
        self.stop();
    }
}

// ===================================================================
// Document-tracking server
//
// Keeps its own copy of each document by applying the changes it is
// sent, exactly as a real server does, and logs that copy. Lets a test
// assert "the server holds what the buffer holds" directly, instead of
// inferring it from the diagnostics on screen (#3258).
// ===================================================================

/// How the document-tracking server below is to behave. The defaults are a
/// plain incremental server that answers nothing of its own.
#[derive(Default)]
pub struct DocumentTracking<'a> {
    /// The `textDocumentSync.change` kind it declares: 1 (the whole document
    /// for every change) or 2 (ranges). Incremental by default.
    pub sync: Option<u8>,
    /// Declare `hoverProvider` and answer `textDocument/hover` with this,
    /// which is how a test tells one server's answers from another's.
    pub hover: Option<&'a str>,
    /// Publish one error for the document while its own copy of it contains
    /// this text, and none while it does not. A test can then see "the
    /// server was told" in the editor's error indicator.
    pub error_on: Option<&'a str>,
}

impl DocumentTracking<'_> {
    /// The arguments [`write_document_tracking_server`]'s script reads these
    /// from, for the `args` of an `LspServerConfig` that runs it.
    pub fn args(&self, log_file: &std::path::Path) -> Vec<String> {
        vec![
            log_file.to_string_lossy().to_string(),
            self.sync.unwrap_or(2).to_string(),
            self.hover.unwrap_or_default().to_string(),
            self.error_on.unwrap_or_default().to_string(),
        ]
    }
}

/// A fake LSP server that keeps its own copy of the document and logs it as
/// `DOC <json-encoded text>` after each notification it applies. It also
/// logs `DIDOPEN` and `DIDCLOSE` on their own lines, so a test can count the
/// notifications a document's lifetime should produce, and `DIDSAVE <uri>
/// <json-encoded text>` for what a save handed it.
///
/// Arguments: `<log> [sync] [hover] [error-on]`, as
/// [`DocumentTracking::args`] writes them.
pub fn write_document_tracking_server(dir: &std::path::Path) -> std::path::PathBuf {
    let script = r#"#!/usr/bin/env python3
import sys, os, json

LOG = sys.argv[1]
SYNC = int(sys.argv[2]) if len(sys.argv) > 2 and sys.argv[2] else 2
HOVER = sys.argv[3] if len(sys.argv) > 3 and sys.argv[3] else None
ERROR_ON = sys.argv[4] if len(sys.argv) > 4 and sys.argv[4] else None
fin = os.fdopen(sys.stdin.fileno(), "rb", 0)
fout = os.fdopen(sys.stdout.fileno(), "wb", 0)

docs = {}


def log(msg):
    with open(LOG, "a") as f:
        f.write(msg + "\n")


def send(payload):
    body = json.dumps(payload).encode()
    fout.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)


def read_message():
    length = 0
    while True:
        line = fin.readline()
        if not line:
            return None
        line = line.strip()
        if not line:
            break
        key, _, value = line.decode().partition(":")
        if key.strip().lower() == "content-length":
            length = int(value.strip())
    if length <= 0:
        return None
    body = b""
    while len(body) < length:
        chunk = fin.read(length - len(body))
        if not chunk:
            return None
        body += chunk
    return json.loads(body.decode())


def apply_change(text, change):
    # A change with no range replaces the whole document.
    if change.get("range") is None:
        return change["text"]
    lines = text.split("\n")

    def offset(pos):
        line = max(0, min(pos["line"], len(lines) - 1))
        base = sum(len(l) + 1 for l in lines[:line])
        return base + min(pos["character"], len(lines[line]))

    start = max(0, min(offset(change["range"]["start"]), len(text)))
    end = max(start, min(offset(change["range"]["end"]), len(text)))
    return text[:start] + change["text"] + text[end:]


def track(uri):
    # What it now holds, and — when a test asked for one — an error for as
    # long as its copy contains the text that test types.
    text = docs.get(uri, "")
    log("DOC " + json.dumps(text))
    if ERROR_ON is None:
        return
    items = []
    if ERROR_ON in text:
        items = [{"range": {"start": {"line": 0, "character": 0},
                            "end": {"line": 0, "character": 1}},
                  "severity": 1, "message": "error"}]
    send({"jsonrpc": "2.0", "method": "textDocument/publishDiagnostics",
          "params": {"uri": uri, "diagnostics": items}})


while True:
    msg = read_message()
    if msg is None:
        break
    method = msg.get("method")
    params = msg.get("params") or {}

    if method == "initialize":
        caps = {"textDocumentSync": {"change": SYNC, "openClose": True,
                                     "save": {"includeText": True}}}
        if HOVER is not None:
            caps["hoverProvider"] = True
        send({"jsonrpc": "2.0", "id": msg.get("id"),
              "result": {"capabilities": caps}})
    elif method == "textDocument/hover":
        send({"jsonrpc": "2.0", "id": msg.get("id"),
              "result": {"contents": {"kind": "plaintext", "value": HOVER}}})
    elif method == "shutdown":
        send({"jsonrpc": "2.0", "id": msg.get("id"), "result": None})
    elif method == "exit":
        break
    elif method == "textDocument/didOpen":
        doc = params["textDocument"]
        docs[doc["uri"]] = doc["text"]
        log("DIDOPEN")
        track(doc["uri"])
    elif method == "textDocument/didChange":
        doc = params["textDocument"]
        uri = doc["uri"]
        text = docs.get(uri, "")
        for change in params.get("contentChanges", []):
            text = apply_change(text, change)
        docs[uri] = text
        track(uri)
    elif method == "textDocument/didSave":
        doc = params["textDocument"]
        log("DIDSAVE %s %s" % (doc["uri"], json.dumps(params.get("text"))))
    elif method == "textDocument/didClose":
        log("DIDCLOSE")
    elif msg.get("id") is not None:
        send({"jsonrpc": "2.0", "id": msg["id"], "result": None})
"#;

    let script_path = dir.join("document_tracking_lsp.py");
    std::fs::write(&script_path, script).expect("write fake server");

    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(&script_path)
            .expect("script metadata")
            .permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(&script_path, perms).expect("chmod script");
    }

    script_path
}

/// The document the server currently holds, read fresh: it appends as it works.
pub fn server_document(log_file: &std::path::Path) -> Option<String> {
    let log = std::fs::read_to_string(log_file).ok()?;
    let last = log.lines().rev().find_map(|l| l.strip_prefix("DOC "))?;
    serde_json::from_str::<String>(last).ok()
}

/// The text the server was handed by the `didSave` for the file named
/// `basename`, or `None` if it has had no such save.
pub fn saved_text(log_file: &std::path::Path, basename: &str) -> Option<String> {
    let log = std::fs::read_to_string(log_file).ok()?;
    let line = log
        .lines()
        .rev()
        .filter_map(|l| l.strip_prefix("DIDSAVE "))
        .find(|rest| {
            rest.split(' ')
                .next()
                .is_some_and(|uri| uri.ends_with(basename))
        })?;
    let (_uri, text) = line.split_once(' ')?;
    serde_json::from_str::<Option<String>>(text).ok().flatten()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_fake_lsp_server_creation() {
        let temp_dir = tempfile::tempdir().unwrap();
        let server = FakeLspServer::spawn(temp_dir.path());
        assert!(server.is_ok());
    }

    #[test]
    fn test_script_path_exists() {
        let temp_dir = tempfile::tempdir().unwrap();
        let _server = FakeLspServer::spawn(temp_dir.path()).unwrap();
        let path = FakeLspServer::script_path(temp_dir.path());
        assert!(path.exists());
    }
}
