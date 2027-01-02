//! QuickJS JavaScript runtime backend for TypeScript plugins
//!
//! This module provides a JavaScript runtime using QuickJS for executing
//! TypeScript plugins. TypeScript is transpiled to JavaScript using oxc.
//!
//! # Adding New API Methods
//!
//! When adding a new method to `JsEditorApi`, follow these steps for full type safety:
//!
//! ## 1. Define Types in `fresh-core/src/api.rs`
//!
//! If your method needs custom types (parameters or return values), define them with:
//! ```rust,ignore
//! #[derive(Debug, Clone, Serialize, Deserialize, TS)]
//! #[serde(rename_all = "camelCase")]  // Match JS naming conventions
//! #[ts(export)]  // Generates TypeScript type definition
//! pub struct MyConfig {
//!     pub field: String,
//! }
//! ```
//!
//! ## 2. Add PluginCommand Variant
//!
//! In `fresh-core/src/api.rs`, add the command variant using typed structs:
//! ```rust,ignore
//! pub enum PluginCommand {
//!     MyCommand {
//!         language: String,
//!         config: MyConfig,  // Use typed struct, not JsonValue
//!     },
//! }
//! ```
//!
//! ## 3. Implement the API Method
//!
//! In `JsEditorApi`, use typed parameters for automatic deserialization:
//! ```rust,ignore
//! /// Description of what this method does
//! pub fn my_method(&self, language: String, config: MyConfig) -> bool {
//!     self.command_sender
//!         .send(PluginCommand::MyCommand { language, config })
//!         .is_ok()
//! }
//! ```
//!
//! For methods returning complex types, use `#[plugin_api(ts_return = "Type")]`:
//! ```rust,ignore
//! #[plugin_api(ts_return = "MyResult | null")]
//! pub fn get_data<'js>(&self, ctx: rquickjs::Ctx<'js>) -> rquickjs::Result<Value<'js>> {
//!     // Serialize result to JS value
//! }
//! ```
//!
//! For async methods:
//! ```rust,ignore
//! #[plugin_api(async_promise, js_name = "myAsyncMethod", ts_return = "MyResult")]
//! #[qjs(rename = "_myAsyncMethodStart")]
//! pub fn my_async_method_start(&self, param: String) -> u64 {
//!     // Return callback ID, actual result sent via PluginResponse
//! }
//! ```
//!
//! ## 4. Register Types for Export
//!
//! In `ts_export.rs`, add your types to `get_type_decl()`:
//! ```rust,ignore
//! "MyConfig" => Some(MyConfig::decl()),
//! ```
//!
//! And import them at the top of the file.
//!
//! ## 5. Handle the Command
//!
//! In `fresh-editor/src/app/plugin_commands.rs`, add the handler:
//! ```rust,ignore
//! pub(super) fn handle_my_command(&mut self, language: String, config: MyConfig) {
//!     // Process the command
//! }
//! ```
//!
//! And dispatch it in `fresh-editor/src/app/mod.rs`.
//!
//! ## 6. Regenerate TypeScript Definitions
//!
//! Run: `cargo test -p fresh-plugin-runtime write_fresh_dts_file -- --ignored`
//!
//! This validates TypeScript syntax and writes `plugins/lib/fresh.d.ts`.

use anyhow::{anyhow, Result};
use fresh_core::api::{
    ActionSpec, BufferInfo, CompositeHunk, CreateCompositeBufferOptions, EditRuleSet,
    EditorStateSnapshot, GrammarInfoSnapshot, JsCallbackId, LanguagePackConfig,
    LspServerPackConfig, OverlayOptions, PluginCommand, PluginMarker, PluginResponse,
    ScrollbarMarker, SearchHandleRegistry, SearchHandleState, SearchTakeResult, SplitWindowOptions,
    SyntaxRegion,
};
use fresh_core::command::Command;
use fresh_core::overlay::OverlayNamespace;
use fresh_core::text_property::TextPropertyEntry;
use fresh_core::{BufferId, SplitId};
use fresh_js::{Context, Function, Object, Runtime, Value};
use fresh_parser_js::has_es_imports;
use fresh_plugin_api_macros::{plugin_api, plugin_api_impl};
use std::cell::RefCell;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::{mpsc, Arc, RwLock};

/// Plugin-API exports map shared across every `JsEditorApi` /
/// `QuickJsBackend` instance on a single runtime. Maps an export name to
/// `(exporter plugin name, persistent JS object)`.
type PluginApiExports =
    Rc<RefCell<HashMap<String, (String, fresh_js::Persistent<fresh_js::Object<'static>>)>>>;

/// A `WidgetSpec` from a plugin, or why it isn't one: malformed JSON, or
/// a `List`/`Tree` whose item keys don't match its items one to one (see
/// `WidgetSpec::item_keys_problem`).
fn parse_widget_spec(json: serde_json::Value) -> Result<fresh_core::api::WidgetSpec, String> {
    let spec: fresh_core::api::WidgetSpec =
        serde_json::from_value(json).map_err(|e| e.to_string())?;
    match spec.item_keys_problem() {
        Some(problem) => Err(problem),
        None => Ok(spec),
    }
}

/// A `WidgetMutation` from a plugin, or why it isn't one; see
/// [`parse_widget_spec`].
fn parse_widget_mutation(
    json: serde_json::Value,
) -> Result<fresh_core::api::WidgetMutation, String> {
    let mutation: fresh_core::api::WidgetMutation =
        serde_json::from_value(json).map_err(|e| e.to_string())?;
    match mutation.item_keys_problem() {
        Some(problem) => Err(problem),
        None => Ok(mutation),
    }
}

/// Convert a QuickJS Value to serde_json::Value
#[allow(clippy::only_used_in_recursion)]
fn js_to_json(ctx: &fresh_js::Ctx<'_>, val: Value<'_>) -> serde_json::Value {
    use fresh_js::Type;
    match val.type_of() {
        Type::Null | Type::Undefined | Type::Uninitialized => serde_json::Value::Null,
        Type::Bool => val
            .as_bool()
            .map(serde_json::Value::Bool)
            .unwrap_or(serde_json::Value::Null),
        Type::Int => val
            .as_int()
            .map(|n| serde_json::Value::Number(n.into()))
            .unwrap_or(serde_json::Value::Null),
        Type::Float => val
            .as_float()
            .map(|f| {
                // Emit whole-number floats as integers so serde deserializes
                // them into u8/i32/etc. (QuickJS promotes ints to float in some ops)
                if f.fract() == 0.0 && f >= i64::MIN as f64 && f <= i64::MAX as f64 {
                    serde_json::Value::Number((f as i64).into())
                } else {
                    serde_json::Number::from_f64(f)
                        .map(serde_json::Value::Number)
                        .unwrap_or(serde_json::Value::Null)
                }
            })
            .unwrap_or(serde_json::Value::Null),
        Type::String => val
            .as_string()
            .and_then(|s| s.to_string().ok())
            .map(serde_json::Value::String)
            .unwrap_or(serde_json::Value::Null),
        Type::Array => {
            if let Some(arr) = val.as_array() {
                let items: Vec<serde_json::Value> = arr
                    .iter()
                    .filter_map(|item| item.ok())
                    .map(|item| js_to_json(ctx, item))
                    .collect();
                serde_json::Value::Array(items)
            } else {
                serde_json::Value::Null
            }
        }
        Type::Object | Type::Constructor | Type::Function => {
            if let Some(obj) = val.as_object() {
                let mut map = serde_json::Map::new();
                for key in obj.keys::<String>().flatten() {
                    if let Ok(v) = obj.get::<_, Value>(&key) {
                        map.insert(key, js_to_json(ctx, v));
                    }
                }
                serde_json::Value::Object(map)
            } else {
                serde_json::Value::Null
            }
        }
        _ => serde_json::Value::Null,
    }
}

/// Convert a serde_json::Value to a QuickJS Value
fn json_to_js_value<'js>(
    ctx: &fresh_js::Ctx<'js>,
    val: &serde_json::Value,
) -> fresh_js::Result<Value<'js>> {
    match val {
        serde_json::Value::Null => Ok(Value::new_null(ctx.clone())),
        serde_json::Value::Bool(b) => Ok(Value::new_bool(ctx.clone(), *b)),
        serde_json::Value::Number(n) => {
            if let Some(i) = n.as_i64() {
                // Integers beyond i32 must go through f64 (exact below
                // 2^53) — `i as i32` would silently truncate them.
                match i32::try_from(i) {
                    Ok(small) => Ok(Value::new_int(ctx.clone(), small)),
                    Err(_) => Ok(Value::new_float(ctx.clone(), i as f64)),
                }
            } else if let Some(f) = n.as_f64() {
                Ok(Value::new_float(ctx.clone(), f))
            } else {
                Ok(Value::new_null(ctx.clone()))
            }
        }
        serde_json::Value::String(s) => {
            let js_str = fresh_js::String::from_str(ctx.clone(), s)?;
            Ok(js_str.into_value())
        }
        serde_json::Value::Array(arr) => {
            let js_arr = fresh_js::Array::new(ctx.clone())?;
            for (i, item) in arr.iter().enumerate() {
                let js_val = json_to_js_value(ctx, item)?;
                js_arr.set(i, js_val)?;
            }
            Ok(js_arr.into_value())
        }
        serde_json::Value::Object(map) => {
            let obj = fresh_js::Object::new(ctx.clone())?;
            for (key, val) in map {
                let js_val = json_to_js_value(ctx, val)?;
                obj.set(key.as_str(), js_val)?;
            }
            Ok(obj.into_value())
        }
    }
}

/// Call a JS handler function directly with structured data, bypassing JSON
/// string serialization and JS-side `JSON.parse()` + source re-parsing.
fn call_handler(ctx: &fresh_js::Ctx<'_>, handler_name: &str, event_data: &serde_json::Value) {
    let js_data = match json_to_js_value(ctx, event_data) {
        Ok(v) => v,
        Err(e) => {
            log_js_error(ctx, e, &format!("handler {} data conversion", handler_name));
            return;
        }
    };

    let globals = ctx.globals();
    let Ok(func) = globals.get::<_, fresh_js::Function>(handler_name) else {
        return;
    };

    match func.call::<_, fresh_js::Value>((js_data,)) {
        Ok(result) => attach_promise_catch(ctx, &globals, handler_name, result),
        Err(e) => log_js_error(ctx, e, &format!("handler {}", handler_name)),
    }

    run_pending_jobs_checked(ctx, &format!("emit handler {}", handler_name));
}

/// If `result` is a thenable (Promise), attach `.catch()` to surface async rejections.
fn attach_promise_catch<'js>(
    ctx: &fresh_js::Ctx<'js>,
    globals: &fresh_js::Object<'js>,
    handler_name: &str,
    result: fresh_js::Value<'js>,
) {
    let Some(obj) = result.as_object() else {
        return;
    };
    if obj.get::<_, fresh_js::Function>("then").is_err() {
        return;
    }
    let _ = globals.set("__pendingPromise", result);
    let catch_code = format!(
        r#"globalThis.__pendingPromise.catch(function(e) {{
            console.error('Handler {} async error:', e);
            throw e;
        }}); delete globalThis.__pendingPromise;"#,
        handler_name
    );
    let _ = ctx.eval::<(), _>(catch_code.as_bytes());
}

/// Get text properties at cursor position
fn get_text_properties_at_cursor_typed(
    snapshot: &Arc<RwLock<EditorStateSnapshot>>,
    buffer_id: u32,
) -> fresh_core::api::TextPropertiesAtCursor {
    use fresh_core::api::TextPropertiesAtCursor;

    let snap = match snapshot.read() {
        Ok(s) => s,
        Err(_) => return TextPropertiesAtCursor(Vec::new()),
    };
    let buffer_id_typed = BufferId(buffer_id as usize);
    let snapshot_pos = snap.buffer_cursor_positions.get(&buffer_id_typed).copied();
    let fallback_pos = if snap.active_buffer_id == buffer_id_typed {
        snap.primary_cursor.as_ref().map(|c| c.position)
    } else {
        None
    };
    let cursor_pos = match snapshot_pos.or(fallback_pos) {
        Some(pos) => pos,
        None => {
            tracing::debug!(
                "getTextPropertiesAtCursor({:?}): no cursor (snapshot_pos={:?}, active_buffer={:?})",
                buffer_id_typed,
                snapshot_pos,
                snap.active_buffer_id
            );
            return TextPropertiesAtCursor(Vec::new());
        }
    };

    let properties = match snap.buffer_text_properties.get(&buffer_id_typed) {
        Some(p) => p,
        None => {
            tracing::debug!(
                "getTextPropertiesAtCursor({:?}): no text_properties in snapshot (cursor_pos={})",
                buffer_id_typed,
                cursor_pos
            );
            return TextPropertiesAtCursor(Vec::new());
        }
    };

    let result: Vec<_> = properties
        .iter()
        .filter(|prop| prop.start <= cursor_pos && cursor_pos < prop.end)
        .map(|prop| prop.properties.clone())
        .collect();

    tracing::debug!(
        "getTextPropertiesAtCursor({:?}): cursor_pos={} (snapshot_pos={:?}, fallback_pos={:?}, active_buffer={:?}), total_props={}, matched={}",
        buffer_id_typed,
        cursor_pos,
        snapshot_pos,
        fallback_pos,
        snap.active_buffer_id,
        properties.len(),
        result.len()
    );

    TextPropertiesAtCursor(result)
}

/// Convert a JavaScript value to a string representation for console output
fn js_value_to_string(ctx: &fresh_js::Ctx<'_>, val: &Value<'_>) -> String {
    use fresh_js::Type;
    match val.type_of() {
        Type::Null => "null".to_string(),
        Type::Undefined => "undefined".to_string(),
        Type::Bool => val.as_bool().map(|b| b.to_string()).unwrap_or_default(),
        Type::Int => val.as_int().map(|n| n.to_string()).unwrap_or_default(),
        Type::Float => val.as_float().map(|f| f.to_string()).unwrap_or_default(),
        Type::String => val
            .as_string()
            .and_then(|s| s.to_string().ok())
            .unwrap_or_default(),
        Type::Object | Type::Exception => {
            // Check if this is an Error object (has message/stack properties)
            if let Some(obj) = val.as_object() {
                // Try to get error properties
                let name: Option<String> = obj.get("name").ok();
                let message: Option<String> = obj.get("message").ok();
                let stack: Option<String> = obj.get("stack").ok();

                if message.is_some() || name.is_some() {
                    // This looks like an Error object
                    let name = name.unwrap_or_else(|| "Error".to_string());
                    let message = message.unwrap_or_default();
                    if let Some(stack) = stack {
                        return format!("{}: {}\n{}", name, message, stack);
                    } else {
                        return format!("{}: {}", name, message);
                    }
                }

                // Regular object - convert to JSON
                let json = js_to_json(ctx, val.clone());
                serde_json::to_string(&json).unwrap_or_else(|_| "[object]".to_string())
            } else {
                "[object]".to_string()
            }
        }
        Type::Array => {
            let json = js_to_json(ctx, val.clone());
            serde_json::to_string(&json).unwrap_or_else(|_| "[array]".to_string())
        }
        Type::Function | Type::Constructor => "[function]".to_string(),
        Type::Symbol => "[symbol]".to_string(),
        Type::BigInt => val
            .as_big_int()
            .and_then(|b| b.clone().to_i64().ok())
            .map(|n| n.to_string())
            .unwrap_or_else(|| "[bigint]".to_string()),
        _ => format!("[{}]", val.type_name()),
    }
}

/// Format a JavaScript error with full details including stack trace
fn format_js_error(
    ctx: &fresh_js::Ctx<'_>,
    err: fresh_js::Error,
    source_name: &str,
) -> anyhow::Error {
    // Check if this is an exception that we can catch for more details
    if err.is_exception() {
        // Try to catch the exception to get the full error object
        let exc = ctx.catch();
        if !exc.is_undefined() && !exc.is_null() {
            // Try to get error message and stack from the exception object
            if let Some(exc_obj) = exc.as_object() {
                let message: String = exc_obj
                    .get::<_, String>("message")
                    .unwrap_or_else(|_| "Unknown error".to_string());
                let stack: String = exc_obj.get::<_, String>("stack").unwrap_or_default();
                let name: String = exc_obj
                    .get::<_, String>("name")
                    .unwrap_or_else(|_| "Error".to_string());

                if !stack.is_empty() {
                    return anyhow::anyhow!(
                        "JS error in {}: {}: {}\nStack trace:\n{}",
                        source_name,
                        name,
                        message,
                        stack
                    );
                } else {
                    return anyhow::anyhow!("JS error in {}: {}: {}", source_name, name, message);
                }
            } else {
                // Exception is not an object, try to convert to string
                let exc_str: String = exc
                    .as_string()
                    .and_then(|s: &fresh_js::String| s.to_string().ok())
                    .unwrap_or_else(|| format!("{:?}", exc));
                return anyhow::anyhow!("JS error in {}: {}", source_name, exc_str);
            }
        }
    }

    // Fall back to the basic error message
    anyhow::anyhow!("JS error in {}: {}", source_name, err)
}

/// Log a JavaScript error with full details
/// If panic_on_js_errors is enabled, this will panic to surface JS errors immediately
/// A JS expression reading `name` off `globalThis`, as a quoted key.
///
/// Handler names are strings a plugin chose, and plugin ids routinely carry
/// characters that are not JS identifiers — every Finder-based plugin
/// registers handlers like `_finder_git-grep_preview_tick`. Interpolated
/// after a dot, that name is not a lookup but an expression (`git` minus
/// `grep_preview_tick`), and the call dies with a ReferenceError naming a
/// function nobody wrote. Quoting the key makes any name work, including
/// one holding a quote or a backslash.
fn js_global_accessor(name: &str) -> String {
    let escaped = name
        .replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n")
        .replace('\r', "\\r");
    format!("globalThis[\"{escaped}\"]")
}

fn log_js_error(ctx: &fresh_js::Ctx<'_>, err: fresh_js::Error, context: &str) {
    let error = format_js_error(ctx, err, context);
    tracing::error!("{}", error);

    // When enabled, panic on JS errors to make them visible and fail fast
    if should_panic_on_js_errors() {
        panic!("JavaScript error in {}: {}", context, error);
    }
}

/// Global flag to panic on JS errors (enabled during testing)
static PANIC_ON_JS_ERRORS: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Enable panicking on JS errors (call this from test setup)
pub fn set_panic_on_js_errors(enabled: bool) {
    PANIC_ON_JS_ERRORS.store(enabled, std::sync::atomic::Ordering::SeqCst);
}

/// Check if panic on JS errors is enabled
fn should_panic_on_js_errors() -> bool {
    PANIC_ON_JS_ERRORS.load(std::sync::atomic::Ordering::SeqCst)
}

/// Global flag indicating a fatal JS error occurred that should terminate the plugin thread.
/// This is used because panicking inside rquickjs callbacks (FFI boundary) gets caught by
/// rquickjs's catch_unwind, so we need an alternative mechanism to signal errors.
static FATAL_JS_ERROR: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

/// Storage for the fatal error message
static FATAL_JS_ERROR_MSG: std::sync::RwLock<Option<String>> = std::sync::RwLock::new(None);

/// Set a fatal JS error - call this instead of panicking inside FFI callbacks
fn set_fatal_js_error(msg: String) {
    if let Ok(mut guard) = FATAL_JS_ERROR_MSG.write() {
        if guard.is_none() {
            // Only store the first error
            *guard = Some(msg);
        }
    }
    FATAL_JS_ERROR.store(true, std::sync::atomic::Ordering::SeqCst);
}

/// Check if a fatal JS error has occurred
pub fn has_fatal_js_error() -> bool {
    FATAL_JS_ERROR.load(std::sync::atomic::Ordering::SeqCst)
}

/// Get and clear the fatal JS error message (returns None if no error)
pub fn take_fatal_js_error() -> Option<String> {
    if !FATAL_JS_ERROR.swap(false, std::sync::atomic::Ordering::SeqCst) {
        return None;
    }
    if let Ok(mut guard) = FATAL_JS_ERROR_MSG.write() {
        guard.take()
    } else {
        Some("Fatal JS error (message unavailable)".to_string())
    }
}

/// Take the context's pending exception, and describe it (see
/// [`describe_js_error`]).
fn take_pending_js_error(ctx: &fresh_js::Ctx<'_>) -> Option<String> {
    describe_js_error(&ctx.catch())
}

/// Describe a thrown value as "message: stack" if it is an `Error` object.
/// Any other thrown value (`throw "x"`) is not reported.
///
/// `Value::is_exception` is not the test for this: it means the engine's
/// exception *marker*, which a value returned by `ctx.catch()` never is, so a
/// check on it silently dropped every exception a job left behind.
fn describe_js_error(exc: &fresh_js::Value<'_>) -> Option<String> {
    let err = exc.as_exception()?;
    Some(format!(
        "{}: {}",
        err.message().unwrap_or_default(),
        err.stack().unwrap_or_default()
    ))
}

/// Log an exception nothing handled, if there is one. If panic_on_js_errors is
/// enabled, this panics. `when` completes "Unhandled JS exception ...".
fn report_unhandled_js_error(error_msg: Option<String>, when: &str) {
    let Some(error_msg) = error_msg else {
        return;
    };
    tracing::error!("Unhandled JS exception {}: {}", when, error_msg);
    if should_panic_on_js_errors() {
        panic!("Unhandled JS exception {}: {}", when, error_msg);
    }
}

/// Run all pending jobs and check for unhandled exceptions
/// If panic_on_js_errors is enabled, this will panic on unhandled exceptions
fn run_pending_jobs_checked(ctx: &fresh_js::Ctx<'_>, context: &str) {
    let during = format!("during {}", context);

    // An exception left pending before any job ran.
    report_unhandled_js_error(take_pending_js_error(ctx), &during);

    // A drain stops at the first job that throws; draining again carries on
    // with the jobs still queued.
    while let Err(job_error) = ctx.drain_jobs() {
        match job_error.into_value(ctx) {
            Ok(exc) => report_unhandled_js_error(describe_js_error(&exc), &during),
            Err(e) => tracing::error!("A JS job failed {}: {}", during, e),
        }
    }

    // One a job left pending without failing.
    report_unhandled_js_error(
        take_pending_js_error(ctx),
        &format!("after running jobs in {}", context),
    );
}

/// Parse a TextPropertyEntry from a JS Object, as every client reads one
/// (`TextPropertyEntry::from_plugin`).
fn parse_text_property_entry(
    ctx: &fresh_js::Ctx<'_>,
    obj: &Object<'_>,
) -> Option<TextPropertyEntry> {
    TextPropertyEntry::from_plugin(&js_to_json(ctx, Value::from_object(obj.clone())))
}

/// Pending response senders type alias
pub type PendingResponses =
    Arc<std::sync::Mutex<HashMap<u64, tokio::sync::oneshot::Sender<PluginResponse>>>>;

/// Information about a loaded plugin
#[derive(Debug, Clone)]
pub struct TsPluginInfo {
    pub name: String,
    pub path: PathBuf,
    /// The folder of the installed package the plugin is an entry of, if
    /// it is one.
    pub package_dir: Option<PathBuf>,
    pub enabled: bool,
    /// `.d.ts` emit for this plugin's source, produced by oxc's
    /// isolated-declarations transformer at load time. Used to build
    /// a consolidated plugins.d.ts under `<config_dir>/types/` so
    /// `getPluginApi("foo")` can be typed without manual casts in
    /// init.ts / downstream plugins. `None` means isolated-
    /// declarations emit failed (plugin still runs).
    pub declarations: Option<String>,
}

/// Handler information for events and actions
/// Tracks state created by a plugin for cleanup on unload.
///
/// Each field records identifiers (namespaces, IDs, names) so that we can send
/// compensating `PluginCommand`s when the plugin is unloaded.
#[derive(Debug, Clone, Default)]
pub struct PluginTrackedState {
    /// (buffer_id, namespace) pairs used for overlays, conceals, soft breaks
    pub overlay_namespaces: Vec<(BufferId, String)>,
    /// (buffer_id, namespace) pairs used for virtual lines
    pub virtual_line_namespaces: Vec<(BufferId, String)>,
    /// (buffer_id, namespace) pairs used for line indicators
    pub line_indicator_namespaces: Vec<(BufferId, String)>,
    /// (buffer_id, namespace) pairs used for scrollbar markers
    pub scrollbar_marker_namespaces: Vec<(BufferId, String)>,
    /// (buffer_id, virtual_text_id) pairs
    pub virtual_text_ids: Vec<(BufferId, String)>,
    /// File explorer decoration namespaces
    pub file_explorer_namespaces: Vec<String>,
    /// Context names set by the plugin
    pub contexts_set: Vec<String>,
    // --- Phase 3: Resource cleanup ---
    /// Background process IDs spawned by this plugin that are still live:
    /// added when `spawnBackgroundProcess` issues the id, removed when the
    /// process's result callback settles or a kill is requested. Backs
    /// `isProcessRunning` and the kill-on-unload cleanup.
    pub background_process_ids: Vec<u64>,
    /// Scroll sync group IDs created by this plugin
    pub scroll_sync_group_ids: Vec<u32>,
    /// Virtual buffer IDs created by this plugin
    pub virtual_buffer_ids: Vec<BufferId>,
    /// Composite buffer IDs created by this plugin
    pub composite_buffer_ids: Vec<BufferId>,
    /// Terminal IDs created by this plugin
    pub terminal_ids: Vec<fresh_core::TerminalId>,
    /// File-watcher handles created by this plugin via
    /// `editor.watchPath`. Cleaned up by sending UnwatchPath on
    /// plugin unload.
    pub watch_handles: Vec<u64>,
    /// Timer ids from `editor.setInterval` / `setTimeout`. Cancelled on
    /// unload, so a hot-reload during plugin development doesn't leave the
    /// previous copy's timers ticking against the new one.
    pub timer_ids: Vec<u64>,
    /// Machine handles from `editor.openMachine`, each holding a connection. Closed on unload.
    pub machine_ids: Vec<u64>,
    /// Ids of the edit rule sets from `editor.registerEditRules`. Dropped on
    /// unload, so a disabled or reloaded plugin's rules stop applying.
    pub edit_rule_ids: Vec<String>,
    /// Whether the plugin added right-click menu items
    /// (`addFileExplorerMenuItem` / `addTabMenuItem`). They are dropped on
    /// unload, so a reloaded plugin does not show each item twice.
    pub has_context_menu_items: bool,
}

/// Forget a background process id (it exited or a kill was requested), so
/// `isProcessRunning` reports it as gone and unload doesn't kill it again.
/// Ids come from the backend-wide request counter, so searching every
/// plugin is unambiguous.
fn forget_background_process(
    tracked: &RefCell<HashMap<String, PluginTrackedState>>,
    process_id: u64,
) {
    for state in tracked.borrow_mut().values_mut() {
        state.background_process_ids.retain(|&id| id != process_id);
    }
}

/// Type alias for the shared async resource owner map.
/// Maps request_id → plugin_name for pending async resource creations
/// (virtual buffers, composite buffers, terminals).
/// Shared between QuickJsBackend (plugin thread) and PluginThreadHandle (main thread).
pub type AsyncResourceOwners = Arc<std::sync::Mutex<HashMap<u64, String>>>;

/// Plugin event handler registry shared between the plugin thread (which
/// reads + mutates on `on` / `off` / `emit` / `cleanup_plugin`) and the
/// editor thread (which only does cheap "does anyone listen?" lookups
/// via `has_subscribers` to gate expensive per-render hook arg building).
///
/// Switched from `Rc<RefCell<...>>` to `Arc<RwLock<...>>` so the editor
/// thread can read it lock-free in the uncontended case (read fast path).
pub type EventHandlerRegistry = Arc<RwLock<HashMap<String, Vec<PluginHandler>>>>;

#[derive(Debug, Clone)]
pub struct PluginHandler {
    pub plugin_name: String,
    pub handler_name: String,
}

/// Parse an `AnimationRect` from a JS object. Missing fields are treated
/// as 0, which renders as a zero-area rect the runner drops immediately.
fn parse_animation_rect(
    obj: &fresh_js::Object<'_>,
) -> fresh_js::Result<fresh_core::api::AnimationRect> {
    Ok(fresh_core::api::AnimationRect {
        x: obj.get::<_, u16>("x").unwrap_or(0),
        y: obj.get::<_, u16>("y").unwrap_or(0),
        width: obj.get::<_, u16>("width").unwrap_or(0),
        height: obj.get::<_, u16>("height").unwrap_or(0),
    })
}

/// Parse a `PluginAnimationKind` from a JS object keyed by `kind`. Unknown
/// kinds fall back to the default `slideIn` shape so the editor side can
/// still construct something sensible rather than crash.
fn parse_animation_kind(
    obj: &fresh_js::Object<'_>,
) -> fresh_js::Result<fresh_core::api::PluginAnimationKind> {
    use fresh_core::api::{PluginAnimationEdge, PluginAnimationKind};
    let kind: String = obj.get::<_, String>("kind").unwrap_or_default();
    match kind.as_str() {
        "slideIn" | "" => {
            let from_str: String = obj.get::<_, String>("from").unwrap_or_default();
            let from = match from_str.as_str() {
                "top" => PluginAnimationEdge::Top,
                "left" => PluginAnimationEdge::Left,
                "right" => PluginAnimationEdge::Right,
                _ => PluginAnimationEdge::Bottom,
            };
            let duration_ms: u32 = obj.get::<_, u32>("durationMs").unwrap_or(300);
            let delay_ms: u32 = obj.get::<_, u32>("delayMs").unwrap_or(0);
            Ok(PluginAnimationKind::SlideIn {
                from,
                duration_ms,
                delay_ms,
            })
        }
        other => Err(fresh_js::Error::new_from_js_message(
            "string",
            "PluginAnimationKind",
            format!("unknown animation kind: {}", other),
        )),
    }
}

/// The plugin thread's end of the command channel. While a hook's handlers
/// run (`QuickJsBackend::emit_to`) what they send is gathered, and goes to the
/// editor as one `PluginCommand::Batch` when they return.
#[derive(Clone)]
struct CommandSender {
    channel: mpsc::Sender<PluginCommand>,
    batch: Rc<RefCell<Option<Vec<PluginCommand>>>>,
    /// Something went to the editor since `QuickJsBackend::wake_editor_if_sent`
    /// last looked.
    sent: Rc<std::cell::Cell<bool>>,
}

impl CommandSender {
    // `mpsc::Sender::send`'s signature, which the callers are written against.
    #[allow(clippy::result_large_err)]
    fn send(&self, command: PluginCommand) -> Result<(), mpsc::SendError<PluginCommand>> {
        match self.batch.borrow_mut().as_mut() {
            Some(batch) => {
                batch.push(command);
                Ok(())
            }
            None => {
                self.sent.set(true);
                self.channel.send(command)
            }
        }
    }

    /// Gather what is sent from here on, unless an outer call already does.
    /// `true` when this call opened the batch, and so closes it.
    fn open_batch(&self) -> bool {
        let mut batch = self.batch.borrow_mut();
        if batch.is_some() {
            return false;
        }
        *batch = Some(Vec::new());
        true
    }

    /// Send what was gathered since `open_batch`, as one command.
    fn close_batch(&self) {
        let Some(mut commands) = self.batch.borrow_mut().take() else {
            return;
        };
        if !commands.is_empty() {
            self.sent.set(true);
        }
        let _ = match commands.len() {
            0 => Ok(()),
            1 => self.channel.send(commands.remove(0)),
            _ => self.channel.send(PluginCommand::Batch { commands }),
        };
    }
}

/// JavaScript-exposed Editor API using rquickjs class system
/// This allows proper lifetime handling for methods returning JS values
#[derive(fresh_js::class::Trace, fresh_js::JsLifetime)]
#[fresh_js::class]
pub struct JsEditorApi {
    #[qjs(skip_trace)]
    state_snapshot: Arc<RwLock<EditorStateSnapshot>>,
    #[qjs(skip_trace)]
    command_sender: CommandSender,
    #[qjs(skip_trace)]
    registered_actions: Rc<RefCell<HashMap<String, PluginHandler>>>,
    #[qjs(skip_trace)]
    event_handlers: EventHandlerRegistry,
    #[qjs(skip_trace)]
    next_request_id: Rc<RefCell<u64>>,
    #[qjs(skip_trace)]
    callback_contexts: Rc<RefCell<HashMap<u64, String>>>,
    #[qjs(skip_trace)]
    services: Arc<dyn fresh_core::services::PluginServiceBridge>,
    #[qjs(skip_trace)]
    plugin_tracked_state: Rc<RefCell<HashMap<String, PluginTrackedState>>>,
    /// `(buffer_id, version)` of the hook currently being dispatched: the buffer
    /// the `lines_changed` epoch belongs to, and that buffer's version. `None`
    /// when no epoch-bearing hook is on the stack. Set by `emit_to` around
    /// handler invocation and read by the coordinate-bearing command senders
    /// (conceals, soft-breaks, virtual lines, inline hints) via
    /// [`Self::hook_epoch_for`], which
    /// returns the epoch only for commands targeting that same buffer — versions
    /// are per-buffer, so stamping buffer A's version on a command for buffer B
    /// would remap against unrelated deltas. The plugin never threads the epoch
    /// by hand and can't forget it.
    #[qjs(skip_trace)]
    current_hook_epoch: Rc<std::cell::Cell<Option<(u32, u64)>>>,
    #[qjs(skip_trace)]
    async_resource_owners: AsyncResourceOwners,
    /// Tracks command name → owning plugin name (first-writer-wins collision detection)
    #[qjs(skip_trace)]
    registered_command_names: Rc<RefCell<HashMap<String, String>>>,
    /// Tracks grammar language → owning plugin name (first-writer-wins collision detection)
    #[qjs(skip_trace)]
    registered_grammar_languages: Rc<RefCell<HashMap<String, String>>>,
    /// Tracks language config language → owning plugin name (first-writer-wins collision detection)
    #[qjs(skip_trace)]
    registered_language_configs: Rc<RefCell<HashMap<String, String>>>,
    /// Tracks LSP server language → owning plugin name (first-writer-wins collision detection)
    #[qjs(skip_trace)]
    registered_lsp_servers: Rc<RefCell<HashMap<String, String>>>,
    /// Plugin-configuration plane (design M3): name → (exporter plugin_name,
    /// persistent JS Object). Shared across every plugin context on the
    /// same Runtime so init.ts can reach another plugin's typed API.
    #[qjs(skip_trace)]
    plugin_api_exports: PluginApiExports,
    /// Streaming-search handle registry. Shared with the editor thread so
    /// host searcher tasks write into the same `SearchHandleState` the JS
    /// side drains via `_searchHandleTake`.
    #[qjs(skip_trace)]
    search_handles: SearchHandleRegistry,
    pub plugin_name: String,
    /// What each plugin's `getPluginDir()` answers, set as it loads (see
    /// [`QuickJsBackend::set_plugin_dir`]).
    #[qjs(skip_trace)]
    plugin_dirs: Rc<RefCell<HashMap<String, PathBuf>>>,
}

// ─── Helpers for the options-taking methods ───────────────────────────
// Free functions kept out of the impl block (which is processed by the
// `plugin_api_impl` macro and would otherwise try to export them).

fn throw_js<'js>(ctx: &fresh_js::Ctx<'js>, msg: &str) -> fresh_js::Error {
    match fresh_js::String::from_str(ctx.clone(), msg) {
        Ok(s) => ctx.throw(s.into_value()),
        Err(e) => e,
    }
}

fn parse_options<'js>(
    ctx: &fresh_js::Ctx<'js>,
    method: &str,
    field: &str,
    options: fresh_js::Object<'js>,
) -> fresh_js::Result<serde_json::Map<String, serde_json::Value>> {
    let value: serde_json::Value = fresh_js::serde::from_value(options.into_value())
        .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
    match value {
        serde_json::Value::Object(m) => Ok(m),
        _ => Err(throw_js(
            ctx,
            &format!("{}(\"{}\"): options must be an object", method, field),
        )),
    }
}

fn validate_allowed_keys<'js>(
    ctx: &fresh_js::Ctx<'js>,
    method: &str,
    field: &str,
    opts: &serde_json::Map<String, serde_json::Value>,
    allowed: &[&str],
) -> fresh_js::Result<()> {
    for k in opts.keys() {
        if !allowed.contains(&k.as_str()) {
            return Err(throw_js(
                ctx,
                &format!(
                    "{}(\"{}\"): unknown option `{}` (allowed: {})",
                    method,
                    field,
                    k,
                    allowed.join(", "),
                ),
            ));
        }
    }
    Ok(())
}

// Internal helpers used by the macro-processed `impl JsEditorApi` below.
// Kept in a plain impl block so they don't get exported as JS methods.
impl JsEditorApi {
    /// The filesystem a plugin path resolves against: the local editor host for
    /// a `LocalPath`, or a window's authority (a specific window, or the active
    /// one for a bare string) otherwise.
    fn fs_for(
        &self,
        path: &fresh_core::api::PluginPath,
    ) -> Arc<dyn fresh_core::services::PluginFilesystem> {
        match path {
            fresh_core::api::PluginPath::Local(_) => self.services.local_filesystem(),
            fresh_core::api::PluginPath::Authority { window, .. } => {
                self.services.authority_filesystem(window.as_ref())
            }
        }
    }

    /// A `defineConfigX(name, options)` call (`method`): its field checked
    /// and built as every client's plugin host builds it
    /// (`fresh_core::plugin_schemas::config_field`), registered with the
    /// host, and the value the call answers (the user's when the field
    /// takes it, else the default).
    fn define_config<'js>(
        &self,
        ctx: &fresh_js::Ctx<'js>,
        method: &str,
        name: &str,
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<serde_json::Value> {
        // The order a map's `value` names its fields in, read from the JS
        // object itself: the JSON form sorts its keys.
        let order: Vec<String> = options
            .get::<_, fresh_js::Object>("value")
            .map(|v| v.keys::<String>().flatten().collect())
            .unwrap_or_default();
        let options: serde_json::Value = fresh_js::serde::from_value(options.into_value())
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        let field = fresh_core::plugin_schemas::config_field(method, name, &options, &order)
            .map_err(|e| throw_js(ctx, &e))?;
        let value = fresh_core::plugin_schemas::config_field_value(
            &field,
            self.current_field_value(name).as_ref(),
        );
        self.send_field_registration(name, field);
        Ok(value)
    }

    /// Send an AddPluginConfigField command to the host.
    fn send_field_registration(&self, field_name: &str, field_schema: serde_json::Value) {
        let _ = self
            .command_sender
            .send(PluginCommand::AddPluginConfigField {
                plugin_name: self.plugin_name.clone(),
                field_name: field_name.to_string(),
                field_schema,
            });
    }

    /// The active hook's epoch (buffer version) to stamp onto a coordinate
    /// command targeting `buffer_id` — but only if it's the same buffer the hook
    /// fired for, since versions are per-buffer. Returns `None` otherwise (the
    /// command is applied verbatim). Auto-stamping here is what lets the plugin
    /// emit coordinate commands without threading the epoch by hand.
    fn hook_epoch_for(&self, buffer_id: u32) -> Option<u64> {
        self.current_hook_epoch
            .get()
            .filter(|(b, _)| *b == buffer_id)
            .map(|(_, epoch)| epoch)
    }

    /// Look up the current value of one of this plugin's settings
    /// fields from the snapshot. Returns `None` if not yet present.
    fn current_field_value(&self, field_name: &str) -> Option<serde_json::Value> {
        self.state_snapshot.read().ok().and_then(|s| {
            s.config
                .pointer(&format!(
                    "/plugins/{}/settings/{}",
                    self.plugin_name, field_name
                ))
                .cloned()
        })
    }

    /// Build the wire-format cursor-activation rule from `addConceal` /
    /// `addSoftBreak`'s optional trailing parameters. Unknown activation
    /// strings and missing scope bounds fall back to `None` (always
    /// active) rather than erroring — a plugin bug should degrade to
    /// today's behavior, not break rendering.
    fn parse_activation(
        activation: Option<String>,
        scope_start: Option<u32>,
        scope_end: Option<u32>,
    ) -> Option<fresh_core::api::MarkerActivation> {
        let if_cursor_in = match activation.as_deref() {
            Some("if-cursor-in") => true,
            Some("unless-cursor-in") => false,
            _ => return None,
        };
        let (Some(start), Some(end)) = (scope_start, scope_end) else {
            return None;
        };
        Some(fresh_core::api::MarkerActivation {
            if_cursor_in,
            scope_start: start as usize,
            scope_end: end as usize,
        })
    }

    /// Build `addSoftBreak`'s optional continuation-row prefix from its JS
    /// object. A missing or empty `text` yields `None` — an empty prefix is
    /// indistinguishable from no prefix, and storing one would make the
    /// renderer emit a zero-width token per wrapped row for nothing.
    fn parse_soft_break_prefix(
        obj: fresh_js::Object<'_>,
    ) -> Option<fresh_core::api::SoftBreakPrefix> {
        use fresh_core::api::OverlayColorSpec;

        fn parse_color_spec(key: &str, obj: &fresh_js::Object<'_>) -> Option<OverlayColorSpec> {
            if let Ok(theme_key) = obj.get::<_, String>(key) {
                if !theme_key.is_empty() {
                    return Some(OverlayColorSpec::ThemeKey(theme_key));
                }
            }
            if let Ok(arr) = obj.get::<_, Vec<u8>>(key) {
                if arr.len() >= 3 {
                    return Some(OverlayColorSpec::Rgb(arr[0], arr[1], arr[2]));
                }
            }
            None
        }

        let text: String = obj.get("text").ok()?;
        if text.is_empty() {
            return None;
        }
        Some(fresh_core::api::SoftBreakPrefix {
            text,
            fg: parse_color_spec("fg", &obj),
            bg: parse_color_spec("bg", &obj),
            bold: obj.get("bold").unwrap_or(false),
            italic: obj.get("italic").unwrap_or(false),
        })
    }
}

/// `labelAlign` from the mount options.
///
/// **An unrecognised value warns instead of quietly meaning `left`.** The
/// option is a bare string at the end of a positional argument list, so
/// `"Right"` or `"end"` is a plausible typo, and its only symptom would be
/// a form that silently keeps the default gutter — the hardest kind of
/// bug to attribute to the call that caused it.
fn parse_label_align(v: Option<&str>) -> fresh_core::api::LabelAlign {
    match v {
        Some("right") => fresh_core::api::LabelAlign::Right,
        Some("left") | None => fresh_core::api::LabelAlign::Left,
        Some(other) => {
            tracing::warn!(
                "mountFloatingWidget: labelAlign {other:?} is not \"left\" or \"right\"; using \"left\""
            );
            fresh_core::api::LabelAlign::Left
        }
    }
}

/// The trust of the project other than the workspace's that the file at `path`
/// belongs to: the innermost one around it.
fn project_trust<'a>(
    state: &'a EditorStateSnapshot,
    path: Option<&str>,
) -> Option<&'a fresh_core::api::ProjectTrust> {
    let path = Path::new(path?);
    let project = state
        .project_trust
        .iter()
        .filter(|p| path.starts_with(&p.folder))
        .max_by_key(|p| Path::new(&p.folder).components().count())?;
    let inside =
        path.starts_with(&state.working_dir) && state.working_dir.starts_with(&project.folder);
    (!inside).then_some(project)
}

#[plugin_api_impl]
#[fresh_js::methods(rename_all = "camelCase")]
impl JsEditorApi {
    #[plugin_api(section = "Plugin Info")]
    /// Get the plugin API version. Plugins can check this to verify
    /// the editor supports the features they need.
    pub fn api_version(&self) -> u32 {
        2
    }

    /// The latest release's notes — its version and one short line per
    /// change — compiled in from the changelog when the editor was built.
    /// `null` for a build made without the changelog. The welcome screen
    /// lists them as "What's new".
    #[plugin_api(ts_return = "ReleaseNotes | null")]
    pub fn release_notes<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let notes = self
            .state_snapshot
            .read()
            .ok()
            .and_then(|s| s.release_notes.clone());
        fresh_js::serde::to_value(ctx, &notes)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// The name of the plugin this `editor` handle belongs to. Used by the
    /// M3 plugin-API plane (`exportPluginApi` tags the exporter). Plugin
    /// authors generally don't call this directly.
    pub fn plugin_name(&self) -> String {
        self.plugin_name.clone()
    }

    #[plugin_api(section = "Plugin APIs")]
    /// Publish a typed API surface under `name`. Another plugin (typically
    /// `init.ts`) can reach it later via `getPluginApi(name)`. Calling
    /// again with the same `name` replaces the previous registration
    /// (idempotent — reload works). Exports are auto-dropped when the
    /// calling plugin is unloaded.
    ///
    /// Returns `true` on success. Rejects with a TypeError if `name` is
    /// empty or `api` is not an object (functions and primitives are not
    /// valid API surfaces — only objects).
    #[plugin_api(ts_return = "boolean")]
    pub fn export_plugin_api<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        api: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        if name.is_empty() {
            let msg =
                fresh_js::String::from_str(ctx.clone(), "exportPluginApi: name must be non-empty")?;
            return Err(ctx.throw(msg.into_value()));
        }
        let obj = match api.as_object() {
            Some(o) => o.clone(),
            None => {
                let msg = fresh_js::String::from_str(
                    ctx.clone(),
                    "exportPluginApi: api must be an object",
                )?;
                return Err(ctx.throw(msg.into_value()));
            }
        };
        let persistent = fresh_js::Persistent::save(&ctx, obj);
        self.plugin_api_exports
            .borrow_mut()
            .insert(name, (self.plugin_name.clone(), persistent));
        Ok(true)
    }

    /// Look up a plugin API previously published via `exportPluginApi`.
    /// Returns the api object (restored into the caller's context) or
    /// `null` if no plugin exports under that name.
    #[plugin_api(ts_return = "unknown | null")]
    pub fn get_plugin_api<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
    ) -> fresh_js::Result<fresh_js::Value<'js>> {
        let persistent = self
            .plugin_api_exports
            .borrow()
            .get(&name)
            .map(|(_exporter, p)| p.clone());
        match persistent {
            Some(p) => {
                let restored = p.restore(&ctx)?;
                Ok(restored.into_value())
            }
            None => Ok(fresh_js::Value::new_null(ctx)),
        }
    }

    #[plugin_api(section = "Buffer Queries")]
    /// Get the active buffer ID (0 if none)
    /// This is the buffer in the focused editor pane. Use the ID with other
    /// buffer operations such as insertText.
    pub fn get_active_buffer_id(&self) -> u32 {
        self.state_snapshot
            .read()
            .map(|s| s.active_buffer_id.0 as u32)
            .unwrap_or(0)
    }

    #[plugin_api(section = "Splits")]
    /// Get the active split ID
    /// This is the ID of the focused split pane. Use it with focusSplit,
    /// setSplitBuffer or createVirtualBufferInExistingSplit to manage split
    /// layouts.
    pub fn get_active_split_id(&self) -> u32 {
        self.state_snapshot
            .read()
            .map(|s| s.active_split_id as u32)
            .unwrap_or(0)
    }

    #[plugin_api(section = "Search & Replace")]
    /// Returns true when search highlights are currently active in the buffer.
    /// Becomes true after a search is confirmed; false once cleared.
    #[plugin_api]
    pub fn has_active_search(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.has_active_search)
            .unwrap_or(false)
    }

    #[plugin_api(section = "Buffer Queries")]
    /// List all open buffers - returns array of BufferInfo objects
    ///
    /// @param windowId - List this window's buffers (from `listWindows()`)
    /// instead of the active window's. A buffer of a window not on screen
    /// is in no split, so its `view_mode`, `splits` and the like describe
    /// nothing visible. An unknown window has none. Such a buffer's id works
    /// with `searchBuffer`, and with `showBuffer` once its window is active;
    /// `getBufferInfo` and the other buffer reads answer for the active
    /// window's buffers only.
    #[plugin_api(ts_return = "BufferInfo[]")]
    pub fn list_buffers<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "WindowId")] window_id: fresh_js::function::Opt<String>,
    ) -> fresh_js::Result<Value<'js>> {
        let buffers: Vec<BufferInfo> = if let Ok(s) = self.state_snapshot.read() {
            match window_id.0.map(fresh_core::WindowId::from_string) {
                Some(id) if Some(&id) != s.active_window_id.as_ref() => {
                    s.background_buffers.get(&id).cloned().unwrap_or_default()
                }
                _ => s.buffers.values().cloned().collect(),
            }
        } else {
            Vec::new()
        };
        fresh_js::serde::to_value(ctx, &buffers)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Languages & LSP")]
    /// List all available grammars with source info - returns array of GrammarInfo objects
    /// Grammars come from all sources: built-in, user-installed, language packs,
    /// bundles and plugin-registered.
    /// Each entry has `name` (use it in the config `grammar` field), `source`
    /// (where the grammar is from, e.g. "built-in" or "plugin (myplugin)") and
    /// `file_extensions` (the file extensions associated with the grammar).
    #[plugin_api(ts_return = "GrammarInfoSnapshot[]")]
    pub fn list_grammars<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let grammars: Vec<GrammarInfoSnapshot> = if let Ok(s) = self.state_snapshot.read() {
            s.available_grammars.clone()
        } else {
            Vec::new()
        };
        fresh_js::serde::to_value(ctx, &grammars)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    // Reads the per-tick snapshot, so it never crosses the IPC boundary.
    #[plugin_api(section = "Macros")]
    /// Register keys of all recorded macros in the active session, sorted.
    #[plugin_api(ts_return = "string[]")]
    pub fn list_macros(&self) -> Vec<String> {
        if let Ok(s) = self.state_snapshot.read() {
            s.macros.iter().map(|m| m.register.clone()).collect()
        } else {
            Vec::new()
        }
    }

    /// The recorded steps of the macro under `register` as `ActionSpec[]`, or
    /// `null` if no macro is stored there. The returned array is the exact
    /// shape `editor.executeActions` accepts, so a macro round-trips into a
    /// replay script with no translation — this equivalence is the core of the
    /// macro<->code bridge.
    #[plugin_api(ts_return = "ActionSpec[] | null")]
    pub fn get_macro<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        register: String,
    ) -> fresh_js::Result<Value<'js>> {
        let steps = if let Ok(s) = self.state_snapshot.read() {
            s.macros
                .iter()
                .find(|m| m.register == register)
                .map(|m| m.steps.clone())
        } else {
            None
        };
        match steps {
            Some(steps) => fresh_js::serde::to_value(ctx, &steps)
                .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string())),
            None => Ok(Value::new_null(ctx)),
        }
    }

    /// Define (or replace) the macro under `register` from a step list. Lets
    /// `init.ts` seed registers at startup so a saved macro plays back exactly
    /// like a hand-recorded one. Returns true if the command was queued.
    pub fn define_macro(&self, register: String, steps: Vec<ActionSpec>) -> bool {
        self.command_sender
            .send(PluginCommand::DefineMacro { register, steps })
            .is_ok()
    }

    /// Play the macro stored under `register` (same effect as the built-in
    /// "play macro" action). Returns true if the command was queued.
    pub fn play_macro(&self, register: String) -> bool {
        self.command_sender
            .send(PluginCommand::PlayMacroByRegister { register })
            .is_ok()
    }

    #[plugin_api(section = "Logging")]

    /// Log a debug message from a plugin.
    /// The message goes to the editor's log file at debug level, prefixed with
    /// "Plugin:". It is written only when the log filter (RUST_LOG) allows
    /// that level. Useful for plugin development and troubleshooting.
    ///
    /// @param msg - Debug message; include context like function name and relevant
    /// values
    pub fn debug(&self, msg: String) {
        tracing::debug!("Plugin: {}", msg);
    }

    /// Log an info message from a plugin.
    /// The message goes to the editor's log file at info level, prefixed with
    /// "Plugin:". It is written only when the log filter (RUST_LOG) allows
    /// that level. Use for important operational messages.
    pub fn info(&self, msg: String) {
        tracing::info!("Plugin: {}", msg);
    }

    /// Log a warning message from a plugin.
    /// The message goes to the editor's log file at warn level, prefixed with
    /// "Plugin:". It is written only when the log filter (RUST_LOG) allows
    /// that level. Use for warnings that don't prevent operation but
    /// indicate issues.
    pub fn warn(&self, msg: String) {
        tracing::warn!("Plugin: {}", msg);
    }

    /// Log an error message from a plugin.
    /// The message goes to the editor's log file at error level, prefixed with
    /// "Plugin:". It is written only when the log filter (RUST_LOG) allows
    /// that level. Use for critical errors that need attention.
    pub fn error(&self, msg: String) {
        tracing::error!("Plugin: {}", msg);
    }

    #[plugin_api(section = "Status Bar")]

    /// Display a transient message in the editor's status bar.
    /// The message stays until the next status update replaces it. An empty
    /// message clears it. Use for feedback on completed operations (e.g. "File
    /// saved", "2 matches found").
    ///
    /// @param msg - Text to display; keep short (status bar has limited width)
    pub fn set_status(&self, msg: String) {
        let _ = self
            .command_sender
            .send(PluginCommand::SetStatus { message: msg });
    }

    #[plugin_api(section = "Clipboard")]

    pub fn copy_to_clipboard(&self, text: String) {
        let _ = self
            .command_sender
            .send(PluginCommand::SetClipboard { text });
    }

    /// Copy text to the clipboard.
    /// Copies the text to both the internal and the system clipboard. The system
    /// copy uses OSC 52 and arboard, as enabled in the clipboard settings.
    pub fn set_clipboard(&self, text: String) {
        let _ = self
            .command_sender
            .send(PluginCommand::SetClipboard { text });
    }

    #[plugin_api(section = "Modes & Keybindings")]
    /// Get the display label for a keybinding by action name and optional mode.
    /// Returns null if no binding is found.
    pub fn get_keybinding_label(&self, action: String, mode: Option<String>) -> Option<String> {
        if let Some(mode_name) = mode {
            let key = format!("{}\0{}", action, mode_name);
            if let Ok(snapshot) = self.state_snapshot.read() {
                return snapshot.keybinding_labels.get(&key).cloned();
            }
        }
        None
    }

    #[plugin_api(section = "Commands")]
    /// Register a command in the command palette (Ctrl+P).
    ///
    /// Usually you should omit `context` so the command is always visible.
    /// If provided, the command is **hidden** unless your plugin has activated
    /// that context with `editor.setContext(name, true)` or the focused buffer's
    /// virtual mode (from `defineMode()`) matches. This is for plugin-defined
    /// contexts only (e.g. `"tour-active"`, `"review-mode"`), not built-in
    /// editor modes.
    ///
    /// @param name - Display name shown in the command palette
    /// @param description - Description shown alongside the command
    /// @param handlerName - Name of the `globalThis` function to call
    pub fn register_command<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        description: String,
        handler_name: String,
        #[plugin_api(ts_type = "string | null")] context: fresh_js::function::Opt<
            fresh_js::Value<'js>,
        >,
        #[plugin_api(ts_type = "{ terminalBypass?: boolean } | null")]
        options: fresh_js::function::Opt<fresh_js::Value<'js>>,
    ) -> fresh_js::Result<bool> {
        // Use stored plugin name instead of global lookup
        let plugin_name = self.plugin_name.clone();
        // Extract context string - handle null, undefined, or missing
        let context_str: Option<String> = context.0.and_then(|v| {
            if v.is_null() || v.is_undefined() {
                None
            } else {
                v.as_string().and_then(|s| s.to_string().ok())
            }
        });

        tracing::debug!(
            "registerCommand: plugin='{}', name='{}', handler='{}'",
            plugin_name,
            name,
            handler_name
        );

        // First-writer-wins: check if another plugin already registered this command name
        // Names starting with '%' are per-plugin i18n keys (e.g. "%cmd.reload") that resolve
        // to different display strings per plugin, so they are scoped by plugin name.
        let tracking_key = if name.starts_with('%') {
            format!("{}:{}", plugin_name, name)
        } else {
            name.clone()
        };
        {
            let names = self.registered_command_names.borrow();
            if let Some(existing_plugin) = names.get(&tracking_key) {
                if existing_plugin != &plugin_name {
                    let msg = format!(
                        "Command '{}' already registered by plugin '{}'",
                        name, existing_plugin
                    );
                    tracing::warn!("registerCommand collision: {}", msg);
                    return Err(
                        ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value())
                    );
                }
                // Same plugin re-registering its own command is allowed (hot-reload)
            }
        }

        // Record ownership
        self.registered_command_names
            .borrow_mut()
            .insert(tracking_key, plugin_name.clone());

        // Store action handler mapping with its plugin name
        self.registered_actions.borrow_mut().insert(
            handler_name.clone(),
            PluginHandler {
                plugin_name: self.plugin_name.clone(),
                handler_name: handler_name.clone(),
            },
        );

        // Extract the options bag. JS shape: `{ terminalBypass: true }` or
        // omitted/null. Anything of the wrong shape is ignored — each field
        // stays at its safe default (no bypass).
        let options_obj = options.0.and_then(|v| {
            if v.is_null() || v.is_undefined() {
                None
            } else {
                v.into_object()
            }
        });
        let terminal_bypass: bool = options_obj
            .as_ref()
            .and_then(|obj| obj.get::<&str, bool>("terminalBypass").ok())
            .unwrap_or(false);

        // Register with editor
        let command = Command {
            name: name.clone(),
            description,
            action_name: handler_name,
            plugin_name,
            custom_contexts: context_str.into_iter().collect(),
            terminal_bypass,
        };

        Ok(self
            .command_sender
            .send(PluginCommand::RegisterCommand { command })
            .is_ok())
    }

    /// Unregister a command by name
    pub fn unregister_command(&self, name: String) -> bool {
        // Clear ownership tracking so another plugin can register this name
        // Use same scoping logic as register_command for %-prefixed i18n keys
        let tracking_key = if name.starts_with('%') {
            format!("{}:{}", self.plugin_name, name)
        } else {
            name.clone()
        };
        self.registered_command_names
            .borrow_mut()
            .remove(&tracking_key);
        self.command_sender
            .send(PluginCommand::UnregisterCommand {
                name,
                plugin_name: self.plugin_name.clone(),
            })
            .is_ok()
    }

    /// Set a context (for keybinding conditions)
    /// Custom contexts also control command visibility: a command registered
    /// with a context is shown only while that context is active. For example,
    /// setting "config-editor" makes the config editor commands visible.
    /// Contexts a plugin sets are cleared when the plugin unloads.
    ///
    /// @param name - Context name (e.g. "config-editor")
    /// @param active - Whether the context is active (true = set, false = unset)
    pub fn set_context(&self, name: String, active: bool) -> bool {
        // Track context name for cleanup on unload
        if active {
            self.plugin_tracked_state
                .borrow_mut()
                .entry(self.plugin_name.clone())
                .or_default()
                .contexts_set
                .push(name.clone());
        }
        self.command_sender
            .send(PluginCommand::SetContext { name, active })
            .is_ok()
    }

    /// Execute a built-in action
    /// The action is given by name, e.g. "move_word_right" or "move_line_end".
    /// The vi mode plugin uses this to run motions. The action is queued and
    /// runs after the call returns; the result says whether it was queued.
    /// An unknown action name is only logged as a warning.
    ///
    /// @param actionName - Action name (e.g. "move_word_right", "move_line_end")
    pub fn execute_action(&self, action_name: String) -> bool {
        self.command_sender
            .send(PluginCommand::ExecuteAction { action_name })
            .is_ok()
    }

    // The request id comes from a `RunCommand` on the agent command channel.
    /// Answer a command that was dispatched with a request id: one started
    /// from outside the editor (for example by an agent driving it) whose
    /// caller waits for the command's result.
    ///
    /// Plugins do not normally call this: the host wraps every such dispatch so
    /// that whatever the handler *returns* — or the promise it returns, once it
    /// resolves — becomes the answer, and a throw becomes the failure. Call it
    /// directly only to answer early, or to answer from somewhere other than
    /// the handler's own return path. `output` is the JSON-encoded result the
    /// caller prints; answering an unknown or already-answered id is a no-op.
    pub fn complete_command(
        &self,
        request_id: f64,
        ok: bool,
        output: Option<String>,
        error: Option<String>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::CompleteCommand {
                request_id: request_id as u64,
                ok,
                output,
                error,
            })
            .is_ok()
    }

    #[plugin_api(section = "Prompts")]
    /// Cancel the active prompt / overlay — the same teardown the
    /// Escape key triggers. Lets a plugin dismiss a prompt it opened
    /// (e.g. exporting Live Grep results to a dock panel) without
    /// routing a synthetic keypress.
    pub fn cancel_prompt(&self) -> bool {
        self.command_sender
            .send(PluginCommand::CancelPrompt)
            .is_ok()
    }

    #[plugin_api(section = "Status Bar")]
    /// Register a custom statusbar token.
    /// Token will be named "plugin_name:token_name" where plugin_name is the current plugin.
    /// Returns true if registration succeeded, false if invalid or already registered.
    pub fn register_status_bar_element(&self, token_name: String, title: String) -> bool {
        let plugin_name = self.plugin_name.clone();
        self.command_sender
            .send(PluginCommand::RegisterStatusBarElement {
                plugin_name,
                token_name,
                title,
            })
            .is_ok()
    }

    /// Set the value of a status-bar token for a specific buffer.
    /// The full token key sent to the editor is "plugin_name:token_name".
    pub fn set_status_bar_value(&self, buffer_id: u64, token_name: String, value: String) -> bool {
        let key = format!("{}:{}", self.plugin_name, token_name);
        self.command_sender
            .send(PluginCommand::SetStatusBarValue {
                buffer_id,
                key,
                value,
            })
            .is_ok()
    }

    /// Publish a named value for web UI skins. A skin's `furniture.html` shows
    /// it with `data-bind="<plugin name>:<name>"` (as text), or as a CSS custom
    /// property with `data-bind-var="--prop:<plugin name>:<name>"` (numbers stay
    /// unitless, for gauges and bars). Values are editor-wide, not persisted,
    /// and dropped when the plugin unloads; an empty `value` removes one.
    /// Publishing the same value again costs no redraw.
    pub fn set_skin_value(&self, name: String, value: String) -> bool {
        let key = format!("{}:{}", self.plugin_name, name);
        self.command_sender
            .send(PluginCommand::SetSkinValue { key, value })
            .is_ok()
    }

    #[plugin_api(section = "Translation")]
    /// Translate a string - reads plugin name from __pluginName__ global
    /// Args is optional - can be omitted, undefined, null, or an object
    pub fn t<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        key: String,
        args: fresh_js::function::Rest<Value<'js>>,
    ) -> String {
        // Use stored plugin name instead of global lookup
        let plugin_name = self.plugin_name.clone();
        // Convert args to HashMap - args.0 is a Vec of the rest arguments
        let args_map: HashMap<String, String> = if let Some(first_arg) = args.0.first() {
            if let Some(obj) = first_arg.as_object() {
                let mut map = HashMap::new();
                for k in obj.keys::<String>().flatten() {
                    if let Ok(v) = obj.get::<_, String>(&k) {
                        map.insert(k, v);
                    }
                }
                map
            } else {
                HashMap::new()
            }
        } else {
            HashMap::new()
        };
        self.services.translate(&plugin_name, &key, &args_map)
    }

    #[plugin_api(section = "Cursors & Viewport")]
    /// Get cursor position in active buffer
    /// The position is a byte offset, not a character index. Returns 0 if there
    /// is no cursor. For multiple cursors, use `getAllCursors`.
    pub fn get_cursor_position(&self) -> u32 {
        self.state_snapshot
            .read()
            .ok()
            .and_then(|s| s.primary_cursor.as_ref().map(|c| c.position as u32))
            .unwrap_or(0)
    }

    #[plugin_api(section = "Buffer Queries")]
    /// Get file path for a buffer
    /// Returns an empty string for unsaved buffers, virtual buffers, or an
    /// unknown buffer ID. Use the path to determine file type, construct related
    /// paths, or display to the user.
    pub fn get_buffer_path(&self, buffer_id: u32) -> String {
        if let Ok(s) = self.state_snapshot.read() {
            if let Some(b) = s.buffers.get(&BufferId(buffer_id as usize)) {
                if let Some(p) = &b.path {
                    return p.to_string_lossy().to_string();
                }
            }
        }
        String::new()
    }

    /// Get buffer length in bytes
    /// Returns 0 if the buffer doesn't exist.
    pub fn get_buffer_length(&self, buffer_id: u32) -> u32 {
        if let Ok(s) = self.state_snapshot.read() {
            if let Some(b) = s.buffers.get(&BufferId(buffer_id as usize)) {
                return b.length as u32;
            }
        }
        0
    }

    /// Check if buffer has unsaved changes
    /// Returns false if the buffer doesn't exist. Setting a virtual buffer's
    /// content does not mark it modified.
    pub fn is_buffer_modified(&self, buffer_id: u32) -> bool {
        if let Ok(s) = self.state_snapshot.read() {
            if let Some(b) = s.buffers.get(&BufferId(buffer_id as usize)) {
                return b.modified;
            }
        }
        false
    }

    #[plugin_api(section = "Opening, Saving & Closing")]
    /// Save a buffer to a specific file path
    /// Used by :w filename to save unnamed buffers or save-as
    pub fn save_buffer_to_path(&self, buffer_id: u32, path: String) -> bool {
        self.command_sender
            .send(PluginCommand::SaveBufferToPath {
                buffer_id: BufferId(buffer_id as usize),
                path: std::path::PathBuf::from(path),
            })
            .is_ok()
    }

    #[plugin_api(section = "Buffer Queries")]
    /// Get buffer info by ID
    /// Returns null if the buffer doesn't exist.
    #[plugin_api(ts_return = "BufferInfo | null")]
    pub fn get_buffer_info<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
    ) -> fresh_js::Result<Value<'js>> {
        let info = if let Ok(s) = self.state_snapshot.read() {
            s.buffers.get(&BufferId(buffer_id as usize)).cloned()
        } else {
            None
        };
        fresh_js::serde::to_value(ctx, &info)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Cursors & Viewport")]
    /// Get primary cursor info for active buffer
    /// The result includes the cursor's selection, if any. Returns null if there
    /// is no active cursor.
    #[plugin_api(ts_return = "CursorInfo | null")]
    pub fn get_primary_cursor<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let cursor = if let Ok(s) = self.state_snapshot.read() {
            s.primary_cursor.clone()
        } else {
            None
        };
        fresh_js::serde::to_value(ctx, &cursor)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Get all cursors for active buffer
    #[plugin_api(ts_return = "CursorInfo[]")]
    pub fn get_all_cursors<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let cursors = if let Ok(s) = self.state_snapshot.read() {
            s.all_cursors.clone()
        } else {
            Vec::new()
        };
        fresh_js::serde::to_value(ctx, &cursors)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Get all cursor positions as byte offsets
    ///
    /// Returns an empty array if there are no cursors. For selection info use
    /// `getAllCursors` instead.
    #[plugin_api(ts_return = "number[]")]
    pub fn get_all_cursor_positions<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
    ) -> fresh_js::Result<Value<'js>> {
        let positions: Vec<u32> = if let Ok(s) = self.state_snapshot.read() {
            s.all_cursors.iter().map(|c| c.position as u32).collect()
        } else {
            Vec::new()
        };
        fresh_js::serde::to_value(ctx, &positions)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Get viewport info for active buffer
    #[plugin_api(ts_return = "ViewportInfo | null")]
    pub fn get_viewport<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let viewport = if let Ok(s) = self.state_snapshot.read() {
            s.viewport.clone()
        } else {
            None
        };
        fresh_js::serde::to_value(ctx, &viewport)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Splits")]
    /// A split's text area exactly as it is on screen: every cell of every
    /// row, gutter included, with its character and colours, plus the
    /// buffer byte each row starts at.
    ///
    /// This is the editor's own drawing, after line wrapping, folding, tab
    /// expansion, horizontal scrolling, concealment and the theme, so a
    /// plugin that wants to copy or animate what the user sees never has to
    /// re-create any of that. The promise resolves after the next frame is
    /// drawn, so a command run from the command palette gets the pane
    /// without the palette over it; it waits for as long as the editor does
    /// not draw. It is the whole picture on screen at that moment: a popup
    /// or hover on top of the split, the dimming of other splits while a
    /// terminal has the keyboard, and the frames of a tab-switch slide are
    /// all part of it.
    ///
    /// Meant for an occasional snapshot (when a command starts), not for
    /// every frame: each call describes every cell of the split.
    ///
    /// Resolves to `null` when the split is not drawn in the active window
    /// (hidden behind a maximized split), or not drawn as buffer text (a
    /// side-by-side diff view, or a widget panel a plugin draws). A buffer
    /// group's panels are drawn as text and are answered; with no `splitId`,
    /// the focused panel is the one read.
    ///
    /// @param splitId - The split to read; omitted or `null` reads the active split (in a focused buffer group, its focused panel)
    #[plugin_api(
        async_promise,
        js_name = "getRenderedRows",
        ts_return = "RenderedPane | null"
    )]
    #[qjs(rename = "_getRenderedRowsStart")]
    pub fn get_rendered_rows_start<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        split_id: fresh_js::function::Opt<Option<u32>>,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();
        let split_id = split_id.0.flatten().map(|s| SplitId(s as usize));
        let _ = self
            .command_sender
            .send(PluginCommand::RequestRenderedRows {
                split_id,
                request_id: id,
            });
        Ok(id)
    }

    #[plugin_api(section = "Windows")]
    /// Total terminal dimensions in cells. Unlike `getViewport()`
    /// (which reports the active split, shrunk by any vertical
    /// split layout), this reflects the full terminal — what a
    /// floating overlay sized by `heightPct` actually gets.
    #[plugin_api(ts_return = "ScreenSize")]
    pub fn get_screen_size<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let size = if let Ok(s) = self.state_snapshot.read() {
            fresh_core::api::ScreenSize {
                width: s.terminal_width,
                height: s.terminal_height,
            }
        } else {
            fresh_core::api::ScreenSize {
                width: 0,
                height: 0,
            }
        };
        fresh_js::serde::to_value(ctx, size)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Windows")]
    /// Whether the terminal Fresh runs in shows pictures in pixels (kitty
    /// graphics, or sixel), rather than as colored half blocks, which give a
    /// cell two pixels: too few for text or fine lines. A plugin can show
    /// something else where a picture would not read, such as a text
    /// rendering of it.
    pub fn terminal_draws_pixels(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.terminal_draws_pixels)
            .unwrap_or(false)
    }

    #[plugin_api(section = "Splits")]
    /// List every split with its active buffer and viewport.
    ///
    /// Plugins that need to operate on every visible buffer
    /// simultaneously (multi-split flash labels, syncing decorations
    /// across panes, …) iterate this list rather than only seeing
    /// `getViewport()`'s active-split data.  Order is unspecified.
    #[plugin_api(ts_return = "SplitSnapshot[]")]
    pub fn list_splits<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let splits = if let Ok(s) = self.state_snapshot.read() {
            s.splits.clone()
        } else {
            Vec::new()
        };
        fresh_js::serde::to_value(ctx, &splits)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Cursors & Viewport")]
    /// Get the line number (0-indexed) of the primary cursor.
    ///
    /// @deprecated Use `getPrimaryCursor()?.line` instead. This accessor cannot
    /// represent "line index unavailable" (huge files before their line scan) —
    /// it returns `0` in that case, indistinguishable from a real first line.
    /// `getPrimaryCursor().line` is `number | null` and also covers every cursor
    /// via `getAllCursors()`.
    pub fn get_cursor_line(&self) -> u32 {
        self.state_snapshot
            .read()
            .ok()
            .and_then(|s| s.primary_cursor.as_ref().and_then(|c| c.line))
            .unwrap_or(0) as u32
    }

    /// Open a machine without attaching it to a window. `spec` is the same
    /// payload `setAuthority` takes. Resolves with `{id, platform, home, label}`.
    /// The handle is closed when the plugin is unloaded.
    #[plugin_api(
        async_promise,
        js_name = "_openMachineRaw",
        ts_return = "{ id: number; platform: string; home: string; label: string }"
    )]
    #[qjs(rename = "_openMachineStart")]
    pub fn open_machine_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "unknown")] spec: fresh_js::Value<'js>,
    ) -> fresh_js::Result<u64> {
        let payload: serde_json::Value = fresh_js::serde::from_value(spec)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        if !payload.is_object() {
            return Err(throw_js(&ctx, "openMachine: spec must be an object"));
        }
        let id = self.alloc_request_id();
        // Attributed to this plugin so the handle is closed on unload.
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self.command_sender.send(PluginCommand::OpenMachine {
            payload,
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    /// Close a machine opened by `openMachine`. Idempotent.
    #[plugin_api(async_promise, js_name = "_closeMachineRaw", ts_return = "boolean")]
    #[qjs(rename = "_closeMachineStart")]
    pub fn close_machine_start(&self, _ctx: fresh_js::Ctx<'_>, machine: i64) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::CloseMachine {
            machine: machine.max(0) as u64,
            callback_id: Some(JsCallbackId::new(id)),
        });
        id
    }

    /// Read environment variables from a machine; only set names come back.
    /// A remote machine is asked with `printenv`; never this computer's values
    /// for another machine. No `printenv` reports nothing.
    #[plugin_api(
        async_promise,
        js_name = "_machineEnvOn",
        ts_return = "Record<string, string>"
    )]
    #[qjs(rename = "_machineEnvStart")]
    pub fn machine_env_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        machine: i64,
        #[plugin_api(ts_type = "string[]")] names: fresh_js::Value<'js>,
    ) -> fresh_js::Result<u64> {
        let parsed: serde_json::Value = fresh_js::serde::from_value(names)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        let serde_json::Value::Array(items) = parsed else {
            return Err(throw_js(&ctx, "machineEnv: `names` must be an array"));
        };
        let names = items
            .iter()
            .filter_map(|v| v.as_str().map(str::to_string))
            .collect();

        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::MachineEnv {
            machine: (machine > 0).then_some(machine as u64),
            names,
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    /// Walk a directory tree on the machine. Resolves with `{entries, truncated}`;
    /// each entry is `{path, rel, kind, mtime, size}`, `kind` one of `"file"`,
    /// `"dir"`, `"symlink"`, `mtime` a unix timestamp. A missing root resolves
    /// empty. `includeHidden` is off by default.
    #[plugin_api(
        async_promise,
        js_name = "_walkTreeOn",
        ts_return = "{ entries: { path: string; rel: string; kind: 'file' | 'dir' | 'symlink'; mtime: number; size: number }[]; truncated: boolean }"
    )]
    #[qjs(rename = "_walkTreeStart")]
    pub fn walk_tree_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        machine: i64,
        root: String,
        #[plugin_api(
            ts_type = "{ skipDirs?: string[]; includeHidden?: boolean; includeDirs?: boolean; maxDepth?: number; maxEntries?: number }"
        )]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<u64> {
        let opts = parse_options(&ctx, "walkTree", &root, options)?;
        validate_allowed_keys(
            &ctx,
            "walkTree",
            &root,
            &opts,
            &[
                "skipDirs",
                "includeHidden",
                "includeDirs",
                "maxDepth",
                "maxEntries",
            ],
        )?;
        let skip_dirs = match opts.get("skipDirs") {
            Some(serde_json::Value::Array(items)) => items
                .iter()
                .filter_map(|v| v.as_str().map(str::to_string))
                .collect(),
            _ => Vec::new(),
        };
        let flag = |key: &str| matches!(opts.get(key), Some(serde_json::Value::Bool(true)));
        let count = |key: &str| {
            opts.get(key)
                .and_then(serde_json::Value::as_u64)
                .unwrap_or(0) as usize
        };

        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::WalkTree {
            machine: (machine > 0).then_some(machine as u64),
            root,
            skip_dirs,
            include_hidden: flag("includeHidden"),
            include_dirs: flag("includeDirs"),
            // 0 reads as "no limit" on the editor side.
            max_depth: count("maxDepth"),
            max_entries: count("maxEntries"),
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    /// Read the first bytes of many files in one call. Takes
    /// `[{path, maxBytes}, …]` and resolves with one result per request, in
    /// order: `{path, text}` on success, `{path, error}` on failure.
    #[plugin_api(
        async_promise,
        js_name = "_readFilePrefixesOn",
        ts_return = "{ path: string; text?: string; error?: string }[]"
    )]
    #[qjs(rename = "_readFilePrefixesStart")]
    pub fn read_file_prefixes_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        machine: i64,
        #[plugin_api(ts_type = "{ path: string; maxBytes: number }[]")] requests: fresh_js::Value<
            'js,
        >,
    ) -> fresh_js::Result<u64> {
        let parsed: serde_json::Value = fresh_js::serde::from_value(requests)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        let serde_json::Value::Array(items) = parsed else {
            return Err(throw_js(
                &ctx,
                "readFilePrefixes: expected an array of { path, maxBytes }",
            ));
        };
        let mut requests = Vec::with_capacity(items.len());
        for item in items {
            let Some(path) = item.get("path").and_then(serde_json::Value::as_str) else {
                return Err(throw_js(
                    &ctx,
                    "readFilePrefixes: every entry needs a `path` string",
                ));
            };
            let max_bytes = item
                .get("maxBytes")
                .and_then(serde_json::Value::as_u64)
                .unwrap_or(0) as usize;
            requests.push((path.to_string(), max_bytes));
        }

        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ReadFilePrefixes {
            machine: (machine > 0).then_some(machine as u64),
            requests,
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    /// Run a command on the machine. Resolves with `{code, stdout, stderr}`; a
    /// non-zero `code` resolves rather than rejecting, and a command that could
    /// not be started (the program missing, the cwd gone, a machine opened
    /// read-only) resolves with `code` -1 and the reason in `stderr`. Unlike
    /// `spawnHostProcess`, a remote machine runs it there.
    /// A non-empty `stdoutTo` streams stdout into that file instead. The id
    /// returned is the process id `_killHostProcess` kills it by.
    #[plugin_api(
        async_promise,
        js_name = "_runOnTargetOn",
        ts_return = "{ code: number; stdout: string; stderr: string }"
    )]
    #[qjs(rename = "_runOnTargetStart")]
    pub fn run_on_target_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        machine: i64,
        program: String,
        #[plugin_api(ts_type = "string[]")] args: fresh_js::Value<'js>,
        cwd: String,
        stdout_to: String,
    ) -> fresh_js::Result<u64> {
        let parsed: serde_json::Value = fresh_js::serde::from_value(args)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        let serde_json::Value::Array(items) = parsed else {
            return Err(throw_js(&ctx, "runOnTarget: `args` must be an array"));
        };
        let args = items
            .iter()
            .map(|v| match v {
                serde_json::Value::String(s) => s.clone(),
                other => other.to_string(),
            })
            .collect();

        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::RunOnTarget {
            machine: (machine > 0).then_some(machine as u64),
            program,
            args,
            cwd: (!cwd.is_empty()).then_some(cwd),
            stdout_to: (!stdout_to.is_empty()).then(|| PathBuf::from(stdout_to)),
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    #[plugin_api(section = "Buffer Queries")]
    /// Get the byte offset of the start of a line (0-indexed line number)
    /// Returns null if the line number is out of range
    #[plugin_api(
        async_promise,
        js_name = "getLineStartPosition",
        ts_return = "number | null"
    )]
    #[qjs(rename = "_getLineStartPositionStart")]
    pub fn get_line_start_position_start(&self, _ctx: fresh_js::Ctx<'_>, line: u32) -> u64 {
        let id = self.alloc_request_id();
        // Use buffer_id 0 for active buffer
        let _ = self
            .command_sender
            .send(PluginCommand::GetLineStartPosition {
                buffer_id: BufferId(0),
                line,
                request_id: id,
            });
        id
    }

    /// Get the byte offset of the end of a line (0-indexed line number)
    /// Returns the position after the last character of the line (before newline)
    /// Returns null if the line number is out of range
    #[plugin_api(
        async_promise,
        js_name = "getLineEndPosition",
        ts_return = "number | null"
    )]
    #[qjs(rename = "_getLineEndPositionStart")]
    pub fn get_line_end_position_start(&self, _ctx: fresh_js::Ctx<'_>, line: u32) -> u64 {
        let id = self.alloc_request_id();
        // Use buffer_id 0 for active buffer
        let _ = self.command_sender.send(PluginCommand::GetLineEndPosition {
            buffer_id: BufferId(0),
            line,
            request_id: id,
        });
        id
    }

    /// Get the total number of lines in the active buffer
    /// Returns null if buffer not found
    #[plugin_api(
        async_promise,
        js_name = "getBufferLineCount",
        ts_return = "number | null"
    )]
    #[qjs(rename = "_getBufferLineCountStart")]
    pub fn get_buffer_line_count_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        // Use buffer_id 0 for active buffer
        let _ = self.command_sender.send(PluginCommand::GetBufferLineCount {
            buffer_id: BufferId(0),
            request_id: id,
        });
        id
    }

    #[plugin_api(section = "Composite Buffers")]
    /// Cursor info for the active composite (side-by-side diff) buffer.
    ///
    /// Resolves with `null` when the active buffer is not a composite
    /// buffer, otherwise an object describing the focused pane and the
    /// 0-indexed source line shown in each pane on the cursor's aligned
    /// row (`null` where a pane has no content on that row). Lets a plugin
    /// map a side-by-side cursor back to a concrete file version + line.
    #[plugin_api(
        async_promise,
        js_name = "getCompositeCursorInfo",
        ts_return = "{ focusedPane: number, paneCount: number, lines: Array<number | null> } | null"
    )]
    #[qjs(rename = "_getCompositeCursorInfoStart")]
    pub fn get_composite_cursor_info_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::GetCompositeCursorInfo { request_id: id });
        id
    }

    #[plugin_api(section = "Cursors & Viewport")]
    /// Scroll a split to center a specific line in the viewport
    /// Line is 0-indexed (0 = first line)
    pub fn scroll_to_line_center(&self, split_id: u32, buffer_id: u32, line: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ScrollToLineCenter {
                split_id: SplitId(split_id as usize),
                buffer_id: BufferId(buffer_id as usize),
                line: line as usize,
            })
            .is_ok()
    }

    /// Scroll any split/panel showing `buffer_id` so `line` is visible.
    /// Unlike `scrollToLineCenter`, this does not require a split id — it
    /// updates every split's viewport whose active buffer is the given
    /// buffer, including inner leaves of a buffer group. Use this from
    /// a panel plugin to keep the user's "selected" row in view after
    /// arrow-key navigation (the plugin's own selection state isn't
    /// automatically reflected in the buffer cursor, so the core-driven
    /// viewport would otherwise stay put).
    pub fn scroll_buffer_to_line(&self, buffer_id: u32, line: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ScrollBufferToLine {
                buffer_id: BufferId(buffer_id as usize),
                line: line as usize,
            })
            .is_ok()
    }

    #[plugin_api(section = "Buffer Queries")]
    /// Find buffer by file path, returns buffer ID or 0 if not found
    pub fn find_buffer_by_path(&self, path: String) -> u32 {
        let path_buf = std::path::PathBuf::from(&path);
        if let Ok(s) = self.state_snapshot.read() {
            for (id, info) in &s.buffers {
                if let Some(buf_path) = &info.path {
                    if buf_path == &path_buf {
                        return id.0 as u32;
                    }
                }
            }
        }
        0
    }

    /// Get diff between buffer content and last saved version
    #[plugin_api(ts_return = "BufferSavedDiff | null")]
    pub fn get_buffer_saved_diff<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
    ) -> fresh_js::Result<Value<'js>> {
        let diff = if let Ok(s) = self.state_snapshot.read() {
            s.buffer_saved_diffs
                .get(&BufferId(buffer_id as usize))
                .cloned()
        } else {
            None
        };
        fresh_js::serde::to_value(ctx, &diff)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Edit Rules")]
    /// Register edit rules: what Enter, Tab and Shift+Tab do to the cursor's
    /// line in buffers of some languages, given as data that the editor
    /// applies itself, synchronously, as part of the key's own edit.
    ///
    /// Each key first offers every cursor (without a selection, alone on its
    /// line) to the rules for the buffer's language; the first rule that
    /// applies rewrites the line, and a cursor no rule takes gets the key's
    /// normal behaviour. The edit is one undo step with the rest of the key,
    /// it lands before the next key is read, and it applies whatever keymap
    /// sent the key — vi's insert mode included. Tab with a selection always
    /// indents the selected lines. See `EditRule` for the rule format.
    ///
    /// Rules that never change belong in the language's config instead (its
    /// `edit_rules` setting, or `editRules` in a language pack). A buffer's
    /// configured rules are tried first, then the sets plugins registered,
    /// in registration order.
    ///
    /// Registering the same `id` again replaces that set. A plugin's rules
    /// are dropped when it is unloaded, reloaded or disabled. Throws when the
    /// set is malformed (a bad pattern, an unknown template function, a
    /// capture the patterns do not have), naming the rule.
    ///
    /// @param id - This plugin's name for the set
    /// @param rules - The languages and the rules
    ///
    /// @example
    /// // Continue `#` comments on Enter in shell scripts and Python.
    /// editor.registerEditRules("comments", {
    ///   languages: ["bash", "python"],
    ///   rules: [{ on: "newline", before: "^([ \\t]*# ?)\\S", insert: "\n$1" }],
    /// });
    pub fn register_edit_rules<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        id: String,
        rules: EditRuleSet,
    ) -> fresh_js::Result<bool> {
        if let Err(e) = fresh_core::edit_rules::CompiledEditRuleSet::compile(&rules) {
            let msg = format!("registerEditRules(\"{id}\"): {e}");
            return Err(ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value()));
        }
        {
            let mut tracked = self.plugin_tracked_state.borrow_mut();
            let ids = &mut tracked
                .entry(self.plugin_name.clone())
                .or_default()
                .edit_rule_ids;
            if !ids.contains(&id) {
                ids.push(id.clone());
            }
        }
        Ok(self
            .command_sender
            .send(PluginCommand::RegisterEditRules {
                plugin_name: self.plugin_name.clone(),
                id,
                rules,
            })
            .is_ok())
    }

    /// Drop this plugin's edit rule set `id` (see `registerEditRules`).
    /// Returns whether the plugin had registered one under that id.
    pub fn unregister_edit_rules(&self, id: String) -> bool {
        let had = self
            .plugin_tracked_state
            .borrow_mut()
            .get_mut(&self.plugin_name)
            .is_some_and(|t| {
                let before = t.edit_rule_ids.len();
                t.edit_rule_ids.retain(|i| *i != id);
                t.edit_rule_ids.len() != before
            });
        if had {
            let _ = self
                .command_sender
                .send(PluginCommand::UnregisterEditRules {
                    plugin_name: self.plugin_name.clone(),
                    id: Some(id),
                });
        }
        had
    }

    #[plugin_api(section = "Text Editing")]
    /// Insert text at a byte position in a buffer.
    ///
    /// The text is inserted before the byte at `position`, and all text after it
    /// shifts. The operation is asynchronous: the return value is true if the
    /// command was sent, not that the edit was applied.
    ///
    /// @param position - Byte offset where text will be inserted (0 to buffer
    /// length, at a UTF-8 char boundary)
    /// @param text - UTF-8 text to insert
    pub fn insert_text(&self, buffer_id: u32, position: u32, text: String) -> bool {
        self.command_sender
            .send(PluginCommand::InsertText {
                buffer_id: BufferId(buffer_id as usize),
                position: position as usize,
                text,
            })
            .is_ok()
    }

    /// Delete a byte range from a buffer.
    ///
    /// Both positions must be at valid UTF-8 char boundaries. The operation is
    /// asynchronous: the return value is true if the command was sent, not that
    /// the edit was applied.
    ///
    /// @param start - Start byte offset (inclusive)
    /// @param end - End byte offset (exclusive)
    pub fn delete_range(&self, buffer_id: u32, start: u32, end: u32) -> bool {
        self.command_sender
            .send(PluginCommand::DeleteRange {
                buffer_id: BufferId(buffer_id as usize),
                range: (start as usize)..(end as usize),
            })
            .is_ok()
    }

    /// Insert text at cursor position in active buffer
    pub fn insert_at_cursor(&self, text: String) -> bool {
        self.command_sender
            .send(PluginCommand::InsertAtCursor { text })
            .is_ok()
    }

    #[plugin_api(section = "Opening, Saving & Closing")]
    /// Open a file, optionally at a specific line/column.
    ///
    /// `editor.openFile(path)` is the whole request most of the time.
    ///
    /// @param path - File path to open
    /// @param line - 1-based line number to jump to; omit or pass null for no jump
    /// @param column - 1-based column (a byte offset within the line) to jump to;
    /// omit or pass null for no jump
    pub fn open_file(
        &self,
        path: String,
        line: fresh_js::function::Opt<Option<u32>>,
        column: fresh_js::function::Opt<Option<u32>>,
    ) -> bool {
        // `Opt<Option<T>>` accepts all three forms callers actually write:
        // omitted, explicit `null`, and a number.
        //
        // A bare `Option<T>` is optional in the *declaration* but still
        // required at the bridge, so `openFile(path)` failed with "Error
        // calling function with 1 argument(s) while 3 where expected" — an
        // arity error naming no function, from a call whose own signature
        // said the trailing arguments were optional. A bare `Opt<T>` fixes
        // that but breaks the other direction: `openFile(path, null, null)`,
        // which is what every existing caller writes, then fails converting
        // null into a number. Only the nested form accepts both.
        self.command_sender
            .send(PluginCommand::OpenFileAtLocation {
                path: PathBuf::from(path),
                line: line.0.flatten().map(|l| l as usize),
                column: column.0.flatten().map(|c| c as usize),
            })
            .is_ok()
    }

    /// Open a file in the background — no focus change, no
    /// active-split mutation. `windowId` defaults to the active
    /// session. Setting it to an inactive session id loads the
    /// file's buffer and adds it as a tab in that session's
    /// stashed split tree, ready to be revealed on next dive.
    /// Orchestrator uses this to populate worktree sessions with
    /// preselected files.
    ///
    /// Pairs with `createTerminal`'s `windowId` for setting up an inactive
    /// session's contents without diving.
    pub fn open_file_in_background(
        &self,
        path: String,
        #[plugin_api(ts_type = "WindowId")] window_id: fresh_js::function::Opt<String>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::OpenFileInBackground {
                path: PathBuf::from(path),
                window_id: window_id.0.map(fresh_core::WindowId::from_string),
            })
            .is_ok()
    }

    /// Open a file in a specific split
    ///
    /// @param splitId - The split ID to open the file in
    /// @param path - File path to open
    /// @param line - 1-based line number to jump to; defaults to the first line
    /// @param column - 1-based column (a byte offset within the line) to jump
    /// to; defaults to the first column
    pub fn open_file_in_split(
        &self,
        split_id: u32,
        path: String,
        line: fresh_js::function::Opt<u32>,
        column: fresh_js::function::Opt<u32>,
    ) -> bool {
        // `line` and `column` are optional: "show this file in that pane" is
        // the whole request most of the time, and requiring a cursor position
        // for it meant the natural two-argument call failed with an arity
        // error that named no function — indistinguishable, from the caller's
        // side, from the file simply not opening.
        self.command_sender
            .send(PluginCommand::OpenFileInSplit {
                split_id: split_id as usize,
                path: PathBuf::from(path),
                line: line.0.map(|l| l as usize),
                column: column.0.map(|c| c as usize),
            })
            .is_ok()
    }

    /// Preview a file in a specific split, as the editor's single
    /// *preview* (ephemeral) tab — what the File Explorer does on a
    /// single click, pointed at a split you name.
    ///
    /// Use this instead of `openFileInSplit` while the user is *browsing*
    /// a list of locations — search results, references, diagnostics — and
    /// call it again as the selection moves. The previous preview is
    /// replaced rather than piling up as tabs, a file the user already had
    /// open is switched to and never demoted to a preview, and the buffer
    /// becomes a permanent tab as soon as they commit to it (open it,
    /// edit it, or move focus to another split). Focus does not move, so
    /// the panel or prompt driving the browse keeps the keys.
    ///
    /// `line` / `column` are 1-indexed and optional. Returns `false` only
    /// when the editor can no longer take commands (for example while it
    /// shuts down); a file that cannot be previewed
    /// (unreadable, or large enough that loading it would have to ask the
    /// user about its encoding) is skipped quietly on the editor side —
    /// a browse never raises a dialog. Pair with `dismissPreview` when the
    /// browse ends without a choice.
    pub fn preview_file_in_split(
        &self,
        split_id: u32,
        path: String,
        line: fresh_js::function::Opt<u32>,
        column: fresh_js::function::Opt<u32>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::PreviewFileInSplit {
                split_id: split_id as usize,
                path: PathBuf::from(path),
                line: line.0.map(|l| l as usize),
                column: column.0.map(|c| c as usize),
            })
            .is_ok()
    }

    /// Drop the preview tab opened by `previewFileInSplit`, if it is still
    /// the preview — the browse ended without a choice (the user cancelled
    /// the prompt), so the split goes back to what it was showing.
    ///
    /// A preview the user edited is kept and promoted to a permanent tab:
    /// their typing was the commitment. Safe to call when there is no
    /// preview.
    pub fn dismiss_preview(&self) -> bool {
        self.command_sender
            .send(PluginCommand::DismissPreview)
            .is_ok()
    }

    /// Open `path` as a regular buffer in forced large-file (file-backed)
    /// mode. The file is created (empty) if missing — designed for
    /// buffers that will be filled by a concurrent `spawnProcess` with
    /// `stdoutTo`. Resolves with the new buffer's id, or `null` on
    /// failure.
    ///
    /// Pair with `refreshBufferFromDisk` to grow the buffer as the
    /// streaming write advances.
    #[plugin_api(
        async_promise,
        js_name = "openFileStreaming",
        ts_return = "number | null"
    )]
    #[qjs(rename = "_openFileStreamingStart")]
    pub fn open_file_streaming_start(&self, _ctx: fresh_js::Ctx<'_>, path: String) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::OpenFileStreaming {
            path: PathBuf::from(path),
            request_id: id,
        });
        id
    }

    /// Re-stat the file backing `bufferId` and extend the buffer if the
    /// file has grown. Resolves with the new total byte length, or
    /// `null` if the buffer has no file path or doesn't exist.
    ///
    /// Used to drive a streaming display: while a `spawnProcess` writes
    /// to a temp file, the plugin polls this on a timer so the buffer
    /// length tracks the file length.
    #[plugin_api(
        async_promise,
        js_name = "refreshBufferFromDisk",
        ts_return = "number | null"
    )]
    #[qjs(rename = "_refreshBufferFromDiskStart")]
    pub fn refresh_buffer_from_disk_start(&self, _ctx: fresh_js::Ctx<'_>, buffer_id: u32) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::RefreshBufferFromDisk {
                buffer_id: BufferId(buffer_id as usize),
                request_id: id,
            });
        id
    }

    /// Show a buffer in the current split
    pub fn show_buffer(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ShowBuffer {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Close a buffer. Pass `force: true` to discard unsaved changes.
    ///
    /// A closed buffer is removed from all splits that show it.
    ///
    /// **A modified buffer is not closed** unless `force` is set — the user's
    /// unsaved edits are not a plugin's to throw away. A scratch buffer the
    /// plugin created and filled itself counts as modified, so disposing of
    /// one needs `closeBuffer(id, true)`.
    ///
    /// The returned boolean is **"the request was delivered"**, not "the
    /// buffer closed": this call is fire-and-forget, and the editor decides
    /// afterwards. A refusal is logged editor-side but is invisible here, so
    /// confirm with `listBuffers()` (after `await editor.flush()`) when it
    /// matters. Without `force` the sequence that used to be required was
    /// delete-the-contents, `saveBufferToPath`, then close — three
    /// round-trips, the first two of which returned `true` while achieving
    /// nothing.
    pub fn close_buffer(
        &self,
        buffer_id: u32,
        force: fresh_js::function::Opt<Option<bool>>,
    ) -> bool {
        // Nested `Opt<Option<_>>` so omitted, `null`, and `true`/`false` all
        // work — see `open_file` for why the two simpler spellings each
        // reject one of the forms callers write.
        self.command_sender
            .send(PluginCommand::CloseBuffer {
                buffer_id: BufferId(buffer_id as usize),
                force: force.0.flatten().unwrap_or(false),
            })
            .is_ok()
    }

    /// Close other buffers in split
    pub fn close_other_buffers_in_split(&self, buffer_id: u32, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseOtherBuffersInSplit {
                buffer_id: BufferId(buffer_id as usize),
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    /// Close all buffers in split
    pub fn close_all_buffers_in_split(&self, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseAllBuffersInSplit {
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    /// Close buffers to right in split
    pub fn close_buffers_to_right_in_split(&self, buffer_id: u32, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseBuffersToRightInSplit {
                buffer_id: BufferId(buffer_id as usize),
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    /// Close buffers to left in split
    pub fn close_buffers_to_left_in_split(&self, buffer_id: u32, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseBuffersToLeftInSplit {
                buffer_id: BufferId(buffer_id as usize),
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    /// Move the active tab to the left in the active split
    #[plugin_api(ts_return = "boolean")]
    pub fn move_tab_to_left(&self) -> bool {
        self.command_sender.send(PluginCommand::MoveTabLeft).is_ok()
    }

    /// Move the active tab to the right in the active split
    #[plugin_api(ts_return = "boolean")]
    pub fn move_tab_to_right(&self) -> bool {
        self.command_sender
            .send(PluginCommand::MoveTabRight)
            .is_ok()
    }

    /// Allocate a fresh request id and register this plugin as the callback owner.
    /// Every async API method that returns a `request_id` must call this instead
    /// of duplicating the borrow-mut dance inline.
    #[plugin_api(skip)]
    #[qjs(skip)]
    fn alloc_request_id(&self) -> u64 {
        let mut id_ref = self.next_request_id.borrow_mut();
        let id = *id_ref;
        *id_ref += 1;
        self.callback_contexts
            .borrow_mut()
            .insert(id, self.plugin_name.clone());
        id
    }

    /// Allocate a fresh animation id from the shared request-id counter.
    /// Not exposed to JS — used internally by `animateArea` /
    /// `animateVirtualBuffer`.
    #[plugin_api(skip)]
    #[qjs(skip)]
    fn alloc_animation_id(&self) -> u64 {
        let mut id_ref = self.next_request_id.borrow_mut();
        let id = *id_ref;
        *id_ref += 1;
        id
    }

    #[plugin_api(section = "Animations")]
    /// Start a frame-buffer animation over an arbitrary screen region.
    /// Returns an animation id usable with `cancelAnimation`.
    pub fn animate_area<'js>(
        &self,
        #[plugin_api(ts_type = "AnimationRect")] rect: fresh_js::Object<'js>,
        #[plugin_api(ts_type = "PluginAnimationKind")] kind: fresh_js::Object<'js>,
    ) -> fresh_js::Result<u64> {
        let rect = parse_animation_rect(&rect)?;
        let kind = parse_animation_kind(&kind)?;
        let id = self.alloc_animation_id();
        let _ = self
            .command_sender
            .send(PluginCommand::StartAnimationArea { id, rect, kind });
        Ok(id)
    }

    /// Start an animation over the on-screen Rect currently occupied by a
    /// virtual buffer. No-op if the buffer is not visible.
    pub fn animate_virtual_buffer<'js>(
        &self,
        buffer_id: u32,
        #[plugin_api(ts_type = "PluginAnimationKind")] kind: fresh_js::Object<'js>,
    ) -> fresh_js::Result<u64> {
        let kind = parse_animation_kind(&kind)?;
        let id = self.alloc_animation_id();
        let _ = self
            .command_sender
            .send(PluginCommand::StartAnimationVirtualBuffer {
                id,
                buffer_id: BufferId(buffer_id as usize),
                kind,
            });
        Ok(id)
    }

    /// Cancel an animation previously started via `animateArea` or
    /// `animateVirtualBuffer`. No-op if the ID is unknown or already done.
    pub fn cancel_animation(&self, id: u64) -> bool {
        self.command_sender
            .send(PluginCommand::CancelAnimation { id })
            .is_ok()
    }

    #[plugin_api(section = "Event Handlers")]
    /// Subscribe to an editor event.
    ///
    /// The handler is a function, or the name of a function on `globalThis`.
    /// Multiple handlers can be registered for the same event. Events include
    /// "after_file_save", "cursor_moved", "buffer_modified", and others.
    ///
    /// ```ts
    /// globalThis.onSave = (data) => {
    ///   editor.setStatus(`Saved: ${data.path}`);
    /// };
    /// editor.on("after_file_save", "onSave");
    /// ```
    ///
    /// @param eventName - Event to subscribe to
    /// @param handlerName - Name of globalThis function to call with event data
    pub fn on<'js>(&self, _ctx: fresh_js::Ctx<'js>, event_name: String, handler_name: String) {
        // If registering for lines_changed, clear all seen_byte_ranges so lines
        // that were already marked "seen" (before this plugin initialized) get
        // re-sent via the hook.
        if event_name == "lines_changed" {
            let _ = self.command_sender.send(PluginCommand::RefreshAllLines);
        }
        self.event_handlers
            .write()
            .expect("event_handlers poisoned")
            .entry(event_name)
            .or_default()
            .push(PluginHandler {
                plugin_name: self.plugin_name.clone(),
                handler_name,
            });
    }

    /// Unsubscribe from an event
    ///
    /// @param handlerName - Name of the handler to remove
    pub fn off(&self, event_name: String, handler_name: String) {
        if let Some(list) = self
            .event_handlers
            .write()
            .expect("event_handlers poisoned")
            .get_mut(&event_name)
        {
            list.retain(|h| h.handler_name != handler_name);
        }
    }

    #[plugin_api(section = "Environment")]
    /// Get an environment variable
    ///
    /// @deprecated Use `getEnvAsync`: the same answer as a promise, as the web
    /// client gives it too (its environment is the workspace server's, where
    /// its programs run).
    pub fn get_env(&self, name: String) -> Option<String> {
        std::env::var(&name).ok()
    }

    /// Get current working directory
    ///
    /// Use it as the base for resolving relative paths.
    pub fn get_cwd(&self) -> String {
        self.state_snapshot
            .read()
            .map(|s| s.working_dir.to_string_lossy().to_string())
            .unwrap_or_else(|_| ".".to_string())
    }

    // The label lives on the `Editor` state snapshot so it is fresh after
    // the authority-transition restart flow.
    #[plugin_api(section = "Remote & Authority")]
    /// Get the active authority's display label.
    ///
    /// Empty means the local (default) authority. A non-empty value
    /// means a plugin-installed or SSH authority is in effect (e.g.
    /// `"Container:abc123def456"` for a devcontainer). Intended as a
    /// simple "am I already attached?" check that survives editor
    /// restarts: after the restart the editor goes through when the
    /// authority changes, it already reports the new label.
    pub fn get_authority_label(&self) -> String {
        self.state_snapshot
            .read()
            .map(|s| s.authority_label.clone())
            .unwrap_or_default()
    }

    #[plugin_api(section = "Remote & Authority")]
    /// Whether a terminal this workspace opens runs on another machine — an
    /// SSH host, a container — rather than on the computer the editor runs on.
    /// `false` for an ordinary local workspace.
    ///
    /// Ask before handing a terminal's child anything that only means
    /// something here: a path on this computer, or the editor's own control
    /// socket. A terminal that runs elsewhere is given no `FRESH_SESSION`,
    /// `FRESH_BIN` or `FRESH_CMD_TOKEN`, so a program started in it cannot
    /// drive this editor through the `fresh` CLI, and telling it to try only
    /// sends it after a socket and a binary its machine does not have.
    ///
    /// Answers for the active workspace. A terminal created with `local` runs
    /// here whatever this says.
    pub fn terminals_run_elsewhere(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.terminals_run_elsewhere)
            .unwrap_or(false)
    }

    #[plugin_api(section = "Environment")]
    /// Current Workspace Trust level for the active project: `"restricted"`,
    /// `"trusted"`, or `"blocked"` (empty when unavailable). Plugins that run
    /// repo-controlled work
    /// should treat anything other than `"trusted"` as "do not execute".
    ///
    /// @param path - A file to ask about: the level of its own project, when
    /// it was opened from another than the workspace's
    pub fn workspace_trust_level(&self, path: fresh_js::function::Opt<String>) -> String {
        let Ok(s) = self.state_snapshot.read() else {
            return String::new();
        };
        match project_trust(&s, path.0.as_deref()) {
            Some(project) => project.level.clone(),
            None => s.workspace_trust_level.clone(),
        }
    }

    #[plugin_api(section = "Environment")]
    /// Say that something the user just did (a command, a click) runs
    /// `program`, which needs the project trusted. If nobody has decided
    /// about the project yet (and the user hasn't put the question off), the
    /// trust prompt asks, naming `program`; otherwise the status bar says
    /// that it needs trust. Never grants trust: wait for the `trust_changed`
    /// hook. Returns whether the request was sent.
    ///
    /// Don't call it for work a plugin starts by itself, such as when a file
    /// or folder opens: skip that quietly, and do it on `trust_changed`.
    ///
    /// @param program - What wants to run, e.g. "git" or "direnv"
    /// @param path - The folder it works in, when that can be in another
    /// project than the workspace's
    pub fn request_workspace_trust(
        &self,
        program: String,
        path: fresh_js::function::Opt<String>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::RequestWorkspaceTrust {
                program,
                path: path.0.map(PathBuf::from),
            })
            .is_ok()
    }

    #[plugin_api(section = "Environment")]
    /// Whether the Workspace Trust level is one the user chose (the trust
    /// dialog or a trust command) rather than the Restricted stand-in of a
    /// folder nobody has decided about yet. A plugin that runs a document's
    /// own code (not the project's tooling) should wait for a chosen
    /// `"trusted"`.
    ///
    /// @param path - A file to ask about, as for `workspaceTrustLevel`
    pub fn workspace_trust_chosen(&self, path: fresh_js::function::Opt<String>) -> bool {
        let Ok(s) = self.state_snapshot.read() else {
            return false;
        };
        match project_trust(&s, path.0.as_deref()) {
            Some(project) => project.chosen,
            None => s.workspace_trust_chosen,
        }
    }

    /// Whether an environment is currently active (set via `editor.setEnv`).
    /// Lets the env-manager plugin
    /// reflect activation and re-establish its file watch after the restart
    /// that `setEnv` triggers.
    pub fn env_active(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.env_active)
            .unwrap_or(false)
    }

    #[plugin_api(section = "Windows")]
    /// Whether the editor is the daemon a bare `fresh` with Auto Attach on
    /// attaches to. This reflects the launch, not the `auto_attach` preference,
    /// which stays on for `fresh FILE`. Plugins in the mode use it to
    /// override their own settings.
    pub fn orchestrator_mode(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.orchestrator_mode)
            .unwrap_or(false)
    }

    /// Whether the editor was launched to open the files on its command line
    /// (`fresh FILE…`, as `$EDITOR` or git's `core.editor` run it, or
    /// `fresh --simple`) rather than a session (a bare `fresh`, `fresh DIR`, a
    /// daemon). Such a launch is
    /// about those files: plugins leave out what belongs to a session, such
    /// as startup pages.
    pub fn file_launch(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.file_launch)
            .unwrap_or(false)
    }

    /// Whether the launch opened piped standard input (`cmd | fresh`,
    /// `fresh -`). The piped content is what such a launch is about, so,
    /// as for `fileLaunch()`, plugins leave out startup pages; the session
    /// is still restored.
    pub fn stdin_launch(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.stdin_launch)
            .unwrap_or(false)
    }

    /// Whether these plugins started by attaching to a session that was
    /// already running rather than with it (a browser page opened while
    /// another page watches the `fresh --web` session). Such a
    /// start is not a launch: plugins leave out startup pages. Always false
    /// here: this editor's plugins start with its session, and a terminal
    /// that attaches to it joins them.
    pub fn attach_launch(&self) -> bool {
        false
    }

    /// The two files of a `fresh --diff LEFT RIGHT` launch, as absolute paths
    /// `[left, right]`; empty for any other launch. The editor doesn't open
    /// them: the plugin that reads this at `ready` does (the bundled
    /// `compare_files` plugin, into the panels of one tab, with a
    /// buffer-group `path` leaf).
    pub fn diff_launch(&self) -> Vec<String> {
        self.state_snapshot
            .read()
            .map(|s| {
                s.diff_launch
                    .iter()
                    .map(|p| p.to_string_lossy().to_string())
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Tell the editor the files of a `fresh --diff` launch are on screen, or
    /// that they won't be (the comparison failed). Until then, or for at most
    /// a few seconds, the editor draws nothing, so the launch doesn't flash
    /// the empty editor it starts with. Call it once the view is complete,
    /// decorations and all, from the plugin that read `diffLaunch()`.
    pub fn diff_launch_shown(&self) -> bool {
        self.command_sender
            .send(PluginCommand::DiffLaunchShown)
            .is_ok()
    }

    /// Whether the left dock slot is open: a panel is in it, or the host is
    /// holding the column for one its manifest declared. The plugin that
    /// fills the dock mounts it at
    /// `ready` iff this is true.
    pub fn dock_open(&self) -> bool {
        self.state_snapshot
            .read()
            .map(|s| s.dock_open)
            .unwrap_or(false)
    }

    /// The dock column's width in cells, open or not; `0` when the terminal
    /// is too narrow for a dock. Lay dock content out to this: the host owns the width and re-fits it on
    /// resize.
    pub fn dock_cols(&self) -> u32 {
        self.state_snapshot
            .read()
            .map(|s| u32::from(s.dock_cols))
            .unwrap_or(0)
    }

    #[plugin_api(section = "Environment")]
    /// The environment the editor detected in the workspace, as a JSON string
    /// (`{name, kind, snippet}`) or empty when none. Detection lives only in
    /// the editor; the env-manager
    /// plugin consumes this result instead of probing the filesystem itself.
    pub fn detected_env(&self) -> String {
        self.state_snapshot
            .read()
            .map(|s| s.detected_env.clone())
            .unwrap_or_default()
    }

    // Rust's `Path::canonicalize` returns `\\?\`-prefixed paths, and
    // `editor.getCwd()` surfaces that to plugin code verbatim.
    #[plugin_api(section = "Paths")]
    /// Join path components (variadic - accepts multiple string arguments)
    /// Always uses forward slashes for cross-platform consistency (like Node.js path.posix.join)
    /// Empty segments are skipped. If a segment is absolute, earlier segments are
    /// discarded.
    ///
    /// Preserves up to 2 leading slashes, which matters on Windows: paths the
    /// editor hands to plugins, such as `editor.getCwd()`, can carry the
    /// `\\?\` prefix (`\\?\C:\...`). After the backslash→slash
    /// normalization the prefix becomes `//?/C:/...`; collapsing the leading
    /// `//` to a single `/` yields `/?/C:/...`, which every filesystem API on
    /// Windows rejects, breaking `findConfig()`-style plugin logic.
    ///
    /// ```ts
    /// editor.pathJoin("/home", "user", "file.txt"); // "/home/user/file.txt"
    /// editor.pathJoin("relative", "/absolute"); // "/absolute"
    /// ```
    pub fn path_join(&self, parts: fresh_js::function::Rest<String>) -> String {
        let mut result_parts: Vec<String> = Vec::new();
        // 0 = no leading slash, 1 = POSIX absolute, 2 = Windows UNC (`\\?\` etc).
        let mut leading_slashes: u8 = 0;

        for part in &parts.0 {
            // Normalize separators to forward slashes
            let normalized = part.replace('\\', "/");

            // Check if this is an absolute path (starts with / or has drive letter like C:/)
            let is_absolute = normalized.starts_with('/')
                || (normalized.len() >= 2
                    && normalized
                        .chars()
                        .next()
                        .map(|c| c.is_ascii_alphabetic())
                        .unwrap_or(false)
                    && normalized.chars().nth(1) == Some(':'));

            if is_absolute {
                // Reset for absolute paths
                result_parts.clear();
                // Cap at 2 — `\\?\` and `\\server\share` both start with two
                // backslashes; anything beyond that is meaningless and a sign
                // of caller confusion, not a deeper namespace.
                leading_slashes = normalized.chars().take_while(|&c| c == '/').count().min(2) as u8;
            }

            // Split and add non-empty parts
            for segment in normalized.split('/') {
                if !segment.is_empty() && segment != "." {
                    if segment == ".." {
                        result_parts.pop();
                    } else {
                        result_parts.push(segment.to_string());
                    }
                }
            }
        }

        // Reconstruct with forward slashes
        let joined = result_parts.join("/");
        let prefix = match leading_slashes {
            0 => "",
            1 => "/",
            _ => "//",
        };

        if leading_slashes > 0 {
            format!("{}{}", prefix, joined)
        } else {
            joined
        }
    }

    /// Get directory name from path.
    ///
    /// Returns the parent directory, or an empty string for a root path or a path
    /// with no parent. Does not resolve symlinks or check that the path exists.
    ///
    /// ```ts
    /// editor.pathDirname("/home/user/file.txt"); // "/home/user"
    /// editor.pathDirname("/"); // ""
    /// ```
    pub fn path_dirname(&self, path: String) -> String {
        Path::new(&path)
            .parent()
            .map(|p| p.to_string_lossy().to_string())
            .unwrap_or_default()
    }

    /// Get file name from path.
    ///
    /// Returns the final component of the path, or an empty string for a root path.
    /// Does not strip the file extension; use `pathExtname` for that.
    ///
    /// ```ts
    /// editor.pathBasename("/home/user/file.txt"); // "file.txt"
    /// editor.pathBasename("/home/user/"); // "user"
    /// ```
    pub fn path_basename(&self, path: String) -> String {
        Path::new(&path)
            .file_name()
            .map(|s| s.to_string_lossy().to_string())
            .unwrap_or_default()
    }

    /// Get file extension.
    ///
    /// Returns the extension including the dot, or an empty string if there is
    /// none. Only the last extension is returned, so "archive.tar.gz" gives ".gz".
    ///
    /// ```ts
    /// editor.pathExtname("file.txt"); // ".txt"
    /// editor.pathExtname("archive.tar.gz"); // ".gz"
    /// editor.pathExtname("Makefile"); // ""
    /// ```
    pub fn path_extname(&self, path: String) -> String {
        Path::new(&path)
            .extension()
            .map(|s| format!(".{}", s.to_string_lossy()))
            .unwrap_or_default()
    }

    /// Check if path is absolute.
    ///
    /// On Unix, a path is absolute if it starts with "/". On Windows, it must start
    /// with a drive letter and separator (such as `C:\`) or be a UNC path.
    pub fn path_is_absolute(&self, path: String) -> bool {
        Path::new(&path).is_absolute()
    }

    // The editor names its own per-path directories with this same key, so a
    // plugin cannot drift from the editor by reimplementing the scheme.
    /// A directory name for data kept *about* a path, such as a plugin's own
    /// per-project state: the path's last component, reduced to letters,
    /// digits, `.`, `_` and `-`, then a `-` and 16 hex digits of a hash of
    /// the whole path.
    ///
    /// Use this rather than building a name out of a path yourself. The
    /// result is a single path component of at most 65 characters, holding
    /// nothing a file cannot be called on any platform and no separator or
    /// drive letter for `pathJoin` to read as a prefix — which is what keeps
    /// `pathJoin(getDataDir(), "myplugin", pathStorageKey(project), name)`
    /// under the data dir even when the project is `C:\code\myrepo`.
    ///
    /// The hash is what tells two projects apart, so the readable part is
    /// free to be lossy: a name written in another script keeps none of it
    /// and reads `dir`, and a filesystem root reads `root`. Two spellings of
    /// one path give one key, so `/a/b`, `/a//b`, `/a/b/` and `/a/./b` agree.
    ///
    /// The answer is the same in every release, so a key can name a
    /// directory that outlives the editor. Nothing turns one back into a
    /// path, so keep the path itself if you will need it later.
    ///
    /// @param path - the path to name a directory after
    ///
    /// ```ts
    /// editor.pathStorageKey("/home/user/project"); // "project-4cbcabc04ebf2296"
    /// ```
    pub fn path_storage_key(&self, path: String) -> String {
        fresh_core::path_encode::storage_key_for_path(Path::new(&path))
    }

    /// Convert a file:// URI to a local file path.
    /// Handles percent-decoding and Windows drive letters.
    /// Returns an empty string if the URI is not a valid file URI.
    pub fn file_uri_to_path(&self, uri: String) -> String {
        fresh_core::file_uri::file_uri_to_path(&uri)
            .map(|p| p.to_string_lossy().to_string())
            .unwrap_or_default()
    }

    /// Convert a local file path to a file:// URI.
    /// Handles Windows drive letters and special characters.
    /// Returns an empty string if the path cannot be converted.
    pub fn path_to_file_uri(&self, path: String) -> String {
        fresh_core::file_uri::path_to_file_uri(std::path::Path::new(&path)).unwrap_or_default()
    }

    #[plugin_api(section = "Utilities")]
    /// Get the UTF-8 byte length of a JavaScript string.
    ///
    /// JS strings are UTF-16 internally, so `str.length` returns the number of
    /// UTF-16 code units, not the number of bytes in a UTF-8 encoding.  The
    /// editor API uses byte offsets for all buffer positions (overlays, cursor,
    /// getBufferText ranges, etc.).  This helper lets plugins convert JS string
    /// lengths / regex match indices to the byte offsets the editor expects.
    pub fn utf8_byte_length(&self, text: String) -> u32 {
        text.len() as u32
    }

    // Native patience diff; see `fresh_core::diff`.
    // Runs synchronously on the plugin thread — cost is near-linear in input
    // size, far below the JS it replaces.
    /// Line-level diff of two texts, using the patience diff algorithm.
    /// Returns hunks of differing line ranges in
    /// increasing order; equal regions are not reported. Lines are
    /// 0-indexed `\n`-terminated segments (a final unterminated segment
    /// counts as a line), matching the `text.split("\n")`-and-drop-
    /// trailing-empty convention plugins already use for line arrays.
    ///
    /// Never refuses an input: pathological chunks degrade to coarser
    /// hunks instead of failing, so callers don't need a "diff too
    /// large" path. The call is synchronous and returns the hunks directly;
    /// its cost is near-linear in input size.
    #[plugin_api(ts_return = "LineDiffHunk[]")]
    pub fn compute_line_diff<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        old_text: String,
        new_text: String,
    ) -> fresh_js::Result<Value<'js>> {
        let hunks = fresh_core::diff::compute_line_diff(&old_text, &new_text);
        fresh_js::serde::to_value(ctx, &hunks)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Files")]
    /// Check if a file exists on the path's filesystem (a window's authority,
    /// or the local host for a `LocalPath`).
    ///
    /// The path may be a file or a directory. Use `fileStatAsync` for more
    /// detailed information.
    ///
    /// @deprecated Use `fileExistsAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn file_exists(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> bool {
        self.fs_for(&path).exists(Path::new(path.as_str()))
    }

    /// Read file contents from the path's filesystem.
    ///
    /// The file is read as a UTF-8 string. Returns `null` if the file does not
    /// exist, cannot be read, or is not valid UTF-8, so binary files cannot be
    /// read this way.
    ///
    /// @deprecated Use `readFileAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn read_file(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> Option<String> {
        self.fs_for(&path)
            .read_file(Path::new(path.as_str()))
            .and_then(|bytes| String::from_utf8(bytes).ok())
    }

    /// Read a file's bytes from the path's filesystem, as base64 (standard
    /// alphabet, padded): how a plugin takes a binary file, a picture a
    /// program drew, into a document it writes (a `data:` URL in an HTML
    /// export). Returns `null` if the file does not exist or cannot be read.
    ///
    /// @deprecated Use `readFileBase64Async`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn read_file_base64(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> Option<String> {
        use base64::Engine as _;
        self.fs_for(&path)
            .read_file(Path::new(path.as_str()))
            .map(|bytes| base64::engine::general_purpose::STANDARD.encode(bytes))
    }

    /// Write file contents to a NEW file on the path's filesystem. Parent
    /// directories are created as needed. Returns false if the path already
    /// exists — use `replaceFile` to replace a file deliberately.
    ///
    /// @param content - UTF-8 string to write
    ///
    /// @deprecated Use `writeFileAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn write_file(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
        content: String,
    ) -> bool {
        self.fs_for(&path)
            .write_file(Path::new(path.as_str()), content.as_bytes())
    }

    /// Write to a file, replacing it if it already exists.
    ///
    /// `writeFile` refuses an existing path, which is what its documentation
    /// always promised and what stops a plugin destroying a user's file by
    /// accident. Use this when replacing the file is the actual intent — a
    /// plugin rewriting its own cache or state, or re-exporting a report the
    /// user asked for again. The write is atomic: the content goes to a temp
    /// file which is renamed over the destination, so a reader sees either the
    /// old file or the new one, never a partial one.
    ///
    /// @deprecated Use `replaceFileAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn replace_file(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
        content: String,
    ) -> bool {
        self.fs_for(&path)
            .replace_file(Path::new(path.as_str()), content.as_bytes())
    }

    /// Replace a file with bytes given as base64 (standard alphabet,
    /// padded), as `replaceFile` does with text: atomically, so a reader
    /// sees the old file or the new one. How a plugin puts a binary file it
    /// made in a directory of its own (`scratchCreate`), a PDF a program
    /// printed, where the user asked for it. Returns false if `base64` is
    /// not base64 or the file cannot be written.
    ///
    /// @deprecated Use `replaceFileBase64Async`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn replace_file_base64(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
        base64: String,
    ) -> bool {
        use base64::Engine as _;
        match base64::engine::general_purpose::STANDARD.decode(base64.as_bytes()) {
            Ok(bytes) => self
                .fs_for(&path)
                .replace_file(Path::new(path.as_str()), &bytes),
            Err(_) => false,
        }
    }

    /// Read directory contents (returns array of {name, is_file, is_dir})
    ///
    /// Entries are in no particular order. Entry names are relative to the
    /// directory; use `pathJoin` to build full paths. Returns an empty array if
    /// the path cannot be read, for example when it is not a directory or
    /// permission is denied.
    ///
    /// ```ts
    /// const entries = editor.readDir("/home/user");
    /// for (const e of entries) {
    ///   const fullPath = editor.pathJoin("/home/user", e.name);
    /// }
    /// ```
    ///
    /// @deprecated Use `readDirAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    #[plugin_api(ts_return = "DirEntry[]")]
    pub fn read_dir<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> fresh_js::Result<Value<'js>> {
        let entries = self.fs_for(&path).read_dir(Path::new(path.as_str()));
        fresh_js::serde::to_value(ctx, &entries)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Find the git repos nested below `root` (async). Resolves with the path
    /// of every directory, down to `maxDepth` levels (1 = direct children),
    /// holding a `.git` entry. A found repo is not descended into, and hidden
    /// directories and `node_modules` are skipped. `root` itself is not
    /// reported, and a missing `root` resolves empty.
    ///
    /// Runs on the active window's filesystem, off the plugin thread. Prefer it
    /// to a `readDir`/`fileExists` walk, which holds the plugin thread for
    /// every directory read — on a large tree or a slow filesystem that is
    /// seconds in which no hook, command or response reaches any plugin.
    ///
    /// @param root - Directory to scan below
    /// @param maxDepth - Levels to scan; omit for the editor's own monorepo
    /// depth, the one its git index watching uses
    #[plugin_api(async_promise, js_name = "discoverSubRepos", ts_return = "string[]")]
    #[qjs(rename = "_discoverSubReposStart")]
    pub fn discover_sub_repos_start(
        &self,
        root: String,
        max_depth: fresh_js::function::Opt<Option<u32>>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::DiscoverSubRepos {
            root,
            max_depth: max_depth.0.flatten(),
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Create a directory (and all parent directories) recursively on the
    /// path's filesystem. Returns true if the directory was created or already
    /// exists.
    ///
    /// @deprecated Use `createDirAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn create_dir(
        &self,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> bool {
        self.fs_for(&path).create_dir_all(Path::new(path.as_str()))
    }

    // `removePath`, `renamePath` and `copyPath` used to live here.
    //
    // All three took a path the plugin chose. `removePath` checked that the
    // top-level target sat under the temp or config directory, but a symlink
    // *inside* that target walked its recursive delete straight back out;
    // `renamePath` had no such check at all and fell back to copy-then-delete,
    // so anything `removePath` refused could be moved somewhere it allowed and
    // deleted from there. `copyPath` overwrote its destination. Between them a
    // plugin bug could destroy any file the editor could write, with no
    // confirmation and nothing in the trash to recover from.
    //
    // What replaced them takes a name instead of a path — a staging token the
    // editor issued, or a package kind and name, or a state namespace and key
    // — and the editor resolves that to a path itself.

    #[plugin_api(section = "Plugin Storage")]
    /// Create an editor-owned staging directory and return the opaque token
    /// that names it. Write into it with the path `scratchPath` returns, then
    /// either publish it with `installScratch` or drop it with
    /// `scratchDiscard`. `label` only makes the directory recognisable to a
    /// human; it does not decide where the directory goes.
    ///
    /// @deprecated Use `scratchCreateAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn scratch_create(&self, label: String) -> Option<String> {
        self.services.scratch_create(&label)
    }

    /// The directory a staging token names, or `null` if the token is unknown
    /// or already spent.
    pub fn scratch_path(&self, token: String) -> Option<String> {
        self.services
            .scratch_path(&token)
            .map(|p| p.to_string_lossy().to_string())
    }

    /// Discard a staging directory. The path is looked up from the token, so
    /// an unknown, forged or already-spent token removes nothing.
    ///
    /// @deprecated Use `scratchDiscardAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn scratch_discard(&self, token: String) -> bool {
        self.services.scratch_discard(&token)
    }

    /// Publish a staging directory as the installed package `<kind>/<name>`,
    /// where `kind` is one of `plugin`, `theme`, `language`, `bundle` or `font`. Any
    /// existing install under that name is moved aside, the new package is put
    /// in its place, and only then does the old one go to the system trash, so an
    /// upgrade is recoverable. If the new package cannot be put in place, the old
    /// install is put back, so a failed upgrade never leaves the user without a
    /// package.
    ///
    /// `subpath` installs one directory out of the staging tree (a package in
    /// a subdirectory of a cloned monorepo); pass `""` for the whole thing. It
    /// chooses the source only — `kind` and `name` decide where the package
    /// lands. Installing the whole tree spends the token; installing a subpath
    /// leaves it live so the rest can be discarded.
    ///
    /// @param name - Package name; must be a single path component
    pub fn install_scratch(
        &self,
        token: String,
        kind: String,
        name: String,
        subpath: String,
    ) -> bool {
        self.services
            .install_scratch(&token, &kind, &name, &subpath)
    }

    /// Create a staging directory holding a copy of `from`, and return the
    /// token that names it — how a package installed from a local directory
    /// reaches staging.
    ///
    /// `from` is a path on the editor host. Staging directories, installed
    /// packages and plugin state all live there by design, so an install
    /// survives the SSH session that started it going away; there is no
    /// authority-path form of this call, so the argument is a plain path
    /// rather than a `LocalPath | WindowPath | AuthorityPath` union with two
    /// thirds of it rejected at runtime.
    ///
    /// The copy can only land in the new staging directory, never on anything
    /// else. Symlinks are recreated as symlinks rather than followed; where the
    /// platform does not allow creating one, the target's contents are copied.
    ///
    /// Answers `null` if `from` is not a directory or could not be copied,
    /// having discarded anything it had already staged — so there is never a
    /// half-filled staging directory to clean up.
    pub fn scratch_from_directory(&self, from: String) -> Option<String> {
        self.services.scratch_from_directory(Path::new(&from))
    }

    /// Move an installed package to the system trash. Returns false if nothing
    /// is installed under that kind and name.
    pub fn uninstall_package(&self, kind: String, name: String) -> bool {
        self.services.uninstall_package(&kind, &name)
    }

    /// Write a namespaced state entry, replacing any previous value. The
    /// editor owns the on-disk layout; a plugin names the entry, not the file.
    ///
    /// Writes are atomic. `namespace` and `key` must each be a single path
    /// component, and a key may not be empty or start with a dot; otherwise
    /// nothing is written and false is returned. Use this instead of
    /// hand-rolling a temp-file-and-rename dance in a directory of your own.
    ///
    /// The web client keeps the state as read when its plugins load: it
    /// answers these at once and writes through to its server, dropping a
    /// value the server refuses once it says so.
    pub fn state_set(&self, namespace: String, key: String, value: String) -> bool {
        self.services.state_set(&namespace, &key, &value)
    }

    /// Read a namespaced state entry, or `null` if it is unset.
    pub fn state_get(&self, namespace: String, key: String) -> Option<String> {
        self.services.state_get(&namespace, &key)
    }

    /// The keys set in a namespace, in no particular order.
    #[plugin_api(ts_return = "string[]")]
    pub fn state_keys<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        namespace: String,
    ) -> fresh_js::Result<Value<'js>> {
        let keys = self.services.state_keys(&namespace);
        fresh_js::serde::to_value(ctx, &keys)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Clear a namespaced state entry. Returns true if it is gone afterwards,
    /// including when it was already unset.
    pub fn state_delete(&self, namespace: String, key: String) -> bool {
        self.services.state_delete(&namespace, &key)
    }

    #[plugin_api(section = "Paths")]
    /// Construct a `LocalPath` — a path that always resolves on the local
    /// editor host, regardless of the active window's authority. Use for
    /// editor-owned state under the config/data dirs.
    #[plugin_api(ts_return = "LocalPath")]
    pub fn local_path<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        path: String,
    ) -> fresh_js::Result<Value<'js>> {
        #[derive(serde::Serialize)]
        struct LocalPathJs<'a> {
            kind: &'static str,
            value: &'a str,
        }
        fresh_js::serde::to_value(
            ctx,
            &LocalPathJs {
                kind: "local",
                value: &path,
            },
        )
        .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Construct a `WindowPath` — a path that resolves on a specific window's
    /// authority filesystem, regardless of which window is focused.
    #[plugin_api(ts_return = "WindowPath")]
    pub fn window_path<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "WindowId")] window_id: String,
        path: String,
    ) -> fresh_js::Result<Value<'js>> {
        #[derive(serde::Serialize)]
        struct WindowPathJs<'a> {
            kind: &'static str,
            window: fresh_core::WindowId,
            value: &'a str,
        }
        fresh_js::serde::to_value(
            ctx,
            &WindowPathJs {
                kind: "authority",
                window: fresh_core::WindowId::from_string(window_id),
                value: &path,
            },
        )
        .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Construct an `AuthorityPath` — the active window's authority filesystem,
    /// stated explicitly. Routes identically to passing a bare string, but is
    /// self-documenting: bundled plugins use it so bare strings are reserved as
    /// the backward-compatible default for external plugins.
    #[plugin_api(ts_return = "AuthorityPath")]
    pub fn authority_path<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        path: String,
    ) -> fresh_js::Result<Value<'js>> {
        #[derive(serde::Serialize)]
        struct AuthorityPathJs<'a> {
            kind: &'static str,
            value: &'a str,
        }
        fresh_js::serde::to_value(
            ctx,
            &AuthorityPathJs {
                kind: "authority",
                value: &path,
            },
        )
        .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Directories")]
    /// Get the OS temporary directory path.
    pub fn get_temp_dir(&self) -> String {
        std::env::temp_dir().to_string_lossy().to_string()
    }

    #[plugin_api(section = "Utilities")]
    /// Parse a JSONC (JSON with comments) string into a JS value.
    ///
    /// Accepts the JSONC superset: line and block comments, trailing
    /// commas, single-quoted strings, and unquoted object keys — matching
    /// devcontainer.json / tsconfig.json / VS Code settings.json.
    ///
    /// Throws a JS error (catchable with try/catch) when the input is not
    /// valid JSONC, like `JSON.parse` does for invalid JSON.
    #[plugin_api(ts_return = "unknown")]
    pub fn parse_jsonc<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        text: String,
    ) -> fresh_js::Result<Value<'js>> {
        let value: serde_json::Value =
            jsonc_parser::parse_to_serde_value(&text, &Default::default()).map_err(|e| {
                fresh_js::Error::new_from_js_message("parseJsonc", "", &e.to_string())
            })?;
        fresh_js::serde::to_value(ctx, &value)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    // The snapshot holds an `Arc<serde_json::Value>` that was serialized
    // on the editor side the last time the underlying `Arc<Config>`
    // changed. Cloning the Arc inside the read lock is a refcount bump;
    // the actual walk into the JS runtime happens outside the lock.
    #[plugin_api(section = "Config")]
    /// Get current config as JS object.
    ///
    /// This is the merged configuration (user config file plus compiled-in
    /// defaults) that the editor is actually using, including all default values
    /// for LSP servers, languages, keybindings and so on. Use `getUserConfig` for
    /// the user's config file alone.
    #[plugin_api(ts_return = "FreshConfig")]
    pub fn get_config<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let config = self
            .state_snapshot
            .read()
            .map(|s| std::sync::Arc::clone(&s.config))
            .unwrap_or_else(|_| std::sync::Arc::new(serde_json::json!({})));

        fresh_js::serde::to_value(ctx, &*config)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    // Same Arc-clone pattern as `get_config`.
    /// Get user config as JS object.
    ///
    /// Returns only the values explicitly set in the config file, not defaults.
    /// The file read is the first that exists: a `config.json` in the working
    /// directory, otherwise the user's config file. Fields not present here use
    /// their default values. Use this with `getConfig()` to tell which values are
    /// defaults.
    #[plugin_api(ts_return = "FreshConfig")]
    pub fn get_user_config<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let config = self
            .state_snapshot
            .read()
            .map(|s| std::sync::Arc::clone(&s.user_config))
            .unwrap_or_else(|_| std::sync::Arc::new(serde_json::json!({})));

        fresh_js::serde::to_value(ctx, &*config)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Declare a boolean config field for the calling plugin.
    ///
    /// Validates `options` synchronously: the JS call throws if any
    /// unknown key is present or if `default` isn't a boolean. The
    /// Settings UI grows a "Plugin Settings → <plugin>" sub-category
    /// containing a toggle for this field. Returns the current value
    /// (user-set if present, otherwise the declared `default`).
    #[plugin_api(ts_return = "boolean")]
    pub fn define_config_boolean<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        #[plugin_api(ts_type = "{ default: boolean; description?: string }")]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<bool> {
        let value = self.define_config(&ctx, "defineConfigBoolean", &name, options)?;
        Ok(value.as_bool().unwrap_or_default())
    }

    /// Declare an integer config field for the calling plugin. Throws on
    /// invalid options or if the default falls outside `minimum/maximum`.
    #[plugin_api(ts_return = "number")]
    pub fn define_config_integer<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        #[plugin_api(
            ts_type = "{ default: number; description?: string; minimum?: number; maximum?: number }"
        )]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<i64> {
        let value = self.define_config(&ctx, "defineConfigInteger", &name, options)?;
        Ok(value.as_i64().unwrap_or_default())
    }

    /// Declare a floating-point number config field. Throws on bad
    /// options or default outside `minimum/maximum`.
    #[plugin_api(ts_return = "number")]
    pub fn define_config_number<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        #[plugin_api(
            ts_type = "{ default: number; description?: string; minimum?: number; maximum?: number }"
        )]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<f64> {
        let value = self.define_config(&ctx, "defineConfigNumber", &name, options)?;
        Ok(value.as_f64().unwrap_or_default())
    }

    /// Declare a free-form string config field.
    #[plugin_api(ts_return = "string")]
    pub fn define_config_string<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        #[plugin_api(ts_type = "{ default: string; description?: string }")]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<String> {
        let value = self.define_config(&ctx, "defineConfigString", &name, options)?;
        Ok(value.as_str().unwrap_or_default().to_string())
    }

    /// Declare a string config field constrained to one of a fixed set
    /// of values. The Settings UI renders this as a dropdown.
    ///
    /// The TS signature for this method is hand-written in the d.ts
    /// trailer because the macro can't express the `<E extends string>`
    /// generic that propagates `values` into the return type.
    #[plugin_api(skip)]
    pub fn define_config_enum<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<String> {
        let value = self.define_config(&ctx, "defineConfigEnum", &name, options)?;
        Ok(value.as_str().unwrap_or_default().to_string())
    }

    /// Declare an array-of-strings config field (e.g. a list of
    /// patterns). The Settings UI renders this as a list editor.
    #[plugin_api(ts_return = "string[]")]
    pub fn define_config_string_array<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        #[plugin_api(ts_type = "{ default: string[]; description?: string }")]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<Vec<String>> {
        let value = self.define_config(&ctx, "defineConfigStringArray", &name, options)?;
        Ok(value
            .as_array()
            .map(|a| {
                a.iter()
                    .filter_map(|x| x.as_str().map(str::to_string))
                    .collect()
            })
            .unwrap_or_default())
    }

    /// Declare a map config field: named entries, each a small record of
    /// typed fields (e.g. a command and its arguments per language).
    ///
    /// `value` names each entry's fields and their types — `"string"`,
    /// `"string[]"`, `"boolean"`, `"integer"` or `"number"`, or
    /// `{ type, description }` to describe one. `displayField` picks the
    /// field a row shows next to its key. The Settings UI renders the map
    /// with a row per entry and an add/edit dialog holding the fields, in
    /// the order `value` declares them, each field's `description` shown
    /// as its help.
    ///
    /// Throws if an option is unknown, a field type is not one of those, or
    /// `default` is not a map of entries whose fields match `value`.
    /// Returns the current value: `default`, with the entries the user set
    /// read over it by name (an entry of the same name replaces the
    /// default's; the others are added). `getPluginConfig()` reads the map
    /// the same way.
    #[plugin_api(ts_return = "Record<string, Record<string, unknown>>")]
    pub fn define_config_map<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
        #[plugin_api(
            ts_type = "{ default: Record<string, Record<string, unknown>>; value: Record<string, 'string' | 'string[]' | 'boolean' | 'integer' | 'number' | { type: 'string' | 'string[]' | 'boolean' | 'integer' | 'number'; description?: string }>; displayField?: string; description?: string }"
        )]
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<Value<'js>> {
        let value = self.define_config(&ctx, "defineConfigMap", &name, options)?;
        fresh_js::serde::to_value(ctx, &value)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Get the calling plugin's settings as a JS object.
    ///
    /// Returns the merged value at `config.plugins.<plugin_name>.settings`.
    /// The shape comes from whatever the plugin declared via
    /// `editor.definePluginConfig(...)` (defaults pre-populated by the
    /// host, user overrides on top from the Settings UI). Returns `null`
    /// if the plugin hasn't declared a schema and has no user-set value.
    pub fn get_plugin_config<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let config = self
            .state_snapshot
            .read()
            .map(|s| std::sync::Arc::clone(&s.config))
            .unwrap_or_else(|_| std::sync::Arc::new(serde_json::json!({})));

        let settings = config
            .pointer(&format!("/plugins/{}/settings", self.plugin_name))
            .cloned()
            .unwrap_or(serde_json::Value::Null);

        fresh_js::serde::to_value(ctx, &settings)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Reload configuration from file
    ///
    /// After a plugin saves config changes to the config file, call this to reload
    /// the editor's in-memory configuration. This keeps the editor and plugins in
    /// sync with the saved config.
    pub fn reload_config(&self) {
        let _ = self.command_sender.send(PluginCommand::ReloadConfig);
    }

    /// Set a single config setting in the runtime layer for this session.
    ///
    /// `path` is dot-separated (e.g. `"editor.tab_size"`). `value` is any JSON
    /// value in the shape the setting expects. The write lives in an
    /// in-memory layer scoped to the calling plugin — it does not modify
    /// `config.json`, and unloading the plugin (or reloading init.ts) drops
    /// it. Intended use is `init.ts` running a conditional:
    /// `if (editor.getEnv("SSH_TTY")) editor.setSetting("terminal.mouse", false);`
    ///
    /// Returns `true` if the write was queued. The actual update is
    /// asynchronous; a subsequent `getConfig()` will reflect it after the
    /// editor processes the command.
    pub fn set_setting<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        path: String,
        value: Value<'js>,
    ) -> fresh_js::Result<bool> {
        let json: serde_json::Value = fresh_js::serde::from_value(value)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        Ok(self
            .command_sender
            .send(PluginCommand::SetSetting {
                plugin_name: self.plugin_name.clone(),
                path,
                value: json,
            })
            .is_ok())
    }

    /// Persist a single core config setting to the user's config file.
    ///
    /// The durable counterpart to `setSetting`: `setSetting` patches the
    /// running editor and is gone at exit, this writes `config.json` the way
    /// the Settings UI does (same layer resolution, same comment-preserving
    /// rewrite) *and* applies the value immediately, so a checkbox a plugin
    /// draws can own a real setting.
    ///
    /// `path` is dot-separated (e.g. `"auto_attach"`,
    /// `"editor.tab_size"`). The host refuses a path that is not a real
    /// config setting rather than writing a key that would be silently
    /// dropped on the next load, and says so in the status bar.
    ///
    /// Returns `true` if the write was queued; it is applied asynchronously,
    /// so a following `getConfig()` reflects it only after the editor
    /// processes the command.
    pub fn save_setting<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        path: String,
        value: Value<'js>,
    ) -> fresh_js::Result<bool> {
        let json: serde_json::Value = fresh_js::serde::from_value(value)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))?;
        Ok(self
            .command_sender
            .send(PluginCommand::SaveSetting {
                plugin_name: self.plugin_name.clone(),
                path,
                value: json,
            })
            .is_ok())
    }

    #[plugin_api(section = "Themes")]
    /// Reload theme registry from disk
    /// Call this after installing theme packages or saving new themes
    pub fn reload_themes(&self) {
        let _ = self
            .command_sender
            .send(PluginCommand::ReloadThemes { apply_theme: None });
    }

    /// Reload theme registry and apply a theme atomically
    pub fn reload_and_apply_theme(&self, theme_name: String) {
        let _ = self.command_sender.send(PluginCommand::ReloadThemes {
            apply_theme: Some(theme_name),
        });
    }

    #[plugin_api(section = "Languages & LSP")]
    /// Register a TextMate grammar file for a language
    /// The grammar will be pending until reload_grammars() is called
    pub fn register_grammar<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        language: String,
        grammar_path: String,
        extensions: Vec<String>,
    ) -> fresh_js::Result<bool> {
        // First-writer-wins: check if another plugin already registered a grammar for this language
        {
            let langs = self.registered_grammar_languages.borrow();
            if let Some(existing_plugin) = langs.get(&language) {
                if existing_plugin != &self.plugin_name {
                    let msg = format!(
                        "Grammar for language '{}' already registered by plugin '{}'",
                        language, existing_plugin
                    );
                    tracing::warn!("registerGrammar collision: {}", msg);
                    return Err(
                        ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value())
                    );
                }
            }
        }
        self.registered_grammar_languages
            .borrow_mut()
            .insert(language.clone(), self.plugin_name.clone());

        Ok(self
            .command_sender
            .send(PluginCommand::RegisterGrammar {
                language,
                grammar_path,
                extensions,
            })
            .is_ok())
    }

    /// Register language configuration (comment prefix, indentation, formatter)
    pub fn register_language_config<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        language: String,
        config: LanguagePackConfig,
    ) -> fresh_js::Result<bool> {
        // Edit rules are compiled here once to report a mistake to the
        // plugin, naming the rule, as `registerEditRules` does.
        for (i, rule) in config.edit_rules.iter().flatten().enumerate() {
            if let Err(e) = fresh_core::edit_rules::CompiledEditRule::compile(rule) {
                let msg = format!("registerLanguageConfig(\"{language}\"): editRules[{i}].{e}");
                return Err(ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value()));
            }
        }
        // First-writer-wins
        {
            let langs = self.registered_language_configs.borrow();
            if let Some(existing_plugin) = langs.get(&language) {
                if existing_plugin != &self.plugin_name {
                    let msg = format!(
                        "Language config for '{}' already registered by plugin '{}'",
                        language, existing_plugin
                    );
                    tracing::warn!("registerLanguageConfig collision: {}", msg);
                    return Err(
                        ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value())
                    );
                }
            }
        }
        self.registered_language_configs
            .borrow_mut()
            .insert(language.clone(), self.plugin_name.clone());

        Ok(self
            .command_sender
            .send(PluginCommand::RegisterLanguageConfig { language, config })
            .is_ok())
    }

    /// Register an LSP server for a language
    pub fn register_lsp_server<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        language: String,
        config: LspServerPackConfig,
    ) -> fresh_js::Result<bool> {
        // First-writer-wins
        {
            let langs = self.registered_lsp_servers.borrow();
            if let Some(existing_plugin) = langs.get(&language) {
                if existing_plugin != &self.plugin_name {
                    let msg = format!(
                        "LSP server for language '{}' already registered by plugin '{}'",
                        language, existing_plugin
                    );
                    tracing::warn!("registerLspServer collision: {}", msg);
                    return Err(
                        ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value())
                    );
                }
            }
        }
        self.registered_lsp_servers
            .borrow_mut()
            .insert(language.clone(), self.plugin_name.clone());

        Ok(self
            .command_sender
            .send(PluginCommand::RegisterLspServer { language, config })
            .is_ok())
    }

    /// Reload the grammar registry to apply registered grammars (async)
    /// Call this after registering one or more grammars.
    /// Returns a Promise that resolves when the grammar rebuild completes.
    #[plugin_api(async_promise, js_name = "reloadGrammars", ts_return = "void")]
    #[qjs(rename = "_reloadGrammarsStart")]
    pub fn reload_grammars_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ReloadGrammars {
            callback_id: fresh_core::api::JsCallbackId::new(id),
        });
        id
    }

    #[plugin_api(section = "Directories")]
    /// Get the directory where this plugin's files are stored: for an
    /// installed package's plugin, the package's folder (a bundle's, for a
    /// plugin in a bundle); for a plugin file outside any package, the
    /// folder it is in. A plugin not loaded from a file (from a buffer)
    /// gets `<plugins_dir>/packages/<plugin_name>/`.
    pub fn get_plugin_dir(&self) -> String {
        let dir = self.plugin_dirs.borrow().get(&self.plugin_name).cloned();
        dir.unwrap_or_else(|| {
            self.services
                .plugins_dir()
                .join("packages")
                .join(&self.plugin_name)
        })
        .to_string_lossy()
        .to_string()
    }

    /// Get config directory path
    ///
    /// Returns the absolute path to the user config directory (e.g.
    /// `~/.config/fresh/` on Linux).
    pub fn get_config_dir(&self) -> String {
        self.services.config_dir().to_string_lossy().to_string()
    }

    // Backed by `DirectoryContext::data_dir`.
    /// Get the path of the editor's persistent data directory (e.g.
    /// `~/.local/share/fresh` on Linux). Intended for plugin state that should outlive a single session — e.g.
    /// review-diff comments keyed off git state.
    pub fn get_data_dir(&self) -> String {
        self.services.data_dir().to_string_lossy().to_string()
    }

    /// The user's home directory as the editor resolved it, or `""` when it
    /// has none. A plugin reading a dotfile asks here rather than reading
    /// `$HOME`, which no test can redirect per-editor.
    pub fn get_home_dir(&self) -> String {
        self.services
            .home_dir()
            .map(|p| p.to_string_lossy().to_string())
            .unwrap_or_default()
    }

    /// Directory holding terminal scrollback backing files for the current
    /// working directory. Each project root / worktree has its own subdir, so
    /// Universal Search's terminal scope can stay scoped to one project.
    ///
    /// @param windowId - The directory of this window's root instead (from
    /// `listWindows()`); `""` for an unknown window.
    pub fn get_terminal_dir(
        &self,
        #[plugin_api(ts_type = "WindowId")] window_id: fresh_js::function::Opt<String>,
    ) -> String {
        let working_dir = match self.state_snapshot.read() {
            Ok(s) => match window_id.0.map(fresh_core::WindowId::from_string) {
                Some(id) => match s.windows.iter().find(|w| w.id == id) {
                    Some(w) => w.root.clone(),
                    None => return String::new(),
                },
                None => s.working_dir.clone(),
            },
            Err(_) => std::path::PathBuf::from("."),
        };
        self.services
            .terminal_dir(&working_dir)
            .to_string_lossy()
            .to_string()
    }

    /// Per-working-directory data root for plugin state scoped to the current
    /// project root / worktree (`<data_dir>/workdirs/<encoded-cwd>/`). Use
    /// instead of `getDataDir()` for state that should not be shared across
    /// worktrees. The directory is not created here — callers create what
    /// they need under it.
    pub fn get_working_data_dir(&self) -> String {
        let working_dir = self
            .state_snapshot
            .read()
            .map(|s| s.working_dir.clone())
            .unwrap_or_else(|_| std::path::PathBuf::from("."));
        self.services
            .working_data_dir(&working_dir)
            .to_string_lossy()
            .to_string()
    }

    /// Get themes directory path
    ///
    /// Returns the absolute path to the directory where user themes are stored
    /// (e.g. `~/.config/fresh/themes/`).
    pub fn get_themes_dir(&self) -> String {
        self.services
            .config_dir()
            .join("themes")
            .to_string_lossy()
            .to_string()
    }

    #[plugin_api(section = "Themes")]
    /// Apply a theme by name
    ///
    /// Loads and applies the theme immediately. The theme can be a built-in theme
    /// name or a custom theme from the themes directory.
    ///
    /// @param themeName - Name of the theme to apply (e.g. "dark", "light",
    /// "my-custom-theme")
    pub fn apply_theme(&self, theme_name: String) -> bool {
        self.command_sender
            .send(PluginCommand::ApplyTheme { theme_name })
            .is_ok()
    }

    /// Render the whole editor with a theme that has not been saved.
    ///
    /// `json` is a theme file's contents. It is loaded the way a theme file
    /// is — `extends`, fallbacks, the `chrome` options — and becomes the
    /// running theme, without touching disk or config. The next
    /// `applyTheme` (or `reloadAndApplyTheme`) replaces it. Invalid JSON
    /// leaves the running theme as it was and reports why in the status bar.
    ///
    /// @param json - The theme, as theme-file JSON
    pub fn preview_theme(&self, json: String) -> bool {
        self.command_sender
            .send(PluginCommand::PreviewTheme { json })
            .is_ok()
    }

    /// End the live preview `previewTheme` began: the theme that was running
    /// before it comes back, exactly as it was — no name is looked up and
    /// config is not touched. Does nothing when no preview is running, or
    /// after `applyTheme` has chosen a theme since.
    pub fn end_theme_preview(&self) -> bool {
        self.command_sender
            .send(PluginCommand::EndThemePreview)
            .is_ok()
    }

    /// Override theme colors in-memory for the running session. `overrides`
    /// is a JS object mapping `"section.field"` keys (same namespace as
    /// `getThemeSchema`) to `[r, g, b]` triplets (0–255 each).
    ///
    /// Unknown keys are dropped silently; out-of-range values are clamped
    /// to `0..=255`. Overrides survive until the next `applyTheme` call
    /// (which replaces the whole `Theme`). Intended for fast animation
    /// loops from `init.ts` — no disk I/O, no theme-registry rescan.
    pub fn override_theme_colors<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        overrides: Value<'js>,
    ) -> fresh_js::Result<bool> {
        // rquickjs_serde can't deserialize a fixed-size `[i32; 3]` from a
        // JS Array at the nested-map position (it asks for a "top level
        // sequence value" and fails). Round-trip through serde_json::Value
        // instead — same pattern as `set_setting` — and hand-roll the
        // triple validation.
        let json: serde_json::Value = fresh_js::serde::from_value(overrides)
            .map_err(|e| fresh_js::Error::new_from_js_message("deserialize", "", &e.to_string()))?;
        let Some(obj) = json.as_object() else {
            return Err(fresh_js::Error::new_from_js_message(
                "type",
                "",
                "overrideThemeColors expects an object of \"key\": [r, g, b]",
            ));
        };
        let to_u8 = |n: &serde_json::Value| -> Option<u8> {
            n.as_i64()
                .or_else(|| n.as_f64().map(|f| f as i64))
                .map(|v| v.clamp(0, 255) as u8)
        };
        let mut clamped: std::collections::HashMap<String, [u8; 3]> =
            std::collections::HashMap::with_capacity(obj.len());
        for (key, value) in obj {
            let Some(arr) = value.as_array() else {
                continue;
            };
            if arr.len() != 3 {
                continue;
            }
            let Some(r) = to_u8(&arr[0]) else { continue };
            let Some(g) = to_u8(&arr[1]) else { continue };
            let Some(b) = to_u8(&arr[2]) else { continue };
            clamped.insert(key.clone(), [r, g, b]);
        }
        Ok(self
            .command_sender
            .send(PluginCommand::OverrideThemeColors { overrides: clamped })
            .is_ok())
    }

    // The schema is the one schemars generates for `ThemeFile`.
    /// Get theme schema as JS object
    ///
    /// Returns the raw JSON Schema for theme files, for use by the theme
    /// editor. The schema uses standard JSON Schema format with `$ref`
    /// for type references. Plugins must parse the schema and resolve `$ref`
    /// references themselves.
    pub fn get_theme_schema<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let schema = self.services.get_theme_schema();
        fresh_js::serde::to_value(ctx, &schema)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Get list of builtin themes as JS object
    pub fn get_builtin_themes<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let themes = self.services.get_builtin_themes();
        fresh_js::serde::to_value(ctx, &themes)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Full theme registry (builtins + user themes + packages + bundles).
    /// Keyed by canonical registry key; each value carries `_key` / `_pack`.
    pub fn get_all_themes<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let themes = self.services.get_all_themes();
        fresh_js::serde::to_value(ctx, &themes)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Delete a custom theme file (sync)
    ///
    /// The editor resolves the name to a path and moves the file to the system
    /// trash: this used to unlink it, so a mis-click lost a hand-tuned theme
    /// with nothing to recover from.
    #[qjs(rename = "_deleteThemeSync")]
    pub fn delete_theme_sync(&self, name: String) -> bool {
        self.services.trash_theme(&name)
    }

    /// Delete a custom theme (alias for deleteThemeSync)
    ///
    /// Only deletes files from the user's themes directory, so a plugin cannot
    /// delete arbitrary files.
    ///
    /// @param name - Theme name (without the .json extension)
    pub fn delete_theme(&self, name: String) -> bool {
        self.delete_theme_sync(name)
    }

    /// Get theme data (JSON) by name from the in-memory cache
    pub fn get_theme_data<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        name: String,
    ) -> fresh_js::Result<Value<'js>> {
        match self.services.get_theme_data(&name) {
            Some(data) => fresh_js::serde::to_value(ctx, &data)
                .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string())),
            None => Ok(Value::new_null(ctx)),
        }
    }

    /// The built-in file-type icons a theme's `file_icons` section
    /// overrides, in that section's shape: `{by_name, by_extension, default,
    /// folder, folder_open}`, each icon `{glyph, color: [r, g, b]}` (a
    /// folder's color is `null`: it takes `ui.file_explorer_directory_fg`).
    pub fn get_builtin_file_icons<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
    ) -> fresh_js::Result<Value<'js>> {
        fresh_js::serde::to_value(ctx, self.services.builtin_file_icons())
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Save a theme file to the user themes directory, returns the saved path
    pub fn save_theme_file(&self, name: String, content: String) -> fresh_js::Result<String> {
        self.services
            .save_theme_file(&name, &content)
            .map_err(|e| fresh_js::Error::new_from_js_message("io", "", &e))
    }

    /// Check if a user theme file exists
    pub fn theme_file_exists(&self, name: String) -> bool {
        self.services.theme_file_exists(&name)
    }

    #[plugin_api(section = "Files")]
    /// Get file stat information
    ///
    /// Follows symlinks. Returns `null` for a path that does not exist rather than
    /// throwing. Otherwise returns `{ isFile, isDir, size, readonly }`, with `size`
    /// in bytes.
    ///
    /// @deprecated Use `fileStatAsync`: the same answer as a promise, as the web
    /// client gives it too (its files are the workspace server's).
    pub fn file_stat<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> fresh_js::Result<Value<'js>> {
        let stat = self.fs_for(&path).stat(Path::new(path.as_str())).map(|s| {
            serde_json::json!({
                "isFile": s.is_file,
                "isDir": s.is_dir,
                "size": s.size,
                "readonly": s.readonly,
            })
        });
        fresh_js::serde::to_value(ctx, &stat)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Processes")]
    /// Check if a background process is still running: true from
    /// `spawnBackgroundProcess` until its result promise settles or it is
    /// killed.
    ///
    /// @param processId - ID returned from spawnBackgroundProcess
    pub fn is_process_running(&self, process_id: u64) -> bool {
        self.plugin_tracked_state
            .borrow()
            .values()
            .any(|state| state.background_process_ids.contains(&process_id))
    }

    /// Kill a process by ID (alias for killBackgroundProcess)
    ///
    /// Forcibly terminates the process (SIGKILL on Unix). Its
    /// `spawnBackgroundProcess` promise then settles with `exit_code` -1. Returns
    /// true once the kill request has been sent.
    ///
    /// @param processId - `processId` of a spawnBackgroundProcess handle
    pub fn kill_process(&self, process_id: u64) -> bool {
        self.kill_background_process(process_id)
    }

    #[plugin_api(section = "Translation")]
    /// Translate a key for a specific plugin
    pub fn plugin_translate<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        plugin_name: String,
        key: String,
        args: fresh_js::function::Opt<fresh_js::Object<'js>>,
    ) -> String {
        let args_map: HashMap<String, String> = args
            .0
            .map(|obj| {
                let mut map = HashMap::new();
                for (k, v) in obj.props::<String, String>().flatten() {
                    map.insert(k, v);
                }
                map
            })
            .unwrap_or_default();

        self.services.translate(&plugin_name, &key, &args_map)
    }

    #[plugin_api(section = "Splits")]
    /// Move a buffer into `splitId`: show it there, and remove its tab from
    /// the pane that held it before.
    ///
    /// Use this to *rearrange* what is where. `setSplitBuffer` only changes
    /// which of a pane's existing tabs is visible, so building a move out of
    /// it leaves the original tab stranded in its old pane.
    ///
    /// Queued, like every layout mutation: the returned bool only reports that
    /// the command was sent, not that it took effect, and a read issued right
    /// after it still sees the old state. `await editor.flush()` before
    /// reading back.
    #[plugin_api(js_name = "moveBufferToSplit", ts_return = "boolean")]
    pub fn move_buffer_to_split(&self, buffer_id: u32, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::MoveBufferToSplit {
                buffer_id: BufferId(buffer_id as usize),
                split_id: fresh_core::SplitId(split_id as usize),
            })
            .is_ok()
    }

    #[plugin_api(section = "Virtual Buffers")]
    /// Make lines of a buffer clickable: a click or Enter on a listed line
    /// opens what it points at.
    ///
    /// ```js
    /// editor.setLineTargets(bufferId, [
    ///   { line: 0, path: "src/main.rs", target: 41, into: "code" },
    ///   { line: 1, path: "src/lib.rs",  target: 12, into: "code" },
    /// ]);
    /// ```
    ///
    /// `line` is the row *in this buffer*; `target` is the line to land on in
    /// the file, both 0-indexed. `into` names a pane by its `setSplitLabel`
    /// label; when it names no live pane the target opens beside this one, so
    /// an index never replaces itself with what you clicked.
    ///
    /// The editor owns the behaviour, which is the point: a script that builds
    /// an index — a search result list, an error list, a review map — exits
    /// immediately, and a `mouse_click` handler would die with it. These
    /// targets keep working.
    ///
    /// Replaces any previous targets for the buffer; pass `[]` to clear.
    #[plugin_api(js_name = "setLineTargets", ts_return = "boolean")]
    pub fn set_line_targets(
        &self,
        buffer_id: u32,
        targets: Vec<fresh_core::api::LineTarget>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetLineTargets {
                buffer_id: BufferId(buffer_id as usize),
                targets,
            })
            .is_ok()
    }

    #[plugin_api(section = "Windows")]
    /// Describe the editor as it is right now: the panes of the active
    /// window in visual order with their geometry and contents, which one
    /// has focus, the working directory, and every open workspace.
    ///
    /// This is the call to start from. It answers "which pane is on the
    /// left", "is that a terminal or a file", and "what am I pointed at"
    /// in one read, instead of stitching `listSplits` + `getBufferInfo` +
    /// `getActiveSplitId` together and still not knowing pane order.
    ///
    /// It reads the editor's cached state, so it is cheap and synchronous —
    /// but that state only reflects changes the editor has already applied.
    /// After a mutation,
    /// `await editor.flush()` first (or await the mutation itself, if it
    /// returns a promise) or this reports what was true before it.
    ///
    /// ```js
    /// const ws = editor.describeWorkspace();
    /// const left = ws.panes[0];               // leftmost pane
    /// const term = ws.panes.find(p => p.kind === "terminal");
    /// ```
    #[plugin_api(js_name = "describeWorkspace", ts_return = "WorkspaceDescription")]
    pub fn describe_workspace<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let snapshot = match self.state_snapshot.read() {
            Ok(s) => s,
            Err(_) => return Ok(fresh_js::Value::new_null(ctx)),
        };
        let active_split_id = snapshot.active_split_id;
        let panes: Vec<fresh_core::api::PaneDescription> = snapshot
            .splits
            .iter()
            .map(|split| {
                let info = snapshot.buffers.get(&split.buffer_id);
                let is_terminal = info.map(|i| i.is_terminal).unwrap_or(false);
                let kind = match info {
                    Some(i) if i.is_terminal => "terminal",
                    Some(i) if i.path.is_some() => "file",
                    Some(i) if i.is_virtual => "virtual",
                    Some(_) => "file",
                    None => "unknown",
                };
                // A terminal is backed by a scratch file for its scrollback.
                // Reporting that path would invite a caller to treat a shell
                // as a document, so a terminal pane has no path and says what
                // it is.
                let path = if is_terminal {
                    None
                } else {
                    info.and_then(|i| i.path.clone())
                };
                let name = if is_terminal {
                    "terminal".to_string()
                } else {
                    path.as_ref()
                        .and_then(|p| p.file_name())
                        .map(|n| n.to_string_lossy().into_owned())
                        .unwrap_or_else(|| format!("buffer {}", split.buffer_id.0))
                };
                fresh_core::api::PaneDescription {
                    split_id: split.split_id,
                    buffer_id: split.buffer_id,
                    kind: kind.to_string(),
                    label: split.label.clone(),
                    path,
                    name,
                    active: split.split_id == active_split_id,
                    modified: info.map(|i| i.modified).unwrap_or(false),
                    x: split.x,
                    y: split.y,
                    width: split.width,
                    height: split.height,
                }
            })
            .collect();

        let Some(window_id) = snapshot.active_window_id.clone() else {
            return Err(fresh_js::Error::new_from_js_message(
                "describeWorkspace",
                "",
                "the editor has no window yet",
            ));
        };
        let description = fresh_core::api::WorkspaceDescription {
            cwd: snapshot.working_dir.clone(),
            window_id,
            windows: snapshot.windows.clone(),
            panes,
            active_split_id,
        };
        fresh_js::serde::to_value(ctx, &description)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Splits")]
    /// Split the active pane and resolve with the new pane.
    ///
    /// This is the primitive for arranging panes. `direction` names the
    /// *divider*: `"vertical"` puts panes side by side (left | right),
    /// `"horizontal"` stacks them (top / bottom). `place` says which side
    /// the new pane lands on — `"before"` is left/top, `"after"` (the
    /// default, and what the keyboard split does) is right/bottom.
    ///
    /// Resolves *after* the layout has been applied and the editor's cached
    /// state refreshed, with the new pane's id and geometry — so
    /// `listSplits()` / `describeWorkspace()` called next observe the split
    /// that was just made, and "did it land on the left" is answered by the
    /// `x` that comes back rather than by guessing.
    ///
    /// ```js
    /// // Terminal on the left, README on the right:
    /// const left = await editor.splitWindow({ direction: "vertical", place: "before" });
    /// await editor.createTerminal({ splitId: left.splitId });
    /// ```
    ///
    /// Rejects when the pane could not be created.
    #[plugin_api(async_promise, js_name = "splitWindow", ts_return = "SplitCreated")]
    #[qjs(rename = "_splitWindowStart")]
    pub fn split_window_start(&self, opts: SplitWindowOptions) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::SplitWindow {
            options: opts,
            request_id: id,
        });
        id
    }

    // Commands are queued and drained on the editor thread.
    #[plugin_api(section = "Windows")]
    /// Wait for every mutation queued so far to be applied, then resolve.
    ///
    /// Mutating calls are queued and the editor applies them after the call
    /// returns, so a read issued right after a mutation reports the state
    /// from *before* it:
    /// `setSplitRatio(...)` followed by `listSplits()` returns the old
    /// widths. Awaiting this closes that window, which is what lets a
    /// single script change the layout and then verify what it changed.
    ///
    /// ```js
    /// editor.setSplitRatio(splitId, 0.3);
    /// await editor.flush();
    /// return editor.describeWorkspace();   // reflects the new ratio
    /// ```
    #[plugin_api(async_promise, js_name = "flush", ts_return = "void")]
    #[qjs(rename = "_flushStart")]
    pub fn flush_start(&self) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::SyncSnapshot { request_id: id });
        id
    }

    #[plugin_api(section = "Composite Buffers")]
    /// Create a composite buffer (async)
    ///
    /// A composite buffer displays several source buffers in a single tab/view area
    /// with a custom layout (side-by-side, stacked or unified). This is useful for
    /// diff views, merge conflict resolution, etc.
    ///
    /// The options are checked when the call is made; options that don't
    /// match the type (for example a misspelled field name) make the call
    /// throw.
    ///
    /// @param opts - Configuration for the composite buffer
    #[plugin_api(async_promise, js_name = "createCompositeBuffer", ts_return = "number")]
    #[qjs(rename = "_createCompositeBufferStart")]
    pub fn create_composite_buffer_start(&self, opts: CreateCompositeBufferOptions) -> u64 {
        let id = self.alloc_request_id();

        // Track request_id → plugin_name for async resource tracking
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self
            .command_sender
            .send(PluginCommand::CreateCompositeBuffer {
                name: opts.name,
                mode: opts.mode,
                layout: opts.layout,
                sources: opts.sources,
                hunks: opts.hunks,
                initial_focus_hunk: opts.initial_focus_hunk,
                request_id: Some(id),
            });

        id
    }

    /// Update alignment hunks for a composite buffer
    ///
    /// The hunks are checked when the call is made; a hunk that doesn't match
    /// the type (for example one with a misspelled field name) makes the call
    /// throw.
    ///
    /// @param bufferId - The composite buffer ID
    /// @param hunks - New diff hunks for alignment
    pub fn update_composite_alignment(&self, buffer_id: u32, hunks: Vec<CompositeHunk>) -> bool {
        self.command_sender
            .send(PluginCommand::UpdateCompositeAlignment {
                buffer_id: BufferId(buffer_id as usize),
                hunks,
            })
            .is_ok()
    }

    #[plugin_api(section = "Highlights")]
    /// Say where a buffer this plugin composed carries code, and in what
    /// language, so the host highlights it. Replaces the buffer's
    /// previous regions; setting the buffer's content clears them.
    ///
    /// The regions are checked when the call is made; a region that doesn't
    /// match the type (for example one with a misspelled field name) makes the
    /// call throw.
    pub fn set_syntax_regions(&self, buffer_id: u32, regions: Vec<SyntaxRegion>) -> bool {
        self.command_sender
            .send(PluginCommand::SetSyntaxRegions {
                buffer_id: BufferId(buffer_id as usize),
                regions,
            })
            .is_ok()
    }

    #[plugin_api(section = "Composite Buffers")]
    /// Close a composite buffer
    pub fn close_composite_buffer(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseCompositeBuffer {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Force-materialize render-dependent state (like `layoutIfNeeded` in UIKit).
    /// After calling this, commands that depend on view state created during
    /// rendering (e.g., `compositeNextHunk`) will work correctly.
    pub fn flush_layout(&self) -> bool {
        self.command_sender.send(PluginCommand::FlushLayout).is_ok()
    }

    /// Put a composite buffer's cursor on the row showing `line`
    /// (0-indexed) of pane `pane` — 0 is the left/OLD pane — and scroll
    /// it into view.
    ///
    /// `initialFocusHunk` on `createCompositeBuffer` lands the view on a
    /// hunk; this lands it on a *line*, which is what a plugin holding a
    /// concrete file position wants (following a review comment, or
    /// keeping the reader's place when a diff view flips between its
    /// unified and side-by-side layouts). No-op if that pane has no such
    /// line.
    ///
    /// Queued, like every layout mutation: the returned bool only reports
    /// that the command was sent.
    #[qjs(rename = "setCompositeCursorLine")]
    pub fn set_composite_cursor_line(&self, buffer_id: u32, pane: u32, line: u32) -> bool {
        self.command_sender
            .send(PluginCommand::SetCompositeCursorLine {
                buffer_id: BufferId(buffer_id as usize),
                pane: pane as usize,
                line: line as usize,
            })
            .is_ok()
    }

    /// Navigate to the next hunk in a composite buffer
    pub fn composite_next_hunk(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CompositeNextHunk {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Navigate to the previous hunk in a composite buffer
    pub fn composite_prev_hunk(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CompositePrevHunk {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    #[plugin_api(section = "Highlights")]
    /// Request syntax highlights for a buffer range (async)
    #[plugin_api(
        async_promise,
        js_name = "getHighlights",
        ts_return = "TsHighlightSpan[]"
    )]
    #[qjs(rename = "_getHighlightsStart")]
    pub fn get_highlights_start<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        start: u32,
        end: u32,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();

        let _ = self.command_sender.send(PluginCommand::RequestHighlights {
            buffer_id: BufferId(buffer_id as usize),
            range: (start as usize)..(end as usize),
            request_id: id,
        });

        Ok(id)
    }

    /// Add an overlay with styling options
    ///
    /// Colors can be specified as RGB arrays `[r, g, b]` or theme key strings.
    /// Theme keys are resolved at render time, so overlays update with theme changes.
    ///
    /// Theme key examples: "ui.status_bar_fg", "editor.selection_bg", "syntax.keyword"
    ///
    /// Options: fg, bg (RGB array or theme key string), bold, italic, underline,
    /// strikethrough, extend_to_line_end (all booleans, default false).
    ///
    /// Example usage in TypeScript:
    /// ```typescript
    /// editor.addOverlay(bufferId, "my-namespace", 0, 10, {
    #[plugin_api(section = "Overlays")]
    /// Add an overlay with styling options
    ///
    /// Colors can be specified as RGB arrays `[r, g, b]` or theme key strings.
    /// Theme keys are resolved at render time, so overlays update with theme changes.
    ///
    /// Theme key examples: "ui.status_bar_fg", "editor.selection_bg", "syntax.keyword"
    ///
    /// Options: fg, bg (RGB array or theme key string), bold, italic, underline,
    /// strikethrough, extendToLineEnd (all booleans, default false).
    /// `composeOnly: true` draws the overlay only in a pane showing the buffer
    /// in compose view, and hides it in every other pane.
    ///
    /// Overlays persist until removed. Use a namespace (e.g. "spell", "todo") to
    /// remove a group at once with `clearNamespace`. Several overlays can cover the
    /// same range.
    ///
    /// Example usage in TypeScript:
    /// ```ts
    /// editor.addOverlay(bufferId, "my-namespace", 0, 10, {
    ///   fg: "syntax.keyword",           // theme key
    ///   bg: [40, 40, 50],               // RGB array
    ///   bold: true,
    ///   strikethrough: true,
    /// });
    /// ```
    ///
    /// @param bufferId - Target buffer ID
    /// @param namespace - Namespace for grouping (use clearNamespace for batch removal)
    /// @param start - Start byte offset
    /// @param end - End byte offset
    pub fn add_overlay<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
        options: fresh_js::Object<'js>,
    ) -> fresh_js::Result<bool> {
        use fresh_core::api::OverlayColorSpec;

        // Parse color spec from JS value (can be [r,g,b] array or "theme.key" string)
        fn parse_color_spec(key: &str, obj: &fresh_js::Object<'_>) -> Option<OverlayColorSpec> {
            // Try as string first (theme key)
            if let Ok(theme_key) = obj.get::<_, String>(key) {
                if !theme_key.is_empty() {
                    return Some(OverlayColorSpec::ThemeKey(theme_key));
                }
            }
            // Try as array [r, g, b]
            if let Ok(arr) = obj.get::<_, Vec<u8>>(key) {
                if arr.len() >= 3 {
                    return Some(OverlayColorSpec::Rgb(arr[0], arr[1], arr[2]));
                }
            }
            None
        }

        let fg = parse_color_spec("fg", &options);
        let bg = parse_color_spec("bg", &options);
        let underline: bool = options.get("underline").unwrap_or(false);
        let bold: bool = options.get("bold").unwrap_or(false);
        let italic: bool = options.get("italic").unwrap_or(false);
        let strikethrough: bool = options.get("strikethrough").unwrap_or(false);
        let extend_to_line_end: bool = options.get("extendToLineEnd").unwrap_or(false);
        let reversed: bool = options.get("reversed").unwrap_or(false);
        let fg_on_collision_only: bool = options.get("fgOnCollisionOnly").unwrap_or(false);
        let url: Option<String> = options.get("url").ok();
        let compose_only: bool = options.get("composeOnly").unwrap_or(false);

        let options = OverlayOptions {
            fg,
            bg,
            underline,
            bold,
            italic,
            strikethrough,
            extend_to_line_end,
            reversed,
            fg_on_collision_only,
            url,
        };

        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .overlay_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));

        let _ = self.command_sender.send(PluginCommand::AddOverlay {
            buffer_id: BufferId(buffer_id as usize),
            namespace: Some(OverlayNamespace::from_string(namespace)),
            range: (start as usize)..(end as usize),
            options,
            compose_only,
            epoch: self.hook_epoch_for(buffer_id),
        });

        Ok(true)
    }

    /// Declare a one-line overlay that follows this buffer's cursor.
    ///
    /// Takes the same options as `addOverlay` and paints the same way — the
    /// difference is who places it. The host re-derives the range from the
    /// cursor while drawing each frame, so the bar marks the row the caret
    /// is on in that very frame. Painting it by hand from `cursor_moved`
    /// cannot: the hook fires after the move that already drew, so the bar
    /// lands a frame late and visibly trails a held arrow key.
    ///
    /// Pass `null` to withdraw it.
    ///
    /// ```typescript
    /// editor.setCursorLineOverlay(bufferId, {
    ///   bg: "editor.selection_bg",
    ///   extendToLineEnd: true,
    /// });
    /// ```
    #[qjs(rename = "setCursorLineOverlay")]
    pub fn set_cursor_line_overlay<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        options: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        use fresh_core::api::OverlayColorSpec;

        // Same parser shape as addOverlay; accepts `[r, g, b]` arrays or
        // theme-key strings.
        fn parse_color_spec(key: &str, obj: &fresh_js::Object<'_>) -> Option<OverlayColorSpec> {
            if let Ok(theme_key) = obj.get::<_, String>(key) {
                if !theme_key.is_empty() {
                    return Some(OverlayColorSpec::ThemeKey(theme_key));
                }
            }
            if let Ok(arr) = obj.get::<_, Vec<u8>>(key) {
                if arr.len() >= 3 {
                    return Some(OverlayColorSpec::Rgb(arr[0], arr[1], arr[2]));
                }
            }
            None
        }

        let parsed = options.as_object().map(|obj| OverlayOptions {
            fg: parse_color_spec("fg", obj),
            bg: parse_color_spec("bg", obj),
            underline: obj.get("underline").unwrap_or(false),
            bold: obj.get("bold").unwrap_or(false),
            italic: obj.get("italic").unwrap_or(false),
            strikethrough: obj.get("strikethrough").unwrap_or(false),
            extend_to_line_end: obj.get("extendToLineEnd").unwrap_or(false),
            reversed: obj.get("reversed").unwrap_or(false),
            fg_on_collision_only: obj.get("fgOnCollisionOnly").unwrap_or(false),
            url: obj.get("url").ok(),
        });

        let _ = self
            .command_sender
            .send(PluginCommand::SetCursorLineOverlay {
                buffer_id: BufferId(buffer_id as usize),
                options: parsed,
            });

        Ok(true)
    }

    /// Clear all overlays in a namespace
    pub fn clear_namespace(&self, buffer_id: u32, namespace: String) -> bool {
        self.command_sender
            .send(PluginCommand::ClearNamespace {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
            })
            .is_ok()
    }

    /// Clear all overlays from a buffer
    pub fn clear_all_overlays(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearAllOverlays {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Clear all overlays that overlap with a byte range
    ///
    /// @param start - Start byte position (inclusive)
    /// @param end - End byte position (exclusive)
    pub fn clear_overlays_in_range(&self, buffer_id: u32, start: u32, end: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearOverlaysInRange {
                buffer_id: BufferId(buffer_id as usize),
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    /// Clear overlays in a namespace that overlap with a byte range
    pub fn clear_overlays_in_range_for_namespace(
        &self,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::ClearOverlaysInRangeForNamespace {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    /// Remove an overlay by its handle
    pub fn remove_overlay(&self, buffer_id: u32, handle: String) -> bool {
        use fresh_core::overlay::OverlayHandle;
        self.command_sender
            .send(PluginCommand::RemoveOverlay {
                buffer_id: BufferId(buffer_id as usize),
                handle: OverlayHandle(handle),
            })
            .is_ok()
    }

    #[plugin_api(section = "Conceals")]
    /// Add a conceal range that hides or replaces a byte range during rendering.
    ///
    /// `activation` optionally makes the conceal cursor-dependent:
    /// `"unless-cursor-in"` (active only while no cursor is inside
    /// `[scopeStart, scopeEnd)`) or `"if-cursor-in"` (active only while a
    /// cursor IS inside it). Emitting both renderings of a
    /// cursor-revealable decoration once — instead of rebuilding markers
    /// on every cursor move — is what keeps cursor movement free of
    /// marker churn (and of the cache invalidation it causes).
    ///
    /// `composeOnly` set to `true` applies the conceal only in a pane showing
    /// the buffer in compose view; every other pane shows the text as is.
    /// Pass `null` for `activation` and the scope to leave the conceal
    /// always active.
    ///
    /// `replacementOverlays` styles parts of `replacement`: an array of
    /// `{ start, end, fg?, bg?, bold?, italic?, underline? }`, where `start`
    /// and `end` are byte offsets into `replacement` and `fg`/`bg` take an
    /// `[r, g, b]` array or a color name (`"Red"`, `"LightBlue"`,
    /// `"Indexed:208"`). Text no range covers is drawn as before.
    #[allow(clippy::too_many_arguments)]
    pub fn add_conceal<'js>(
        &self,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
        replacement: Option<String>,
        activation: fresh_js::function::Opt<Option<String>>,
        scope_start: fresh_js::function::Opt<Option<u32>>,
        scope_end: fresh_js::function::Opt<Option<u32>>,
        compose_only: fresh_js::function::Opt<bool>,
        #[plugin_api(ts_type = "VirtualLineTextOverlay[] | null")]
        replacement_overlays: fresh_js::function::Opt<fresh_js::Value<'js>>,
    ) -> bool {
        let replacement_overlays = replacement_overlays
            .0
            .filter(|v| !v.is_undefined() && !v.is_null())
            .and_then(|v| fresh_js::serde::from_value(v).ok())
            .map(|v: Vec<fresh_core::api::VirtualLineTextOverlay>| {
                v.into_iter().filter(|o| o.end > o.start).collect()
            })
            .unwrap_or_default();

        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .overlay_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));

        self.command_sender
            .send(PluginCommand::AddConceal {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
                start: start as usize,
                end: end as usize,
                replacement,
                replacement_overlays,
                epoch: self.hook_epoch_for(buffer_id),
                activation: Self::parse_activation(
                    activation.0.flatten(),
                    scope_start.0.flatten(),
                    scope_end.0.flatten(),
                ),
                compose_only: compose_only.0.unwrap_or(false),
            })
            .is_ok()
    }

    /// Clear all conceal ranges in a namespace
    pub fn clear_conceal_namespace(&self, buffer_id: u32, namespace: String) -> bool {
        self.command_sender
            .send(PluginCommand::ClearConcealNamespace {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
            })
            .is_ok()
    }

    /// Clear all conceal ranges that overlap with a byte range
    pub fn clear_conceals_in_range(&self, buffer_id: u32, start: u32, end: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearConcealsInRange {
                buffer_id: BufferId(buffer_id as usize),
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    #[plugin_api(section = "Text Measurement")]
    /// Display width of a single Unicode code point, in terminal columns
    /// (0 for control/zero-width, 2 for CJK/fullwidth and most emoji, else 1).
    ///
    /// Backed by the editor's own width logic (`fresh_core::display_width`), so
    /// plugins measure width exactly as the editor lays out cells — no
    /// per-plugin width tables. An invalid code point returns 0.
    pub fn char_width(&self, code_point: u32) -> u32 {
        char::from_u32(code_point)
            .map(fresh_core::display_width::char_width)
            .unwrap_or(0) as u32
    }

    /// Display width of a string, in terminal columns (the sum of its
    /// characters' widths). Prefer this over per-character `charWidth` calls
    /// when measuring whole cells — one boundary crossing instead of many.
    pub fn string_width(&self, text: String) -> u32 {
        fresh_core::display_width::str_width(&text) as u32
    }

    #[plugin_api(section = "Conceals")]
    /// Clear conceal ranges overlapping a byte range, restricted to one
    /// namespace — other plugins' conceals in the range are untouched.
    pub fn clear_conceals_in_range_for_namespace(
        &self,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::ClearConcealsInRangeForNamespace {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    #[plugin_api(section = "Folds")]
    /// Add a collapsed fold range. Hides bytes [start, end) from
    /// rendering — the line containing `start - 1` (the fold "header")
    /// stays visible, while subsequent lines covered by the range are
    /// skipped.
    pub fn add_fold(
        &self,
        buffer_id: u32,
        start: u32,
        end: u32,
        placeholder: fresh_js::function::Opt<String>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::AddFold {
                buffer_id: BufferId(buffer_id as usize),
                start: start as usize,
                end: end as usize,
                placeholder: placeholder.0,
            })
            .is_ok()
    }

    /// Clear every collapsed fold range on the buffer.
    pub fn clear_folds(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearFolds {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Publish a set of toggleable fold ranges on the buffer. Same
    /// shape an LSP `foldingRange` response would take. Unlike
    /// `addFold`, this does *not* pre-collapse anything — the
    /// standard fold-toggle keybinding finds the range under the
    /// cursor and collapses or expands it on demand. Replacing call
    /// replaces the prior set.
    ///
    /// `ranges` is a JS array of objects shaped
    /// `{ startLine, endLine, kind? }` (lines are 0-indexed).
    /// `kind` is one of `"comment"`, `"imports"`, `"region"` per
    /// the LSP spec; omitted/unknown values are accepted as plain
    /// folds.
    pub fn set_folding_ranges<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        ranges_arr: Vec<fresh_js::Object<'js>>,
    ) -> fresh_js::Result<bool> {
        let mut ranges: Vec<lsp_types::FoldingRange> = Vec::with_capacity(ranges_arr.len());
        for obj in ranges_arr {
            let start_line: u32 = obj.get("startLine").unwrap_or(0);
            let end_line: u32 = obj.get("endLine").unwrap_or(start_line);
            let kind = obj
                .get::<_, String>("kind")
                .ok()
                .and_then(|s| match s.as_str() {
                    "comment" => Some(lsp_types::FoldingRangeKind::Comment),
                    "imports" => Some(lsp_types::FoldingRangeKind::Imports),
                    "region" => Some(lsp_types::FoldingRangeKind::Region),
                    _ => None,
                });
            ranges.push(lsp_types::FoldingRange {
                start_line,
                end_line,
                start_character: None,
                end_character: None,
                kind,
                collapsed_text: None,
            });
        }
        Ok(self
            .command_sender
            .send(PluginCommand::SetFoldingRanges {
                buffer_id: BufferId(buffer_id as usize),
                ranges,
            })
            .is_ok())
    }

    #[plugin_api(section = "Soft Breaks & Layout Hints")]
    /// Add a soft break point for marker-based line wrapping.
    ///
    /// `activation` optionally makes the break cursor-dependent — same
    /// semantics as `addConceal`'s activation parameters.
    ///
    /// `prefix` optionally draws a glyph run at the head of the continuation
    /// row, shaped `{ text, fg?, bg?, bold?, italic? }` with the same colour
    /// spec `addOverlay` takes (a theme key string or an `[r, g, b]` array).
    /// It is drawn *inside* the `indent` columns rather than in addition to
    /// them, so a wrapped block quote can keep its `▌` down every row without
    /// shifting the text. `indent` grows to fit a prefix wider than it.
    #[allow(clippy::too_many_arguments)]
    pub fn add_soft_break<'js>(
        &self,
        buffer_id: u32,
        namespace: String,
        position: u32,
        indent: u32,
        activation: fresh_js::function::Opt<Option<String>>,
        scope_start: fresh_js::function::Opt<Option<u32>>,
        scope_end: fresh_js::function::Opt<Option<u32>>,
        prefix: fresh_js::function::Opt<Option<fresh_js::Object<'js>>>,
    ) -> bool {
        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .overlay_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));

        self.command_sender
            .send(PluginCommand::AddSoftBreak {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
                position: position as usize,
                indent: indent as u16,
                epoch: self.hook_epoch_for(buffer_id),
                // `Opt<Option<T>>` rather than `Opt<T>`: `Opt` alone only
                // covers a *missing* argument, so a caller that wants a later
                // parameter (a `prefix` with no activation, say) and passes
                // `undefined` for these would hit a conversion error.
                activation: Self::parse_activation(
                    activation.0.flatten(),
                    scope_start.0.flatten(),
                    scope_end.0.flatten(),
                ),
                prefix: prefix.0.flatten().and_then(Self::parse_soft_break_prefix),
            })
            .is_ok()
    }

    /// Clear all soft breaks in a namespace
    pub fn clear_soft_break_namespace(&self, buffer_id: u32, namespace: String) -> bool {
        self.command_sender
            .send(PluginCommand::ClearSoftBreakNamespace {
                buffer_id: BufferId(buffer_id as usize),
                namespace: OverlayNamespace::from_string(namespace),
            })
            .is_ok()
    }

    /// Clear all soft breaks that fall within a byte range
    pub fn clear_soft_breaks_in_range(&self, buffer_id: u32, start: u32, end: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearSoftBreaksInRange {
                buffer_id: BufferId(buffer_id as usize),
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    /// Set layout hints (compose width, column guides) for a buffer/split
    /// directly.
    ///
    /// @param splitId - The pane to set them in; omitted or `null`, the pane
    /// the user is in (inside a buffer group, its focused panel).
    pub fn set_layout_hints<'js>(
        &self,
        buffer_id: u32,
        split_id: Option<u32>,
        #[plugin_api(ts_type = "LayoutHints")] hints: fresh_js::Object<'js>,
    ) -> fresh_js::Result<bool> {
        use fresh_core::api::LayoutHints;

        let compose_width: Option<u16> = hints.get("composeWidth").ok();
        let column_guides: Option<Vec<u16>> = hints.get("columnGuides").ok();
        let parsed_hints = LayoutHints {
            compose_width,
            column_guides,
        };

        Ok(self
            .command_sender
            .send(PluginCommand::SetLayoutHints {
                buffer_id: BufferId(buffer_id as usize),
                split_id: split_id.map(|id| SplitId(id as usize)),
                range: 0..0,
                hints: parsed_hints,
            })
            .is_ok())
    }

    #[plugin_api(section = "Document Structure")]
    /// Declare what the line starting at `lineStart` is in the document
    /// a compose view of the buffer shows (`DocumentLine`): its block, how
    /// it continues the one above, and its markup.
    ///
    /// A client that draws a compose view as a document — the web client,
    /// in a proportional font, with sized headings, flowing paragraphs and
    /// tables — draws the buffer's lines as these blocks. There the blocks
    /// take the place of the buffer's compose-only conceals, soft breaks,
    /// virtual lines and virtual text, which draw the same document in
    /// character cells; its overlays still style the text. The terminal
    /// editor draws compose views in cells: it checks the declaration and
    /// keeps nothing of it.
    ///
    /// Throws when `line` is not a `DocumentLine`.
    pub fn add_document_line<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        namespace: String,
        line_start: u32,
        #[plugin_api(ts_type = "DocumentLine")] line: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        let _ = (buffer_id, namespace, line_start);
        fresh_js::serde::from_value::<fresh_core::api::DocumentLine>(line)
            .map(|_| true)
            .map_err(|e| throw_js(&ctx, &format!("addDocumentLine: {}", e)))
    }

    /// Remove namespace `namespace`'s document lines that start in
    /// `[start, end)` (`addDocumentLine`).
    pub fn clear_document_lines_in_range(
        &self,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
    ) -> bool {
        let _ = (buffer_id, namespace, start, end);
        true
    }

    /// Remove all of namespace `namespace`'s document lines
    /// (`addDocumentLine`).
    pub fn clear_document_line_namespace(&self, buffer_id: u32, namespace: String) -> bool {
        let _ = (buffer_id, namespace);
        true
    }

    #[plugin_api(section = "File Explorer")]
    /// Set file explorer decorations for a namespace
    ///
    /// Namespaces are isolated per plugin at runtime, so different plugins may
    /// safely reuse the same namespace label without clearing each other's
    /// explorer state.
    ///
    /// @param namespace - Namespace for grouping (e.g., "git-status")
    /// @param decorations - Decoration entries (`FileExplorerDecoration` objects:
    /// `path`, `symbol`, `color` as an RGB array or theme key, optional `priority`)
    pub fn set_file_explorer_decorations<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        namespace: String,
        decorations: Vec<fresh_js::Object<'js>>,
    ) -> fresh_js::Result<bool> {
        use fresh_core::file_explorer::FileExplorerDecoration;
        let scoped_namespace = format!("{}::{}", self.plugin_name, namespace);

        let decorations: Vec<FileExplorerDecoration> = decorations
            .into_iter()
            .map(|obj| {
                let path: String = obj.get("path")?;
                let symbol: String = obj.get("symbol")?;
                let priority: i32 = obj.get("priority").unwrap_or(0);

                // Color can be an RGB array [r, g, b] or a theme key string
                let color_val: fresh_js::Value = obj.get("color")?;
                let color = if color_val.is_string() {
                    let key: String = color_val.get()?;
                    fresh_core::api::OverlayColorSpec::ThemeKey(key)
                } else if color_val.is_array() {
                    let arr: Vec<u8> = color_val.get()?;
                    if arr.len() < 3 {
                        return Err(fresh_js::Error::FromJs {
                            from: "array",
                            to: "color",
                            message: Some(format!(
                                "color array must have at least 3 elements, got {}",
                                arr.len()
                            )),
                        });
                    }
                    fresh_core::api::OverlayColorSpec::Rgb(arr[0], arr[1], arr[2])
                } else {
                    return Err(fresh_js::Error::FromJs {
                        from: "value",
                        to: "color",
                        message: Some("color must be an RGB array or theme key string".to_string()),
                    });
                };

                Ok(FileExplorerDecoration {
                    path: std::path::PathBuf::from(path),
                    symbol,
                    color,
                    priority,
                })
            })
            .collect::<fresh_js::Result<Vec<_>>>()?;

        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .file_explorer_namespaces
            .push(scoped_namespace.clone());

        Ok(self
            .command_sender
            .send(PluginCommand::SetFileExplorerDecorations {
                namespace: scoped_namespace,
                decorations,
            })
            .is_ok())
    }

    /// Clear file explorer decorations for a namespace
    ///
    /// @param namespace - Namespace to clear (e.g., "git-status")
    pub fn clear_file_explorer_decorations(&self, namespace: String) -> bool {
        let scoped_namespace = format!("{}::{}", self.plugin_name, namespace);
        self.command_sender
            .send(PluginCommand::ClearFileExplorerDecorations {
                namespace: scoped_namespace,
            })
            .is_ok()
    }

    /// Set file explorer slot overrides for a namespace
    ///
    /// Each entry can override the leading icon, trailing badge, and/or name color
    /// for a path. Unset fields fall back to the editor default: no leading icon,
    /// and the badge and name color that file explorer decorations produce. Use
    /// `suppressLeading`, `suppressTrailing`, or `suppressNameColor` to explicitly
    /// clear a slot instead of replacing it.
    ///
    /// Example (git-style name coloring):
    ///
    /// ```ts
    /// editor.setFileExplorerSlots("git-status", [{
    ///   path: "/project/src/main.rs",
    ///   nameColor: "ui.syntax.string",
    ///   priority: 10,
    /// }]);
    /// ```
    ///
    /// @param namespace - Namespace for grouping (e.g., "git-status")
    /// @param slots - Slot override entries (`FileExplorerSlotEntry` objects)
    pub fn set_file_explorer_slots<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        namespace: String,
        slots: Vec<fresh_js::Object<'js>>,
    ) -> fresh_js::Result<bool> {
        use fresh_core::file_explorer::FileExplorerSlotEntry;
        let scoped_namespace = format!("{}::{}", self.plugin_name, namespace);

        let slots: Vec<FileExplorerSlotEntry> = slots
            .into_iter()
            .map(|obj| <FileExplorerSlotEntry as fresh_js::FromJs>::from_js(&ctx, obj.into()))
            .collect::<fresh_js::Result<Vec<_>>>()?;

        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .file_explorer_namespaces
            .push(scoped_namespace.clone());

        Ok(self
            .command_sender
            .send(PluginCommand::SetFileExplorerSlots {
                namespace: scoped_namespace,
                slots,
            })
            .is_ok())
    }

    /// Clear file explorer slot overrides for a namespace
    ///
    /// @param namespace - Namespace to clear (e.g., "git-status")
    pub fn clear_file_explorer_slots(&self, namespace: String) -> bool {
        let scoped_namespace = format!("{}::{}", self.plugin_name, namespace);
        self.command_sender
            .send(PluginCommand::ClearFileExplorerSlots {
                namespace: scoped_namespace,
            })
            .is_ok()
    }

    #[plugin_api(section = "Virtual Text")]
    /// Add virtual text (inline text that doesn't exist in the buffer)
    ///
    /// @param virtualTextId - Unique identifier for this virtual text
    /// @param position - Byte position to insert at
    /// @param r - Red color component (0-255)
    /// @param g - Green color component (0-255)
    /// @param b - Blue color component (0-255)
    /// @param before - Whether to insert before (true) or after (false) the position
    /// @param useBg - Whether to use the color as background (true) or foreground
    /// (false)
    #[allow(clippy::too_many_arguments)]
    pub fn add_virtual_text(
        &self,
        buffer_id: u32,
        virtual_text_id: String,
        position: u32,
        text: String,
        r: u8,
        g: u8,
        b: u8,
        before: bool,
        use_bg: bool,
    ) -> bool {
        // Track virtual text ID for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .virtual_text_ids
            .push((BufferId(buffer_id as usize), virtual_text_id.clone()));

        self.command_sender
            .send(PluginCommand::AddVirtualText {
                buffer_id: BufferId(buffer_id as usize),
                virtual_text_id,
                position: position as usize,
                text,
                color: (r, g, b),
                use_bg,
                before,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    /// Remove a virtual text by ID
    pub fn remove_virtual_text(&self, buffer_id: u32, virtual_text_id: String) -> bool {
        self.command_sender
            .send(PluginCommand::RemoveVirtualText {
                buffer_id: BufferId(buffer_id as usize),
                virtual_text_id,
            })
            .is_ok()
    }

    /// Add styled virtual text — richer form of `addVirtualText` whose
    /// `options` accepts an `addOverlay`-style record: `fg`/`bg` may
    /// be RGB arrays or theme-key strings, plus `bold`/`italic`. Theme
    /// keys are resolved at render time so the label follows theme
    /// changes live.
    ///
    /// `options.padToColumn` (number) pads the text so it *ends* at that
    /// column of the row, instead of the usual single space of inlay
    /// padding — use it for decoration that has to hold a column, such as
    /// the right edge of a box drawn around a block. The padding is
    /// measured as the row is laid out, so it holds the column even for
    /// the frames between an edit and the `lines_changed` that reports it;
    /// a width you compute here cannot, since your view of the buffer
    /// always trails the one being drawn.
    ///
    /// `options.composeOnly: true` draws the text only in a pane showing the
    /// buffer in compose view, and hides it in every other pane.
    #[allow(clippy::too_many_arguments)]
    pub fn add_virtual_text_styled<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        virtual_text_id: String,
        position: u32,
        text: String,
        options: fresh_js::Object<'js>,
        before: bool,
    ) -> fresh_js::Result<bool> {
        use fresh_core::api::OverlayColorSpec;

        // Same parser shape as addOverlay; accepts `[r, g, b]` arrays
        // or theme-key strings.
        fn parse_color_spec(key: &str, obj: &fresh_js::Object<'_>) -> Option<OverlayColorSpec> {
            if let Ok(theme_key) = obj.get::<_, String>(key) {
                if !theme_key.is_empty() {
                    return Some(OverlayColorSpec::ThemeKey(theme_key));
                }
            }
            if let Ok(arr) = obj.get::<_, Vec<u8>>(key) {
                if arr.len() >= 3 {
                    return Some(OverlayColorSpec::Rgb(arr[0], arr[1], arr[2]));
                }
            }
            None
        }

        let fg = parse_color_spec("fg", &options);
        let bg = parse_color_spec("bg", &options);
        let bold: bool = options.get("bold").unwrap_or(false);
        let italic: bool = options.get("italic").unwrap_or(false);
        let pad_to_column: Option<u32> = options.get("padToColumn").ok();
        let compose_only: bool = options.get("composeOnly").unwrap_or(false);

        // Track virtual text ID for cleanup on unload.
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .virtual_text_ids
            .push((BufferId(buffer_id as usize), virtual_text_id.clone()));

        let _ = self
            .command_sender
            .send(PluginCommand::AddVirtualTextStyled {
                buffer_id: BufferId(buffer_id as usize),
                virtual_text_id,
                position: position as usize,
                text,
                fg,
                bg,
                bold,
                italic,
                before,
                epoch: self.hook_epoch_for(buffer_id),
                pad_to_column,
                compose_only,
            });
        Ok(true)
    }

    /// Remove virtual texts whose ID starts with the given prefix
    pub fn remove_virtual_texts_by_prefix(&self, buffer_id: u32, prefix: String) -> bool {
        self.command_sender
            .send(PluginCommand::RemoveVirtualTextsByPrefix {
                buffer_id: BufferId(buffer_id as usize),
                prefix,
            })
            .is_ok()
    }

    /// Clear all virtual texts from a buffer
    pub fn clear_virtual_texts(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearVirtualTexts {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Clear all virtual texts in a namespace
    ///
    /// @param namespace - The namespace to clear (e.g., "git-blame")
    pub fn clear_virtual_text_namespace(&self, buffer_id: u32, namespace: String) -> bool {
        self.command_sender
            .send(PluginCommand::ClearVirtualTextNamespace {
                buffer_id: BufferId(buffer_id as usize),
                namespace,
            })
            .is_ok()
    }

    /// Clear virtual lines in a namespace whose anchor byte falls in
    /// `[start, end)`. The per-line analogue of `clearConcealsInRange`, so a
    /// plugin can rebuild one line's virtual lines without nuking the namespace.
    pub fn clear_virtual_lines_in_range(
        &self,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::ClearVirtualLinesInRange {
                buffer_id: BufferId(buffer_id as usize),
                namespace,
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    /// Clear *inline* virtual texts whose id starts with `idPrefix` and whose
    /// anchor byte falls in `[start, end)`. The inline analogue of
    /// `clearVirtualLinesInRange`, so a per-line pass can rebuild one line's
    /// inline decorations without dropping the rest of the set.
    pub fn clear_virtual_texts_in_range(
        &self,
        buffer_id: u32,
        id_prefix: String,
        start: u32,
        end: u32,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::ClearVirtualTextsInRange {
                buffer_id: BufferId(buffer_id as usize),
                id_prefix,
                start: start as usize,
                end: end as usize,
                epoch: self.hook_epoch_for(buffer_id),
            })
            .is_ok()
    }

    /// Add a virtual line (full line above/below a position)
    ///
    /// The `options` object accepts:
    ///   * `fg`, `bg` — either an `[r, g, b]` array (each `0..=255`) or a
    ///     theme-key string (e.g. `"editor.line_number_fg"`).  Theme keys
    ///     are resolved at render time so the line follows theme changes.
    ///     Both default to `null` (no foreground / transparent background).
    ///   * `gutterGlyph` — optional single character (any short string)
    ///     rendered in the line-number column on this virtual line's
    ///     first visual row. Use to mark e.g. a deletion line with "-"
    ///     so the indicator sits next to the deleted content instead
    ///     of on the following source line.
    ///   * `gutterColor` — color for `gutterGlyph`, same shape as
    ///     `fg`/`bg`. Falls back to the theme's line-number fg.
    ///   * `composeOnly` — `true` draws the line only in a pane showing the
    ///     buffer in compose view, and hides it in every other pane.
    ///   * `textOverlays` — styles parts of `text`: an array of
    ///     `{ start, end, fg?, bg?, bold?, italic?, underline? }` with byte
    ///     offsets into `text`; `fg`/`bg` take an `[r, g, b]` array or a
    ///     color name (`"Red"`, `"LightBlue"`, `"Indexed:208"`).
    ///
    /// @param position - Byte position to anchor the virtual line to
    /// @param above - Whether to insert above (true) or below (false) the line
    /// @param namespace - Namespace for bulk removal (e.g., "git-blame")
    /// @param priority - Priority for ordering multiple lines at the same position
    /// (higher comes later)
    #[allow(clippy::too_many_arguments)]
    pub fn add_virtual_line<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        position: u32,
        text: String,
        options: fresh_js::Object<'js>,
        above: bool,
        namespace: String,
        priority: i32,
    ) -> fresh_js::Result<bool> {
        use fresh_core::api::OverlayColorSpec;

        // Same flexible parser as add_overlay: accepts theme key string or
        // RGB array.  Returns None when the key is missing or unusable.
        fn parse_color_spec(key: &str, obj: &fresh_js::Object<'_>) -> Option<OverlayColorSpec> {
            if let Ok(theme_key) = obj.get::<_, String>(key) {
                if !theme_key.is_empty() {
                    return Some(OverlayColorSpec::ThemeKey(theme_key));
                }
            }
            if let Ok(arr) = obj.get::<_, Vec<u8>>(key) {
                if arr.len() >= 3 {
                    return Some(OverlayColorSpec::Rgb(arr[0], arr[1], arr[2]));
                }
            }
            None
        }

        let fg_color = parse_color_spec("fg", &options);
        let bg_color = parse_color_spec("bg", &options);
        let gutter_glyph = options
            .get::<_, String>("gutterGlyph")
            .ok()
            .filter(|s| !s.is_empty());
        let gutter_color = parse_color_spec("gutterColor", &options);
        let compose_only: bool = options.get("composeOnly").unwrap_or(false);
        // The buffer version `position` was computed against: the epoch of the
        // hook this handler is running in, auto-stamped by the runtime. Lets the
        // editor remap a stale anchor forward before placing the line.
        let epoch = self.hook_epoch_for(buffer_id);

        // Deserialize the array via the same serde-over-rquickjs path the
        // rest of the runtime uses (cf. `set_setting`), so the plugin-facing
        // shape is whatever `VirtualLineTextOverlay`'s `Deserialize` derive
        // accepts (camelCase keys, default-initialised modifier flags).
        // Drops empty/inverted ranges defensively.
        let text_overlays: Vec<fresh_core::api::VirtualLineTextOverlay> = options
            .get::<_, fresh_js::Value<'js>>("textOverlays")
            .ok()
            .filter(|v| !v.is_undefined() && !v.is_null())
            .and_then(|v| fresh_js::serde::from_value(v).ok())
            .map(|v: Vec<fresh_core::api::VirtualLineTextOverlay>| {
                v.into_iter().filter(|o| o.end > o.start).collect()
            })
            .unwrap_or_default();

        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .virtual_line_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));

        Ok(self
            .command_sender
            .send(PluginCommand::AddVirtualLine {
                buffer_id: BufferId(buffer_id as usize),
                position: position as usize,
                text,
                fg_color,
                bg_color,
                above,
                namespace,
                priority,
                gutter_glyph,
                gutter_color,
                text_overlays,
                epoch,
                compose_only,
            })
            .is_ok())
    }

    /// Run a program that draws a picture with the kitty graphics protocol
    /// (`kitten icat`, `chafa -f kitty`, `timg`) and keep the picture, to
    /// show in a buffer with `placeProgramImage`.
    ///
    /// The program runs on this computer in a terminal no pane shows,
    /// `cols` × `rows` cells at the cell size of the terminal Fresh runs in;
    /// it is told that terminal shows kitty graphics, as a Fresh terminal
    /// tells it. Resolves once it exits with a handle to the picture and its
    /// size in cells, which is at most `cols` × `rows` (`kitten icat --place
    /// {cols}x{rows}@0x0` fits a picture in it). Rejects with why nothing was
    /// drawn: the program could not be started (not installed, or refused in
    /// an untrusted workspace), it took over 10 seconds, or it drew no image
    /// (its output, usually its own error, is the message). Handles of
    /// pictures are kept until `releaseProgramImage` lets them go (or, for a
    /// plugin that never does, until many newer ones push them out).
    ///
    /// @param command - The program, found on PATH
    /// @param args - Its arguments
    /// @param cols - Columns of room for the picture
    /// @param rows - Rows of room for the picture
    #[plugin_api(
        async_promise,
        js_name = "captureProgramImage",
        ts_return = "{ handle: number; cols: number; rows: number }"
    )]
    #[qjs(rename = "_captureProgramImageStart")]
    pub fn capture_program_image_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        command: String,
        args: Vec<String>,
        cols: u32,
        rows: u32,
    ) -> u64 {
        let id = self.alloc_request_id();
        let clamp = |v: u32| v.clamp(1, 1000) as u16;
        let _ = self
            .command_sender
            .send(PluginCommand::CaptureProgramImage {
                command,
                args,
                cwd: None,
                cols: clamp(cols),
                rows: clamp(rows),
                callback_id: JsCallbackId::new(id),
            });
        id
    }

    /// Read an image file as a picture, to show in a buffer with
    /// `placeProgramImage`, without running a program to draw it: an image
    /// a document shows, or the PNG a tool writes its drawing to (a formula
    /// typeset by TeX, a graph laid out by Graphviz). Reads PNG, and GIF
    /// (its first frame), JPEG, WebP and BMP in builds with the
    /// `image-formats` feature (the default).
    ///
    /// Resolves with a handle to the picture, as `captureProgramImage`'s, and
    /// its size in cells, at most `cols` × `rows`: its own pixel size at the
    /// cell size of the terminal Fresh runs in when that fits, else scaled
    /// down to fit, keeping its aspect. It is drawn as kitty graphics, sixel
    /// or colored half blocks, whichever that terminal can show. Rejects with
    /// why there is none: the file can't be read, is too large, or is not an
    /// image of a format read, or the terminal shows no images
    /// (`terminal.graphics`).
    ///
    /// @param path - The image file, on this computer
    /// @param cols - Columns of room for the picture
    /// @param rows - Rows of room for the picture
    #[plugin_api(
        async_promise,
        js_name = "loadImageFile",
        ts_return = "{ handle: number; cols: number; rows: number }"
    )]
    #[qjs(rename = "_loadImageFileStart")]
    pub fn load_image_file_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        path: String,
        cols: u32,
        rows: u32,
    ) -> u64 {
        let id = self.alloc_request_id();
        let clamp = |v: u32| v.clamp(1, 1000) as u16;
        let _ = self.command_sender.send(PluginCommand::LoadImageFile {
            path,
            cols: clamp(cols),
            rows: clamp(rows),
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Let go of a handle from `captureProgramImage` once it will not be
    /// placed again. A picture already shown with it stays shown. Handles not
    /// let go are kept until many newer ones push the least recently used
    /// out, after which placing them shows nothing.
    ///
    /// @param handle - The handle `captureProgramImage` resolved with
    pub fn release_program_image(&self, handle: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ReleaseProgramImage {
                handle: u64::from(handle),
            })
            .is_ok()
    }

    /// Show a picture from `captureProgramImage` in a buffer, under the line
    /// holding `position`, at the column the buffer's text starts — or in
    /// the line's place, from its own row on, with `overLine`.
    ///
    /// Adds as many blank virtual lines below that line as the picture needs
    /// rows (one fewer when it starts on the line's row, and at least one),
    /// in `namespace`, and draws the picture over them; it moves
    /// with them as the buffer is edited, and goes when they are cleared
    /// (`clearVirtualTextNamespace`, `clearVirtualLinesInRange`). It is drawn
    /// as kitty graphics, sixel or colored half blocks, whichever the
    /// terminal Fresh runs in can show, and cut where popups cover it.
    /// A handle that was let go shows nothing.
    ///
    /// @param position - A byte position in the line the picture goes under
    /// @param handle - The handle `captureProgramImage` resolved with
    /// @param namespace - The namespace of the virtual lines it is drawn on
    /// @param composeOnly - Show it only in panes showing the buffer in
    /// compose view, as `addVirtualLine`'s option of the same name does
    /// @param overLine - Start the picture on the line's own row, as an image
    /// takes its line's place in a rendered document; hide the line's text
    /// (with a conceal) so it doesn't show through. The picture steps aside
    /// while a pane's cursor is on the line (or at the start of the next),
    /// as an `unless-cursor-in` conceal does, so the line can be edited.
    /// Omitted: under the line
    #[allow(clippy::too_many_arguments)]
    pub fn place_program_image(
        &self,
        buffer_id: u32,
        position: u32,
        handle: u32,
        namespace: String,
        compose_only: bool,
        over_line: fresh_js::function::Opt<bool>,
    ) -> bool {
        let epoch = self.hook_epoch_for(buffer_id);
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .virtual_line_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));
        self.command_sender
            .send(PluginCommand::PlaceProgramImage {
                buffer_id: BufferId(buffer_id as usize),
                handle: u64::from(handle),
                position: position as usize,
                namespace,
                compose_only,
                over_line: over_line.0.unwrap_or(false),
                epoch,
            })
            .is_ok()
    }

    #[plugin_api(section = "Prompts")]
    /// Show a prompt and wait for user input (async)
    /// Returns the user input or null if cancelled
    ///
    /// @param label - Text shown before the input
    /// @param initialValue - Text already in the input when it opens
    #[plugin_api(async_promise, js_name = "prompt", ts_return = "string | null")]
    #[qjs(rename = "_promptStart")]
    pub fn prompt_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        label: String,
        initial_value: String,
    ) -> u64 {
        let id = self.alloc_request_id();

        let _ = self.command_sender.send(PluginCommand::StartPromptAsync {
            label,
            initial_value,
            callback_id: JsCallbackId::new(id),
        });

        id
    }

    /// Open the editor's native Open File browser and wait for a pick
    /// (async) — the terminal analogue of a browser's file-input dialog.
    /// Resolves with the chosen file's absolute path, or null if the
    /// user cancels. The browser anchors where Open File does (the
    /// active file's directory, else the window's working directory),
    /// with the same navigation: Backspace walks up the tree, Tab
    /// descends into directories, and typed input filters or resolves
    /// as a path. No buffer is opened — the path is only returned.
    ///
    /// `directory` anchors the browser somewhere else (a relative path
    /// resolves against the window's working directory) and typed
    /// relative input then resolves there too. `showHidden` overrides
    /// the config's dotfile visibility for this pick — pass `true` when
    /// the file being picked is itself a dotfile (a tour manifest, an
    /// editorconfig), which the default would hide.
    ///
    /// @param label - Text shown before the input
    // `Opt<Option<..>>` like `set_prompt_suggestions`: `Opt` accepts the
    // argument being omitted entirely, `Option` accepts an explicit
    // `undefined`/`null`, so `pickFile(label)` keeps working unchanged.
    #[plugin_api(async_promise, js_name = "pickFile", ts_return = "string | null")]
    #[qjs(rename = "_pickFileStart")]
    pub fn pick_file_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        label: String,
        directory: fresh_js::function::Opt<Option<String>>,
        show_hidden: fresh_js::function::Opt<Option<bool>>,
    ) -> u64 {
        let id = self.alloc_request_id();

        let _ = self.command_sender.send(PluginCommand::StartFilePickAsync {
            label,
            directory: directory.0.flatten(),
            show_hidden: show_hidden.0.flatten(),
            callback_id: JsCallbackId::new(id),
        });

        id
    }

    /// Start an interactive prompt.
    ///
    /// When `floatingOverlay` is true, the editor renders the prompt
    /// and its suggestions inside a centred floating frame instead of
    /// the bottom minibuffer row (issue #1796 — Live Grep). The flag
    /// is rendering-only; confirm/cancel/hooks behave identically to a
    /// non-overlay prompt of the same `promptType`.
    ///
    /// @param label - Label to display (e.g., "Git grep: ")
    /// @param promptType - Type identifier (e.g., "git-grep")
    // `floating_overlay` uses `rquickjs::function::Opt` (not `Option<bool>`)
    // so JS callers can omit the argument; `Option<bool>` would require
    // the argument position to be present at the JS layer.
    pub fn start_prompt(
        &self,
        label: String,
        prompt_type: String,
        floating_overlay: fresh_js::function::Opt<bool>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::StartPrompt {
                label,
                prompt_type,
                floating_overlay: floating_overlay.0.unwrap_or(false),
            })
            .is_ok()
    }

    #[plugin_api(section = "Reading Keys")]
    /// Begin a key-capture window for the calling plugin.
    ///
    /// Pair with `endKeyCapture()` around any `getNextKey()` loop.
    /// While capture is active, keys arriving between two
    /// `getNextKey()` calls are buffered in-order rather than
    /// falling through to the buffer / mode bindings, so fast typing,
    /// pastes, or held-key auto-repeat are delivered losslessly.
    /// Without this, a plugin's input loop has a race where keys
    /// typed while the plugin is mid-redraw can leak into the editor.
    pub fn begin_key_capture(&self) -> bool {
        self.command_sender
            .send(PluginCommand::SetKeyCaptureActive { active: true })
            .is_ok()
    }

    /// End the key-capture window and discard any unconsumed buffered
    /// keys.  Call from a `finally` block so capture is released even
    /// if the plugin's loop throws.
    pub fn end_key_capture(&self) -> bool {
        self.command_sender
            .send(PluginCommand::SetKeyCaptureActive { active: false })
            .is_ok()
    }

    /// Wait for the next keypress and resolve with a `KeyEventPayload`.
    ///
    /// While the returned promise is pending the editor consumes the
    /// next key and resolves it; the key does not propagate to mode
    /// bindings or other dispatch. Multiple in-flight requests across
    /// plugins are FIFO. Designed for short input loops (flash labels,
    /// vi find-char, replace-char) that would otherwise need to bind
    /// every printable key in `defineMode`.
    ///
    /// For lossless capture against fast typing or paste, wrap the
    /// loop with `beginKeyCapture()` / `endKeyCapture()`.
    ///
    /// `KeyEventPayload` has `key` (e.g. `"a"`, `"escape"`, `"f1"`) and the
    /// modifier flags `ctrl`, `alt`, `shift` and `meta`.
    #[plugin_api(async_promise, js_name = "getNextKey", ts_return = "KeyEventPayload")]
    #[qjs(rename = "_getNextKeyStart")]
    pub fn get_next_key_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::AwaitNextKey {
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    #[plugin_api(section = "Prompts")]
    /// Start a prompt with initial value. See `startPrompt` for the
    /// meaning of `floatingOverlay`.
    ///
    /// @param label - Label to display (e.g., "Git grep: ")
    /// @param promptType - Type identifier (e.g., "git-grep")
    /// @param initialValue - Initial text to pre-fill in the prompt
    pub fn start_prompt_with_initial(
        &self,
        label: String,
        prompt_type: String,
        initial_value: String,
        floating_overlay: fresh_js::function::Opt<bool>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::StartPromptWithInitial {
                label,
                prompt_type,
                initial_value,
                floating_overlay: floating_overlay.0.unwrap_or(false),
            })
            .is_ok()
    }

    /// Set suggestions for the current prompt
    ///
    /// The suggestions are checked when the call is made; a suggestion that
    /// doesn't match the type (for example one with a misspelled field name)
    /// makes the call throw.
    ///
    /// Every suggestion's `id` must be unique in the array; a list that repeats one
    /// throws instead of being shown.
    ///
    /// @param suggestions - Array of suggestions to display
    // Uses `Opt<Option<u32>>` (not `Opt<u32>` or `Option<u32>` alone):
    //   - `Opt` handles omitted args (fewer params than declared).
    //   - `Option` handles `undefined` values (which rquickjs treats
    //     as present but void, failing `u32::from_js`).
    // Together they accept both `fn(suggestions)` and
    // `fn(suggestions, undefined)` from JS.
    //
    // Every suggestion carries an `id`, unique in the list — the rows are
    // keyed by it — and a list that repeats one is refused with a thrown
    // error rather than drawn.
    #[plugin_api(ts_return = "boolean")]
    pub fn set_prompt_suggestions<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        suggestions: Vec<fresh_core::command::Suggestion>,
        selected_index: fresh_js::function::Opt<Option<u32>>,
    ) -> fresh_js::Result<bool> {
        if let Some(id) = fresh_core::command::Suggestion::duplicate_id(&suggestions) {
            let msg = fresh_js::String::from_str(
                ctx.clone(),
                &format!("setPromptSuggestions: duplicate suggestion id {id:?}"),
            )?;
            return Err(ctx.throw(msg.into_value()));
        }
        Ok(self
            .command_sender
            .send(PluginCommand::SetPromptSuggestions {
                suggestions,
                selected_index: selected_index.0.flatten(),
            })
            .is_ok())
    }

    pub fn set_prompt_input_sync(&self, sync: bool) -> bool {
        self.command_sender
            .send(PluginCommand::SetPromptInputSync { sync })
            .is_ok()
    }

    /// Set the title shown in the floating-overlay prompt's frame
    /// header (issue #1796) as styled segments. Each segment
    /// carries optional `Partial<OverlayOptions>`, the same
    /// styling primitive used by virtual text — plugins mark
    /// keybinding hints with `{ fg: "ui.help_key_fg" }`,
    /// separators with `{ fg: "ui.popup_border_fg" }`, etc. Pass
    /// an empty array to clear the title and fall back to the
    /// prompt-type default. Has no visible effect on non-overlay
    /// prompts.
    ///
    /// @param title - Styled segments rendered along the overlay's top toolbar row
    pub fn set_prompt_title(
        &self,
        #[plugin_api(ts_type = "StyledText[]")] title: Vec<fresh_core::api::StyledText>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetPromptTitle { title })
            .is_ok()
    }

    /// Set the footer chrome row of the floating-overlay prompt's
    /// results pane. Plugins use this for hotkey-hint banners
    /// (Orchestrator's `[n] new   [d] dive   [Esc] close` row).
    /// Empty array clears the footer. Has no visible effect on
    /// non-overlay prompts.
    ///
    /// @param footer - Styled segments rendered along the overlay's bottom row
    pub fn set_prompt_footer(
        &self,
        #[plugin_api(ts_type = "StyledText[]")] footer: Vec<fresh_core::api::StyledText>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetPromptFooter { footer })
            .is_ok()
    }

    /// Centre the floating-overlay prompt's card on the whole frame — 90%
    /// of it, over the dock and sidebar, as the Settings dialog is — instead
    /// of on the chrome area beside the dock. `false` puts it back. Has no
    /// visible effect on non-overlay prompts.
    ///
    /// Live Grep uses it so its results, preview and toolbar get the room.
    pub fn set_prompt_fullscreen(&self, fullscreen: bool) -> bool {
        self.command_sender
            .send(PluginCommand::SetPromptFullscreen { fullscreen })
            .is_ok()
    }

    /// Set the floating-overlay prompt's input-row status text (right-aligned,
    /// left of the match count). Empty string clears it.
    pub fn set_prompt_status(&self, status: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetPromptStatus { status })
            .is_ok()
    }

    /// Set the floating-overlay prompt's toolbar as a `WidgetSpec` (real,
    /// clickable `Toggle`/`Button` widgets rendered in the header band, in
    /// place of the styled-text title). Pass `null`/`undefined` to clear it.
    #[qjs(rename = "setPromptToolbar")]
    pub fn set_prompt_toolbar<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        spec_obj: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        let spec = if spec_obj.is_null() || spec_obj.is_undefined() {
            None
        } else {
            let json = js_to_json(&ctx, spec_obj);
            match parse_widget_spec(json) {
                Ok(s) => Some(s),
                Err(e) => {
                    tracing::error!("setPromptToolbar: invalid spec: {}", e);
                    return Ok(false);
                }
            }
        };
        Ok(self
            .command_sender
            .send(PluginCommand::SetPromptToolbar {
                plugin: self.plugin_name.clone(),
                spec,
            })
            .is_ok())
    }

    /// Toggle a floating-overlay toolbar control by its widget `key`. The host
    /// owns the toggle's checked state, flips it, and emits a `widget_event`
    /// the plugin can listen for. Lets a plugin route its own Alt+… shortcut
    /// through the same host path as a click / Space on the toggle.
    #[qjs(rename = "toggleOverlayToolbarWidget")]
    pub fn toggle_overlay_toolbar_widget(&self, key: String) -> bool {
        self.command_sender
            .send(PluginCommand::ToggleOverlayToolbarWidget { key })
            .is_ok()
    }

    /// Override the currently-highlighted suggestion row in the
    /// open prompt. The editor clamps `index` to the suggestion
    /// list's bounds and the renderer scrolls it into view on
    /// the next frame. No-op when no prompt is open or the
    /// suggestion list is empty. Typical use: re-opening a
    /// picker and pre-selecting the entry the user last acted on
    /// (Orchestrator highlights the active session).
    pub fn set_prompt_selected_index(&self, index: u32) -> bool {
        self.command_sender
            .send(PluginCommand::SetPromptSelectedIndex { index })
            .is_ok()
    }

    #[plugin_api(section = "Modes & Keybindings")]
    /// Define a buffer mode (takes bindings as array of [key, command] pairs)
    ///
    /// On a widget panel whose keymap is this mode, **the focused control
    /// handles a key first** — a field types and moves its caret, an open
    /// list takes the arrows and Enter, a button takes Enter and Space, Esc
    /// closes a pop-up before the dialog — and a binding gets only the keys
    /// the control does not use. Bind commands ("submit", "close"), not the
    /// controls' own keys.
    ///
    /// A binding whose third element is `"shortcut"` —
    /// `["C-Enter", "submit", "shortcut"]` — is a **dialog-wide shortcut**
    /// instead: it runs ahead of any control, wherever focus is. Keep that
    /// list short and made of chords no control uses.
    ///
    /// A binding whose third element is `"on:a,b"` —
    /// `["Up", "history_prev", "on:name,cmd"]` — belongs to the controls
    /// named: it applies only while one of those widgets holds the panel's
    /// focus, and on any other control the key is left to the panel's
    /// defaults (↑/↓ move focus to the control above or below). Use it for a
    /// command that is about one field, rather than binding the key for the
    /// whole dialog and forwarding it back.
    ///
    /// Example:
    ///
    /// ```ts
    /// editor.defineMode("diagnostics-list", [
    ///   ["Return", "diagnostics_goto"],
    ///   ["q", "close_buffer"],
    /// ], true);
    /// ```
    ///
    /// `holdKeys` makes keystrokes in this mode wait for one another: a key
    /// that arrives while the handler of the previous one is still running
    /// is held until it settles (at most 2 s), so it is read in whatever
    /// mode that handler switched to. Set it for modal editing (vi's `d`
    /// then `w`), where a key changes how the next one reads; leave it off
    /// otherwise, since a slow handler then delays typing.
    ///
    /// @param name - Mode name (e.g., "diagnostics-list")
    /// @param bindingsArr - Array of [key_string, command_name] pairs
    /// @param readOnly - Whether buffers in this mode are read-only
    /// @param allowTextInput - Whether unbound characters reach the plugin as `mode_text_input`
    /// @param inheritNormalBindings - Whether unbound keys fall through to the Normal bindings
    /// @param holdKeys - Whether a key waits for the previous key's handler to settle
    pub fn define_mode(
        &self,
        name: String,
        bindings_arr: Vec<Vec<String>>,
        read_only: fresh_js::function::Opt<bool>,
        allow_text_input: fresh_js::function::Opt<bool>,
        inherit_normal_bindings: fresh_js::function::Opt<bool>,
        hold_keys: fresh_js::function::Opt<bool>,
    ) -> bool {
        // A binding's optional third element `"shortcut"` declares it a
        // dialog-wide shortcut: on a widget panel it runs before the focused
        // control instead of after it.
        let shortcuts: Vec<String> = bindings_arr
            .iter()
            .filter(|arr| arr.len() >= 3 && arr[2] == "shortcut")
            .map(|arr| arr[0].clone())
            .collect();
        // `"on:a,b"` scopes a binding to the controls named: it applies only
        // while one of them holds the panel's focus.
        let scoped: Vec<(String, Vec<String>)> = bindings_arr
            .iter()
            .filter_map(|arr| {
                let widgets = arr.get(2)?.strip_prefix("on:")?;
                Some((
                    arr[0].clone(),
                    widgets
                        .split(',')
                        .map(|w| w.trim().to_string())
                        .filter(|w| !w.is_empty())
                        .collect(),
                ))
            })
            .collect();
        let bindings: Vec<(String, String)> = bindings_arr
            .into_iter()
            .filter_map(|arr| {
                if arr.len() >= 2 {
                    Some((arr[0].clone(), arr[1].clone()))
                } else {
                    None
                }
            })
            .collect();

        // Register commands associated with this mode so start_action can find them
        // and execute them in the correct plugin context
        {
            let mut registered = self.registered_actions.borrow_mut();
            for (_, cmd_name) in &bindings {
                registered.insert(
                    cmd_name.clone(),
                    PluginHandler {
                        plugin_name: self.plugin_name.clone(),
                        handler_name: cmd_name.clone(),
                    },
                );
            }
        }

        // If allow_text_input is set, register a wildcard handler for text input
        // so the plugin can receive arbitrary character input.
        //
        // Register it twice: once under the mode-qualified name, which is
        // what the host dispatches, and once under the bare name as a
        // fallback. The bare name is a single global slot — every
        // text-input mode overwrites it — so without the qualified entry
        // the plugin that happened to call `defineMode` last would receive
        // the characters typed into *every* other plugin's text field.
        let allow_text = allow_text_input.0.unwrap_or(false);
        if allow_text {
            let handler = PluginHandler {
                plugin_name: self.plugin_name.clone(),
                handler_name: "mode_text_input".to_string(),
            };
            let mut registered = self.registered_actions.borrow_mut();
            registered.insert(format!("mode_text_input@{}", name), handler.clone());
            registered.insert("mode_text_input".to_string(), handler);
        }

        self.command_sender
            .send(PluginCommand::DefineMode {
                name,
                bindings,
                read_only: read_only.0.unwrap_or(false),
                allow_text_input: allow_text,
                inherit_normal_bindings: inherit_normal_bindings.0.unwrap_or(false),
                plugin_name: Some(self.plugin_name.clone()),
                shortcuts,
                scoped,
                hold_keys: hold_keys.0.unwrap_or(false),
            })
            .is_ok()
    }

    /// Set the active window's editor mode — a plugin mode scoped to that
    /// window, such as flash's label mode. It outranks the editor-wide input
    /// mode in that window and is invisible in every other. `null` clears
    /// it. A modal-editing personality that should apply everywhere (vi)
    /// belongs in `setInputMode` instead.
    pub fn set_editor_mode(&self, mode: Option<String>) -> bool {
        self.command_sender
            .send(PluginCommand::SetEditorMode { mode })
            .is_ok()
    }

    /// Set the editor-wide input mode — a modal-editing personality such as
    /// vi (`"vi-normal"`, `"vi-insert"`, …). It applies in every window,
    /// including windows created later, and nothing window-scoped clears it.
    /// Keys resolve against a focused panel's mode, then the buffer's, then
    /// the window's editor mode, then this, then the base keymap. `null`
    /// turns it off.
    ///
    /// A change fires the `input_mode_changed` hook. Setting the mode it
    /// already has does nothing.
    pub fn set_input_mode(&self, mode: Option<String>) -> bool {
        self.command_sender
            .send(PluginCommand::SetInputMode { mode })
            .is_ok()
    }

    #[plugin_api(section = "Dialogs & Widgets")]
    /// Which widget holds focus in one of this plugin's mounted panels —
    /// its key, or `""` when nothing is focused or the panel is not mounted.
    ///
    /// The host owns a panel's focus: Tab, a click, a control's own move and
    /// `setFocusKey` all write the one fact this reads. Read it rather than
    /// mirroring focus from `focus` events — every `widget_event` also carries
    /// it, as `focus_key`.
    pub fn get_panel_focus_key(&self, panel_id: u32) -> String {
        self.state_snapshot
            .read()
            .ok()
            .and_then(|s| {
                s.panel_focus
                    .get(&self.plugin_name)
                    .and_then(|m| m.get(&(panel_id as u64)))
                    .cloned()
            })
            .unwrap_or_default()
    }

    #[plugin_api(section = "Dialogs & Widgets")]
    /// Whether one of this plugin's sidebar sections (`mountSidebarSection`)
    /// is on screen: the sidebar is showing, the section is open rather than
    /// collapsed to its header, and its scope is the active window's or
    /// buffer's. A section can be mounted and still out of sight — the
    /// sidebar hidden — so a command that toggles one asks this before
    /// taking it away: there, the user wants it shown (`floatingPanelControl`
    /// `"reveal"`). `false` for a panel that is not a mounted section.
    pub fn is_sidebar_section_shown(&self, panel_id: u32) -> bool {
        self.state_snapshot.read().ok().is_some_and(|s| {
            s.sidebar_sections_shown
                .get(&self.plugin_name)
                .is_some_and(|ids| ids.contains(&(panel_id as u64)))
        })
    }

    #[plugin_api(section = "Modes & Keybindings")]
    /// Get the active window's editor mode (see `setEditorMode`)
    pub fn get_editor_mode(&self) -> Option<String> {
        self.state_snapshot
            .read()
            .ok()
            .and_then(|s| s.editor_mode.clone())
    }

    /// Get the editor-wide input mode (see `setInputMode`)
    pub fn get_input_mode(&self) -> Option<String> {
        self.state_snapshot
            .read()
            .ok()
            .and_then(|s| s.input_mode.clone())
    }

    #[plugin_api(section = "Splits")]
    /// Close a split.
    ///
    /// The last remaining split cannot be closed; the request is logged and
    /// ignored.
    ///
    /// Queued, like every layout mutation: the returned bool only reports that
    /// the command was sent, not that it took effect, and a read issued right
    /// after it still sees the old state. `await editor.flush()` before
    /// reading back.
    pub fn close_split(&self, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseSplit {
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    /// Show one of a split's existing tabs. To *move* a buffer into a pane —
    /// and take it out of the pane it was in — use `moveBufferToSplit`.
    ///
    /// Queued, like every layout mutation: the returned bool only reports that
    /// the command was sent, not that it took effect, and a read issued right
    /// after it still sees the old state. `await editor.flush()` before
    /// reading back.
    pub fn set_split_buffer(&self, split_id: u32, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::SetSplitBuffer {
                split_id: SplitId(split_id as usize),
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    /// Move focus to a split.
    ///
    /// To open something without taking focus in the first place, prefer
    /// `splitWindow({ keepFocus: true })` — one call, and the user's cursor
    /// never moves.
    ///
    /// Queued, like every layout mutation: the returned bool only reports that
    /// the command was sent, not that it took effect, and a read issued right
    /// after it still sees the old state. `await editor.flush()` before
    /// reading back.
    pub fn focus_split(&self, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::FocusSplit {
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    //
    // See docs/internal/orchestrator-sessions-design.md. The base
    // session is always id 1 and survives every editor session.
    // Plugins observe lifecycle through the `window_created`,
    // `window_closed`, and `active_window_changed` hooks; the
    // current snapshot of all sessions and the active id is
    // available synchronously from `listWindows` / `activeSession`.

    #[plugin_api(section = "Windows")]
    /// Create a new editor session rooted at `root`. `root` must be
    /// an absolute path; relative paths are rejected by the editor
    /// (logged, no session created). The new session's id is
    /// reported via the `window_created` hook payload — plugins
    /// that need the id should listen for that event rather than
    /// polling `listWindows`.
    ///
    /// It does not switch to the new session. Call `setActiveWindow` for
    /// that.
    ///
    /// Returns `false` only when the editor can no longer take commands (for
    /// example while it shuts down).
    ///
    /// @param label - Display label. An empty string uses the root's base
    /// name.
    pub fn create_window(&self, root: String, label: String) -> bool {
        self.command_sender
            .send(PluginCommand::CreateWindow {
                root: std::path::PathBuf::from(root),
                label,
            })
            .is_ok()
    }

    /// Make the session with id `id` the active one. No-op if
    /// already active. Errors (id not found) are logged on the
    /// editor side; the JS caller can verify by reading
    /// `activeWindow()` after.
    ///
    /// Each session keeps its own splits, buffers and language servers, so
    /// switching back to one does not recreate buffers or restart its
    /// language servers.
    ///
    /// A workspace the orchestrator lists that has no window yet (one
    /// discovered on disk, never activated) has an id but no window: this
    /// does nothing for it; open it with
    /// `getPluginApi("orchestrator").focusWorkspace(workspaceId)`, which
    /// attaches a session at the worktree first.
    pub fn set_active_window(&self, #[plugin_api(ts_type = "WindowId")] id: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetActiveWindow {
                id: fresh_core::WindowId::from_string(id),
            })
            .is_ok()
    }

    // See `PluginCommand::SetActiveWindowAnimated`.
    /// Switch the active window with a directional wipe on the
    /// incoming content. `fromEdge`: "top" | "bottom" | "left" |
    /// "right".
    ///
    /// Same id rules as `setActiveWindow`.
    #[qjs(rename = "setActiveWindowAnimated")]
    pub fn set_active_window_animated(
        &self,
        #[plugin_api(ts_type = "WindowId")] id: String,
        from_edge: String,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetActiveWindowAnimated {
                id: fresh_core::WindowId::from_string(id),
                from_edge,
            })
            .is_ok()
    }

    /// Restrict (and order) the windows that Next/Prev Window cycle
    /// through to `ids`, in this order. An empty array clears the
    /// override (back to every window, in creation order). Non-open ids
    /// are skipped at cycle time.
    // See `PluginCommand::SetWindowCycleOrder`.
    #[qjs(rename = "setWindowCycleOrder")]
    pub fn set_window_cycle_order(
        &self,
        #[plugin_api(ts_type = "WindowId[]")] ids: Vec<String>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetWindowCycleOrder {
                ids: ids
                    .into_iter()
                    .map(fresh_core::WindowId::from_string)
                    .collect(),
            })
            .is_ok()
    }

    /// Load every saved workspace into `listWindows()`, once.
    ///
    /// A launch starts with only the workspaces of its own directory (plus,
    /// in Orchestrator mode, the one last used); the rest of the registry is
    /// read on first use rather than at startup. Call this before listing workspaces to a
    /// user. Resolves once `listWindows()` includes them all; resolves at
    /// once when they already are.
    #[plugin_api(async_promise, js_name = "loadWorkspaces", ts_return = "void")]
    #[qjs(rename = "_loadWorkspacesStart")]
    pub fn load_workspaces_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::LoadWorkspaces {
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Request `op` of the workspace server, as one of its clients: the
    /// requests the web client makes (`workspace.list`, `workspace.set`,
    /// `folder.create`, `folder.rename`, `folder.delete`, ...), with `args`
    /// as their fields. Resolves with the server's reply; rejects with its
    /// error. What the server tells its clients arrives in the
    /// `workspace_server_event` hook.
    #[plugin_api(async_promise, js_name = "workspaceServer", ts_return = "unknown")]
    #[qjs(rename = "_workspaceServerStart")]
    pub fn workspace_server_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        op: String,
        #[plugin_api(ts_type = "Record<string, unknown>")] args: fresh_js::Value<'js>,
    ) -> u64 {
        let args = if args.is_undefined() || args.is_null() {
            serde_json::json!({})
        } else {
            js_to_json(&ctx, args)
        };
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::WorkspaceServer {
            op,
            args,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Close session `id`. Refuses to close the active session or
    /// the base session (`WindowInfo.base`). Logs and no-ops on failure.
    ///
    /// The session's buffers close with it.
    pub fn close_window(&self, #[plugin_api(ts_type = "WindowId")] id: String) -> bool {
        self.command_sender
            .send(PluginCommand::CloseWindow {
                id: fresh_core::WindowId::from_string(id),
            })
            .is_ok()
    }

    /// Forget a directory's persisted workspace so a permanently deleted
    /// or archived in-place session does not reappear on the next launch.
    /// `closeWindow` only drops the live window — this removes the on-disk
    /// registry file the session discovery would otherwise rediscover.
    /// Call it *after* `closeWindow` for a session whose directory stays
    /// on disk (a worktree-owning session is forgotten by removing its
    /// worktree instead). No-op if nothing is persisted for `root`.
    pub fn delete_workspace(&self, root: String) -> bool {
        self.command_sender
            .send(PluginCommand::DeleteWorkspace {
                root: PathBuf::from(root),
            })
            .is_ok()
    }

    /// Eagerly initialise an inactive session's per-session state
    /// (file tree walk, ignore matcher, etc.) without diving.
    /// No-op for the active session or unknown id.
    pub fn prewarm_window(&self, #[plugin_api(ts_type = "WindowId")] id: String) -> bool {
        self.command_sender
            .send(PluginCommand::PrewarmWindow {
                id: fresh_core::WindowId::from_string(id),
            })
            .is_ok()
    }

    // The watch is backed by the `notify` crate. See
    // `services/file_watcher.rs` for the rationale behind non-recursive
    // watches covering direct children.
    #[plugin_api(section = "File Watching")]
    /// Register a watch on `path`. Returns a
    /// promise that resolves to a numeric `handle` (also passed
    /// in subsequent `path_changed` event payloads). The promise
    /// rejects when the watch cannot be set up (path missing, kernel limit).
    ///
    /// Each change fires a `path_changed` hook with the handle, the changed
    /// path and the change kind. Release the watch with
    /// `unwatchPath(handle)`.
    ///
    /// `recursive` defaults to `false`. Non-recursive watches
    /// cover the path itself plus its direct children for
    /// directories.
    #[plugin_api(async_promise, js_name = "watchPath", ts_return = "number")]
    #[qjs(rename = "_watchPathStart")]
    pub fn watch_path_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        path: String,
        recursive: fresh_js::function::Opt<bool>,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self.command_sender.send(PluginCommand::WatchPath {
            path: std::path::PathBuf::from(path),
            recursive: recursive.0.unwrap_or(false),
            request_id: id,
        });
        Ok(id)
    }

    /// Drop a watcher by its handle. Unknown handles are
    /// silently ignored.
    pub fn unwatch_path(&self, handle: u64) -> bool {
        self.command_sender
            .send(PluginCommand::UnwatchPath { handle })
            .is_ok()
    }

    #[plugin_api(section = "Windows")]
    /// Tell the editor that the floating-overlay prompt's
    /// preview pane should render the entire split tree of
    /// session `id` natively. An unknown id draws nothing there;
    /// `clearWindowPreview` clears the override, and the preview falls back
    /// to the existing path-based phantom-leaf renderer.
    ///
    /// Orchestrator calls this on each prompt-selection-change so
    /// the right pane shows the highlighted session's full
    /// editor UI live — splits, terminals, syntax highlighting,
    /// decorations — at native rendering cost.
    pub fn preview_window_in_rect(&self, #[plugin_api(ts_type = "WindowId")] id: String) -> bool {
        self.command_sender
            .send(PluginCommand::PreviewWindowInRect {
                id: Some(fresh_core::WindowId::from_string(id)),
            })
            .is_ok()
    }

    /// Clear the session-preview override.
    pub fn clear_window_preview(&self) -> bool {
        self.command_sender
            .send(PluginCommand::PreviewWindowInRect { id: None })
            .is_ok()
    }

    /// All editor sessions, in creation order. Always non-empty (the base
    /// session is always present).
    ///
    /// Each entry gives the session's id, label and root, among other
    /// fields.
    #[plugin_api(ts_return = "WindowInfo[]")]
    pub fn list_windows<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<Value<'js>> {
        let sessions: Vec<fresh_core::api::WindowInfo> = self
            .state_snapshot
            .read()
            .map(|s| s.windows.clone())
            .unwrap_or_default();
        fresh_js::serde::to_value(ctx, &sessions).map_err(|e| {
            fresh_js::Error::new_from_js_message("serialize", "WindowInfo", &e.to_string())
        })
    }

    /// The currently active window's id. Always present in
    /// `listWindows()`.
    #[plugin_api(ts_return = "WindowId")]
    pub fn active_window<'js>(&self, ctx: fresh_js::Ctx<'js>) -> fresh_js::Result<String> {
        // The editor names its window before any plugin loads; only a
        // runtime with no editor behind it has none.
        match self.active_window_id() {
            Some(id) => Ok(id.to_string()),
            None => Err(throw_js(&ctx, "activeWindow: the editor has no window")),
        }
    }

    /// The active window's id, once the editor has one.
    #[plugin_api(skip)]
    #[qjs(skip)]
    fn active_window_id(&self) -> Option<fresh_core::WindowId> {
        self.state_snapshot
            .read()
            .ok()
            .and_then(|s| s.active_window_id.clone())
    }

    #[plugin_api(section = "Dialogs & Widgets")]
    /// Scroll a widget-panel buffer so the widget with `key` sits at the
    /// top of its split, with the cursor on it.
    ///
    /// The panel already knows where it painted every keyed widget, so
    /// a page navigating to its own content asks rather than derives.
    /// Deriving means painting, reading the buffer text back, matching
    /// your own captions as strings and converting line numbers to byte
    /// offsets — which is what this replaces, and which broke twice in
    /// the welcome screen before it did.
    ///
    /// A widget spanning several rows (a card whose rows share one key)
    /// anchors at its top. Unknown keys are a no-op.
    ///
    /// Queued like every layout mutation: `await editor.flush()` before
    /// reading back.
    pub fn scroll_to_widget(
        &self,
        buffer_id: u32,
        key: String,
        #[plugin_api(ts_type = "ScrollAlign")] align: fresh_js::function::Opt<String>,
    ) -> bool {
        // An unrecognised alignment keeps the historical one rather than
        // dropping the scroll: a page that mistypes it should look
        // wrong, not stop navigating.
        let align = match align.0.as_deref() {
            Some("minimal") => fresh_core::api::ScrollAlign::Minimal,
            Some("top") | None => fresh_core::api::ScrollAlign::Top,
            Some(other) => {
                tracing::warn!("scrollToWidget: unknown align {other:?}, using \"top\"");
                fresh_core::api::ScrollAlign::Top
            }
        };
        self.command_sender
            .send(PluginCommand::ScrollToWidget {
                buffer_id: BufferId(buffer_id as usize),
                key,
                align,
            })
            .is_ok()
    }

    #[plugin_api(section = "Splits")]
    /// Set the scroll position of a split.
    ///
    /// Queued, like every layout mutation: the returned bool only reports that
    /// the command was sent, not that it took effect, and a read issued right
    /// after it still sees the old state. `await editor.flush()` before
    /// reading back.
    ///
    /// @param topByte - The byte offset of the top visible line
    pub fn set_split_scroll(&self, split_id: u32, top_byte: u32) -> bool {
        self.command_sender
            .send(PluginCommand::SetSplitScroll {
                split_id: SplitId(split_id as usize),
                top_byte: top_byte as usize,
            })
            .is_ok()
    }

    /// Resize the split that `split_id` lives in.
    ///
    /// `split_id` is a leaf id (as returned by `getActiveSplitId`,
    /// `listSplits`, `BufferInfo.splits`, `createTerminal`); the editor
    /// resolves it to its parent split container and sets that container's
    /// ratio, moving the divider between this pane and its sibling. `ratio`
    /// is the fraction of space given to the container's FIRST child
    /// (0.0–1.0, 0.5 = equal), clamped to [0.1, 0.9]. A leaf with no parent
    /// container (the only pane) is a no-op.
    ///
    /// Queued, like every layout mutation: the returned bool only reports that
    /// the command was sent, not that the resize succeeded, and a read issued
    /// right after it still sees the old widths. `await editor.flush()` before
    /// reading back.
    pub fn set_split_ratio(&self, split_id: u32, ratio: f32) -> bool {
        self.command_sender
            .send(PluginCommand::SetSplitRatio {
                split_id: SplitId(split_id as usize),
                ratio,
            })
            .is_ok()
    }

    /// Set a label on a split (e.g., "sidebar")
    pub fn set_split_label(&self, split_id: u32, label: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetSplitLabel {
                split_id: SplitId(split_id as usize),
                label,
            })
            .is_ok()
    }

    /// Remove a label from a split
    pub fn clear_split_label(&self, split_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::ClearSplitLabel {
                split_id: SplitId(split_id as usize),
            })
            .is_ok()
    }

    /// Find a split by label (async)
    #[plugin_api(
        async_promise,
        js_name = "getSplitByLabel",
        ts_return = "number | null"
    )]
    #[qjs(rename = "_getSplitByLabelStart")]
    pub fn get_split_by_label_start(&self, _ctx: fresh_js::Ctx<'_>, label: String) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::GetSplitByLabel {
            label,
            request_id: id,
        });
        id
    }

    /// Distribute all splits evenly
    ///
    /// It sets the ratio of every split container in the active window so
    /// each leaf split gets equal space.
    pub fn distribute_splits_evenly(&self) -> bool {
        // Get all split IDs - for now send empty vec (app will handle)
        self.command_sender
            .send(PluginCommand::DistributeSplitsEvenly { split_ids: vec![] })
            .is_ok()
    }

    #[plugin_api(section = "Cursors & Viewport")]
    /// Set cursor position in a buffer
    ///
    /// The cursor moves in every split showing the buffer, and each viewport
    /// scrolls to keep it visible.
    ///
    /// @param position - Byte offset position for the cursor
    pub fn set_buffer_cursor(&self, buffer_id: u32, position: u32) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferCursor {
                buffer_id: BufferId(buffer_id as usize),
                position: position as usize,
            })
            .is_ok()
    }

    /// Toggle whether the editor draws a native caret in this buffer.
    ///
    /// Buffer-group panel buffers default to `show_cursors = false`, which
    /// also blocks all native movement actions in `action_to_events`. Plugins
    /// that want native cursor motion in a panel (e.g. magit-style row
    /// navigation) call this with `true` after `createBufferGroup` returns.
    #[qjs(rename = "setBufferShowCursors")]
    pub fn set_buffer_show_cursors(&self, buffer_id: u32, show: bool) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferShowCursors {
                buffer_id: BufferId(buffer_id as usize),
                show,
            })
            .is_ok()
    }

    #[plugin_api(section = "Languages & LSP")]
    /// Choose the grammar a virtual buffer is highlighted with.
    ///
    /// Panel buffers are named `*<panel id>*`, which resolves to no
    /// grammar; a plugin composing a known text shape into one calls this
    /// so the host highlights it instead of the plugin painting overlays.
    #[qjs(rename = "setBufferLanguage")]
    pub fn set_buffer_language(&self, buffer_id: u32, name: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferLanguage {
                buffer_id: BufferId(buffer_id as usize),
                name,
            })
            .is_ok()
    }

    #[plugin_api(section = "Gutter & Line Display")]
    /// Show old/new diff line numbers in a composed diff stream's gutter,
    /// derived by the host from the stream's `@@` headers.
    #[qjs(rename = "setBufferDiffGutter")]
    pub fn set_buffer_diff_gutter(&self, buffer_id: u32, enabled: bool) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferDiffGutter {
                buffer_id: BufferId(buffer_id as usize),
                enabled,
            })
            .is_ok()
    }

    /// Set a line indicator in the gutter
    ///
    /// The symbol is drawn in the gutter's indicator column. When several
    /// indicators land on the same line, the one with the highest priority wins.
    /// Indicator namespaces are cleared automatically when the plugin unloads.
    ///
    /// @param line - Line number (0-indexed)
    /// @param namespace - Namespace for grouping (e.g., "git-gutter", "breakpoints")
    /// @param symbol - Symbol to display (e.g., "│", "●", "★")
    /// @param r - Red color component (0-255)
    /// @param g - Green color component (0-255)
    /// @param b - Blue color component (0-255)
    /// @param priority - Priority when multiple indicators exist (higher wins)
    #[allow(clippy::too_many_arguments)]
    pub fn set_line_indicator(
        &self,
        buffer_id: u32,
        line: u32,
        namespace: String,
        symbol: String,
        r: u8,
        g: u8,
        b: u8,
        priority: i32,
    ) -> bool {
        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .line_indicator_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));

        self.command_sender
            .send(PluginCommand::SetLineIndicator {
                buffer_id: BufferId(buffer_id as usize),
                line: line as usize,
                namespace,
                symbol,
                color: (r, g, b),
                priority,
            })
            .is_ok()
    }

    /// Batch set line indicators in the gutter
    #[allow(clippy::too_many_arguments)]
    pub fn set_line_indicators(
        &self,
        buffer_id: u32,
        lines: Vec<u32>,
        namespace: String,
        symbol: String,
        r: u8,
        g: u8,
        b: u8,
        priority: i32,
    ) -> bool {
        // Track namespace for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .line_indicator_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));

        self.command_sender
            .send(PluginCommand::SetLineIndicators {
                buffer_id: BufferId(buffer_id as usize),
                lines: lines.into_iter().map(|l| l as usize).collect(),
                namespace,
                symbol,
                color: (r, g, b),
                priority,
            })
            .is_ok()
    }

    /// Clear line indicators in a namespace
    ///
    /// Removes all of this namespace's indicators from the buffer.
    ///
    /// @param namespace - Namespace to clear (e.g., "git-gutter")
    pub fn clear_line_indicators(&self, buffer_id: u32, namespace: String) -> bool {
        self.command_sender
            .send(PluginCommand::ClearLineIndicators {
                buffer_id: BufferId(buffer_id as usize),
                namespace,
            })
            .is_ok()
    }

    #[plugin_api(section = "Scrollbar Markers")]
    /// Replace this namespace's scrollbar markers for a buffer.
    ///
    /// Markers are painted on the vertical scrollbar track at positions
    /// proportional to their location in the buffer, so marked content is
    /// visible at a glance even when it is scrolled off screen. Each marker is
    /// positioned by byte offset (`position`, preferred — it is exact on files
    /// of any size) or by 0-based `line`, optionally spans to `end`, and
    /// carries an RGB triple or a theme key as its `color`.
    ///
    /// A `line` is converted to a byte anchor when the marker is set. An `end`
    /// byte makes a range marker that paints a proportional streak instead of a
    /// single cell. Theme keys are resolved at render time, so markers follow
    /// theme changes. `priority` breaks ties when several markers land on the
    /// same track cell (higher wins).
    ///
    /// The set is replaced atomically, so a refresh never renders a partially
    /// rebuilt set.
    ///
    /// ```ts
    /// editor.setScrollbarMarkers(bufferId, "my-plugin", [
    ///   { position: 4096, color: "diagnostic.error" },
    ///   { position: 8192, end: 9000, color: [80, 200, 120], priority: 2 },
    /// ]);
    /// ```
    pub fn set_scrollbar_markers(
        &self,
        buffer_id: u32,
        namespace: String,
        markers: Vec<ScrollbarMarker>,
    ) -> bool {
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .scrollbar_marker_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));
        self.command_sender
            .send(PluginCommand::SetScrollbarMarkers {
                buffer_id: BufferId(buffer_id as usize),
                namespace,
                markers,
            })
            .is_ok()
    }

    /// Replace only the scrollbar markers currently anchored in
    /// `[start, end)`, leaving this namespace's markers elsewhere in the
    /// buffer untouched.
    ///
    /// This is the primitive for plugins that decorate the viewport as it
    /// scrolls (a `lines_changed` producer): publish the region you just
    /// scanned without resending — or losing — the rest of the file.
    ///
    /// The `lines_changed` hook reports only the lines the editor decided to
    /// process, usually the viewport. A whole-namespace replace from it would
    /// delete the markers for everything off screen. With range scoping,
    /// coverage builds up as the user explores the document. See
    /// `markdown_compose.ts`, which marks headings this way.
    ///
    /// @param start - Start byte offset of the region (inclusive)
    /// @param end - End byte offset of the region (exclusive)
    pub fn set_scrollbar_markers_in_range(
        &self,
        buffer_id: u32,
        namespace: String,
        start: u32,
        end: u32,
        markers: Vec<ScrollbarMarker>,
    ) -> bool {
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .scrollbar_marker_namespaces
            .push((BufferId(buffer_id as usize), namespace.clone()));
        self.command_sender
            .send(PluginCommand::SetScrollbarMarkersInRange {
                buffer_id: BufferId(buffer_id as usize),
                namespace,
                start: start as usize,
                end: end as usize,
                markers,
            })
            .is_ok()
    }

    /// Remove all scrollbar markers in a namespace
    ///
    /// Namespaces are also cleared automatically when the plugin unloads.
    pub fn clear_scrollbar_markers(&self, buffer_id: u32, namespace: String) -> bool {
        self.command_sender
            .send(PluginCommand::ClearScrollbarMarkers {
                buffer_id: BufferId(buffer_id as usize),
                namespace,
            })
            .is_ok()
    }

    #[plugin_api(section = "Gutter & Line Display")]
    /// Show or hide line numbers for a buffer **on the user's behalf**.
    ///
    /// This records the same explicit per-buffer pin as "Toggle Line Numbers
    /// (Current Buffer)": it beats any mode default, and is persisted with the
    /// rest of the per-file workspace state. Use it for a setting the user
    /// asked for — vi's `:set number` / `:set nonumber` are exactly that, a
    /// typed command that happens to arrive through a plugin.
    ///
    /// A mode stating its own preference for the buffers it has taken over
    /// wants `setLineNumbersDefault` instead: re-asserting the pin from a
    /// `buffer_activated` handler overwrites whatever the user chose
    /// (issue #2931).
    ///
    /// The return value says the command was queued, not that the gutter ended
    /// up visible.
    ///
    /// @param enabled - Whether to show line numbers
    pub fn set_line_numbers(&self, buffer_id: u32, enabled: bool) -> bool {
        self.command_sender
            .send(PluginCommand::SetLineNumbers {
                buffer_id: BufferId(buffer_id as usize),
                enabled,
            })
            .is_ok()
    }

    /// Set this plugin's line-number *default* for a buffer, the way
    /// `setFoldIndicators` does for the gutter's fold arrows.
    ///
    /// Three settings decide whether the gutter shows line numbers, in this
    /// order:
    ///
    /// 1. the user's per-buffer pin ("Toggle Line Numbers (Current Buffer)",
    ///    or `setLineNumbers`);
    /// 2. this plugin default;
    /// 3. the global `editor.line_numbers` setting.
    ///
    /// Pass `null` to withdraw the plugin's opinion and fall back to the
    /// user's own setting. The plugin's value is stored separately from that
    /// setting and is never persisted, so it can neither overwrite a
    /// deliberate choice — "Toggle Line Numbers (Current Buffer)" and
    /// `setLineNumbers` still win while this is set — nor leak into the saved
    /// session. No save/restore is needed on the way out, because the user's
    /// setting is untouched. A mode that hides the gutter should still clear
    /// its value on the way out.
    ///
    /// @param enabled - The mode's default, or `null` to withdraw it
    pub fn set_line_numbers_default(&self, buffer_id: u32, enabled: Option<bool>) -> bool {
        self.command_sender
            .send(PluginCommand::SetLineNumbersDefault {
                buffer_id: BufferId(buffer_id as usize),
                enabled,
            })
            .is_ok()
    }

    /// Show or hide the gutter's fold indicators (`▾` / `▸`) for a buffer in
    /// the active split, the way `setLineNumbers` does for line numbers.
    ///
    /// Pass `null` to withdraw the plugin's opinion and fall back to the
    /// user's own setting. The plugin's value is stored separately from that
    /// setting and is never persisted, so it can neither overwrite a
    /// deliberate choice — "Toggle Folding Indicators (Current Buffer)" still
    /// wins while this is set — nor leak into the saved session. A mode that
    /// hides them should still clear its value on the way out.
    pub fn set_fold_indicators(&self, buffer_id: u32, enabled: Option<bool>) -> bool {
        self.command_sender
            .send(PluginCommand::SetFoldIndicators {
                buffer_id: BufferId(buffer_id as usize),
                enabled,
            })
            .is_ok()
    }

    /// Enable or disable indentation guides for a buffer, overriding the global
    /// `editor.indentation_guide` setting. Tool views that render non-editable
    /// content (e.g. the Git Log commit-detail diff) disable them, and so does
    /// markdown compose mode. `null` withdraws the override rather than forcing
    /// guides on, so a buffer leaving compose gets back whatever the user's own
    /// settings resolve to — the same shape `setFoldIndicators` uses.
    pub fn set_indentation_guide(&self, buffer_id: u32, enabled: Option<bool>) -> bool {
        self.command_sender
            .send(PluginCommand::SetIndentationGuide {
                buffer_id: BufferId(buffer_id as usize),
                enabled,
            })
            .is_ok()
    }

    /// Set the view mode for a buffer ("source" or "compose")
    pub fn set_view_mode(&self, buffer_id: u32, mode: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetViewMode {
                buffer_id: BufferId(buffer_id as usize),
                mode,
            })
            .is_ok()
    }

    /// Enable or disable line wrapping for a buffer/split
    pub fn set_line_wrap(&self, buffer_id: u32, split_id: Option<u32>, enabled: bool) -> bool {
        self.command_sender
            .send(PluginCommand::SetLineWrap {
                buffer_id: BufferId(buffer_id as usize),
                split_id: split_id.map(|s| SplitId(s as usize)),
                enabled,
            })
            .is_ok()
    }

    // Write-through to snapshot + command for persistence.
    #[plugin_api(section = "View State")]
    /// Set plugin-managed per-buffer view state, as seen in the active split.
    /// `getViewState` returns the new value straight away; `null` or
    /// `undefined` deletes the key. For a buffer backed by a file, the state
    /// is saved with the workspace and comes back when it is restored.
    pub fn set_view_state<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        key: String,
        value: Value<'js>,
    ) -> bool {
        let bid = BufferId(buffer_id as usize);

        // Convert JS value to serde_json::Value
        let json_value = if value.is_undefined() || value.is_null() {
            None
        } else {
            Some(js_to_json(&ctx, value))
        };

        // Write-through: update the snapshot immediately so getViewState sees it
        if let Ok(mut snapshot) = self.state_snapshot.write() {
            if let Some(ref json_val) = json_value {
                snapshot
                    .plugin_view_states
                    .entry(bid)
                    .or_default()
                    .insert(key.clone(), json_val.clone());
            } else {
                // null/undefined = delete the key
                if let Some(map) = snapshot.plugin_view_states.get_mut(&bid) {
                    map.remove(&key);
                    if map.is_empty() {
                        snapshot.plugin_view_states.remove(&bid);
                    }
                }
            }
        }

        // Send command to persist in BufferViewState.plugin_state
        self.command_sender
            .send(PluginCommand::SetViewState {
                buffer_id: bid,
                key,
                value: json_value,
            })
            .is_ok()
    }

    // Reads from snapshot.
    /// Get plugin-managed per-buffer view state, as set by `setViewState`.
    /// `undefined` if missing.
    pub fn get_view_state<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        key: String,
    ) -> fresh_js::Result<Value<'js>> {
        let bid = BufferId(buffer_id as usize);
        if let Ok(snapshot) = self.state_snapshot.read() {
            if let Some(map) = snapshot.plugin_view_states.get(&bid) {
                if let Some(json_val) = map.get(&key) {
                    return json_to_js_value(&ctx, json_val);
                }
            }
        }
        Ok(Value::new_undefined(ctx.clone()))
    }

    //
    // Byte-range markers `[start, end)` + an opaque payload, keyed by a
    // plugin-chosen string id, stored per buffer in the shared state snapshot.
    // The editor shifts `start`/`end` on every edit (so plugins never track
    // byte offsets), and refreshes the snapshot before each hook — so a
    // `queryMarkers` in an edit/cursor hook sees current coordinates. CRUD
    // writes through to the snapshot for immediate same-thread read-back.

    #[plugin_api(section = "Markers")]
    /// Create or replace an interval marker `[start, end)` with `payload`,
    /// keyed by `key`, on the given buffer. The editor keeps `start`/`end`
    /// shifted across edits; an edit inside the range is the plugin's signal
    /// (via after_insert/after_delete) to re-parse and update or delete it.
    pub fn create_marker<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        key: String,
        start: u32,
        end: u32,
        payload: Value<'js>,
    ) -> bool {
        let bid = BufferId(buffer_id as usize);
        let payload_json = js_to_json(&ctx, payload);
        let marker = PluginMarker {
            start: start as usize,
            end: end as usize,
            payload: payload_json,
        };
        if let Ok(mut snapshot) = self.state_snapshot.write() {
            snapshot
                .plugin_markers
                .entry(bid)
                .or_default()
                .insert(key, marker);
            true
        } else {
            false
        }
    }

    /// Update an existing marker's payload (keeping its current byte range).
    /// Returns false if no marker with `key` exists on the buffer.
    pub fn update_marker<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        key: String,
        payload: Value<'js>,
    ) -> bool {
        let bid = BufferId(buffer_id as usize);
        let payload_json = js_to_json(&ctx, payload);
        if let Ok(mut snapshot) = self.state_snapshot.write() {
            if let Some(m) = snapshot
                .plugin_markers
                .get_mut(&bid)
                .and_then(|m| m.get_mut(&key))
            {
                m.payload = payload_json;
                return true;
            }
        }
        false
    }

    /// Delete a marker by key. Returns false if it did not exist.
    pub fn delete_marker(&self, buffer_id: u32, key: String) -> bool {
        let bid = BufferId(buffer_id as usize);
        if let Ok(mut snapshot) = self.state_snapshot.write() {
            if let Some(map) = snapshot.plugin_markers.get_mut(&bid) {
                let removed = map.remove(&key).is_some();
                if map.is_empty() {
                    snapshot.plugin_markers.remove(&bid);
                }
                return removed;
            }
        }
        false
    }

    /// Return all markers on the buffer whose range overlaps `[start, end)`,
    /// as an array of `{ id, start, end, payload }`. O(n) over the buffer's
    /// markers (a handful for typical documents).
    pub fn query_markers<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        start: u32,
        end: u32,
    ) -> fresh_js::Result<Value<'js>> {
        let bid = BufferId(buffer_id as usize);
        let qs = start as usize;
        let qe = end as usize;
        let arr = fresh_js::Array::new(ctx.clone())?;
        if let Ok(snapshot) = self.state_snapshot.read() {
            if let Some(map) = snapshot.plugin_markers.get(&bid) {
                let mut idx = 0usize;
                for (key, m) in map.iter() {
                    // overlap test: not (m.end <= qs || m.start >= qe), with
                    // inclusive end so a zero-length query at a boundary hits.
                    //
                    // The inclusive end is intentional and load-bearing: a tall
                    // table's next scroll batch starts exactly one byte (the
                    // newline) after the previous batch's width-memo end, so its
                    // `[gStart-1, gEnd+1]` query's start equals the memo's end —
                    // the inclusive boundary is what lets the batch find and grow
                    // the shared memo instead of starting a second one (see
                    // markdown_compose `computeRowWidths`). Two *different* tables
                    // are always separated by a blank line (a ≥2-byte gap), so
                    // they never collide on this boundary.
                    if m.end < qs || m.start > qe {
                        continue;
                    }
                    let obj = fresh_js::Object::new(ctx.clone())?;
                    obj.set("id", key.clone())?;
                    obj.set("start", m.start as u32)?;
                    obj.set("end", m.end as u32)?;
                    obj.set("payload", json_to_js_value(&ctx, &m.payload)?)?;
                    arr.set(idx, obj)?;
                    idx += 1;
                }
            }
        }
        Ok(arr.into_value())
    }

    /// Return a single marker by key as `{ id, start, end, payload }`, or null.
    pub fn get_marker<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        key: String,
    ) -> fresh_js::Result<Value<'js>> {
        let bid = BufferId(buffer_id as usize);
        if let Ok(snapshot) = self.state_snapshot.read() {
            if let Some(m) = snapshot
                .plugin_markers
                .get(&bid)
                .and_then(|map| map.get(&key))
            {
                let obj = fresh_js::Object::new(ctx.clone())?;
                obj.set("id", key)?;
                obj.set("start", m.start as u32)?;
                obj.set("end", m.end as u32)?;
                obj.set("payload", json_to_js_value(&ctx, &m.payload)?)?;
                return Ok(obj.into_value());
            }
        }
        Ok(Value::new_null(ctx.clone()))
    }

    // Write-through to snapshot + command for persistence.
    // TODO: Need to think about plugin isolation / namespacing strategy for these APIs.
    #[plugin_api(section = "Plugin Storage")]
    /// Set plugin-managed global state.
    /// State is automatically isolated per plugin using the plugin's name.
    /// `getGlobalState` returns the new value straight away; `null` or
    /// `undefined` deletes the key. The state is saved to disk as soon as the
    /// editor applies the change, so it survives restarts.
    pub fn set_global_state<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        key: String,
        value: Value<'js>,
    ) -> bool {
        // Convert JS value to serde_json::Value
        let json_value = if value.is_undefined() || value.is_null() {
            None
        } else {
            Some(js_to_json(&ctx, value))
        };

        // Write-through: update the snapshot immediately so getGlobalState sees it
        if let Ok(mut snapshot) = self.state_snapshot.write() {
            if let Some(ref json_val) = json_value {
                snapshot
                    .plugin_global_states
                    .entry(self.plugin_name.clone())
                    .or_default()
                    .insert(key.clone(), json_val.clone());
            } else {
                // null/undefined = delete the key
                if let Some(map) = snapshot.plugin_global_states.get_mut(&self.plugin_name) {
                    map.remove(&key);
                    if map.is_empty() {
                        snapshot.plugin_global_states.remove(&self.plugin_name);
                    }
                }
            }
        }

        // Send command to persist in Editor.plugin_global_state
        self.command_sender
            .send(PluginCommand::SetGlobalState {
                plugin_name: self.plugin_name.clone(),
                key,
                value: json_value,
            })
            .is_ok()
    }

    // Reads from snapshot.
    // TODO: Need to think about plugin isolation / namespacing strategy for these APIs.
    /// Get plugin-managed global state, as set by `setGlobalState`.
    /// `undefined` if missing.
    /// State is automatically isolated per plugin using the plugin's name.
    pub fn get_global_state<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        key: String,
    ) -> fresh_js::Result<Value<'js>> {
        if let Ok(snapshot) = self.state_snapshot.read() {
            if let Some(map) = snapshot.plugin_global_states.get(&self.plugin_name) {
                if let Some(json_val) = map.get(&key) {
                    return json_to_js_value(&ctx, json_val);
                }
            }
        }
        Ok(Value::new_undefined(ctx.clone()))
    }

    /// The keys of this plugin's global state, sorted: what `getGlobalState`
    /// can read. For a plugin that keeps one record per key — so a save
    /// touches only the record it changed, and two editors running at once
    /// cannot overwrite each other's records — and needs to find them all.
    pub fn get_global_state_keys(&self) -> Vec<String> {
        let mut keys: Vec<String> = self
            .state_snapshot
            .read()
            .ok()
            .and_then(|s| {
                s.plugin_global_states
                    .get(&self.plugin_name)
                    .map(|m| m.keys().cloned().collect())
            })
            .unwrap_or_default();
        keys.sort();
        keys
    }

    // Write-through to snapshot + dispatched to editor; the underlying
    // storage lives on `Session.plugin_state`.
    /// Set per-session state on the **active** session, or on the window
    /// `windowId` names. Same
    /// shape as `setGlobalState` (`getWindowState` returns the new value
    /// straight away; null/undefined deletes), but the state belongs to
    /// the active session and swaps with the rest of session state on
    /// `setActiveWindow`.
    /// Plugins that genuinely want per-project state use this;
    /// Orchestrator itself uses `setGlobalState` because its session
    /// list lives above session boundaries.
    ///
    /// The state is per plugin. It follows the session across saves and
    /// restores instead of applying globally.
    ///
    /// @param windowId - Write to this window (from `listWindows()` or
    /// `createWindowWithTerminal`) instead of the active one. A window just
    /// created in the background is not the active one, so tag it by id.
    pub fn set_window_state<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        key: String,
        value: Value<'js>,
        #[plugin_api(ts_type = "WindowId | null")] window_id: fresh_js::function::Opt<
            Option<String>,
        >,
    ) -> bool {
        let json_value = if value.is_undefined() || value.is_null() {
            None
        } else {
            Some(js_to_json(&ctx, value))
        };
        let window_id = window_id.0.flatten().map(fresh_core::WindowId::from_string);
        // Write-through to snapshot's active-session map so the
        // very next getWindowState observes our write without
        // waiting for a tick. A write to another window does not touch
        // the active window's state.
        if let Ok(mut snapshot) = self.state_snapshot.write() {
            // Another window's state has nothing in the snapshot to update.
            if window_id.is_none() || window_id == snapshot.active_window_id {
                match &json_value {
                    Some(v) => {
                        snapshot
                            .active_session_plugin_states
                            .entry(self.plugin_name.clone())
                            .or_default()
                            .insert(key.clone(), v.clone());
                    }
                    None => {
                        if let Some(map) = snapshot
                            .active_session_plugin_states
                            .get_mut(&self.plugin_name)
                        {
                            map.remove(&key);
                            if map.is_empty() {
                                snapshot
                                    .active_session_plugin_states
                                    .remove(&self.plugin_name);
                            }
                        }
                    }
                }
            }
        }
        self.command_sender
            .send(PluginCommand::SetWindowState {
                plugin_name: self.plugin_name.clone(),
                key,
                value: json_value,
                window_id,
            })
            .is_ok()
    }

    // Snapshot read.
    /// Get per-session state from the **active** session.
    /// `undefined` if missing.
    ///
    /// The state is per plugin, as written by `setWindowState`.
    pub fn get_window_state<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        key: String,
    ) -> fresh_js::Result<Value<'js>> {
        if let Ok(snapshot) = self.state_snapshot.read() {
            if let Some(map) = snapshot.active_session_plugin_states.get(&self.plugin_name) {
                if let Some(json_val) = map.get(&key) {
                    return json_to_js_value(&ctx, json_val);
                }
            }
        }
        Ok(Value::new_undefined(ctx.clone()))
    }

    #[plugin_api(section = "Scroll Sync")]
    /// Create a scroll sync group for anchor-based synchronized scrolling
    ///
    /// Used for side-by-side diff views where two panes need to scroll
    /// together. Lines follow the anchors; the horizontal scroll is shared
    /// as-is between two panes that both scroll sideways (a pane in compose
    /// view, or with line wrap on, keeps its own).
    ///
    /// The plugin provides the group ID, which must be unique per plugin. A
    /// group is removed automatically when the plugin unloads, or when
    /// either of its panes closes; its ID can then be used again.
    ///
    /// @param groupId - Plugin-assigned group ID
    /// @param leftSplit - The left (primary) split; scroll is tracked in its lines
    /// @param rightSplit - The right (secondary) split; follows via the anchors
    pub fn create_scroll_sync_group(
        &self,
        group_id: u32,
        left_split: u32,
        right_split: u32,
    ) -> bool {
        // Track group ID for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .scroll_sync_group_ids
            .push(group_id);
        self.command_sender
            .send(PluginCommand::CreateScrollSyncGroup {
                group_id,
                left_split: SplitId(left_split as usize),
                right_split: SplitId(right_split as usize),
            })
            .is_ok()
    }

    /// Set sync anchors for a scroll sync group
    ///
    /// Anchors map corresponding line numbers between the left and right
    /// buffers. Each anchor is a `[leftLine, rightLine]` pair. Entries with
    /// fewer than two numbers are ignored.
    ///
    /// @param groupId - The group ID passed to `createScrollSyncGroup`
    /// @param anchors - `[leftLine, rightLine]` pairs marking matching positions
    pub fn set_scroll_sync_anchors<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        group_id: u32,
        anchors: Vec<Vec<u32>>,
    ) -> bool {
        let anchors: Vec<(usize, usize)> = anchors
            .into_iter()
            .filter_map(|pair| {
                if pair.len() >= 2 {
                    Some((pair[0] as usize, pair[1] as usize))
                } else {
                    None
                }
            })
            .collect();
        self.command_sender
            .send(PluginCommand::SetScrollSyncAnchors { group_id, anchors })
            .is_ok()
    }

    /// Remove a scroll sync group
    pub fn remove_scroll_sync_group(&self, group_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::RemoveScrollSyncGroup { group_id })
            .is_ok()
    }

    #[plugin_api(section = "Commands")]
    /// Execute multiple actions in sequence
    ///
    /// The actions are checked when the call is made; an entry that doesn't
    /// match the type (for example one with a misspelled field name) makes the
    /// call throw.
    ///
    /// Each action has an optional repeat count. Vi mode uses this for count
    /// prefixes (e.g., "3dw" deletes 3 words). All actions run in one batch,
    /// with no plugin round trips between them. Execution stops at the first
    /// unknown or failing action.
    ///
    /// @param actions - Array of `{action: string, count?: number}` objects
    pub fn execute_actions(&self, actions: Vec<ActionSpec>) -> bool {
        self.command_sender
            .send(PluginCommand::ExecuteActions { actions })
            .is_ok()
    }

    #[plugin_api(section = "Popups & Menus")]
    /// Show an action popup
    ///
    /// The options are checked when the call is made; options that don't match
    /// the type (for example a misspelled field name) make the call throw.
    ///
    /// Each action's `id` is its row's key and must be unique among the
    /// actions; a repeated one throws.
    ///
    /// The popup shows buttons for user interaction. When the user selects an
    /// action, the `action_popup_result` hook is fired.
    ///
    /// @param opts - Popup configuration with id, title, message, and actions
    #[plugin_api(ts_return = "boolean")]
    pub fn show_action_popup<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        opts: fresh_core::api::ActionPopupOptions,
    ) -> fresh_js::Result<bool> {
        if let Some(id) =
            fresh_core::api::first_duplicate_id(opts.actions.iter().map(|a| a.id.as_str()))
        {
            let msg = fresh_js::String::from_str(
                ctx.clone(),
                &format!("showActionPopup: duplicate action id {id:?}"),
            )?;
            return Err(ctx.throw(msg.into_value()));
        }
        Ok(self
            .command_sender
            .send(PluginCommand::ShowActionPopup {
                popup_id: opts.id,
                title: opts.title,
                message: opts.message,
                actions: opts.actions,
                buffer_id: opts.buffer_id,
                focus: opts.focus.unwrap_or(true),
                width: opts.width,
            })
            .is_ok())
    }

    #[plugin_api(section = "Popups & Menus")]
    /// Close an action popup
    ///
    /// Closes the popups shown with `showActionPopup` under this `id`,
    /// on a buffer or over every buffer, when what they say no longer
    /// holds. No `action_popup_result` is fired for them.
    ///
    /// @param id - The `id` the popup was shown with
    #[plugin_api(ts_return = "boolean")]
    pub fn close_action_popup(&self, id: String) -> bool {
        self.command_sender
            .send(PluginCommand::CloseActionPopup { popup_id: id })
            .is_ok()
    }

    #[plugin_api(section = "Popups & Menus")]
    /// Ask a question in the editor's confirmation dialog
    ///
    /// The dialog is the one the editor asks its own questions in (quit with
    /// unsaved changes, delete a file): a card in the middle of the frame,
    /// over everything else — a floating panel such as a full-screen board
    /// included — with one button per answer. List the answers in order of
    /// consequence with the retreat last: Esc chooses the last button, and
    /// the dialog never opens on a `destructive` one.
    ///
    /// The message and detail wrap as prose. A line of either indented by two
    /// spaces is shown verbatim — use it for a path, a URL or a command the
    /// user is confirming — and the dialog widens, up to the screen, to keep
    /// such a line on one row.
    ///
    /// The answer fires `confirm_result` with the dialog's `id` and the
    /// chosen button's id. Another prompt or dialog opened over this one
    /// replaces it, and it then answers `""`.
    ///
    /// Button ids must be unique, there must be at least one, and the last
    /// (what Esc chooses) must not be `destructive`; otherwise the call
    /// throws, as do options that don't match the type. A prompt already
    /// open is cancelled first, as Esc would cancel it.
    ///
    /// @param opts - The dialog's id, title, message, optional detail, and buttons
    #[plugin_api(ts_return = "boolean")]
    pub fn show_confirm<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        opts: fresh_core::api::ConfirmOptions,
    ) -> fresh_js::Result<bool> {
        let problem = match opts.buttons.last() {
            None => Some("showConfirm: a dialog needs at least one button".to_string()),
            // Esc chooses the last button: a dialog that would do the
            // destructive thing on Esc is refused outright.
            Some(b) if b.destructive == Some(true) => Some(format!(
                "showConfirm: the last button ({:?}) is what Esc chooses, so it cannot be destructive; put the retreat last",
                b.id
            )),
            Some(_) => {
                fresh_core::api::first_duplicate_id(opts.buttons.iter().map(|b| b.id.as_str()))
                    .map(|id| format!("showConfirm: duplicate button id {id:?}"))
            }
        };
        if let Some(problem) = problem {
            let msg = fresh_js::String::from_str(ctx.clone(), &problem)?;
            return Err(ctx.throw(msg.into_value()));
        }
        Ok(self
            .command_sender
            .send(PluginCommand::ShowConfirm {
                id: opts.id,
                title: opts.title,
                message: opts.message,
                detail: opts.detail.unwrap_or_default(),
                buttons: opts.buttons,
            })
            .is_ok())
    }

    /// Contribute a row to one of the menu bar's menus (e.g. a "Show Dock"
    /// toggle under "View"). The target menu and the neighbour named by
    /// `after` / `before` are matched by stable id (a menu `id`, an item's
    /// `action`) as well as by display label, so the placement survives a
    /// locale change. Naming a menu that doesn't exist is a no-op.
    ///
    /// `submenu` groups related rows: the row goes in the menu's submenu of
    /// that label, which is made when there is none.
    ///
    /// The options are checked when the call is made; options that don't match
    /// the type (for example a misspelled field name) make the call throw.
    pub fn add_menu_item(&self, opts: fresh_core::api::AddMenuItemOptions) -> bool {
        self.command_sender.send(opts.into_command()).is_ok()
    }

    #[plugin_api(section = "Popups & Menus")]
    /// Add an item to the file explorer's right-click menu. It is offered
    /// when a single entry of `scope`'s kind is selected (never on the
    /// project root), after the editor's own items, in the order plugins
    /// added them.
    ///
    /// Choosing it calls `handler` with a `FileExplorerMenuTarget`: the
    /// entry's kind and its `WindowPath`, which the file APIs and
    /// `openInSystemApp` take as is. Items are dropped when the plugin is
    /// unloaded.
    ///
    /// The options are checked when the call is made; options that don't
    /// match the type (for example a misspelled field name or an unknown
    /// `scope`) make the call throw, as does a `handler` name another plugin
    /// has already registered (with a menu item, `registerCommand` or a
    /// timer). Returns whether the item was sent to the editor.
    ///
    /// @param opts - The item
    ///
    /// @example
    /// registerHandler("myPluginReveal", (target: FileExplorerMenuTarget) => {
    ///   editor.setStatus(target.path.value);
    /// });
    /// editor.addFileExplorerMenuItem({
    ///   label: editor.t("menu.reveal"),
    ///   scope: "file",
    ///   handler: "myPluginReveal",
    /// });
    #[plugin_api(ts_return = "boolean")]
    pub fn add_file_explorer_menu_item<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        opts: fresh_core::api::FileExplorerMenuItemOptions,
    ) -> fresh_js::Result<bool> {
        self.add_context_menu_item(
            &ctx,
            opts.label,
            fresh_core::api::PluginContextMenuPlacement::FileExplorer(opts.scope),
            opts.handler,
            opts.context,
        )
    }

    #[plugin_api(section = "Popups & Menus")]
    /// Add an item to the tabs' right-click menu. It is offered on the tabs
    /// `scope` names, after the editor's own items, in the order plugins
    /// added them.
    ///
    /// Choosing it calls `handler` with a `TabMenuTarget`: the tab's window,
    /// split and buffer, and the `WindowPath` of the file it shows. Items are
    /// dropped when the plugin is unloaded.
    ///
    /// The options are checked when the call is made; options that don't
    /// match the type make the call throw, as does a `handler` name another
    /// plugin has already registered (with a menu item, `registerCommand` or
    /// a timer). Returns whether the item was sent to the editor.
    ///
    /// @param opts - The item
    #[plugin_api(ts_return = "boolean")]
    pub fn add_tab_menu_item<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        opts: fresh_core::api::TabMenuItemOptions,
    ) -> fresh_js::Result<bool> {
        self.add_context_menu_item(
            &ctx,
            opts.label,
            fresh_core::api::PluginContextMenuPlacement::Tab(opts.scope),
            opts.handler,
            opts.context,
        )
    }

    /// Shared body of the two menu-item methods above.
    #[plugin_api(skip)]
    #[qjs(skip)]
    fn add_context_menu_item<'js>(
        &self,
        ctx: &fresh_js::Ctx<'js>,
        label: String,
        placement: fresh_core::api::PluginContextMenuPlacement,
        handler_name: String,
        context: Option<String>,
    ) -> fresh_js::Result<bool> {
        // The host calls the handler by name when the item is chosen, and a
        // name resolves to one plugin (as for `registerCommand` and timers):
        // another plugin's is refused rather than taken over.
        let owner = self
            .registered_actions
            .borrow()
            .get(&handler_name)
            .map(|h| h.plugin_name.clone());
        if let Some(owner) = owner.filter(|owner| *owner != self.plugin_name) {
            let msg = format!("handler '{handler_name}' is already registered by plugin '{owner}'");
            return Err(ctx.throw(fresh_js::String::from_str(ctx.clone(), &msg)?.into_value()));
        }
        self.registered_actions.borrow_mut().insert(
            handler_name.clone(),
            PluginHandler {
                plugin_name: self.plugin_name.clone(),
                handler_name: handler_name.clone(),
            },
        );
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .has_context_menu_items = true;
        Ok(self
            .command_sender
            .send(PluginCommand::AddContextMenuItem {
                item: fresh_core::api::PluginContextMenuItem {
                    plugin_name: self.plugin_name.clone(),
                    label,
                    handler: handler_name,
                    placement,
                    context,
                },
            })
            .is_ok())
    }

    #[plugin_api(section = "Files")]
    /// Open a file in the app this computer uses for its type, as a file
    /// manager's double click would: an image viewer for a picture, a PDF
    /// reader for a PDF. The editor carries on meanwhile. Resolves once the
    /// system's launcher has finished, with `{ kind: "failed" }` if it could
    /// not open the file; a launcher that stays until its app closes keeps
    /// the promise pending until then.
    ///
    /// Only for files on this computer: a `LocalPath`, or a path of a
    /// window whose files are here (a local window, or a container's, which
    /// shares this computer's files). A path of a window on another machine
    /// opens nothing and resolves with `{ kind: "notLocal" }`; such a window
    /// has a `remote` entry in `listWindows()`.
    ///
    /// @param path - The file: a `WindowPath` (as a file explorer or tab
    /// menu item's handler receives), an absolute `LocalPath`, or a path of
    /// the active window, relative to its folder or absolute
    #[plugin_api(
        async_promise,
        js_name = "openInSystemApp",
        ts_return = "OpenInSystemAppResult"
    )]
    #[qjs(rename = "_openInSystemAppStart")]
    pub fn open_in_system_app_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        #[plugin_api(ts_type = "string | LocalPath | WindowPath | AuthorityPath")]
        path: fresh_core::api::PluginPath,
    ) -> u64 {
        use fresh_core::api::{FileLocation, PluginPath, WindowPath};
        let path = match path {
            PluginPath::Local(path) => FileLocation::ThisComputer(path),
            PluginPath::Authority { window, path } => FileLocation::InWindow(WindowPath {
                window: match window.or_else(|| self.active_window_id()) {
                    Some(window) => window,
                    None => return 0,
                },
                value: path,
            }),
        };
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::OpenInSystemApp {
            path,
            request_id: id,
        });
        id
    }

    // See `PluginCommand::SetLspMenuContributions`.
    #[plugin_api(section = "Languages & LSP")]
    /// Contribute (or replace, or clear) menu rows for the LSP-Servers
    /// popup. Pass an empty `items` to clear this plugin's slice for
    /// the given language.
    ///
    /// Each item's `id` is its row's key and must be unique among the
    /// items; a repeated one throws.
    #[plugin_api(ts_return = "boolean")]
    pub fn set_lsp_menu_contributions<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        plugin_id: String,
        language: String,
        items: Vec<fresh_core::api::LspMenuItem>,
    ) -> fresh_js::Result<bool> {
        if let Some(id) = fresh_core::api::first_duplicate_id(items.iter().map(|i| i.id.as_str())) {
            let msg = fresh_js::String::from_str(
                ctx.clone(),
                &format!("setLspMenuContributions: duplicate item id {id:?}"),
            )?;
            return Err(ctx.throw(msg.into_value()));
        }
        Ok(self
            .command_sender
            .send(PluginCommand::SetLspMenuContributions {
                plugin_id,
                language,
                items,
            })
            .is_ok())
    }

    /// Disable LSP for a specific language
    ///
    /// Stops the language's server and persists the change to the config.
    /// LSP helper plugins use this to let users disable LSP for languages
    /// where the server is not available or not working.
    ///
    /// @param language - The language to disable LSP for (e.g., "python", "rust")
    pub fn disable_lsp_for_language(&self, language: String) -> bool {
        self.command_sender
            .send(PluginCommand::DisableLspForLanguage { language })
            .is_ok()
    }

    /// Restart LSP server for a specific language
    ///
    /// With `server`, only the language's server of that name: it starts
    /// anew from the language's settings, or stops if they no longer have
    /// it. A plugin that adds or removes one server with `saveSetting`
    /// applies the change to open files this way, leaving the others be.
    pub fn restart_lsp_for_language(
        &self,
        language: String,
        server: fresh_js::function::Opt<String>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::RestartLspForLanguage {
                language,
                server: server.0,
            })
            .is_ok()
    }

    /// Claim an LSP URI scheme (e.g. "slang-synth"). LSP navigations that
    /// resolve to a non-file URI with this scheme are routed to the
    /// `lsp_open_external_uri` hook instead of the core's fallback message.
    pub fn register_lsp_uri_scheme(&self, scheme: String) -> bool {
        self.command_sender
            .send(PluginCommand::RegisterLspUriScheme { scheme })
            .is_ok()
    }

    #[plugin_api(section = "Opening, Saving & Closing")]
    /// Mark the buffer backing `path` read-only. Race-free right after
    /// `openFile` because both are FIFO commands.
    pub fn mark_file_read_only(&self, path: String) -> bool {
        self.command_sender
            .send(PluginCommand::MarkBufferReadOnly {
                path: std::path::PathBuf::from(path),
            })
            .is_ok()
    }

    #[plugin_api(section = "Languages & LSP")]
    /// Set the workspace root URI for a specific language's LSP server
    /// This allows plugins to specify project roots (e.g., directory containing .csproj)
    pub fn set_lsp_root_uri(&self, language: String, uri: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetLspRootUri { language, uri })
            .is_ok()
    }

    /// Get all diagnostics from LSP
    ///
    /// Returns the diagnostics for all files.
    #[plugin_api(ts_return = "JsDiagnostic[]")]
    pub fn get_all_diagnostics<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
    ) -> fresh_js::Result<Value<'js>> {
        use fresh_core::api::{JsDiagnostic, JsPosition, JsRange};

        let diagnostics = if let Ok(s) = self.state_snapshot.read() {
            // Convert to JsDiagnostic format for JS
            let mut result: Vec<JsDiagnostic> = Vec::new();
            for (uri, diags) in s.diagnostics.iter() {
                for diag in diags {
                    result.push(JsDiagnostic {
                        uri: uri.clone(),
                        message: diag.message.clone(),
                        severity: diag.severity.map(|s| match s {
                            lsp_types::DiagnosticSeverity::ERROR => 1,
                            lsp_types::DiagnosticSeverity::WARNING => 2,
                            lsp_types::DiagnosticSeverity::INFORMATION => 3,
                            lsp_types::DiagnosticSeverity::HINT => 4,
                            _ => 0,
                        }),
                        range: JsRange {
                            start: JsPosition {
                                line: diag.range.start.line,
                                character: diag.range.start.character,
                            },
                            end: JsPosition {
                                line: diag.range.end.line,
                                character: diag.range.end.character,
                            },
                        },
                        source: diag.source.clone(),
                    });
                }
            }
            result
        } else {
            Vec::new()
        };
        fresh_js::serde::to_value(ctx, &diagnostics)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    #[plugin_api(section = "Event Handlers")]
    /// Get registered event handlers for an event
    ///
    /// Returns the handler names.
    ///
    /// @param eventName - Name of the event
    pub fn get_handlers(&self, event_name: String) -> Vec<String> {
        self.event_handlers
            .read()
            .expect("event_handlers poisoned")
            .get(&event_name)
            .cloned()
            .unwrap_or_default()
            .into_iter()
            .map(|h| h.handler_name)
            .collect()
    }

    #[plugin_api(section = "Virtual Buffers")]
    /// Create a virtual buffer in current split (async, returns buffer and split IDs)
    ///
    /// Without `splitId`, the buffer opens as a new tab in the current split.
    /// This suits help panels, documentation and similar views that should
    /// open alongside other buffers rather than in a separate split.
    ///
    /// @param opts - Configuration for the virtual buffer
    #[plugin_api(
        async_promise,
        js_name = "createVirtualBuffer",
        ts_return = "VirtualBufferResult"
    )]
    #[qjs(rename = "_createVirtualBufferStart")]
    pub fn create_virtual_buffer_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        mut opts: fresh_core::api::CreateVirtualBufferOptions,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();

        let entries = initial_entries(opts.entries.take());

        // Track request_id → plugin_name for async resource tracking
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }

        // An explicit `splitId` means "put it there", which is the
        // existing-split path. Without this the option was accepted and
        // ignored, and the buffer took over the focused pane instead —
        // clobbering whatever the user was looking at.
        if let Some(split_id) = opts.split_id {
            let _ = self
                .command_sender
                .send(PluginCommand::CreateVirtualBufferInExistingSplit {
                    name: opts.name,
                    mode: opts.mode.unwrap_or_default(),
                    read_only: opts.read_only.unwrap_or(false),
                    entries,
                    split_id: fresh_core::SplitId(split_id),
                    show_line_numbers: opts.show_line_numbers.unwrap_or(false),
                    show_cursors: opts.show_cursors.unwrap_or(true),
                    editing_disabled: opts.editing_disabled.unwrap_or(false),
                    // The plain constructor has no line-wrap option; the
                    // existing-split command does, so pass its default.
                    line_wrap: None,
                    initial_cursor_line: opts.initial_cursor_line,
                    request_id: Some(id),
                });
            return Ok(id);
        }

        tracing::debug!(
            "_createVirtualBufferStart: sending CreateVirtualBufferWithContent command, request_id={}",
            id
        );
        let _ = self
            .command_sender
            .send(PluginCommand::CreateVirtualBufferWithContent {
                name: opts.name,
                mode: opts.mode.unwrap_or_default(),
                read_only: opts.read_only.unwrap_or(false),
                entries,
                show_line_numbers: opts.show_line_numbers.unwrap_or(false),
                show_cursors: opts.show_cursors.unwrap_or(true),
                editing_disabled: opts.editing_disabled.unwrap_or(false),
                hidden_from_tabs: opts.hidden_from_tabs.unwrap_or(false),
                background: opts.background.unwrap_or(false),
                highlight_current_line: opts.highlight_current_line,
                initial_cursor_line: opts.initial_cursor_line,
                indentation_guide: opts.indentation_guide,
                scrollable: opts.scrollable,
                request_id: Some(id),
            });
        Ok(id)
    }

    /// Create a virtual buffer in a new split (async, returns buffer and split IDs)
    ///
    /// By default the new split is stacked below the current pane. Use it for
    /// results panels, diagnostics, logs and similar. `panelId` makes updates
    /// idempotent: if a panel with that ID already exists, its content is
    /// replaced instead of creating a new split. Define the mode with
    /// `defineMode` first.
    ///
    /// `ratio` is the share of the first pane, which is the existing content
    /// unless `before` is set.
    ///
    /// ```ts
    /// // First define the mode with keybindings
    /// editor.defineMode("search-results", [
    ///   ["Return", "search_goto"],
    ///   ["q", "close_buffer"],
    /// ], true);
    ///
    /// // Then create the buffer
    /// const { bufferId, splitId } = await editor.createVirtualBufferInSplit({
    ///   name: "*Search*",
    ///   mode: "search-results",
    ///   readOnly: true,
    ///   entries: [
    ///     { text: "src/main.rs:42: match\n", properties: { file: "src/main.rs", line: 42 } },
    ///   ],
    ///   ratio: 0.7, // existing pane keeps 70%, the panel gets 30%
    ///   panelId: "search",
    /// });
    /// ```
    #[plugin_api(
        async_promise,
        js_name = "createVirtualBufferInSplit",
        ts_return = "VirtualBufferResult"
    )]
    #[qjs(rename = "_createVirtualBufferInSplitStart")]
    pub fn create_virtual_buffer_in_split_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        mut opts: fresh_core::api::CreateVirtualBufferInSplitOptions,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();

        let entries = initial_entries(opts.entries.take());

        // Track request_id → plugin_name for async resource tracking
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self
            .command_sender
            .send(PluginCommand::CreateVirtualBufferInSplit {
                name: opts.name,
                mode: opts.mode.unwrap_or_default(),
                read_only: opts.read_only.unwrap_or(false),
                entries,
                ratio: opts.ratio.unwrap_or(0.5),
                direction: opts.direction,
                panel_id: opts.panel_id,
                show_line_numbers: opts.show_line_numbers.unwrap_or(true),
                show_cursors: opts.show_cursors.unwrap_or(true),
                editing_disabled: opts.editing_disabled.unwrap_or(false),
                line_wrap: opts.line_wrap,
                before: opts.before.unwrap_or(false),
                role: opts.role,
                scrollable: opts.scrollable,
                request_id: Some(id),
            });
        Ok(id)
    }

    /// Create a virtual buffer in an existing split (async, returns buffer and split IDs)
    #[plugin_api(
        async_promise,
        js_name = "createVirtualBufferInExistingSplit",
        ts_return = "VirtualBufferResult"
    )]
    #[qjs(rename = "_createVirtualBufferInExistingSplitStart")]
    pub fn create_virtual_buffer_in_existing_split_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        mut opts: fresh_core::api::CreateVirtualBufferInExistingSplitOptions,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();

        let entries = initial_entries(opts.entries.take());

        // Track request_id → plugin_name for async resource tracking
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self
            .command_sender
            .send(PluginCommand::CreateVirtualBufferInExistingSplit {
                name: opts.name,
                mode: opts.mode.unwrap_or_default(),
                read_only: opts.read_only.unwrap_or(false),
                entries,
                split_id: SplitId(opts.split_id),
                show_line_numbers: opts.show_line_numbers.unwrap_or(true),
                show_cursors: opts.show_cursors.unwrap_or(true),
                editing_disabled: opts.editing_disabled.unwrap_or(false),
                line_wrap: opts.line_wrap,
                initial_cursor_line: opts.initial_cursor_line,
                request_id: Some(id),
            });
        Ok(id)
    }

    /// Create a buffer group: multiple panels appearing as one tab
    #[qjs(rename = "_createBufferGroupStart")]
    pub fn create_buffer_group_start<'js>(
        &self,
        _ctx: fresh_js::Ctx<'js>,
        name: String,
        mode: String,
        layout_json: String,
        options: fresh_js::function::Opt<fresh_js::Value<'js>>,
    ) -> fresh_js::Result<u64> {
        // `{ inTabOf: bufferId }`: shown in that buffer's tab rather than a
        // tab of its own (see `PluginCommand::CreateBufferGroup`).
        let in_tab_of = options
            .0
            .and_then(|v| v.into_object())
            .and_then(|o| o.get::<_, Option<u64>>("inTabOf").ok().flatten())
            .map(|b| BufferId(b as usize));
        let id = self.alloc_request_id();
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self.command_sender.send(PluginCommand::CreateBufferGroup {
            name,
            mode,
            layout_json,
            in_tab_of,
            request_id: Some(id),
        });
        Ok(id)
    }

    #[plugin_api(section = "Buffer Groups")]
    /// Set the content of a panel within a buffer group
    #[qjs(rename = "setPanelContent")]
    pub fn set_panel_content<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        group_id: u32,
        panel_name: String,
        entries_arr: Vec<fresh_js::Object<'js>>,
    ) -> fresh_js::Result<bool> {
        let entries: Vec<TextPropertyEntry> = entries_arr
            .iter()
            .filter_map(|obj| parse_text_property_entry(&ctx, obj))
            .collect();
        Ok(self
            .command_sender
            .send(PluginCommand::SetPanelContent {
                group_id: group_id as usize,
                panel_name,
                entries,
            })
            .is_ok())
    }

    /// Close a buffer group
    #[qjs(rename = "closeBufferGroup")]
    pub fn close_buffer_group(&self, group_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::CloseBufferGroup {
                group_id: group_id as usize,
            })
            .is_ok()
    }

    #[plugin_api(section = "Virtual Buffers")]
    /// Switch a virtual buffer's mode — the keybinding set that applies
    /// while it is focused.
    ///
    /// A panel that grows a text field (an in-panel filter) needs the
    /// single-key commands of its normal mode to stop firing while the
    /// user types; giving the panel a text-input mode for the duration
    /// does that without the plugin re-registering bindings. Modes are
    /// declared with `defineMode`; a mode name with no definition falls
    /// back to the global bindings.
    #[qjs(rename = "setBufferMode")]
    pub fn set_buffer_mode(&self, buffer_id: u32, mode: String) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferMode {
                buffer_id: BufferId(buffer_id as usize),
                mode,
            })
            .is_ok()
    }

    #[plugin_api(section = "Buffer Groups")]
    /// Set the title a buffer group's tab shows, as a list of segments.
    ///
    /// The tab shows the segments' text one after another. A segment that
    /// names a panel stands for the file that panel shows: while that file
    /// has unsaved changes, the tab shows `*` right after the segment, as a
    /// file's own tab does after its name. So a group comparing two files
    /// can say which of them is unsaved, rather than marking the whole tab.
    ///
    /// Replaces the name the group was created with. Returns `false` only
    /// if the command could not be sent; an unknown group or panel is
    /// ignored (an unknown panel's segment shows its text, never a `*`).
    ///
    /// @param groupId - The group, as `createBufferGroup` returned it
    /// @param segments - The title's pieces, in order
    #[qjs(rename = "setBufferGroupTitle")]
    pub fn set_buffer_group_title(
        &self,
        group_id: u32,
        segments: Vec<fresh_core::api::BufferGroupTitleSegment>,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferGroupTitle {
                group_id: group_id as usize,
                segments,
            })
            .is_ok()
    }

    #[plugin_api(section = "Buffer Groups")]
    /// Show or hide one panel of a buffer group, without tearing the
    /// group down.
    ///
    /// The panel's buffer, its content and its scroll position all
    /// survive being hidden — only the group's split tree changes, so
    /// the remaining panels take over the freed space and a re-shown
    /// panel comes back where it was. Use it for optional sidebars a
    /// mode wants to toggle (a file list, a comments rail) instead of
    /// closing and recreating the group.
    ///
    /// Hiding a panel that holds focus moves focus to a panel that is
    /// still rendered; focusing a hidden panel is a no-op. Returns
    /// `false` if the group or panel is unknown, or if the call would
    /// hide the group's last visible panel.
    ///
    /// Queued, like every layout mutation: the returned bool only reports
    /// that the command was sent.
    #[qjs(rename = "setBufferGroupPanelVisible")]
    pub fn set_buffer_group_panel_visible(
        &self,
        group_id: u32,
        panel_name: String,
        visible: bool,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetBufferGroupPanelVisible {
                group_id: group_id as usize,
                panel_name,
                visible,
            })
            .is_ok()
    }

    /// Focus a specific panel within a buffer group
    #[qjs(rename = "focusBufferGroupPanel")]
    pub fn focus_buffer_group_panel(&self, group_id: u32, panel_name: String) -> bool {
        self.command_sender
            .send(PluginCommand::FocusPanel {
                group_id: group_id as usize,
                panel_name,
            })
            .is_ok()
    }

    /// Re-point a buffer-group's panel at a different buffer id.
    ///
    /// Streaming plugins (e.g. git-log) allocate one file-backed
    /// buffer per item and call this on navigation to swap which
    /// buffer the panel displays — instead of mutating a single
    /// shared buffer's contents. Resolves with `true` on success.
    #[plugin_api(
        async_promise,
        js_name = "setBufferGroupPanelBuffer",
        ts_return = "boolean"
    )]
    #[qjs(rename = "_setBufferGroupPanelBufferStart")]
    pub fn set_buffer_group_panel_buffer_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        group_id: u32,
        panel_name: String,
        buffer_id: u32,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::SetBufferGroupPanelBuffer {
                group_id: group_id as usize,
                panel_name,
                buffer_id: BufferId(buffer_id as usize),
                request_id: id,
            });
        id
    }

    #[plugin_api(section = "Virtual Buffers")]
    /// Replace a virtual buffer's content with a list of styled **spans**.
    ///
    /// Spans are concatenated *verbatim*: they are runs of text, not lines,
    /// and nothing inserts separators for you. `[{text:"a"},{text:"b"}]` is
    /// the single line `ab`; for two lines, write `[{text:"a\n"},{text:"b\n"}]`.
    /// A buffer built without those newlines reports a plausible `length` and
    /// a `lineCount` of 1 — read it back from `getBufferInfo` if it matters,
    /// since otherwise the mistake is only visible on screen.
    ///
    /// If you are an agent putting text in front of a human, prefer writing a
    /// file and opening it (`splitWindow({ file })` /
    /// `openFileInSplit(splitId, path)`). A file buffer gives you syntax
    /// highlighting, search, save, and renders ANSI escape codes as colour —
    /// so command output can go straight in. Virtual buffers exist for
    /// plugin-owned panels: ephemeral, styled per span, driven by a mode's
    /// keybindings.
    pub fn set_virtual_buffer_content<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        buffer_id: u32,
        entries_arr: Vec<fresh_js::Object<'js>>,
    ) -> fresh_js::Result<bool> {
        let entries: Vec<TextPropertyEntry> = entries_arr
            .iter()
            .filter_map(|obj| parse_text_property_entry(&ctx, obj))
            .collect();
        Ok(self
            .command_sender
            .send(PluginCommand::SetVirtualBufferContent {
                buffer_id: BufferId(buffer_id as usize),
                entries,
            })
            .is_ok())
    }

    /// Get text properties at cursor position (returns JS array)
    ///
    /// Returns the `properties` object of every entry whose text covers the
    /// cursor, or an empty array when none does.
    ///
    /// ```ts
    /// const props = editor.getTextPropertiesAtCursor(bufferId);
    /// if (props.length > 0 && typeof props[0].file === "string") {
    ///   editor.openFile(props[0].file, props[0].line as number, 0);
    /// }
    /// ```
    ///
    /// @param bufferId - ID of the buffer to query
    pub fn get_text_properties_at_cursor(
        &self,
        buffer_id: u32,
    ) -> fresh_core::api::TextPropertiesAtCursor {
        get_text_properties_at_cursor_typed(&self.state_snapshot, buffer_id)
    }

    #[plugin_api(section = "Dialogs & Widgets")]
    /// Mount a declarative widget panel inside a virtual buffer.
    ///
    /// `spec` is a `WidgetSpec` JSON tree (see fresh.d.ts for the
    /// shape). The host renders the spec into the buffer; subsequent
    /// `updateWidgetPanel` calls re-render the panel against the
    /// previously-mounted spec.
    ///
    /// Returns `true` once the mount is queued. Returns `false` when `spec`
    /// or `options` is malformed (the error is logged), or when the editor
    /// can no longer take commands (for example while it shuts down).
    #[qjs(rename = "mountWidgetPanel")]
    pub fn mount_widget_panel<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        buffer_id: u32,
        spec_obj: fresh_js::Value<'js>,
        #[plugin_api(ts_type = "WidgetPanelOptions")] options_obj: fresh_js::function::Opt<
            fresh_js::Value<'js>,
        >,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, spec_obj);
        let spec = match parse_widget_spec(json) {
            Ok(s) => s,
            Err(e) => {
                tracing::error!("mountWidgetPanel: invalid spec: {}", e);
                return Ok(false);
            }
        };
        // A malformed options bag fails the mount, exactly as a
        // malformed spec does above. Falling back to defaults would be
        // worse than it sounds: the defaults are the behaviour the
        // options exist to turn *off*, so a typo would quietly restore
        // the thing the plugin was trying to prevent, and the call would
        // still report success. Unknown fields are not malformed — the
        // struct accepts them, so a plugin built against a newer host
        // keeps the options this one understands.
        let options = match options_obj.0 {
            Some(v) if !v.is_undefined() && !v.is_null() => {
                match serde_json::from_value(js_to_json(&ctx, v)) {
                    Ok(o) => o,
                    Err(e) => {
                        tracing::error!("mountWidgetPanel: invalid options: {}", e);
                        return Ok(false);
                    }
                }
            }
            _ => fresh_core::api::WidgetPanelOptions::default(),
        };
        Ok(self
            .command_sender
            .send(PluginCommand::MountWidgetPanel {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                buffer_id: BufferId(buffer_id as usize),
                spec,
                options,
            })
            .is_ok())
    }

    /// Replace the spec of a previously-mounted widget panel.
    /// No-op if the panel id was never mounted.
    #[qjs(rename = "updateWidgetPanel")]
    pub fn update_widget_panel<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        spec_obj: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, spec_obj);
        let spec = match parse_widget_spec(json) {
            Ok(s) => s,
            Err(e) => {
                tracing::error!("updateWidgetPanel: invalid spec: {}", e);
                return Ok(false);
            }
        };
        Ok(self
            .command_sender
            .send(PluginCommand::UpdateWidgetPanel {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                spec,
            })
            .is_ok())
    }

    /// Unmount a previously-mounted widget panel. The plugin retains
    /// ownership of the underlying virtual buffer.
    #[qjs(rename = "unmountWidgetPanel")]
    pub fn unmount_widget_panel(&self, panel_id: f64) -> bool {
        self.command_sender
            .send(PluginCommand::UnmountWidgetPanel {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
            })
            .is_ok()
    }

    /// Route a keystroke / nav action to the panel's focused widget.
    ///
    /// `action` is a `WidgetAction` JSON object — see fresh.d.ts for
    /// the shapes (`{kind: "focusAdvance", delta: 1}` etc.). Plugin's
    /// `defineMode` bindings dispatch into here for keys handled by
    /// the widget layer; the host runtime acts on the panel's
    /// currently focused widget and fires `widget_event` as
    /// appropriate.
    #[qjs(rename = "widgetCommand")]
    pub fn widget_command<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        action_obj: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, action_obj);
        let action: fresh_core::api::WidgetAction = match serde_json::from_value(json) {
            Ok(a) => a,
            Err(e) => {
                tracing::error!("widgetCommand: invalid action: {}", e);
                return Ok(false);
            }
        };
        Ok(self
            .command_sender
            .send(PluginCommand::WidgetCommand {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                action,
            })
            .is_ok())
    }

    // The IPC fast path.
    /// Apply a targeted mutation to a mounted widget panel. Use instead of
    /// `updateWidgetPanel` when the
    /// model change touches a single widget; the host applies the
    /// mutation in place without re-transmitting the full spec.
    /// See `WidgetMutation` in fresh.d.ts for the shapes.
    #[qjs(rename = "widgetMutate")]
    pub fn widget_mutate<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        mutation_obj: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, mutation_obj);
        let mutation = match parse_widget_mutation(json) {
            Ok(m) => m,
            Err(e) => {
                tracing::error!("widgetMutate: invalid mutation: {}", e);
                return Ok(false);
            }
        };
        // Write-through, the way `setViewState` does: the host applies the
        // focus a moment later, but a `getPanelFocusKey` right after this
        // call must already read the focus this plugin just decided.
        if let fresh_core::api::WidgetMutation::SetFocusKey { widget_key } = &mutation {
            if let Ok(mut snapshot) = self.state_snapshot.write() {
                snapshot
                    .panel_focus
                    .entry(self.plugin_name.clone())
                    .or_default()
                    .insert(panel_id as u64, widget_key.clone());
            }
        }
        Ok(self
            .command_sender
            .send(PluginCommand::WidgetMutate {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                mutation,
            })
            .is_ok())
    }

    /// Mount a declarative widget panel as a centered floating
    /// overlay (not bound to any virtual buffer).
    ///
    /// @param panelId - Your id for this panel. Events for it carry the same id
    /// @param specObj - The `WidgetSpec` widgets to show
    /// @param widthPct - Width, as a percent of the screen (1-100)
    /// @param heightPct - Height, as a percent of the screen (1-100)
    /// @param asDock - Dock it at the side instead of centring it
    /// @param focusMarker - Draw `▸` next to the focused control
    /// @param title - Title in the frame
    /// @param closable - Show a `[×]` that closes the dialog like Esc
    /// @param startBlurred - Open without taking the keyboard
    /// @param mode - A `defineMode` keymap for the dialog (e.g. Enter to submit)
    /// @param labelAlign - `"left"` (default) or `"right"` alignment of field labels
    // The argument list is the JS-facing binding: rquickjs maps each
    // parameter positionally to a `mountFloatingWidget(...)` call argument,
    // so it can't be collapsed into a params struct without changing the
    // plugin API.
    #[allow(clippy::too_many_arguments)]
    #[qjs(rename = "mountFloatingWidget")]
    pub fn mount_floating_widget<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        spec_obj: fresh_js::Value<'js>,
        width_pct: f64,
        height_pct: f64,
        as_dock: fresh_js::function::Opt<bool>,
        focus_marker: fresh_js::function::Opt<bool>,
        // Native modal-frame chrome for a centered panel: an optional title
        // bar and an optional `[×]` close button, drawn by the host around
        // the declarative `WidgetSpec` content. Both default off for
        // back-compat with existing mount calls.
        title: fresh_js::function::Opt<String>,
        closable: fresh_js::function::Opt<bool>,
        // Mount without taking keyboard focus (the auto-opened dock).
        // Optional trailing arg, default false, for call-site back-compat.
        start_blurred: fresh_js::function::Opt<bool>,
        // The panel's own keymap: a `defineMode` name whose bindings its
        // keys resolve against first. Optional trailing arg, default none.
        mode: fresh_js::function::Opt<String>,
        // How the panel's form controls align their labels in the shared
        // column: `"right"` or `"left"` (default). Optional trailing arg.
        label_align: fresh_js::function::Opt<String>,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, spec_obj);
        let spec = match parse_widget_spec(json) {
            Ok(s) => s,
            Err(e) => {
                tracing::error!("mountFloatingWidget: invalid spec: {}", e);
                return Ok(false);
            }
        };
        let width_pct = width_pct.clamp(1.0, 100.0) as u8;
        let height_pct = height_pct.clamp(1.0, 100.0) as u8;
        Ok(self
            .command_sender
            .send(PluginCommand::MountFloatingWidget {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                spec,
                width_pct,
                height_pct,
                as_dock: as_dock.0.unwrap_or(false),
                focus_marker: focus_marker.0.unwrap_or(false),
                title: title.0.filter(|s| !s.is_empty()),
                closable: closable.0.unwrap_or(false),
                start_blurred: start_blurred.0.unwrap_or(false),
                mode: mode.0.filter(|s| !s.is_empty()),
                label_align: parse_label_align(label_align.0.as_deref()),
            })
            .is_ok())
    }

    /// Mount a declarative widget panel as a **sidebar section**: a titled,
    /// collapsible section of the file explorer's column, appended after
    /// the explorer and any section already there. The sidebar is shown if
    /// it was hidden.
    ///
    /// `rows` is the section's requested body height in rows (`0` shares the
    /// column with the explorer); a divider the user has dragged overrides
    /// it. `opts.closable` (default `true`) puts a `×` on the header that
    /// removes the section and fires the panel's `cancel` `widget_event`;
    /// `opts.startBlurred` (default `false`) mounts without taking keyboard
    /// focus.
    ///
    /// The section is an ordinary panel: `updateFloatingWidget(panelId, spec)`
    /// replaces its content, `unmountFloatingWidget(panelId)` removes the
    /// section, `widgetMutate` / `widgetCommand` apply, and its hits arrive
    /// through the `widget_event` hook with this `panelId` unchanged.
    /// `floatingPanelControl(panelId, "sidebar_rows", n)` changes the
    /// requested rows, `"focus"` / `"blur"` work as for the dock, and
    /// `"dock"` / `"center"` re-anchor the panel out of the sidebar (with
    /// `"sidebar"` bringing a dock or centered panel in). Mounting an id that
    /// is already a section replaces its content in place.
    #[qjs(rename = "mountSidebarSection")]
    pub fn mount_sidebar_section<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        spec_obj: fresh_js::Value<'js>,
        title: String,
        rows: f64,
        #[plugin_api(
            ts_type = "{ closable?: boolean; startBlurred?: boolean; scope?: { buffer: number } | { window: WindowId } | 'editor' }"
        )]
        opts: fresh_js::function::Opt<fresh_js::Value<'js>>,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, spec_obj);
        let spec = match parse_widget_spec(json) {
            Ok(s) => s,
            Err(e) => {
                tracing::error!("mountSidebarSection: invalid spec: {}", e);
                return Ok(false);
            }
        };
        let opts = opts
            .0
            .map(|v| js_to_json(&ctx, v))
            .unwrap_or(serde_json::Value::Null);
        let flag =
            |name: &str, default: bool| opts.get(name).and_then(|v| v.as_bool()).unwrap_or(default);
        // `scope`: `"editor"`, `{ window }`, `{ buffer }`, or absent for the
        // window the mount came from.
        let scope = match opts.get("scope") {
            Some(serde_json::Value::String(s)) if s == "editor" => {
                fresh_core::api::SectionScopeSpec {
                    editor: true,
                    ..Default::default()
                }
            }
            Some(serde_json::Value::Object(o)) => fresh_core::api::SectionScopeSpec {
                editor: false,
                window: o
                    .get("window")
                    .and_then(|v| v.as_str())
                    .map(fresh_core::WindowId::from_string),
                buffer: o.get("buffer").and_then(|v| v.as_u64()),
            },
            _ => fresh_core::api::SectionScopeSpec::default(),
        };
        Ok(self
            .command_sender
            .send(PluginCommand::MountSidebarSection {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                spec,
                title,
                rows: rows.clamp(0.0, u16::MAX as f64) as u16,
                closable: flag("closable", true),
                start_blurred: flag("startBlurred", false),
                scope,
            })
            .is_ok())
    }

    /// Replace the spec of the currently-mounted floating widget panel.
    ///
    /// What the user typed into keyed fields is kept.
    #[qjs(rename = "updateFloatingWidget")]
    pub fn update_floating_widget<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        panel_id: f64,
        spec_obj: fresh_js::Value<'js>,
    ) -> fresh_js::Result<bool> {
        let json = js_to_json(&ctx, spec_obj);
        let spec = match parse_widget_spec(json) {
            Ok(s) => s,
            Err(e) => {
                tracing::error!("updateFloatingWidget: invalid spec: {}", e);
                return Ok(false);
            }
        };
        Ok(self
            .command_sender
            .send(PluginCommand::UpdateFloatingWidget {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                spec,
            })
            .is_ok())
    }

    /// Tear down the floating widget panel.
    #[qjs(rename = "unmountFloatingWidget")]
    pub fn unmount_floating_widget(&self, panel_id: f64) -> bool {
        self.command_sender
            .send(PluginCommand::UnmountFloatingWidget {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
            })
            .is_ok()
    }

    /// Control a mounted floating panel's placement / focus without
    /// re-sending its spec. `op`: "dock" (re-anchor as the left dock and
    /// focus; `arg` unused — the width is the editor's), "dock_width"
    /// (`arg` = width in columns; sticks like a drag, across resizes and
    /// launches), "center", "focus", "blur", "fullscreen" (`arg != 0` makes
    /// a centered panel cover the whole frame over the dock), "fill" (`arg != 0`
    /// makes a centered panel `heightPct` tall instead of as tall as its
    /// rows, so a list or tree with `visibleRows` omitted has a height to
    /// fill — in a box that hugs its rows it draws nothing), "frameless"
    /// (`arg != 0` draws a centered panel without its ring, title and `[×]`),
    /// "sidebar"
    /// (`arg` = requested rows; re-anchors the panel as a sidebar section
    /// under the file explorer — "dock" / "center" re-anchor it back out),
    /// "sidebar_rows" (`arg` = requested rows for a section; a divider the
    /// user has dragged wins).
    // See `PluginCommand::FloatingPanelControl`.
    #[qjs(rename = "floatingPanelControl")]
    pub fn floating_panel_control(&self, panel_id: f64, op: String, arg: f64) -> bool {
        self.command_sender
            .send(PluginCommand::FloatingPanelControl {
                plugin: self.plugin_name.clone(),
                panel_id: panel_id as u64,
                op,
                arg,
            })
            .is_ok()
    }

    #[plugin_api(section = "Processes")]
    /// Spawn a process (async, returns request_id)
    ///
    /// **No shell is involved.** `command` is executed directly, so quoting,
    /// globbing, `|`, `&&`, `>` and `$VAR` are not interpreted — pass the
    /// program and its arguments already split:
    ///
    /// ```js
    /// await editor.spawnProcess("gh", ["api", "graphql", "-f", query], repoDir);
    /// ```
    ///
    /// Wrapping the call in `/bin/sh -lc "…"` to get shell behaviour is
    /// usually a mistake: a login shell sources the user's profile, which is
    /// slow and can block outright.
    ///
    /// The child inherits the **editor's** environment, including `PATH`, so
    /// `git`, `gh` and anything else the user can run from their shell
    /// resolves by bare name — no absolute paths needed.
    ///
    /// `cwd` is the third argument; without it the child inherits the
    /// editor's working directory, which is not necessarily the workspace you
    /// meant.
    ///
    /// Optional 4th argument `stdoutTo: string` pipes the child's stdout
    /// directly into the named file instead of buffering it. The
    /// resolved `SpawnResult.stdout` is empty in that case; the bytes
    /// land on disk for `openFile` to pick up as a file-backed buffer.
    ///
    /// @deprecated Run commands on a machine instead: `editor.runOnTarget`
    /// for the active window, or `run` on the machine
    /// `editor.openMachine({ kind: "window", window })` returns for any
    /// window, so the command runs where that window's files are. Both take
    /// the same arguments, return the same killable handle, and resolve with
    /// `{ code, stdout, stderr }`. `spawnHostProcess` runs on this computer.
    #[plugin_api(async_thenable, js_name = "spawnProcess", ts_return = "SpawnResult")]
    #[qjs(rename = "_spawnProcessStart")]
    pub fn spawn_process_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        command: String,
        args: Vec<String>,
        cwd: fresh_js::function::Opt<String>,
        stdout_to: fresh_js::function::Opt<String>,
    ) -> u64 {
        let id = self.alloc_request_id();
        // Use provided cwd, or fall back to snapshot's working_dir.
        // An explicit empty string is treated the same as omitting the
        // argument — the TS declaration says `cwd?: string`, so scripts
        // that don't know a cwd can pass "" without tripping the
        // QuickJS-side `undefined → String` coercion.
        let effective_cwd = cwd.0.filter(|s| !s.is_empty()).or_else(|| {
            self.state_snapshot
                .read()
                .ok()
                .map(|s| s.working_dir.to_string_lossy().to_string())
        });
        let stdout_to_path = stdout_to
            .0
            .filter(|s| !s.is_empty())
            .map(std::path::PathBuf::from);
        tracing::info!(
            "spawn_process_start: plugin='{}', command='{}', args={:?}, cwd={:?}, stdout_to={:?}, callback_id={}",
            self.plugin_name,
            command,
            args,
            effective_cwd,
            stdout_to_path,
            id
        );
        let _ = self.command_sender.send(PluginCommand::SpawnProcess {
            callback_id: JsCallbackId::new(id),
            command,
            args,
            cwd: effective_cwd,
            stdout_to: stdout_to_path,
        });
        id
    }

    /// Spawn a process on the host regardless of the active authority.
    ///
    /// Intended for plugin internals that must run host-side work
    /// (e.g. `devcontainer up`) before installing an authority that
    /// would otherwise route the spawn elsewhere. Same calling shape
    /// as `spawnProcess`. With no `cwd`, it runs in the active window's
    /// folder — or, when that folder no longer exists, in the folder
    /// the editor itself was started in.
    ///
    /// Optional 4th argument `stderrTo: string` appends the child's stderr
    /// to the named file on this computer (created if missing) as it
    /// arrives, instead of collecting it: a log the user can watch while
    /// the process runs, after anything the plugin wrote there first.
    /// The resolved `SpawnResult.stderr` is empty in that case, unless the
    /// file could not be opened.
    #[plugin_api(
        async_thenable,
        js_name = "spawnHostProcess",
        ts_return = "SpawnResult"
    )]
    #[qjs(rename = "_spawnHostProcessStart")]
    pub fn spawn_host_process_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        command: String,
        args: Vec<String>,
        cwd: fresh_js::function::Opt<String>,
        stderr_to: fresh_js::function::Opt<String>,
    ) -> u64 {
        let id = self.alloc_request_id();
        // The default is only a convenience: the active window's folder.
        // That folder can be gone (renamed or deleted, e.g. while Fresh was
        // closed), and a spawn there fails with ENOENT before the program
        // even starts — which broke every host probe made from such a
        // window, including the Projects dialog's check of the folder the
        // user picked to repair it. This always runs on this computer, so
        // test it on the local filesystem and leave the default out when it
        // is not a folder.
        // An empty `cwd` is no `cwd`: the wrapper passes "" to reach the
        // 4th argument without one.
        let effective_cwd = cwd.0.filter(|s| !s.is_empty()).or_else(|| {
            let local = self.services.local_filesystem();
            self.state_snapshot
                .read()
                .ok()
                .map(|s| s.working_dir.clone())
                .filter(|d| local.stat(d).is_some_and(|st| st.is_dir))
                .map(|d| d.to_string_lossy().to_string())
        });
        let _ = self.command_sender.send(PluginCommand::SpawnHostProcess {
            callback_id: JsCallbackId::new(id),
            command,
            args,
            cwd: effective_cwd,
            stderr_to: stderr_to
                .0
                .filter(|s| !s.is_empty())
                .map(std::path::PathBuf::from),
        });
        id
    }

    /// Cancel a host-side process started via `spawnHostProcess`.
    /// `process_id` is the callback id the JS wrapper stashed on the
    /// handle. Returns `false` only when the command channel is dead
    /// (editor tearing down). Unknown ids no-op on the editor side —
    /// see `PluginCommand::KillHostProcess` in fresh-core/api.rs.
    ///
    /// Exposed on the JS side as `editor._killHostProcess`; the
    /// public API is `handle.kill()` from the `spawnHostProcess`
    /// wrapper.
    #[plugin_api(js_name = "_killHostProcess")]
    #[qjs(rename = "_killHostProcess")]
    pub fn kill_host_process(&self, process_id: u64) -> bool {
        self.command_sender
            .send(PluginCommand::KillHostProcess { process_id })
            .is_ok()
    }

    #[plugin_api(section = "Remote & Authority")]
    /// Run the active window's programs (its processes, terminals and
    /// language servers) as an opaque payload says, such as in a container.
    /// Its open files stay as they are. A window on another machine is not
    /// changed.
    ///
    /// The payload is a JS object describing filesystem + spawner +
    /// terminal wrapper + display label. The canonical schema lives in
    /// the `AuthorityPayload` type in `fresh-editor`; plugins should
    /// hand-build objects that match it. Fire-and-forget: returns before the
    /// authority is live and reloads nothing, so follow-up work belongs in an
    /// `authority_changed` handler.
    #[plugin_api(js_name = "setAuthority")]
    pub fn set_authority(
        &self,
        ctx: fresh_js::Ctx<'_>,
        #[plugin_api(ts_type = "AuthorityPayload")] payload: fresh_js::Value<'_>,
    ) -> bool {
        let json = js_to_json(&ctx, payload);
        let _ = self
            .command_sender
            .send(PluginCommand::SetAuthority { payload: json });
        true
    }

    /// Leave where the active window's programs run, or its machine: a window
    /// on this computer has its programs run here again, and one on another
    /// machine closes, for one on this computer. Fire-and-forget, as
    /// `setAuthority`.
    #[plugin_api(js_name = "clearAuthority")]
    pub fn clear_authority(&self) {
        let _ = self.command_sender.send(PluginCommand::ClearAuthority);
    }

    /// Attach to a remote agent that needs a live connection (an SSH host or a
    /// `kubectl exec` agent in a Kubernetes pod). The connect is asynchronous —
    /// the editor spawns the carrier, bootstraps the agent and builds the
    /// session in the background — and this returns a promise that settles on
    /// the real outcome:
    ///
    ///   * resolves once the session (always a window of its own) is fully
    ///     constructed, so a caller can keep its dialog open until there is a
    ///     real session to show;
    ///   * rejects with the failure reason (e.g. ssh "Could not resolve
    ///     hostname") if the connect or window creation fails — in which case
    ///     no window is created and the editor stays on its current authority.
    ///
    /// The payload schema (`RemoteAgentSpec`) lives in `fresh-editor`;
    /// plugins hand-build an object matching it.
    #[plugin_api(async_promise, js_name = "attachRemoteAgent", ts_return = "void")]
    #[qjs(rename = "_attachRemoteAgentStart")]
    pub fn attach_remote_agent(
        &self,
        ctx: fresh_js::Ctx<'_>,
        #[plugin_api(ts_type = "RemoteAgentSpec")] payload: fresh_js::Value<'_>,
    ) -> u64 {
        let json = js_to_json(&ctx, payload);
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::AttachRemoteAgent {
            payload: json,
            request_id: id,
        });
        id
    }

    /// Cancel any in-flight `attachRemoteAgent` connect — the New-Session
    /// dialog's Cancel. The pending promise rejects with "cancelled" and the
    /// background connect's late result is discarded, so no window is built.
    /// A no-op when nothing is connecting.
    #[plugin_api(js_name = "cancelRemoteAgent")]
    pub fn cancel_remote_agent(&self) {
        let _ = self.command_sender.send(PluginCommand::CancelRemoteAttach);
    }

    #[plugin_api(section = "Environment")]
    /// Activate an environment: set the live env recipe (`snippet` run in
    /// `dir`). Applied to every spawn, re-evaluated on demand — no restart.
    /// Honored only when the workspace is Trusted.
    #[plugin_api(js_name = "setEnv")]
    pub fn set_env(&self, snippet: String, dir: Option<String>) {
        let _ = self
            .command_sender
            .send(PluginCommand::SetEnv { snippet, dir });
    }

    /// Deactivate the environment — spawns return to the inherited env.
    #[plugin_api(js_name = "clearEnv")]
    pub fn clear_env(&self) {
        let _ = self.command_sender.send(PluginCommand::ClearEnv);
    }

    #[plugin_api(section = "Remote & Authority")]
    /// Override the Remote Indicator's displayed state. Plugins call
    /// this to surface lifecycle transitions that the authority layer
    /// doesn't know about yet — "Connecting" while `devcontainer up`
    /// runs, "FailedAttach" after a non-zero exit, etc.
    ///
    /// Accepts a tagged JS object:
    /// ```ts
    /// editor.setRemoteIndicatorState({ kind: "connecting", label: "Building" });
    /// editor.setRemoteIndicatorState({ kind: "failed_attach", error: "exit 1" });
    /// editor.setRemoteIndicatorState({ kind: "connected", label: "Container:abc" });
    /// editor.setRemoteIndicatorState({ kind: "local" });
    /// ```
    ///
    /// The override sticks until replaced or cleared via
    /// `clearRemoteIndicatorState`. It survives an authority change but not a
    /// relaunch.
    #[plugin_api(js_name = "setRemoteIndicatorState")]
    pub fn set_remote_indicator_state(
        &self,
        ctx: fresh_js::Ctx<'_>,
        #[plugin_api(ts_type = "RemoteIndicatorStatePayload")] state: fresh_js::Value<'_>,
    ) -> bool {
        let json = js_to_json(&ctx, state);
        let _ = self
            .command_sender
            .send(PluginCommand::SetRemoteIndicatorState { state: json });
        true
    }

    /// Drop any active Remote Indicator override. Safe to call even
    /// without a prior `setRemoteIndicatorState`.
    #[plugin_api(js_name = "clearRemoteIndicatorState")]
    pub fn clear_remote_indicator_state(&self) {
        let _ = self
            .command_sender
            .send(PluginCommand::ClearRemoteIndicatorState);
    }

    #[plugin_api(section = "Network")]
    /// Fetch a URL over HTTP(S) and stream the response body into `target_path`.
    ///
    /// Resolves with a `SpawnResult`-shaped value: `exit_code` is `0` on a
    /// 2xx response (file written), the HTTP status code on non-2xx
    /// (target file untouched), and `-1` on transport errors. `stderr`
    /// carries an error message in the non-success cases; `stdout` is
    /// always empty.
    ///
    /// This uses the editor's built-in HTTP client (`ureq`), so plugins
    /// don't need `curl`/`wget` on PATH.
    ///
    /// `headers` are extra request headers (`{ "Authorization": "Bearer …" }`).
    /// They travel in the request only: never logged, never on a command line,
    /// which is why a credential goes here rather than through `curl -H`.
    /// Non-string values are ignored.
    #[plugin_api(async_thenable, js_name = "httpFetch", ts_return = "SpawnResult")]
    #[qjs(rename = "_httpFetchStart")]
    pub fn http_fetch_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        url: String,
        target_path: String,
        #[plugin_api(ts_type = "Record<string, string> | null")] headers: fresh_js::function::Opt<
            fresh_js::Value<'js>,
        >,
    ) -> u64 {
        let id = self.alloc_request_id();
        let headers: Vec<(String, String)> = match headers.0 {
            Some(v) if !v.is_null() && !v.is_undefined() => match js_to_json(&ctx, v) {
                serde_json::Value::Object(map) => map
                    .into_iter()
                    .filter_map(|(k, v)| match v {
                        serde_json::Value::String(s) => Some((k, s)),
                        _ => None,
                    })
                    .collect(),
                _ => Vec::new(),
            },
            _ => Vec::new(),
        };
        // Header names only: values may be credentials.
        tracing::info!(
            "http_fetch_start: plugin='{}', url='{}', target='{}', headers={:?}, callback_id={}",
            self.plugin_name,
            url,
            target_path,
            headers.iter().map(|(k, _)| k.as_str()).collect::<Vec<_>>(),
            id
        );
        let _ = self.command_sender.send(PluginCommand::HttpFetch {
            url,
            target_path: std::path::PathBuf::from(target_path),
            headers,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    #[plugin_api(section = "Processes")]
    /// Wait for a process to complete and get its result (async)
    #[plugin_api(async_promise, js_name = "spawnProcessWait", ts_return = "SpawnResult")]
    #[qjs(rename = "_spawnProcessWaitStart")]
    pub fn spawn_process_wait_start(&self, _ctx: fresh_js::Ctx<'_>, process_id: u64) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::SpawnProcessWait {
            process_id,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    #[plugin_api(section = "Buffer Queries")]
    /// Read buffer text.
    ///
    /// `getBufferText(id)` returns the **whole buffer** — the common case,
    /// and the one that used to require reading `length` from
    /// `getBufferInfo` and passing it back. `getBufferText(id, start, end)`
    /// still reads a byte range, so existing callers are unaffected.
    ///
    /// Byte offsets, not character or line offsets.
    #[plugin_api(async_promise, js_name = "getBufferText", ts_return = "string")]
    #[qjs(rename = "_getBufferTextStart")]
    pub fn get_buffer_text_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        buffer_id: u32,
        start: fresh_js::function::Opt<u32>,
        end: fresh_js::function::Opt<u32>,
    ) -> u64 {
        let id = self.alloc_request_id();
        // No end offset means "to the end of the buffer": resolve it from the
        // snapshot so the caller doesn't have to make that round trip itself.
        let buffer_len = || {
            self.state_snapshot
                .read()
                .ok()
                .and_then(|s| {
                    s.buffers
                        .get(&BufferId(buffer_id as usize))
                        .map(|b| b.length)
                })
                .unwrap_or(usize::MAX)
        };
        let _ = self.command_sender.send(PluginCommand::GetBufferText {
            buffer_id: BufferId(buffer_id as usize),
            start: start.0.unwrap_or(0) as usize,
            end: end.0.map(|e| e as usize).unwrap_or_else(buffer_len),
            request_id: id,
        });
        id
    }

    #[plugin_api(section = "Diff Baselines")]
    /// Register a diff baseline for a buffer (async). `kind` is one of
    /// "saved" | "disk" | "gitRef" | "gitIndex"; `gitRef` carries the ref
    /// for kind "gitRef". Resolves with the baseline id once the
    /// reference content is loaded host-side — no file content ever
    /// crosses the plugin bridge. Baselines are dropped automatically
    /// when their buffer closes, or explicitly via
    /// `releaseDiffBaseline`.
    #[plugin_api(async_promise, js_name = "registerDiffBaseline", ts_return = "number")]
    #[qjs(rename = "_registerDiffBaselineStart")]
    pub fn register_diff_baseline_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        buffer_id: u32,
        kind: String,
        git_ref: Option<String>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::RegisterDiffBaseline {
                buffer_id: BufferId(buffer_id as usize),
                kind,
                git_ref,
                callback_id: JsCallbackId::new(id),
            });
        id
    }

    /// Diff a buffer's live content against a registered baseline
    /// (async). Resolves with a `DiffBaselineResult`; check its
    /// `revision` against the buffer's current version before anchoring
    /// decorations on the hunks.
    #[plugin_api(
        async_promise,
        js_name = "diffAgainstBaseline",
        ts_return = "DiffBaselineResult"
    )]
    #[qjs(rename = "_diffAgainstBaselineStart")]
    pub fn diff_against_baseline_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        buffer_id: u32,
        baseline_id: u64,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::DiffAgainstBaseline {
                buffer_id: BufferId(buffer_id as usize),
                baseline_id,
                callback_id: JsCallbackId::new(id),
            });
        id
    }

    /// Diff two registered baselines against each other (async) — e.g.
    /// disk vs HEAD, the git-gutter comparison. Resolves with a
    /// `DiffBaselineResult` whose `revision` is 0.
    #[plugin_api(
        async_promise,
        js_name = "diffBaselinePair",
        ts_return = "DiffBaselineResult"
    )]
    #[qjs(rename = "_diffBaselinePairStart")]
    pub fn diff_baseline_pair_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        old_baseline_id: u64,
        new_baseline_id: u64,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::DiffBaselinePair {
            old_baseline_id,
            new_baseline_id,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Line diff of two live buffers, measured in their own bytes (async):
    /// each hunk's byte range on both sides, each changed line's text
    /// range, and the part of a paired line that differs from its
    /// counterpart. The texts never cross into the plugin — use this
    /// instead of `getBufferText` + `computeLineDiff` when the offsets will
    /// be used to decorate or edit the buffers.
    ///
    /// Rejects when either buffer is binary or in large-file mode.
    #[plugin_api(async_promise, js_name = "compareBuffers", ts_return = "CompareResult")]
    #[qjs(rename = "_compareBuffersStart")]
    pub fn compare_buffers_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        left_id: u32,
        right_id: u32,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::CompareBuffers {
            left_id: BufferId(left_id as usize),
            right_id: BufferId(right_id as usize),
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Shape paragraphs of styled text in this computer's fonts, for a page
    /// the plugin lays out itself (async): each paragraph cut where its
    /// lines may break, each piece shaped into glyphs (in the first of its
    /// style's families that has them, else another installed font that
    /// has), with the white space after it, its direction level, and where
    /// its words may be hyphenated. The paragraph's runs name their fonts
    /// by index into `fonts`, which `typesetRender` draws with; with
    /// `images`, their sizes in pixels too.
    ///
    /// The fonts are listed on the first call, off the editor's thread.
    /// Rejects in a build without the typesetter (`typesetFonts` says
    /// whether there is one).
    /// @param request - The styles, paragraphs and images to measure
    #[plugin_api(
        async_promise,
        js_name = "typesetMeasure",
        ts_return = "TypesetMeasureResult"
    )]
    #[qjs(rename = "_typesetMeasureStart")]
    pub fn typeset_measure_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "TypesetMeasureRequest")] request: fresh_js::Value<'js>,
    ) -> fresh_js::Result<u64> {
        let request = js_to_json(&ctx, request);
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::TypesetMeasure {
            request,
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    /// Write pages laid out with `typesetMeasure`'s runs (async): as a PDF,
    /// returned base64 (with `pdf`), its fonts embedded with only the glyphs
    /// used, its text copying out as it reads, its links, outline, title and
    /// language; and with `preview`, one page drawn as a PNG to a file on
    /// this computer, from the same items, for a preview.
    ///
    /// Rejects when a page names no font `typesetMeasure` gave, and in a
    /// build without the typesetter.
    ///
    /// @param request - The pages, and what to make of them
    #[plugin_api(
        async_promise,
        js_name = "typesetRender",
        ts_return = "TypesetRenderResult"
    )]
    #[qjs(rename = "_typesetRenderStart")]
    pub fn typeset_render_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        #[plugin_api(ts_type = "TypesetRenderRequest")] request: fresh_js::Value<'js>,
    ) -> fresh_js::Result<u64> {
        let request = js_to_json(&ctx, request);
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::TypesetRender {
            request,
            callback_id: JsCallbackId::new(id),
        });
        Ok(id)
    }

    /// The font families the typesetter can set text in (async): those
    /// installed on this computer and those in Fresh's own font folder
    /// (`dir`, in the config folder), by name, sorted. A font file put
    /// there, or a `font` package installed (`installScratch(token,
    /// "font", name, "")`, which lands in `dir/packages/<name>`), is found
    /// on the next call. `typesetter` is false in a build without the
    /// typesetter (no families then, and `typesetMeasure` and
    /// `typesetRender` reject).
    #[plugin_api(async_promise, js_name = "typesetFonts", ts_return = "TypesetFontList")]
    #[qjs(rename = "_typesetFontsStart")]
    pub fn typeset_fonts_start(&self) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::TypesetFonts {
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Replace the bytes `start..end` of a buffer with `text`, as one edit
    /// and one undo step (async). Resolves `true` once applied; `false`,
    /// leaving the buffer as it was, when it is read-only or binary or the
    /// range is outside it.
    ///
    /// `expectedVersion` (a `leftVersion` / `rightVersion` from
    /// `compareBuffers`) makes the edit conditional: if the buffer has
    /// changed since, the offsets may name other text, so nothing is done
    /// and it resolves `false`.
    ///
    /// `deleteRange` followed by `insertText` is two edits, so undoing it
    /// stops half way.
    #[plugin_api(async_promise, js_name = "replaceRange", ts_return = "boolean")]
    #[qjs(rename = "_replaceRangeStart")]
    pub fn replace_range_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        buffer_id: u32,
        start: u32,
        end: u32,
        text: String,
        expected_version: fresh_js::function::Opt<u64>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ReplaceRange {
            buffer_id: BufferId(buffer_id as usize),
            start: start as usize,
            end: end as usize,
            text,
            expected_version: expected_version.0,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Fetch baseline lines for `(startLine, count)` ranges in one
    /// batched call (async). Lines come back without trailing newlines,
    /// grouped per requested range — fetch only the old-side lines a
    /// diff view actually renders.
    #[plugin_api(async_promise, js_name = "getBaselineLines", ts_return = "string[][]")]
    #[qjs(rename = "_getBaselineLinesStart")]
    pub fn get_baseline_lines_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        baseline_id: u64,
        ranges: Vec<Vec<u32>>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let ranges: Vec<(u32, u32)> = ranges
            .into_iter()
            .filter_map(|r| match r.as_slice() {
                [start, count] => Some((*start, *count)),
                _ => None,
            })
            .collect();
        let _ = self.command_sender.send(PluginCommand::GetBaselineLines {
            baseline_id,
            ranges,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Reload a baseline's reference content (async; call after a HEAD
    /// move or an external write). Resolves once the fresh content is
    /// serving.
    #[plugin_api(async_promise, js_name = "refreshDiffBaseline", ts_return = "void")]
    #[qjs(rename = "_refreshDiffBaselineStart")]
    pub fn refresh_diff_baseline_start(&self, _ctx: fresh_js::Ctx<'_>, baseline_id: u64) -> u64 {
        let id = self.alloc_request_id();
        let _ = self
            .command_sender
            .send(PluginCommand::RefreshDiffBaseline {
                baseline_id,
                callback_id: JsCallbackId::new(id),
            });
        id
    }

    /// Drop a registered diff baseline.
    pub fn release_diff_baseline(&self, baseline_id: u64) {
        let _ = self
            .command_sender
            .send(PluginCommand::ReleaseDiffBaseline { baseline_id });
    }

    #[plugin_api(section = "Timers")]
    /// Run `handlerName` every `intervalMs` milliseconds until cancelled.
    /// Returns a timer id for `clearInterval`.
    ///
    /// The alternative — a detached `while (alive) { await editor.delay(ms);
    /// … }` loop — does work, and the bundled dashboard plugin uses one. But
    /// it puts three obligations on you that a timer discharges for free:
    ///
    /// 1. **A throw anywhere in the loop body ends it, silently.** The loop
    ///    is a detached async function, so the rejection has nowhere to
    ///    surface; the panel simply stops updating, with nothing in the log
    ///    pointing at why. Every `await` inside must be individually
    ///    guarded. A timer handler's throw is caught and logged by the host,
    ///    and the *next* tick still fires.
    /// 2. **You must cancel it yourself.** A loop keeps running after its
    ///    plugin is unloaded or reloaded until its own guard notices, so it
    ///    needs a liveness check that survives a reload — an identity check
    ///    (`myBufferId === currentBufferId`), not a boolean, or a reopened
    ///    panel ends up with two loops. Timers are cancelled on unload.
    /// 3. **The first iteration is one period late** unless you also do the
    ///    work once before entering the loop.
    ///
    /// A loop is still the better shape when each iteration's decision
    /// depends on the last one's result, or when you want a single ticker
    /// driving many items on their own schedules (again: see dashboard.ts,
    /// which ticks at 1s and re-runs a section only once its own TTL has
    /// expired, so cost scales with the sum of the sections' rates rather
    /// than tick-rate × section-count).
    ///
    /// The handler is named, not passed as a function, for the same reason
    /// `registerCommand` takes a name: the host invokes it by looking it up
    /// on `globalThis`. Declare it with `registerHandler("myTick", fn)`.
    ///
    /// The handler may be `async`; a fire is not awaited, and a slow handler
    /// does not delay the editor. Ticks are *not* queued — if a fire is
    /// still outstanding when the next is due, the next simply happens, so
    /// guard re-entrancy yourself (`if (inFlight) return;`) when a tick can
    /// outlast its period.
    ///
    /// Timers are cancelled automatically when the owning plugin is unloaded
    /// or reloaded, so a hot-reload during development does not leave the
    /// previous copy ticking alongside the new one.
    ///
    /// `intervalMs` is clamped to a floor (see `MIN_PLUGIN_TIMER_MS` in the
    /// host) so a `0` cannot spin the editor.
    #[plugin_api(js_name = "setInterval", ts_return = "number")]
    pub fn set_interval(&self, interval_ms: u64, handler_name: String) -> u64 {
        self.register_timer(interval_ms, handler_name, true)
    }

    /// Run `handlerName` once, `delayMs` from now. Returns a timer id, so a
    /// pending one-shot can still be cancelled with `clearInterval`.
    ///
    /// Same contract as `setInterval` — named handler, host-driven, cancelled
    /// on plugin unload. Use it when the continuation should happen whether
    /// or not the code that scheduled it is still around; use
    /// `await editor.delay(ms)` when you are pausing work you are already
    /// inside of and want to keep the local variables.
    #[plugin_api(js_name = "setTimeout", ts_return = "number")]
    pub fn set_timeout(&self, delay_ms: u64, handler_name: String) -> u64 {
        self.register_timer(delay_ms, handler_name, false)
    }

    /// Cancel a timer from `setInterval` / `setTimeout`.
    ///
    /// Returns `false` when this plugin holds no live timer under that id —
    /// which covers a typo, a double-cancel, and a one-shot that has already
    /// fired. None of those is an error, so none throws.
    ///
    /// Only your own timers are cancellable: ids come from a counter shared
    /// across plugins, so accepting an arbitrary id would let one plugin stop
    /// another's refresh.
    #[plugin_api(js_name = "clearInterval", ts_return = "boolean")]
    pub fn clear_interval(&self, timer_id: u64) -> bool {
        let owned = {
            let mut tracked = self.plugin_tracked_state.borrow_mut();
            match tracked.get_mut(&self.plugin_name) {
                Some(state) => {
                    let before = state.timer_ids.len();
                    state.timer_ids.retain(|id| *id != timer_id);
                    state.timer_ids.len() != before
                }
                None => false,
            }
        };
        if !owned {
            return false;
        }
        self.command_sender
            .send(PluginCommand::ClearPluginTimer { timer_id })
            .is_ok()
    }

    /// Shared body of `setInterval` / `setTimeout`: mint an id, record it
    /// against the plugin so unload can cancel it, and tell the host.
    #[plugin_api(skip)]
    #[qjs(skip)]
    fn register_timer(&self, interval_ms: u64, handler_name: String, repeat: bool) -> u64 {
        let timer_id = self.alloc_animation_id();
        // Same bookkeeping `registerCommand` does, and for the same reason:
        // a fire arrives from the host as a bare handler name, and this map
        // is what tells the runtime *which realm* to look that name up in.
        // Without it the lookup falls back to the main context, where a
        // plugin's own function does not exist.
        self.registered_actions.borrow_mut().insert(
            handler_name.clone(),
            PluginHandler {
                plugin_name: self.plugin_name.clone(),
                handler_name: handler_name.clone(),
            },
        );
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .timer_ids
            .push(timer_id);
        let _ = self.command_sender.send(PluginCommand::SetPluginTimer {
            timer_id,
            plugin_name: self.plugin_name.clone(),
            handler_name,
            interval_ms,
            repeat,
        });
        timer_id
    }

    /// Delay/sleep (async, returns request_id)
    ///
    /// Resolves after `durationMs`. Two things it is very good at:
    ///
    /// - a pause inside work you are already inside of — a debounce, a retry
    ///   backoff, a settle before reading state back;
    /// - a **timeout**, by racing it against the real work:
    ///   ```js
    ///   const timedOut = Symbol("timeout");
    ///   const outcome = await Promise.race([
    ///       doTheWork().then(() => "ok"),
    ///       editor.delay(8000).then(() => timedOut),
    ///   ]);
    ///   ```
    ///   which is how the bundled dashboard stops one slow section from
    ///   stalling the panel.
    ///
    /// For a *periodic background* task, weigh it against
    /// `editor.setInterval(ms, "handlerName")`. A detached
    /// `while (…) { await editor.delay(ms); … }` loop works, but it dies
    /// silently on the first unguarded throw, is not cancelled when the
    /// plugin unloads, and does its first iteration one period late — see
    /// `setInterval` for when each shape is the right one.
    ///
    /// Note the loop keeps running after the plugin that created it is
    /// unloaded or reloaded, until its own guard notices. Gate it on an
    /// identity (`myBufferId === currentBufferId`) rather than a boolean, or
    /// reloading leaves two loops racing.
    ///
    /// @param durationMs - Number of milliseconds to delay
    #[plugin_api(async_promise, js_name = "delay", ts_return = "void")]
    #[qjs(rename = "_delayStart")]
    pub fn delay_start(&self, _ctx: fresh_js::Ctx<'_>, duration_ms: u64) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::Delay {
            callback_id: JsCallbackId::new(id),
            duration_ms,
        });
        id
    }

    #[plugin_api(section = "Search & Replace")]
    /// Project-wide grep search (async)
    /// Searches the project's files by Quick Open's rules, with hidden and
    /// gitignored files left out whatever the explorer shows: in a git
    /// repository, what `git ls-files --cached --others --exclude-standard`
    /// reports (so .gitignore is respected) plus the files of submodules and
    /// nested repositories; otherwise every non-hidden file outside `.git`,
    /// `node_modules`, `target` and similar directories. Either way, files
    /// matched by `file_explorer.custom_ignore_patterns` are left out.
    /// Open buffers with dirty edits are searched in-memory.
    #[plugin_api(async_promise, js_name = "grepProject", ts_return = "GrepMatch[]")]
    #[qjs(rename = "_grepProjectStart")]
    pub fn grep_project_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        pattern: String,
        fixed_string: Option<bool>,
        case_sensitive: Option<bool>,
        max_results: Option<u32>,
        whole_words: Option<bool>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::GrepProject {
            plugin_name: self.plugin_name.clone(),
            pattern,
            fixed_string: fixed_string.unwrap_or(true),
            case_sensitive: case_sensitive.unwrap_or(true),
            max_results: max_results.unwrap_or(200) as usize,
            whole_words: whole_words.unwrap_or(false),
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Begin a streaming project-wide search and return a `SearchHandle`.
    /// The producer (host) writes matches at full speed into shared state;
    /// the consumer drains via `handle.take()` at its own cadence. Call
    /// `handle.cancel()` to abort. Searches the same files as `grepProject`,
    /// or with `bufferId` only that buffer, as it is.
    #[plugin_api(
        js_name = "beginSearch",
        ts_raw = "beginSearch(pattern: string, opts?: { fixedString?: boolean; caseSensitive?: boolean; maxResults?: number; wholeWords?: boolean; sourceBufferId?: number; fileGlob?: string; bufferId?: number }): SearchHandle"
    )]
    // The argument list is the JS-facing binding (see the `ts_raw`
    // signature above): rquickjs maps each parameter positionally to the
    // `beginSearch(...)` call, so it can't be collapsed into a params
    // struct without changing the plugin API.
    #[allow(clippy::too_many_arguments)]
    #[qjs(rename = "_beginSearch")]
    pub fn begin_search(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        pattern: String,
        fixed_string: bool,
        case_sensitive: bool,
        max_results: u32,
        whole_words: bool,
        source_buffer_id: u32,
        file_glob: String,
        buffer_id: u32,
    ) -> u64 {
        let id = self.alloc_request_id();
        // Register the shared state before sending the command so the
        // editor's task always sees an entry on lookup.
        let entry = Arc::new(SearchHandleState::new());
        if let Ok(mut map) = self.search_handles.lock() {
            map.insert(id, entry);
        }
        let _ = self.command_sender.send(PluginCommand::BeginSearch {
            pattern,
            fixed_string,
            case_sensitive,
            max_results: max_results as usize,
            whole_words,
            file_glob,
            source_buffer_id: source_buffer_id as usize,
            buffer_id: buffer_id as usize,
            handle_id: id,
        });
        id
    }

    /// Search one buffer as it is now, unsaved edits included, with the
    /// editor's own search — the one Ctrl+F and `beginSearch` use. Resolves
    /// with its matches in order: each with its byte offset and length, its
    /// 1-based line and byte column, and the text of its line. `bufferId` 0
    /// is the active buffer; a buffer of any window (`listBuffers(windowId)`)
    /// can be searched. Every match is found unless `maxResults` is
    /// given; `fixedString` and `caseSensitive` default to true. `cancel()`
    /// stops it, resolving with no matches.
    #[plugin_api(
        js_name = "searchBuffer",
        ts_raw = "searchBuffer(bufferId: number, pattern: string, opts?: { fixedString?: boolean; caseSensitive?: boolean; wholeWords?: boolean; maxResults?: number }): Promise<GrepMatch[]> & { cancel(): void }"
    )]
    // A `beginSearch` of one buffer; the JS wrapper (`editor.searchBuffer`
    // below) drains its handle into the promise.
    #[allow(clippy::too_many_arguments)]
    #[qjs(rename = "_searchBuffer")]
    pub fn search_buffer(
        &self,
        ctx: fresh_js::Ctx<'_>,
        buffer_id: u32,
        pattern: String,
        fixed_string: bool,
        case_sensitive: bool,
        whole_words: bool,
        max_results: u32,
    ) -> u64 {
        self.begin_search(
            ctx,
            pattern,
            fixed_string,
            case_sensitive,
            max_results,
            whole_words,
            0,
            String::new(),
            buffer_id,
        )
    }

    /// Drain pending matches for a search handle. Returns the matches that
    /// have arrived since the previous call plus terminal-state flags.
    /// After `done` is observed, the handle entry is removed from the
    /// registry.
    #[plugin_api(ts_return = "SearchTakeResult")]
    #[qjs(rename = "_searchHandleTake")]
    pub fn search_handle_take<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        handle_id: u64,
    ) -> fresh_js::Result<Value<'js>> {
        let entry = self
            .search_handles
            .lock()
            .ok()
            .and_then(|m| m.get(&handle_id).cloned());
        let result = match entry {
            Some(handle) => {
                // Drain under the lock — O(1) `mem::take` of the pending vec.
                let mut state = match handle.state.lock() {
                    Ok(s) => s,
                    Err(poisoned) => poisoned.into_inner(),
                };
                let matches = std::mem::take(&mut state.pending);
                let snapshot = SearchTakeResult {
                    matches,
                    done: state.done,
                    total_seen: state.total_seen,
                    truncated: state.truncated,
                    error: state.error.clone(),
                };
                let done = snapshot.done;
                drop(state);
                if done {
                    if let Ok(mut map) = self.search_handles.lock() {
                        map.remove(&handle_id);
                    }
                }
                snapshot
            }
            None => SearchTakeResult {
                matches: Vec::new(),
                done: true,
                total_seen: 0,
                truncated: false,
                error: None,
            },
        };
        fresh_js::serde::to_value(ctx, &result)
            .map_err(|e| fresh_js::Error::new_from_js_message("serialize", "", &e.to_string()))
    }

    /// Cancel a streaming search. Idempotent and safe to call after the
    /// handle has been removed from the registry.
    #[qjs(rename = "_searchHandleCancel")]
    pub fn search_handle_cancel(&self, handle_id: u64) {
        if let Ok(map) = self.search_handles.lock() {
            if let Some(entry) = map.get(&handle_id) {
                entry
                    .cancel
                    .store(true, std::sync::atomic::Ordering::Relaxed);
            }
        }
    }

    /// Replace matches in a file's buffer (async)
    /// Opens the file if not already in a buffer, applies edits via the buffer model,
    /// and saves. All edits are grouped as a single undo action.
    ///
    /// Pass `regex` — the search the matches came from — to treat
    /// `replacement` as a template: `$1`, `${name}` and `\n` are expanded
    /// per match. Without it, `replacement` is written as is.
    #[plugin_api(
        async_promise,
        js_name = "replaceInFile",
        ts_raw = "replaceInFile(filePath: string, matches: number[][], replacement: string, bufferId?: number, regex?: { pattern: string; caseSensitive?: boolean; wholeWords?: boolean }): Promise<ReplaceResult>"
    )]
    // Positional: the JS wrapper unpacks the `regex` object into the
    // trailing three arguments (see `editor.replaceInFile` below).
    #[allow(clippy::too_many_arguments)]
    #[qjs(rename = "_replaceInFileStart")]
    pub fn replace_in_file_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        file_path: String,
        matches: Vec<Vec<u32>>,
        replacement: String,
        buffer_id: fresh_js::function::Opt<u32>,
        regex_pattern: fresh_js::function::Opt<String>,
        case_sensitive: fresh_js::function::Opt<bool>,
        whole_words: fresh_js::function::Opt<bool>,
    ) -> u64 {
        let id = self.alloc_request_id();
        // Convert [[offset, length], ...] to Vec<(usize, usize)>
        let match_pairs: Vec<(usize, usize)> = matches
            .iter()
            .map(|m| (m[0] as usize, m[1] as usize))
            .collect();
        let regex = regex_pattern
            .0
            .map(|pattern| fresh_core::api::ReplaceRegex {
                pattern,
                case_sensitive: case_sensitive.0.unwrap_or(true),
                whole_words: whole_words.0.unwrap_or(false),
            });
        let _ = self.command_sender.send(PluginCommand::ReplaceInBuffer {
            file_path: PathBuf::from(file_path),
            buffer_id: buffer_id.0.unwrap_or(0) as usize,
            matches: match_pairs,
            replacement,
            regex,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    #[plugin_api(section = "Languages & LSP")]
    /// Send LSP request (async, returns request_id)
    ///
    /// Sends an arbitrary LSP request and resolves with the raw JSON response.
    ///
    /// @param language - Language ID (e.g., "cpp")
    /// @param method - Full LSP method (e.g., "textDocument/switchSourceHeader")
    /// @param params - Request payload, or null for none
    #[plugin_api(async_promise, js_name = "sendLspRequest", ts_return = "unknown")]
    #[qjs(rename = "_sendLspRequestStart")]
    pub fn send_lsp_request_start<'js>(
        &self,
        ctx: fresh_js::Ctx<'js>,
        language: String,
        method: String,
        params: Option<fresh_js::Object<'js>>,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();
        // Convert params object to serde_json::Value
        let params_json: Option<serde_json::Value> = params.map(|obj| {
            let val = obj.into_value();
            js_to_json(&ctx, val)
        });
        let _ = self.command_sender.send(PluginCommand::SendLspRequest {
            request_id: id,
            language,
            method,
            params: params_json,
        });
        Ok(id)
    }

    #[plugin_api(section = "Processes")]
    /// Spawn a background process (async, returns request_id which is also process_id)
    ///
    /// Unlike `spawnProcess`, which waits for completion, this starts a process
    /// in the background and returns immediately with a handle. Its
    /// `processId` identifies the process; it is the same id that
    /// `onProcessStdout` / `onProcessStderr` payloads carry. The handle is also
    /// a promise that settles with the `BackgroundProcessResult` once the
    /// process exits. Use `handle.kill()` or `killProcess(id)` to terminate the
    /// process later; the promise then settles with `exit_code` -1. Use
    /// `isProcessRunning(id)` to check if it is still running.
    ///
    /// ```ts
    /// const proc = editor.spawnBackgroundProcess("asciinema", ["rec", "output.cast"]);
    /// // Later...
    /// if (editor.isProcessRunning(proc.processId)) {
    ///   await proc.kill(); // or editor.killProcess(proc.processId)
    /// }
    /// ```
    ///
    /// @param command - Program name (searched in PATH) or absolute path
    /// @param args - Command arguments (each array element is one argument)
    /// @param cwd - Working directory; omit it (or pass "") to use the editor's working directory
    /// @param stdin - Give the process a stdin to write to with `writeProcessStdin`, for a
    /// server that reads requests (a language server); otherwise it reads nothing
    #[plugin_api(
        async_thenable,
        js_name = "spawnBackgroundProcess",
        ts_return = "BackgroundProcessResult"
    )]
    #[qjs(rename = "_spawnBackgroundProcessStart")]
    pub fn spawn_background_process_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        command: String,
        args: Vec<String>,
        cwd: fresh_js::function::Opt<String>,
        stdin: fresh_js::function::Opt<bool>,
    ) -> u64 {
        let id = self.alloc_request_id();
        // Use id as process_id for simplicity
        let process_id = id;
        // Track process ID for cleanup on unload
        self.plugin_tracked_state
            .borrow_mut()
            .entry(self.plugin_name.clone())
            .or_default()
            .background_process_ids
            .push(process_id);
        // Match `spawn_process_start`: empty-string cwd == omitted.
        let _ = self
            .command_sender
            .send(PluginCommand::SpawnBackgroundProcess {
                process_id,
                command,
                args,
                cwd: cwd.0.filter(|s| !s.is_empty()),
                stdin: stdin.0.unwrap_or(false),
                callback_id: JsCallbackId::new(id),
            });
        id
    }

    /// Kill a background process
    pub fn kill_background_process(&self, process_id: u64) -> bool {
        forget_background_process(&self.plugin_tracked_state, process_id);
        self.command_sender
            .send(PluginCommand::KillBackgroundProcess { process_id })
            .is_ok()
    }

    /// Write `data` to the stdin of a background process spawned with
    /// `stdin` set, in the order written. Returns false when it could not be
    /// queued; data for a process without a stdin, or one that has exited, is
    /// dropped.
    ///
    /// @param processId - `processId` of a spawnBackgroundProcess handle
    /// @param data - Text to write, as UTF-8
    pub fn write_process_stdin(&self, process_id: u64, data: String) -> bool {
        self.command_sender
            .send(PluginCommand::WriteBackgroundProcessStdin { process_id, data })
            .is_ok()
    }

    #[plugin_api(section = "Terminals")]
    /// Create a new terminal in a split (async, returns TerminalResult)
    ///
    /// The `TerminalResult` holds the buffer, terminal and split IDs.
    ///
    /// When `opts.windowId` is set, the terminal attaches to that session's
    /// stashed split tree without diving into it. The user's current view stays
    /// put, and the terminal becomes visible only when the user dives into the
    /// named session. This is how Orchestrator spawns agents into background
    /// worktrees without disturbing the foreground session.
    #[plugin_api(
        async_promise,
        js_name = "createTerminal",
        ts_return = "TerminalResult"
    )]
    #[qjs(rename = "_createTerminalStart")]
    pub fn create_terminal_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        opts: fresh_js::function::Opt<fresh_core::api::CreateTerminalOptions>,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();

        let opts = opts.0.unwrap_or(fresh_core::api::CreateTerminalOptions {
            cwd: None,
            direction: None,
            ratio: None,
            focus: None,
            persistent: None,
            window_id: None,
            command: None,
            title: None,
            resume: None,
            resume_requires: None,
            relaunch: None,
            env: None,
            allow_script: None,
            local: None,
        });

        // Track request_id → plugin_name for async resource tracking
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self.command_sender.send(PluginCommand::CreateTerminal {
            cwd: opts.cwd,
            direction: opts.direction,
            ratio: opts.ratio,
            focus: opts.focus,
            window_id: opts.window_id,
            // Plugin-created terminals default to ephemeral. Opt in explicitly
            // by passing `persistent: true` in the options if the plugin wants
            // the terminal to survive workspace save/restore.
            persistent: opts.persistent.unwrap_or(false),
            command: opts.command,
            title: opts.title,
            resume: opts.resume,
            resume_requires: opts.resume_requires,
            relaunch: opts.relaunch,
            env: opts.env,
            allow_script: opts.allow_script.unwrap_or(false),
            local: opts.local.unwrap_or(false),
            request_id: id,
        });
        Ok(id)
    }

    /// Create a new editor window seeded with an agent terminal as
    /// its only buffer. Atomic — replaces the legacy
    /// `createWindow` + `setActiveWindow` + `createTerminal`
    /// chain that left a transient `[No Name]` tab alongside the
    /// agent terminal.
    #[plugin_api(
        async_promise,
        js_name = "createWindowWithTerminal",
        ts_return = "SessionWithTerminalResult"
    )]
    #[qjs(rename = "_createWindowWithTerminalStart")]
    pub fn create_window_with_terminal_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        opts: fresh_core::api::CreateWindowWithTerminalOptions,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self
            .command_sender
            .send(PluginCommand::CreateWindowWithTerminal {
                root: std::path::PathBuf::from(opts.root),
                label: opts.label,
                cwd: opts.cwd,
                command: opts.command,
                title: opts.title,
                resume: opts.resume,
                resume_requires: opts.resume_requires,
                relaunch: opts.relaunch,
                env: opts.env,
                allow_script: opts.allow_script.unwrap_or(false),
                adopt_window: opts.adopt_window,
                request_id: id,
            });
        Ok(id)
    }

    /// Open a workspace *before* its contents exist: a real window (own id,
    /// durable stable id, label, authority) showing a "still being built"
    /// placeholder page. Focus can move into it right away, and the dock
    /// row is a full workspace — renameable, filable, closable — while the
    /// slow part (a `git worktree add`, say) runs behind it.
    ///
    /// Narrate progress with `setWindowPreparing`, then hand the id to
    /// `createWindowWithTerminal` as `adoptWindow` to turn the placeholder
    /// into the live session in place, ids and all.
    #[plugin_api(
        async_promise,
        js_name = "createPreparingWindow",
        ts_return = "PreparingWindowResult"
    )]
    #[qjs(rename = "_createPreparingWindowStart")]
    pub fn create_preparing_window_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        opts: fresh_core::api::CreatePreparingWindowOptions,
    ) -> fresh_js::Result<u64> {
        let id = self.alloc_request_id();
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.insert(id, self.plugin_name.clone());
        }
        let _ = self
            .command_sender
            .send(PluginCommand::CreatePreparingWindow {
                root: std::path::PathBuf::from(opts.root),
                label: opts.label,
                message: opts.message,
                activate: opts.activate.unwrap_or(false),
                request_id: id,
            });
        Ok(id)
    }

    /// Update the progress line (and displayed name) on a preparing window
    /// — `failed` switches it to the error copy — or clear the preparing
    /// state with `done` so the window renders as an ordinary session
    /// again. An empty `label` leaves the displayed name alone.
    ///
    /// Returns `false` only when the editor can no longer take commands (for
    /// example while it shuts down).
    pub fn set_window_preparing(
        &self,
        #[plugin_api(ts_type = "WindowId")] id: String,
        message: String,
        label: Option<String>,
        failed: bool,
        done: bool,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SetWindowPreparing {
                id: fresh_core::WindowId::from_string(id),
                message,
                label: label.unwrap_or_default(),
                failed,
                done,
            })
            .is_ok()
    }

    /// The visible screen of each terminal open in a window, read from
    /// memory: a terminal's backing file (in `getTerminalDir()`) holds only
    /// the lines that have scrolled off it.
    ///
    /// @param windowId - The window (from `listWindows()`); defaults to the
    /// active one. An unknown window has no terminals.
    #[plugin_api(
        async_promise,
        js_name = "getTerminalScreens",
        ts_return = "TerminalScreen[]"
    )]
    #[qjs(rename = "_getTerminalScreensStart")]
    pub fn get_terminal_screens_start(
        &self,
        #[plugin_api(ts_type = "WindowId")] window_id: fresh_js::function::Opt<String>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::GetTerminalScreens {
            window_id: window_id.0.map(fresh_core::WindowId::from_string),
            callback_id: fresh_core::api::JsCallbackId::new(id),
        });
        id
    }

    /// Send input data to a terminal
    ///
    /// @param terminalId - The terminal ID (from `TerminalResult`)
    /// @param data - Data to write to the terminal PTY (UTF-8 string, may include escape sequences)
    pub fn send_terminal_input(&self, terminal_id: u64, data: String) -> bool {
        self.command_sender
            .send(PluginCommand::SendTerminalInput {
                terminal_id: fresh_core::TerminalId(terminal_id as usize),
                data,
            })
            .is_ok()
    }

    /// Close a terminal
    pub fn close_terminal(&self, terminal_id: u64) -> bool {
        self.command_sender
            .send(PluginCommand::CloseTerminal {
                terminal_id: fresh_core::TerminalId(terminal_id as usize),
            })
            .is_ok()
    }

    /// Send `signal` ("SIGTERM" / "SIGKILL" / "SIGINT" / "SIGHUP")
    /// to every process group the window `id` is tracking. The
    /// window's authority decides delivery; this is the
    /// canonical entry point for "stop everything this window
    /// owns" rather than reaching at the terminal level. Returns
    /// `false` only when the editor can no longer take commands (for
    /// example while it shuts down).
    pub fn signal_window(
        &self,
        #[plugin_api(ts_type = "WindowId")] id: String,
        signal: String,
    ) -> bool {
        self.command_sender
            .send(PluginCommand::SignalWindow {
                id: fresh_core::WindowId::from_string(id),
                signal,
            })
            .is_ok()
    }

    #[plugin_api(section = "Virtual Text")]
    /// Force refresh of line display
    pub fn refresh_lines(&self, buffer_id: u32) -> bool {
        self.command_sender
            .send(PluginCommand::RefreshLines {
                buffer_id: BufferId(buffer_id as usize),
            })
            .is_ok()
    }

    #[plugin_api(section = "Translation")]
    /// Get the current locale
    pub fn get_current_locale(&self) -> String {
        self.services.current_locale()
    }

    #[plugin_api(section = "Plugin Management")]
    /// Load a plugin from a file path (async). `packageDir` is the folder
    /// of the installed package the file is an entry of, which the
    /// plugin's `getPluginDir()` then answers with; without it, the folder
    /// the file is in.
    #[plugin_api(async_promise, js_name = "loadPlugin", ts_return = "boolean")]
    #[qjs(rename = "_loadPluginStart")]
    pub fn load_plugin_start(
        &self,
        _ctx: fresh_js::Ctx<'_>,
        path: String,
        package_dir: fresh_js::function::Opt<String>,
    ) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::LoadPlugin {
            path: std::path::PathBuf::from(path),
            package_dir: package_dir.0.map(std::path::PathBuf::from),
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Unload a plugin by name (async)
    #[plugin_api(async_promise, js_name = "unloadPlugin", ts_return = "boolean")]
    #[qjs(rename = "_unloadPluginStart")]
    pub fn unload_plugin_start(&self, _ctx: fresh_js::Ctx<'_>, name: String) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::UnloadPlugin {
            name,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Reload a plugin by name (async)
    #[plugin_api(async_promise, js_name = "reloadPlugin", ts_return = "boolean")]
    #[qjs(rename = "_reloadPluginStart")]
    pub fn reload_plugin_start(&self, _ctx: fresh_js::Ctx<'_>, name: String) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ReloadPlugin {
            name,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// List all loaded plugins (async)
    /// Returns array of { name: string, path: string, enabled: boolean }
    #[plugin_api(
        async_promise,
        js_name = "listPlugins",
        ts_return = "Array<{name: string, path: string, enabled: boolean}>"
    )]
    #[qjs(rename = "_listPluginsStart")]
    pub fn list_plugins_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ListPlugins {
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Re-read `~/.config/fresh/init.ts` and run it — the scriptable form of
    /// the "init: Reload" palette command, and the same thing
    /// `fresh --cmd init reload` sends.
    ///
    /// Use this rather than `reloadPlugin("init.ts")`: init.ts is not loaded
    /// from a path (its plugin path is the sentinel `<buffer:init.ts>`), so
    /// the by-name plugin reload cannot find it.
    ///
    /// Reloading drops the previous init.ts's commands, handlers, event
    /// subscriptions and settings before the new source runs, so the
    /// author → reload → test loop needs no editor restart. Resolves `true`
    /// once the new source has run; rejects with the parse error if the file
    /// does not compile (the old init.ts stays live in that case).
    ///
    /// Calling this *from* init.ts re-enters the reload; guard it if you do.
    #[plugin_api(async_promise, js_name = "reloadInit", ts_return = "boolean")]
    #[qjs(rename = "_reloadInitStart")]
    pub fn reload_init_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ReloadInit {
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    #[plugin_api(section = "Commands")]
    /// Run a registered command by the exact name it shows in the command
    /// palette — the same dispatch the palette performs on that row, so a
    /// command handler is exercised through its real path rather than by
    /// calling the plugin function directly.
    ///
    /// Resolves `true` when the command was found and dispatched; rejects
    /// when no command carries that name (so a typo is an error, not a
    /// silent no-op). The command's *own* async work is not awaited — this
    /// resolves once dispatch happened, exactly like a keypress would.
    ///
    /// `fresh --cmd command run "<name>"` is this call from a shell.
    #[plugin_api(async_promise, js_name = "runCommand", ts_return = "boolean")]
    #[qjs(rename = "_runCommandStart")]
    pub fn run_command_start(&self, _ctx: fresh_js::Ctx<'_>, name: String) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::RunEditorCommand {
            name,
            callback_id: JsCallbackId::new(id),
        });
        id
    }

    /// Every registered command — built-ins and plugin commands together —
    /// as `{ name, description, source, plugin }`, where `source` is
    /// `"builtin"` or `"plugin"` and `plugin` names the owner (empty for
    /// built-ins).
    ///
    /// The point of this from a plugin's own script: confirming that your
    /// `registerCommand` actually landed, under the name you expect, before
    /// hunting for why the palette "doesn't show it".
    #[plugin_api(
        async_promise,
        js_name = "listCommands",
        ts_return = "Array<{name: string, description: string, source: string, plugin: string}>"
    )]
    #[qjs(rename = "_listCommandsStart")]
    pub fn list_commands_start(&self, _ctx: fresh_js::Ctx<'_>) -> u64 {
        let id = self.alloc_request_id();
        let _ = self.command_sender.send(PluginCommand::ListEditorCommands {
            callback_id: JsCallbackId::new(id),
        });
        id
    }
}

/// Interpret the value `setVirtualBufferContent` was handed: a string, an
/// array of strings, or an array of styled-span objects.
/// Convert the `entries` option — styled spans — into what the editor stores.
///
/// Shared by the three `createVirtualBuffer*` entry points, which previously
/// carried three identical copies of this mapping.
fn initial_entries(
    entries: Option<Vec<fresh_core::api::JsTextPropertyEntry>>,
) -> Vec<TextPropertyEntry> {
    entries
        .unwrap_or_default()
        .into_iter()
        .map(|e| TextPropertyEntry {
            text: e.text,
            properties: e.properties.unwrap_or_default(),
            style: e.style,
            inline_overlays: e.inline_overlays.unwrap_or_default(),
            segments: e.segments.unwrap_or_default(),
            pad_to_chars: e.pad_to_chars,
            truncate_to_chars: e.truncate_to_chars,
            trailing: Vec::new(),
        })
        .collect()
}

/// The request id behind an agent script's context, if this context belongs to
/// one.
///
/// `Editor::eval_agent_script` names each script's plugin `agent-script-<id>`,
/// and `setup_context_api` publishes that name as `__pluginName__`. Reading it
/// back is what lets a runtime-level event — which knows a context but no
/// request — be attributed to the caller waiting on it.
fn agent_script_request_id(ctx: &fresh_js::Ctx<'_>) -> Option<u64> {
    let name: String = ctx.globals().get("__pluginName__").ok()?;
    name.strip_prefix("agent-script-")?.parse().ok()
}

/// QuickJS-based JavaScript runtime for plugins
pub struct QuickJsBackend {
    runtime: Runtime,
    /// Main context for shared/internal operations
    main_context: Context,
    /// Plugin-specific contexts: plugin_name -> Context
    plugin_contexts: Rc<RefCell<HashMap<String, Context>>>,
    /// Event handlers: event_name -> list of PluginHandler.
    /// Shared with the editor thread so it can cheaply check
    /// "does anyone listen to this hook?" — see `EventHandlerRegistry`.
    event_handlers: EventHandlerRegistry,
    /// Registered actions: action_name -> PluginHandler
    registered_actions: Rc<RefCell<HashMap<String, PluginHandler>>>,
    /// Editor state snapshot (read-only access)
    state_snapshot: Arc<RwLock<EditorStateSnapshot>>,
    /// Command sender for write operations
    command_sender: CommandSender,
    /// Pending response senders for async operations (held to keep Arc alive)
    #[allow(dead_code)]
    pending_responses: PendingResponses,
    /// Next request ID for async operations
    next_request_id: Rc<RefCell<u64>>,
    /// Plugin name for each pending callback ID
    callback_contexts: Rc<RefCell<HashMap<u64, String>>>,
    /// Bridge for editor services (i18n, theme, etc.)
    pub services: Arc<dyn fresh_core::services::PluginServiceBridge>,
    /// Per-plugin tracking of created state (namespaces, IDs) for cleanup on unload
    pub(crate) plugin_tracked_state: Rc<RefCell<HashMap<String, PluginTrackedState>>>,
    /// `(buffer_id, version)` of the hook currently being dispatched (see
    /// `JsEditorApi`). Shared with every `JsEditorApi` handle so command senders
    /// can stamp it.
    current_hook_epoch: Rc<std::cell::Cell<Option<(u32, u64)>>>,
    /// Shared map of request_id → plugin_name for async resource creations.
    /// Used by PluginThreadHandle to track buffer/terminal IDs when responses arrive.
    async_resource_owners: AsyncResourceOwners,
    /// Tracks command name → owning plugin name (first-writer-wins collision detection)
    registered_command_names: Rc<RefCell<HashMap<String, String>>>,
    /// Tracks grammar language → owning plugin name (first-writer-wins)
    registered_grammar_languages: Rc<RefCell<HashMap<String, String>>>,
    /// Tracks language config language → owning plugin name (first-writer-wins)
    registered_language_configs: Rc<RefCell<HashMap<String, String>>>,
    /// Tracks LSP server language → owning plugin name (first-writer-wins)
    registered_lsp_servers: Rc<RefCell<HashMap<String, String>>>,
    /// Plugin name → what its `getPluginDir()` answers.
    plugin_dirs: Rc<RefCell<HashMap<String, PathBuf>>>,
    /// Plugin-configuration plane (design M3): name → (exporter, persistent
    /// JS Object). Shared across every JsEditorApi instance on this
    /// Runtime.
    plugin_api_exports: PluginApiExports,
    /// Streaming-search handle registry shared with the editor thread.
    search_handles: SearchHandleRegistry,
}

impl Drop for QuickJsBackend {
    fn drop(&mut self) {
        // Persistent<Object> holds references into the QuickJS heap; if any
        // are alive when `runtime` drops, QuickJS asserts non-empty
        // gc_obj_list. Clear the plugin-API export map (and any other
        // Persistent-holding map we add later) before the Runtime field
        // gets to run its own Drop.
        self.plugin_api_exports.borrow_mut().clear();
    }
}

/// JS bootstrap installed into every plugin context: defines the `getEditor()`
/// and `registerHandler(name, fn)` globals.
const EDITOR_GLOBALS_BOOTSTRAP: &str = "globalThis.getEditor = function() { return editor; };\nglobalThis.registerHandler = function(name, fn) { globalThis[name] = fn; };";

/// Closure-friendly overload for `editor.on(event, fn)` / `editor.off` (design
/// M2). The Rust methods take a string handler name registered on `globalThis`;
/// this shim lets callers pass a function directly by synthesizing a unique
/// name, stashing the function on `globalThis`, and delegating to the original
/// path. The legacy string form passes through unchanged.
const EDITOR_ON_OFF_SHIM: &str = r#"
                (function() {
                    const originalOn = editor.on.bind(editor);
                    const originalOff = editor.off.bind(editor);
                    let counter = 0;
                    const anonNames = new WeakMap();
                    editor.on = function(eventName, handlerOrName) {
                        if (typeof handlerOrName === 'function') {
                            const existing = anonNames.get(handlerOrName);
                            const name = existing || `__anon_on_${++counter}`;
                            if (!existing) {
                                anonNames.set(handlerOrName, name);
                            }
                            globalThis[name] = handlerOrName;
                            return originalOn(eventName, name);
                        }
                        return originalOn(eventName, handlerOrName);
                    };
                    editor.off = function(eventName, handlerOrName) {
                        if (typeof handlerOrName === 'function') {
                            const name = anonNames.get(handlerOrName);
                            if (name === undefined) return false;
                            return originalOff(eventName, name);
                        }
                        return originalOff(eventName, handlerOrName);
                    };
                })();
                "#;

/// The calls that have an `…Async` form (`readFileAsync`, …), which the
/// bootstrap makes from them: the web client can only answer them later, so
/// the async forms are what a plugin calls, and these are deprecated.
/// ts_export.rs declares the forms (a test checks every one is declared).
pub const ASYNC_FILE_CALLS: &[&str] = &[
    "readFile",
    "readFileBase64",
    "fileExists",
    "fileStat",
    "readDir",
    "writeFile",
    "replaceFile",
    "replaceFileBase64",
    "createDir",
    "getEnv",
    "scratchCreate",
    "scratchDiscard",
];

/// Promise infrastructure plus the per-method async wrappers (`_wrapAsync`,
/// `spawnProcess`, `beginSearch`, …) that turn the host's callback-id returning
/// `_*Start` methods into promise-returning `editor.*` methods.
const EDITOR_PROMISE_BOOTSTRAP: &str = r#"
                // Pending promise callbacks: callbackId -> { resolve, reject }
                globalThis._pendingCallbacks = new Map();

                // Resolve a pending callback (called from Rust)
                globalThis._resolveCallback = function(callbackId, result) {
                    // No per-resolve logging here: this fires once per async op
                    // completion (potentially at very high frequency), and
                    // console.log is captured into the host log, so logging here
                    // floods the log and can feed a tail-driven feedback loop.
                    const cb = globalThis._pendingCallbacks.get(callbackId);
                    if (cb) {
                        globalThis._pendingCallbacks.delete(callbackId);
                        cb.resolve(result);
                    }
                };

                // Reject a pending callback (called from Rust)
                globalThis._rejectCallback = function(callbackId, error) {
                    const cb = globalThis._pendingCallbacks.get(callbackId);
                    if (cb) {
                        globalThis._pendingCallbacks.delete(callbackId);
                        cb.reject(new Error(error));
                    }
                };

                // Generic async wrapper decorator
                // Wraps a function that returns a callbackId into a promise-returning function
                // Usage: editor.foo = _wrapAsync("_fooStart", "foo");
                // NOTE: We pass the method name as a string and call via bracket notation
                // to preserve rquickjs's automatic Ctx injection for methods
                globalThis._wrapAsync = function(methodName, fnName) {
                    const startFn = editor[methodName];
                    if (typeof startFn !== 'function') {
                        // Return a function that always throws - catches missing implementations
                        return function(...args) {
                            const error = new Error(`editor.${fnName || 'unknown'} is not implemented (missing ${methodName})`);
                            editor.debug(`[ASYNC ERROR] ${error.message}`);
                            throw error;
                        };
                    }
                    return function(...args) {
                        // Call via bracket notation to preserve method binding and Ctx injection
                        const callbackId = editor[methodName](...args);
                        return new Promise((resolve, reject) => {
                            // NOTE: setTimeout not available in QuickJS - timeout disabled for now
                            // TODO: Implement setTimeout polyfill using editor.delay() or similar
                            globalThis._pendingCallbacks.set(callbackId, { resolve, reject });
                        });
                    };
                };

                // Async wrapper that returns a thenable object (for APIs like spawnProcess)
                // The returned object has .result promise and is itself thenable
                globalThis._wrapAsyncThenable = function(methodName, fnName) {
                    const startFn = editor[methodName];
                    if (typeof startFn !== 'function') {
                        // Return a function that always throws - catches missing implementations
                        return function(...args) {
                            const error = new Error(`editor.${fnName || 'unknown'} is not implemented (missing ${methodName})`);
                            editor.debug(`[ASYNC ERROR] ${error.message}`);
                            throw error;
                        };
                    }
                    return function(...args) {
                        // Call via bracket notation to preserve method binding and Ctx injection
                        const callbackId = editor[methodName](...args);
                        const resultPromise = new Promise((resolve, reject) => {
                            // NOTE: setTimeout not available in QuickJS - timeout disabled for now
                            globalThis._pendingCallbacks.set(callbackId, { resolve, reject });
                        });
                        return {
                            get result() { return resultPromise; },
                            then(onFulfilled, onRejected) {
                                return resultPromise.then(onFulfilled, onRejected);
                            },
                            catch(onRejected) {
                                return resultPromise.catch(onRejected);
                            }
                        };
                    };
                };

                // Apply wrappers to async functions on editor
                // spawnProcess accepts either form for the 4th arg:
                //   editor.spawnProcess(cmd, args, cwd?, stdoutTo?: string)
                //   editor.spawnProcess(cmd, args, cwd?, { stdoutTo?: string })
                // The first matches the auto-generated TS signature
                // (flat positional from the Rust binding's `Opt<String>`
                // args); the second is the structured options form
                // plugin authors often prefer.
                editor.spawnProcess = function(command, argsArr, cwdOrOpts, fourth) {
                    if (typeof editor._spawnProcessStart !== 'function') {
                        throw new Error('editor.spawnProcess is not implemented (missing _spawnProcessStart)');
                    }
                    // The 3rd arg is either cwd (string) or an options
                    // object when cwd is omitted; the 4th is either a
                    // stdoutTo string or an options object.
                    let cwd = "";
                    let stdoutTo = "";
                    if (typeof cwdOrOpts === "string") {
                        cwd = cwdOrOpts;
                    } else if (cwdOrOpts && typeof cwdOrOpts === "object") {
                        if (typeof cwdOrOpts.stdoutTo === "string") stdoutTo = cwdOrOpts.stdoutTo;
                    }
                    if (typeof fourth === "string") {
                        stdoutTo = fourth;
                    } else if (fourth && typeof fourth === "object") {
                        if (typeof fourth.stdoutTo === "string") stdoutTo = fourth.stdoutTo;
                    }
                    const callbackId = editor._spawnProcessStart(
                        command,
                        argsArr || [],
                        cwd,
                        stdoutTo,
                    );
                    const resultPromise = new Promise((resolve, reject) => {
                        globalThis._pendingCallbacks.set(callbackId, { resolve, reject });
                    });
                    return {
                        processId: callbackId,
                        get result() { return resultPromise; },
                        // `kill()` cancels a still-running spawn. The
                        // dispatcher stores a oneshot keyed by callbackId;
                        // _killHostProcess fires it and the spawner's
                        // tokio::select! kills the child. No-op if the
                        // child already exited (id removed from the map).
                        kill() {
                            if (typeof editor._killHostProcess === 'function') {
                                return editor._killHostProcess(callbackId);
                            }
                            return false;
                        },
                        then(onFulfilled, onRejected) {
                            return resultPromise.then(onFulfilled, onRejected);
                        },
                        catch(onRejected) {
                            return resultPromise.catch(onRejected);
                        }
                    };
                };
                // spawnHostProcess gets a bespoke wrapper (instead of
                // `_wrapAsyncThenable`) because its `ProcessHandle`
                // exposes a real `kill()` that forwards to
                // `_killHostProcess`. Generic wrap has no hook for
                // that.
                editor.spawnHostProcess = function(command, args, cwd, stderrTo) {
                    if (typeof editor._spawnHostProcessStart !== 'function') {
                        throw new Error('editor.spawnHostProcess is not implemented (missing _spawnHostProcessStart)');
                    }
                    // Pass real strings only. Earlier revisions forwarded
                    // `""` for a missing cwd, which landed verbatim as
                    // `Command::current_dir("")` in the dispatcher —
                    // every host-spawn then failed with ENOENT. Use two
                    // arity forms so the Rust `Opt<String>` stays `None`
                    // instead of `Some("")`.
                    // With `stderrTo`, a missing cwd is "", which the Rust
                    // side reads as none.
                    let callbackId;
                    if (typeof stderrTo === "string" && stderrTo.length > 0) {
                        const dir = (typeof cwd === "string") ? cwd : "";
                        callbackId = editor._spawnHostProcessStart(command, args || [], dir, stderrTo);
                    } else if (typeof cwd === "string" && cwd.length > 0) {
                        callbackId = editor._spawnHostProcessStart(command, args || [], cwd);
                    } else {
                        callbackId = editor._spawnHostProcessStart(command, args || []);
                    }
                    const resultPromise = new Promise(function(resolve, reject) {
                        globalThis._pendingCallbacks.set(callbackId, { resolve: resolve, reject: reject });
                    });
                    return {
                        processId: callbackId,
                        get result() { return resultPromise; },
                        then: function(f, r) { return resultPromise.then(f, r); },
                        catch: function(r) { return resultPromise.catch(r); },
                        kill: function() {
                            // Returns true when the kill was enqueued
                            // (the process may have already exited; in
                            // that case the dispatcher silently
                            // drops it). Matches the
                            // `ProcessHandle.kill(): Promise<boolean>`
                            // type signature by wrapping the sync
                            // boolean in a Promise.
                            return Promise.resolve(editor._killHostProcess(callbackId));
                        }
                    };
                };
                editor.delay = _wrapAsync("_delayStart", "delay");
                editor.captureProgramImage = _wrapAsync("_captureProgramImageStart", "captureProgramImage");
                editor.createVirtualBuffer = _wrapAsync("_createVirtualBufferStart", "createVirtualBuffer");
                editor.createVirtualBufferInSplit = _wrapAsync("_createVirtualBufferInSplitStart", "createVirtualBufferInSplit");
                editor.createVirtualBufferInExistingSplit = _wrapAsync("_createVirtualBufferInExistingSplitStart", "createVirtualBufferInExistingSplit");
                editor.createBufferGroup = _wrapAsync("_createBufferGroupStart", "createBufferGroup");
                editor.sendLspRequest = _wrapAsync("_sendLspRequestStart", "sendLspRequest");
                // spawnBackgroundProcess also gets a bespoke wrapper so its
                // `ProcessHandle` carries `processId` (the id the
                // onProcessStdout/Stderr hooks report) and a real `kill()`.
                editor.spawnBackgroundProcess = function(...args) {
                    if (typeof editor._spawnBackgroundProcessStart !== 'function') {
                        throw new Error('editor.spawnBackgroundProcess is not implemented (missing _spawnBackgroundProcessStart)');
                    }
                    const processId = editor._spawnBackgroundProcessStart(...args);
                    const resultPromise = new Promise(function(resolve, reject) {
                        globalThis._pendingCallbacks.set(processId, { resolve: resolve, reject: reject });
                    });
                    return {
                        processId: processId,
                        get result() { return resultPromise; },
                        then: function(f, r) { return resultPromise.then(f, r); },
                        catch: function(r) { return resultPromise.catch(r); },
                        // Resolves true when the kill was enqueued; the
                        // result promise then settles with exit_code -1.
                        kill: function() {
                            return Promise.resolve(editor.killBackgroundProcess(processId));
                        }
                    };
                };
                editor.httpFetch = _wrapAsyncThenable("_httpFetchStart", "httpFetch");
                editor.spawnProcessWait = _wrapAsync("_spawnProcessWaitStart", "spawnProcessWait");
                editor.watchPath = _wrapAsync("_watchPathStart", "watchPath");
                editor.getBufferText = _wrapAsync("_getBufferTextStart", "getBufferText");
                editor.discoverSubRepos = _wrapAsync("_discoverSubReposStart", "discoverSubRepos");
                editor.createCompositeBuffer = _wrapAsync("_createCompositeBufferStart", "createCompositeBuffer");
                editor.getCompositeCursorInfo = _wrapAsync("_getCompositeCursorInfoStart", "getCompositeCursorInfo");
                editor.getHighlights = _wrapAsync("_getHighlightsStart", "getHighlights");
                editor.loadPlugin = _wrapAsync("_loadPluginStart", "loadPlugin");
                editor.unloadPlugin = _wrapAsync("_unloadPluginStart", "unloadPlugin");
                editor.reloadPlugin = _wrapAsync("_reloadPluginStart", "reloadPlugin");
                editor.listPlugins = _wrapAsync("_listPluginsStart", "listPlugins");
                editor.reloadInit = _wrapAsync("_reloadInitStart", "reloadInit");
                editor.runCommand = _wrapAsync("_runCommandStart", "runCommand");
                editor.listCommands = _wrapAsync("_listCommandsStart", "listCommands");
                editor.prompt = _wrapAsync("_promptStart", "prompt");
                editor.getNextKey = _wrapAsync("_getNextKeyStart", "getNextKey");
                editor._walkTreeOn = _wrapAsync("_walkTreeStart", "walkTree");
                editor._readFilePrefixesOn = _wrapAsync("_readFilePrefixesStart", "readFilePrefixes");
                // A run is a `ProcessHandle`: awaitable, and `kill()` stops it.
                editor._runOnTargetOn = function(machine, program, args, cwd, stdoutTo) {
                    const callbackId = editor._runOnTargetStart(
                        machine, program, args || [], cwd || "", stdoutTo || "");
                    const resultPromise = new Promise((resolve, reject) => {
                        globalThis._pendingCallbacks.set(callbackId, { resolve, reject });
                    });
                    return {
                        processId: callbackId,
                        result: resultPromise,
                        kill() {
                            return Promise.resolve(editor._killHostProcess(callbackId));
                        },
                        then(onFulfilled, onRejected) {
                            return resultPromise.then(onFulfilled, onRejected);
                        },
                        catch(onRejected) {
                            return resultPromise.catch(onRejected);
                        },
                    };
                };
                editor._machineEnvOn = _wrapAsync("_machineEnvStart", "machineEnv");
                editor._openMachineRaw = _wrapAsync("_openMachineStart", "openMachine");
                editor._closeMachineRaw = _wrapAsync("_closeMachineStart", "closeMachine");

                // Machine id 0 means the active window's authority.
                editor.walkTree = function(root, options) {
                    return editor._walkTreeOn(0, root, options || {});
                };
                editor.readFilePrefixes = function(requests) {
                    return editor._readFilePrefixesOn(0, requests);
                };
                editor.runOnTarget = function(program, args, cwd, stdoutTo) {
                    return editor._runOnTargetOn(0, program, args, cwd, stdoutTo);
                };
                editor.machineEnv = function(names) {
                    return editor._machineEnvOn(0, names || []);
                };
                editor.openMachine = function(spec) {
                    return editor._openMachineRaw(spec).then(function(info) {
                        var id = info.id;
                        return {
                            id: id,
                            platform: info.platform,
                            home: info.home,
                            label: info.label,
                            walkTree: function(root, options) {
                                return editor._walkTreeOn(id, root, options || {});
                            },
                            readFilePrefixes: function(requests) {
                                return editor._readFilePrefixesOn(id, requests);
                            },
                            run: function(program, args, cwd, stdoutTo) {
                                return editor._runOnTargetOn(id, program, args, cwd, stdoutTo);
                            },
                            env: function(names) {
                                return editor._machineEnvOn(id, names || []);
                            },
                            close: function() {
                                return editor._closeMachineRaw(id);
                            },
                        };
                    });
                };
                editor.getLineStartPosition = _wrapAsync("_getLineStartPositionStart", "getLineStartPosition");
                editor.getLineEndPosition = _wrapAsync("_getLineEndPositionStart", "getLineEndPosition");
                editor.createTerminal = _wrapAsync("_createTerminalStart", "createTerminal");
                editor.createWindowWithTerminal = _wrapAsync("_createWindowWithTerminalStart", "createWindowWithTerminal");
                editor.createPreparingWindow = _wrapAsync("_createPreparingWindowStart", "createPreparingWindow");
                editor.reloadGrammars = _wrapAsync("_reloadGrammarsStart", "reloadGrammars");

                // Everything else that follows the `_<name>Start` convention
                // gets its promise wrapper automatically. The explicit lines
                // above run first, so the handful that need a different
                // wrapper (`_wrapAsyncThenable`) keep it; this only fills in
                // what nothing has claimed.
                //
                // Without this, adding an async method to the Rust API left it
                // callable only as `_fooStart` — the method existed, the types
                // advertised it, and `editor.foo(...)` threw "not a function".
                // From the outside that is indistinguishable from a capability
                // the editor simply doesn't have, which is the worst kind of
                // gap: it sends a caller off to build a workaround for
                // something already implemented.
                (function autoWrapAsyncMethods() {
                    const seen = new Set();
                    let obj = editor;
                    while (obj && obj !== Object.prototype) {
                        for (const key of Object.getOwnPropertyNames(obj)) {
                            if (seen.has(key)) continue;
                            seen.add(key);
                            const match = /^_(.+)Start$/.exec(key);
                            if (!match) continue;
                            const name = match[1].charAt(0).toLowerCase() + match[1].slice(1);
                            if (typeof editor[name] === "function") continue;
                            editor[name] = _wrapAsync(key, name);
                        }
                        obj = Object.getPrototypeOf(obj);
                    }
                })();
                // The async forms of the file calls (`readFileAsync`, …):
                // the sync call's answer as a promise (a throw: rejected),
                // "none" as the declared `null` (the sync calls answer
                // `Option::None` as `undefined`).
                // The web client's files are the workspace server's, so it
                // can only answer them later; a plugin that calls these
                // reads the same in both. The sync forms are deprecated.
                for (const name of ASYNC_FILE_CALLS) {
                    const sync = editor[name];
                    editor[name + "Async"] = function(...args) {
                        try {
                            const answer = sync.apply(editor, args);
                            return Promise.resolve(answer === undefined ? null : answer);
                        } catch (e) {
                            return Promise.reject(e);
                        }
                    };
                }
                editor.grepProject = _wrapAsync("_grepProjectStart", "grepProject");
                // Unpack the optional `regex` search into the positional
                // arguments `_replaceInFileStart` takes.
                editor.replaceInFile = (function(start) {
                    return function(filePath, matches, replacement, bufferId, regex) {
                        const args = [filePath, matches, replacement, bufferId || 0];
                        if (regex) {
                            args.push(regex.pattern, regex.caseSensitive !== false, !!regex.wholeWords);
                        }
                        return start(...args);
                    };
                })(_wrapAsync("_replaceInFileStart", "replaceInFile"));
                editor.openFileStreaming = _wrapAsync("_openFileStreamingStart", "openFileStreaming");
                editor.refreshBufferFromDisk = _wrapAsync("_refreshBufferFromDiskStart", "refreshBufferFromDisk");
                editor.setBufferGroupPanelBuffer = _wrapAsync("_setBufferGroupPanelBufferStart", "setBufferGroupPanelBuffer");
                editor.attachRemoteAgent = _wrapAsync("_attachRemoteAgentStart", "attachRemoteAgent");

                // Pull-based streaming search. Producers (host searcher tasks)
                // write into shared state at full speed; the consumer drains
                // it via take() at its own cadence — no per-chunk JS dispatch.
                editor.beginSearch = function(pattern, opts) {
                    opts = opts || {};
                    const fixedString = opts.fixedString !== undefined ? opts.fixedString : true;
                    const caseSensitive = opts.caseSensitive !== undefined ? opts.caseSensitive : true;
                    const maxResults = opts.maxResults || 10000;
                    const wholeWords = opts.wholeWords || false;
                    const sourceBufferId = opts.sourceBufferId || 0;
                    const fileGlob = opts.fileGlob || "";
                    const bufferId = opts.bufferId || 0;
                    const handleId = editor._beginSearch(
                        pattern, fixedString, caseSensitive, maxResults, wholeWords, sourceBufferId, fileGlob, bufferId
                    );
                    return {
                        searchId: handleId,
                        take: function() { return editor._searchHandleTake(handleId); },
                        cancel: function() { editor._searchHandleCancel(handleId); }
                    };
                };

                // One buffer's search, its handle drained into a promise;
                // `cancel()` stops it (the promise resolves with nothing).
                editor.searchBuffer = function(bufferId, pattern, opts) {
                    opts = opts || {};
                    const handleId = editor._searchBuffer(
                        bufferId || editor.getActiveBufferId(),
                        pattern,
                        opts.fixedString !== undefined ? !!opts.fixedString : true,
                        opts.caseSensitive !== undefined ? !!opts.caseSensitive : true,
                        !!opts.wholeWords,
                        opts.maxResults || 0
                    );
                    const found = [];
                    const promise = new Promise(function(resolve, reject) {
                        const pump = function() {
                            const batch = editor._searchHandleTake(handleId);
                            for (const m of batch.matches) found.push(m);
                            if (batch.error) reject(new Error(batch.error));
                            else if (batch.done) resolve(found);
                            else editor.delay(5).then(pump, reject);
                        };
                        pump();
                    });
                    promise.cancel = function() { editor._searchHandleCancel(handleId); };
                    return promise;
                };

                // Wrapper for deleteTheme - wraps sync function in Promise
                editor.deleteTheme = function(name) {
                    return new Promise(function(resolve, reject) {
                        const success = editor._deleteThemeSync(name);
                        if (success) {
                            resolve();
                        } else {
                            reject(new Error("Failed to delete theme: " + name));
                        }
                    });
                };
            "#;

/// Install a `console` object (`log` / `warn` / `error`) that forwards to
/// `tracing`, stringifying each variadic argument via `js_value_to_string`.
fn install_console<'js>(
    ctx: &fresh_js::Ctx<'js>,
    globals: &fresh_js::Object<'js>,
) -> fresh_js::Result<()> {
    let console = Object::new(ctx.clone())?;
    console.set(
        "log",
        Function::new(
            ctx.clone(),
            |ctx: fresh_js::Ctx, args: fresh_js::function::Rest<fresh_js::Value>| {
                let parts: Vec<String> =
                    args.0.iter().map(|v| js_value_to_string(&ctx, v)).collect();
                tracing::info!("console.log: {}", parts.join(" "));
            },
        )?,
    )?;
    console.set(
        "warn",
        Function::new(
            ctx.clone(),
            |ctx: fresh_js::Ctx, args: fresh_js::function::Rest<fresh_js::Value>| {
                let parts: Vec<String> =
                    args.0.iter().map(|v| js_value_to_string(&ctx, v)).collect();
                tracing::warn!("console.warn: {}", parts.join(" "));
            },
        )?,
    )?;
    console.set(
        "error",
        Function::new(
            ctx.clone(),
            |ctx: fresh_js::Ctx, args: fresh_js::function::Rest<fresh_js::Value>| {
                let parts: Vec<String> =
                    args.0.iter().map(|v| js_value_to_string(&ctx, v)).collect();
                tracing::error!("console.error: {}", parts.join(" "));
            },
        )?,
    )?;
    globals.set("console", console)?;
    Ok(())
}

impl QuickJsBackend {
    /// Create a new QuickJS backend (standalone, for testing)
    pub fn new() -> Result<Self> {
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        Self::with_state(state_snapshot, tx, services)
    }

    /// Create a new QuickJS backend with editor state
    pub fn with_state(
        state_snapshot: Arc<RwLock<EditorStateSnapshot>>,
        command_sender: mpsc::Sender<PluginCommand>,
        services: Arc<dyn fresh_core::services::PluginServiceBridge>,
    ) -> Result<Self> {
        let pending_responses: PendingResponses = Arc::new(std::sync::Mutex::new(HashMap::new()));
        Self::with_state_and_responses(state_snapshot, command_sender, pending_responses, services)
    }

    /// Create a new QuickJS backend with editor state and shared pending responses
    pub fn with_state_and_responses(
        state_snapshot: Arc<RwLock<EditorStateSnapshot>>,
        command_sender: mpsc::Sender<PluginCommand>,
        pending_responses: PendingResponses,
        services: Arc<dyn fresh_core::services::PluginServiceBridge>,
    ) -> Result<Self> {
        let async_resource_owners: AsyncResourceOwners =
            Arc::new(std::sync::Mutex::new(HashMap::new()));
        let search_handles: SearchHandleRegistry = Arc::new(std::sync::Mutex::new(HashMap::new()));
        let event_handlers: EventHandlerRegistry = Arc::new(RwLock::new(HashMap::new()));
        Self::with_state_responses_and_resources(
            state_snapshot,
            command_sender,
            pending_responses,
            services,
            async_resource_owners,
            search_handles,
            event_handlers,
        )
    }

    /// Create a new QuickJS backend with editor state, shared pending responses,
    /// and a shared async resource owner map
    pub fn with_state_responses_and_resources(
        state_snapshot: Arc<RwLock<EditorStateSnapshot>>,
        command_sender: mpsc::Sender<PluginCommand>,
        pending_responses: PendingResponses,
        services: Arc<dyn fresh_core::services::PluginServiceBridge>,
        async_resource_owners: AsyncResourceOwners,
        search_handles: SearchHandleRegistry,
        event_handlers: EventHandlerRegistry,
    ) -> Result<Self> {
        tracing::debug!("QuickJsBackend::new: creating QuickJS runtime");

        let runtime =
            Runtime::new().map_err(|e| anyhow!("Failed to create QuickJS runtime: {}", e))?;

        // Set up promise rejection tracker to catch unhandled rejections
        let rejection_sender = command_sender.clone();
        runtime.set_host_promise_rejection_tracker(Some(Box::new(
            move |ctx, _promise, reason, is_handled| {
                if !is_handled {
                    // Format the rejection reason
                    let error_msg = if let Some(exc) = reason.as_exception() {
                        format!(
                            "{}: {}",
                            exc.message().unwrap_or_default(),
                            exc.stack().unwrap_or_default()
                        )
                    } else {
                        format!("{:?}", reason)
                    };

                    tracing::error!("Unhandled Promise rejection: {}", error_msg);

                    // An agent-submitted script has a caller waiting on a
                    // socket, and a rejection that escaped its wrapper would
                    // otherwise settle nothing: the editor logs this line and
                    // the agent — a different process, reading its own stderr —
                    // sees only a timeout. Answer the request instead, so the
                    // failure reaches the caller that asked for it.
                    //
                    // The script's context is named for its request id (see
                    // `Editor::eval_agent_script`), which is how a rejection
                    // with no other provenance finds its way home. Settling an
                    // already-settled id is a no-op, so a late rejection after
                    // a successful return changes nothing.
                    if let Some(request_id) = agent_script_request_id(&ctx) {
                        let _ = rejection_sender.send(PluginCommand::CompleteCommand {
                            request_id,
                            ok: false,
                            output: None,
                            error: Some(error_msg.clone()),
                        });
                    }

                    if should_panic_on_js_errors() {
                        // Don't panic here - we're inside an FFI callback and rquickjs catches panics.
                        // Instead, set a fatal error flag that the plugin thread loop will check.
                        let full_msg = format!("Unhandled Promise rejection: {}", error_msg);
                        set_fatal_js_error(full_msg);
                    }
                }
            },
        )));

        let main_context = Context::full(&runtime)
            .map_err(|e| anyhow!("Failed to create QuickJS context: {}", e))?;

        let plugin_contexts = Rc::new(RefCell::new(HashMap::new()));
        let registered_actions = Rc::new(RefCell::new(HashMap::new()));
        let next_request_id = Rc::new(RefCell::new(1u64));
        let callback_contexts = Rc::new(RefCell::new(HashMap::new()));
        let plugin_tracked_state = Rc::new(RefCell::new(HashMap::new()));
        let registered_command_names = Rc::new(RefCell::new(HashMap::new()));
        let registered_grammar_languages = Rc::new(RefCell::new(HashMap::new()));
        let registered_language_configs = Rc::new(RefCell::new(HashMap::new()));
        let registered_lsp_servers = Rc::new(RefCell::new(HashMap::new()));
        let plugin_api_exports = Rc::new(RefCell::new(HashMap::new()));

        let backend = Self {
            runtime,
            main_context,
            plugin_contexts,
            event_handlers,
            registered_actions,
            state_snapshot,
            command_sender: CommandSender {
                channel: command_sender,
                batch: Rc::new(RefCell::new(None)),
                sent: Rc::new(std::cell::Cell::new(false)),
            },
            pending_responses,
            next_request_id,
            callback_contexts,
            services,
            plugin_tracked_state,
            current_hook_epoch: Rc::new(std::cell::Cell::new(None)),
            async_resource_owners,
            registered_command_names,
            registered_grammar_languages,
            registered_language_configs,
            registered_lsp_servers,
            plugin_dirs: Rc::new(RefCell::new(HashMap::new())),
            plugin_api_exports,
            search_handles,
        };

        // Initialize main context (for internal utilities if needed)
        backend.setup_context_api(&backend.main_context.clone(), "internal")?;

        tracing::debug!("QuickJsBackend::new: runtime created successfully");
        Ok(backend)
    }

    /// Set up the editor API in a specific JavaScript context
    /// Build a fresh [`JsEditorApi`] handle for `plugin_name`, cloning the
    /// shared runtime state this backend hands to every plugin context.
    fn build_editor_api(&self, plugin_name: &str) -> JsEditorApi {
        JsEditorApi {
            state_snapshot: Arc::clone(&self.state_snapshot),
            command_sender: self.command_sender.clone(),
            registered_actions: Rc::clone(&self.registered_actions),
            event_handlers: Arc::clone(&self.event_handlers),
            next_request_id: Rc::clone(&self.next_request_id),
            callback_contexts: Rc::clone(&self.callback_contexts),
            services: self.services.clone(),
            plugin_tracked_state: Rc::clone(&self.plugin_tracked_state),
            current_hook_epoch: Rc::clone(&self.current_hook_epoch),
            async_resource_owners: Arc::clone(&self.async_resource_owners),
            registered_command_names: Rc::clone(&self.registered_command_names),
            registered_grammar_languages: Rc::clone(&self.registered_grammar_languages),
            registered_language_configs: Rc::clone(&self.registered_language_configs),
            registered_lsp_servers: Rc::clone(&self.registered_lsp_servers),
            plugin_api_exports: Rc::clone(&self.plugin_api_exports),
            search_handles: Arc::clone(&self.search_handles),
            plugin_name: plugin_name.to_string(),
            plugin_dirs: Rc::clone(&self.plugin_dirs),
        }
    }

    fn setup_context_api(&self, context: &Context, plugin_name: &str) -> Result<()> {
        context
            .with(|ctx| {
                let globals = ctx.globals();

                // Set the plugin name global.
                globals.set("__pluginName__", plugin_name)?;

                // Create the `editor` object from the JsEditorApi class (which
                // gives proper lifetime handling for methods returning JS
                // values) and export it as a global.
                let editor = fresh_js::Class::<JsEditorApi>::instance(
                    ctx.clone(),
                    self.build_editor_api(plugin_name),
                )?;
                globals.set("editor", editor)?;

                // Bootstrap, in order: the getEditor()/registerHandler()
                // globals, the closure-friendly editor.on/off shim, a console
                // that forwards to tracing, then the Promise/async-wrapper
                // infrastructure.
                ctx.eval::<(), _>(EDITOR_GLOBALS_BOOTSTRAP)?;
                ctx.eval::<(), _>(EDITOR_ON_OFF_SHIM)?;
                install_console(&ctx, &globals)?;
                // The calls that have an `…Async` form, for the bootstrap.
                let names = ASYNC_FILE_CALLS
                    .iter()
                    .map(|n| format!("\"{n}\""))
                    .collect::<Vec<_>>()
                    .join(", ");
                ctx.eval::<(), _>(format!("const ASYNC_FILE_CALLS = [{names}];"))?;
                ctx.eval::<(), _>(EDITOR_PROMISE_BOOTSTRAP.as_bytes())?;

                Ok::<_, fresh_js::Error>(())
            })
            .map_err(|e| anyhow!("Failed to set up global API: {}", e))?;

        Ok(())
    }

    /// Record what `plugin_name`'s `getPluginDir()` answers, as it loads:
    /// `Some` folder for a plugin loaded from a file, `None` for one that
    /// is not.
    pub fn set_plugin_dir(&self, plugin_name: &str, dir: Option<PathBuf>) {
        let mut dirs = self.plugin_dirs.borrow_mut();
        match dir {
            // Stored in the platform's own form. A package manager builds
            // the folder with `editor.pathJoin`, which writes `/`, and on
            // Windows `getPluginDir()` then answered `C:/Users/…` for a
            // package installed this session but `C:\Users\…` for the same
            // package loaded at startup. Rebuilding the path from its
            // components joins them with the platform's separator, so the
            // answer is one string however the folder was spelled.
            Some(dir) => {
                dirs.insert(plugin_name.to_string(), dir.components().collect());
            }
            None => {
                dirs.remove(plugin_name);
            }
        }
    }

    /// Load and execute a TypeScript/JavaScript plugin from a file path
    pub async fn load_module_with_source(
        &mut self,
        path: &str,
        _plugin_source: &str,
    ) -> Result<()> {
        let path_buf = PathBuf::from(path);
        let source = std::fs::read_to_string(&path_buf)
            .map_err(|e| anyhow!("Failed to read plugin {}: {}", path, e))?;

        // Compile to JS, unless this build compiled the plugin already
        // (fresh_parser_js::precompiled).
        let js_code = match fresh_parser_js::precompiled::lookup(&path_buf, &source) {
            Some(_) => source,
            None => match fresh_parser_js::compile_plugin(&path_buf, &source) {
                Ok(js) => js,
                // An error, not a silent skip: "Load Plugin from Buffer" and
                // `reloadPlugin` report it, and the startup scan (`thread.rs`)
                // already fails the same way.
                Err(e) if has_es_imports(&source) => {
                    return Err(anyhow!("Failed to bundle plugin {}: {}", path, e));
                }
                Err(e) => return Err(e),
            },
        };
        self.execute_js(&js_code, path)?;

        Ok(())
    }

    /// Execute JavaScript code in the context
    pub(crate) fn execute_js(&mut self, code: &str, source_name: &str) -> Result<()> {
        // Extract plugin name from path (filename without extension)
        let plugin_name = Path::new(source_name)
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("unknown");
        self.execute_js_as(code, source_name, plugin_name)
    }

    /// [`Self::execute_js`] with the plugin name given rather than derived
    /// from `source_name`, for a plugin whose name is itself a file name
    /// (`init.ts`).
    fn execute_js_as(&mut self, code: &str, source_name: &str, plugin_name: &str) -> Result<()> {
        tracing::debug!(
            "execute_js: starting for plugin '{}' from '{}'",
            plugin_name,
            source_name
        );

        // Get or create context for this plugin
        let context = {
            let mut contexts = self.plugin_contexts.borrow_mut();
            if let Some(ctx) = contexts.get(plugin_name) {
                ctx.clone()
            } else {
                let ctx = Context::full(&self.runtime).map_err(|e| {
                    anyhow!(
                        "Failed to create QuickJS context for plugin {}: {}",
                        plugin_name,
                        e
                    )
                })?;
                self.setup_context_api(&ctx, plugin_name)?;
                contexts.insert(plugin_name.to_string(), ctx.clone());
                ctx
            }
        };

        // Wrap plugin code in IIFE to prevent TDZ errors and scope pollution
        // This is critical for plugins like vi_mode that declare `const editor = ...`
        // which shadows the global `editor` causing TDZ if not wrapped.
        let wrapped_code = format!("(function() {{ {} }})();", code);
        let wrapped = wrapped_code.as_str();

        context.with(|ctx| {
            tracing::debug!("execute_js: executing plugin code for '{}'", plugin_name);

            // Execute the plugin code with filename for better stack traces
            let mut eval_options = fresh_js::context::EvalOptions::default();
            eval_options.global = true;
            eval_options.filename = Some(source_name.to_string());
            let result = ctx
                .eval_with_options::<(), _>(wrapped.as_bytes(), eval_options)
                .map_err(|e| format_js_error(&ctx, e, source_name));

            tracing::debug!(
                "execute_js: plugin code execution finished for '{}', result: {:?}",
                plugin_name,
                result.is_ok()
            );

            result
        })
    }

    /// Execute JavaScript source code directly as a plugin (no file I/O).
    ///
    /// This is the entry point for "load plugin from buffer" — the source code
    /// goes through the same transpile/strip pipeline as file-based plugins, but
    /// without reading from disk or resolving imports.
    pub fn execute_source(
        &mut self,
        source: &str,
        plugin_name: &str,
        is_typescript: bool,
    ) -> Result<()> {
        use fresh_parser_js::{
            has_es_imports, has_es_module_syntax, strip_imports_and_exports, transpile_typescript,
        };

        if has_es_imports(source) {
            tracing::warn!(
                "Buffer plugin '{}' has ES imports which cannot be resolved (no filesystem path). Stripping them.",
                plugin_name
            );
        }

        // The name errors and stack traces show. A plugin already named like a
        // file (`init.ts`) keeps its name rather than becoming `init.ts.ts`.
        let ext = if is_typescript { ".ts" } else { ".js" };
        let source_name = if plugin_name.ends_with(ext) {
            plugin_name.to_string()
        } else {
            format!("{plugin_name}{ext}")
        };

        let js_code = if has_es_module_syntax(source) {
            let stripped = strip_imports_and_exports(source);
            if is_typescript {
                transpile_typescript(&stripped, &source_name)?
            } else {
                stripped
            }
        } else if is_typescript {
            transpile_typescript(source, &source_name)?
        } else {
            source.to_string()
        };

        // The context key is unchanged: what `execute_js` derived from the
        // `<plugin_name><ext>` name it used to be handed.
        let with_ext = format!("{plugin_name}{ext}");
        let context_name = Path::new(&with_ext)
            .file_stem()
            .and_then(|s| s.to_str())
            .unwrap_or("unknown");
        self.execute_js_as(&js_code, &source_name, context_name)
    }

    /// Queue the removal of every command `plugin_name` registered.
    ///
    /// For a plugin whose code threw while loading. Its `registerCommand`
    /// calls reached the editor as queued messages, which may not have been
    /// handled yet; the removals go into the same queue behind them, so they
    /// win. (Removing the commands straight from the editor's registry, as an
    /// unload does, lands first and is then undone by the queued
    /// registrations.)
    pub fn unregister_plugin_commands_queued(&self, plugin_name: &str) {
        let scope = format!("{plugin_name}:");
        let names: Vec<String> = {
            let mut owners = self.registered_command_names.borrow_mut();
            let keys: Vec<String> = owners
                .iter()
                .filter(|(_, owner)| owner.as_str() == plugin_name)
                .map(|(key, _)| key.clone())
                .collect();
            for key in &keys {
                owners.remove(key);
            }
            // A `%`-key is tracked as `plugin:%key` (see `register_command`).
            keys.into_iter()
                .map(|key| match key.strip_prefix(&scope) {
                    Some(rest) if rest.starts_with('%') => rest.to_string(),
                    _ => key,
                })
                .collect()
        };
        for name in names {
            let _ = self.command_sender.send(PluginCommand::UnregisterCommand {
                name,
                plugin_name: plugin_name.to_string(),
            });
        }
    }

    /// Clean up all runtime state owned by a plugin.
    ///
    /// This removes the plugin's JS context, event handlers, registered actions,
    /// callback contexts, and sends compensating commands to the editor to clear
    /// namespaced visual state (overlays, conceals, virtual text, etc.).
    pub fn cleanup_plugin(&self, plugin_name: &str) {
        // 1. Remove plugin's JS context (CRITICAL — without this, execute_js reuses old context)
        self.plugin_contexts.borrow_mut().remove(plugin_name);

        // 2. Remove event handlers for this plugin
        {
            let mut handlers_map = self
                .event_handlers
                .write()
                .expect("event_handlers poisoned");
            for handlers in handlers_map.values_mut() {
                handlers.retain(|h| h.plugin_name != plugin_name);
            }
            // Drop any keys whose lists are now empty so a future
            // `has_subscribers(name)` check returns the right answer
            // without scanning a stale empty Vec.
            handlers_map.retain(|_, list| !list.is_empty());
        }

        // 3. Remove registered actions for this plugin
        self.registered_actions
            .borrow_mut()
            .retain(|_, h| h.plugin_name != plugin_name);

        // 4. Remove callback contexts for this plugin
        self.callback_contexts
            .borrow_mut()
            .retain(|_, pname| pname != plugin_name);

        // 5. Send compensating commands for editor-side state
        if let Some(tracked) = self.plugin_tracked_state.borrow_mut().remove(plugin_name) {
            // Deduplicate (buffer_id, namespace) pairs before sending
            let mut seen_overlay_ns: std::collections::HashSet<(usize, String)> =
                std::collections::HashSet::new();
            for (buf_id, ns) in &tracked.overlay_namespaces {
                if seen_overlay_ns.insert((buf_id.0, ns.clone())) {
                    // ClearNamespace clears overlays for this namespace
                    let _ = self.command_sender.send(PluginCommand::ClearNamespace {
                        buffer_id: *buf_id,
                        namespace: OverlayNamespace::from_string(ns.clone()),
                    });
                    // Also clear conceals and soft breaks (same namespace system)
                    let _ = self
                        .command_sender
                        .send(PluginCommand::ClearConcealNamespace {
                            buffer_id: *buf_id,
                            namespace: OverlayNamespace::from_string(ns.clone()),
                        });
                    let _ = self
                        .command_sender
                        .send(PluginCommand::ClearSoftBreakNamespace {
                            buffer_id: *buf_id,
                            namespace: OverlayNamespace::from_string(ns.clone()),
                        });
                }
            }

            // Note: Virtual lines have no namespace-based clear command in the API.
            // They will persist until the buffer is closed. This is acceptable for now
            // since most plugins re-create virtual lines on init anyway.

            // Clear line indicator namespaces
            let mut seen_li_ns: std::collections::HashSet<(usize, String)> =
                std::collections::HashSet::new();
            for (buf_id, ns) in &tracked.line_indicator_namespaces {
                if seen_li_ns.insert((buf_id.0, ns.clone())) {
                    let _ = self
                        .command_sender
                        .send(PluginCommand::ClearLineIndicators {
                            buffer_id: *buf_id,
                            namespace: ns.clone(),
                        });
                }
            }

            // Clear scrollbar marker namespaces
            let mut seen_sb_ns: std::collections::HashSet<(usize, String)> =
                std::collections::HashSet::new();
            for (buf_id, ns) in &tracked.scrollbar_marker_namespaces {
                if seen_sb_ns.insert((buf_id.0, ns.clone())) {
                    let _ = self
                        .command_sender
                        .send(PluginCommand::ClearScrollbarMarkers {
                            buffer_id: *buf_id,
                            namespace: ns.clone(),
                        });
                }
            }

            // Remove virtual text items
            let mut seen_vt: std::collections::HashSet<(usize, String)> =
                std::collections::HashSet::new();
            for (buf_id, vt_id) in &tracked.virtual_text_ids {
                if seen_vt.insert((buf_id.0, vt_id.clone())) {
                    let _ = self.command_sender.send(PluginCommand::RemoveVirtualText {
                        buffer_id: *buf_id,
                        virtual_text_id: vt_id.clone(),
                    });
                }
            }

            // Clear file explorer decoration namespaces
            let mut seen_fe_ns: std::collections::HashSet<String> =
                std::collections::HashSet::new();
            for ns in &tracked.file_explorer_namespaces {
                if seen_fe_ns.insert(ns.clone()) {
                    let _ = self
                        .command_sender
                        .send(PluginCommand::ClearFileExplorerDecorations {
                            namespace: ns.clone(),
                        });
                    let _ = self
                        .command_sender
                        .send(PluginCommand::ClearFileExplorerSlots {
                            namespace: ns.clone(),
                        });
                }
            }

            // Deactivate contexts set by this plugin
            let mut seen_ctx: std::collections::HashSet<String> = std::collections::HashSet::new();
            for ctx_name in &tracked.contexts_set {
                if seen_ctx.insert(ctx_name.clone()) {
                    let _ = self.command_sender.send(PluginCommand::SetContext {
                        name: ctx_name.clone(),
                        active: false,
                    });
                }
            }

            // --- Phase 3: Resource cleanup ---

            // Kill background processes spawned by this plugin
            for process_id in &tracked.background_process_ids {
                let _ = self
                    .command_sender
                    .send(PluginCommand::KillBackgroundProcess {
                        process_id: *process_id,
                    });
            }

            // Remove scroll sync groups created by this plugin
            for group_id in &tracked.scroll_sync_group_ids {
                let _ = self
                    .command_sender
                    .send(PluginCommand::RemoveScrollSyncGroup {
                        group_id: *group_id,
                    });
            }

            // Close virtual buffers created by this plugin. Forced: a panel
            // the plugin wrote into counts as modified, and without this an
            // unloaded plugin left its panels behind — one more per reload.
            for buffer_id in &tracked.virtual_buffer_ids {
                let _ = self.command_sender.send(PluginCommand::CloseBuffer {
                    buffer_id: *buffer_id,
                    force: true,
                });
            }

            // Close composite buffers created by this plugin
            for buffer_id in &tracked.composite_buffer_ids {
                let _ = self
                    .command_sender
                    .send(PluginCommand::CloseCompositeBuffer {
                        buffer_id: *buffer_id,
                    });
            }

            // Close terminals created by this plugin
            for terminal_id in &tracked.terminal_ids {
                let _ = self.command_sender.send(PluginCommand::CloseTerminal {
                    terminal_id: *terminal_id,
                });
            }

            // Drop any file watchers this plugin registered. The
            // editor side ignores unknown handles, so it's safe to
            // resend on partial failures.
            for handle in &tracked.watch_handles {
                let _ = self
                    .command_sender
                    .send(PluginCommand::UnwatchPath { handle: *handle });
            }

            // Stop this plugin's timers. Without this a hot-reload — the
            // normal inner loop of plugin development — would leave the
            // previous copy's `setInterval` ticking into a handler that no
            // longer exists, once per reload, forever.
            for timer_id in &tracked.timer_ids {
                let _ = self.command_sender.send(PluginCommand::ClearPluginTimer {
                    timer_id: *timer_id,
                });
            }

            // Drop the plugin's right-click menu items.
            if tracked.has_context_menu_items {
                let _ = self
                    .command_sender
                    .send(PluginCommand::RemoveContextMenuItems {
                        plugin_name: plugin_name.to_string(),
                    });
            }

            // Drop the plugin's edit rules (all of its sets at once).
            if !tracked.edit_rule_ids.is_empty() {
                let _ = self
                    .command_sender
                    .send(PluginCommand::UnregisterEditRules {
                        plugin_name: plugin_name.to_string(),
                        id: None,
                    });
            }

            // Close the machines this plugin opened. No callback: the promise is
            // in the heap being discarded. Closing twice is a no-op editor-side.
            for machine in &tracked.machine_ids {
                let _ = self.command_sender.send(PluginCommand::CloseMachine {
                    machine: *machine,
                    callback_id: None,
                });
            }
        }

        // Clean up any pending async resource owner entries for this plugin
        if let Ok(mut owners) = self.async_resource_owners.lock() {
            owners.retain(|_, name| name != plugin_name);
        }

        // Drop any plugin-API exports (design M3) this plugin published.
        self.plugin_api_exports
            .borrow_mut()
            .retain(|_, (exporter, _)| exporter != plugin_name);

        // Clear collision tracking maps so another plugin can re-register these names
        self.registered_command_names
            .borrow_mut()
            .retain(|_, pname| pname != plugin_name);
        self.registered_grammar_languages
            .borrow_mut()
            .retain(|_, pname| pname != plugin_name);
        self.registered_language_configs
            .borrow_mut()
            .retain(|_, pname| pname != plugin_name);
        self.registered_lsp_servers
            .borrow_mut()
            .retain(|_, pname| pname != plugin_name);

        tracing::debug!(
            "cleanup_plugin: cleaned up runtime state for plugin '{}'",
            plugin_name
        );
    }

    /// Emit an event to all registered handlers
    pub async fn emit(&mut self, event_name: &str, event_data: &serde_json::Value) -> Result<bool> {
        self.emit_to(event_name, event_data, None).await
    }

    /// Emit an event to registered handlers. When `target` is set, only
    /// handlers registered by that plugin run — events owned by a single
    /// plugin (a panel's `widget_event`) are never broadcast to others.
    pub async fn emit_to(
        &mut self,
        event_name: &str,
        event_data: &serde_json::Value,
        target: Option<&str>,
    ) -> Result<bool> {
        tracing::trace!("emit: event '{}' with data: {:?}", event_name, event_data);

        self.services
            .set_js_execution_state(format!("hook '{}'", event_name));

        // Stamp the hook's `(buffer_id, epoch)` (carried by `lines_changed` etc.)
        // so every coordinate-bearing command the handlers emit *for that buffer*
        // is auto-tagged with the buffer version it was computed against — the
        // editor remaps stale coordinates on apply. Saved/restored to nest
        // correctly if a handler emits another event. Both fields must be
        // present; an event without an `epoch` (or `buffer_id`) clears it to
        // `None`, which is correct: its commands carry no stale coordinate.
        let prev_epoch = self.current_hook_epoch.get();
        let hook_epoch = event_data
            .get("epoch")
            .and_then(|v| v.as_u64())
            .zip(event_data.get("buffer_id").and_then(|v| v.as_u64()))
            .map(|(epoch, buffer_id)| (buffer_id as u32, epoch));
        self.current_hook_epoch.set(hook_epoch);

        let handlers = self
            .event_handlers
            .read()
            .expect("event_handlers poisoned")
            .get(event_name)
            .cloned();
        // The handlers' commands go to the editor together, so no frame is
        // drawn from half of them (see `PluginCommand::Batch`). Only what they
        // send while they run: a handler cannot block on the editor, and what
        // runs after an `await` is sent as it comes.
        let opened = self.command_sender.open_batch();
        if let Some(handler_pairs) = handlers {
            let plugin_contexts = self.plugin_contexts.borrow();
            for handler in &handler_pairs {
                if target.is_some_and(|t| t != handler.plugin_name) {
                    continue;
                }
                let Some(context) = plugin_contexts.get(&handler.plugin_name) else {
                    continue;
                };
                context.with(|ctx| {
                    call_handler(&ctx, &handler.handler_name, event_data);
                });
            }
        }

        if opened {
            self.command_sender.close_batch();
        }

        self.current_hook_epoch.set(prev_epoch);
        self.services.clear_js_execution_state();
        Ok(true)
    }

    /// Check if any handlers are registered for an event
    pub fn has_handlers(&self, event_name: &str) -> bool {
        self.event_handlers
            .read()
            .expect("event_handlers poisoned")
            .get(event_name)
            .map(|v| !v.is_empty())
            .unwrap_or(false)
    }

    /// Start an action without waiting for async operations to complete.
    /// This is useful when the calling thread needs to continue processing
    /// ResolveCallback requests that the action may be waiting for.
    /// Start a registered action. `args_json`, when set, must be a JSON object
    /// literal; it is handed to the handler as its single argument, which is
    /// how a `RunCommand` over the agent command channel passes its `k=v` args
    /// to a plugin command. `None` calls the handler with no arguments.
    ///
    /// `request_id`, when set, makes the call *answerable*: the handler's
    /// return value — awaited first if it is a promise — is reported back to
    /// the editor under that id via `editor.completeCommand`, and a throw or
    /// rejection is reported as a failure. The wrapper lives here rather than
    /// in every plugin because a handler should stay an ordinary function that
    /// returns a value; and it cannot be an `await` on the Rust side, because
    /// the handler's own host calls only resolve on later editor ticks, which
    /// this thread must stay free to service.
    pub fn start_action(
        &mut self,
        action_name: &str,
        args_json: Option<&str>,
        request_id: Option<u64>,
    ) -> Result<()> {
        // Handle text input from a mode that was defined with
        // `allowTextInput`. The host dispatches the mode-qualified form
        // `mode_text_input@<mode>:<char>`; resolve it to the plugin that
        // defined *that* mode, and fall back to the bare `mode_text_input`
        // registration for the unqualified form (and for a mode defined
        // before this qualification existed). The character is everything
        // after the first `:`, so a typed `:` survives intact.
        let qualified = action_name
            .strip_prefix("mode_text_input@")
            .and_then(|rest| rest.split_once(':'));
        if qualified.is_some() || action_name.starts_with("mode_text_input:") {
            // Nothing in-tree produces this string encoding anymore —
            // the host dispatches typed ModeTextInput requests. This
            // parse survives only for user keymaps that bound the
            // string form directly; the warning is the signal for when
            // it can be deleted.
            tracing::warn!(
                action = action_name,
                "deprecated mode_text_input string encoding — bind the mode's \
                 text-input action instead; this compatibility parse will be removed"
            );
        }
        let (lookup_name, fallback_name, text_input_char) = match qualified {
            Some((mode, ch)) => (
                format!("mode_text_input@{}", mode),
                Some("mode_text_input"),
                Some(ch.to_string()),
            ),
            None => match action_name.strip_prefix("mode_text_input:") {
                Some(ch) => ("mode_text_input".to_string(), None, Some(ch.to_string())),
                None => (action_name.to_string(), None, None),
            },
        };
        self.start_action_resolved(
            action_name,
            lookup_name,
            fallback_name,
            text_input_char,
            args_json,
            request_id,
        )
    }

    /// Typed fast lane for a mode's printable text input. Carries the
    /// mode and the typed text as structured fields instead of the
    /// legacy `mode_text_input@<mode>:<char>` action-name encoding
    /// (which `start_action` still parses for keymap-bound plugin
    /// actions). Rides the same request channel as every other
    /// dispatched action, so a mode's own bindings (Backspace, Space,
    /// ...) and plain characters stay strictly ordered.
    pub fn start_mode_text_input(&mut self, mode: Option<&str>, text: &str) -> Result<()> {
        let (lookup_name, fallback_name) = match mode {
            // A mode-qualified dispatch resolves to the plugin that
            // defined that mode, falling back to the bare registration
            // (and finally to a main-context global of the bare name).
            Some(m) => (format!("mode_text_input@{}", m), Some("mode_text_input")),
            None => ("mode_text_input".to_string(), None),
        };
        self.start_action_resolved(
            "mode_text_input",
            lookup_name,
            fallback_name,
            Some(text.to_string()),
            None,
            None,
        )
    }

    /// Shared tail of [`start_action`] / [`start_mode_text_input`]:
    /// resolve the handler registration and invoke it. `lookup_name` is
    /// the primary registration key, `fallback_name` the secondary; a
    /// `text_input_char` is passed to the handler as `({text})`.
    fn start_action_resolved(
        &mut self,
        action_name: &str,
        lookup_name: String,
        fallback_name: Option<&str>,
        text_input_char: Option<String>,
        args_json: Option<&str>,
        request_id: Option<u64>,
    ) -> Result<()> {
        let pair = {
            let registered = self.registered_actions.borrow();
            registered
                .get(&lookup_name)
                .or_else(|| fallback_name.and_then(|n| registered.get(n)))
                .cloned()
        };
        let (plugin_name, function_name) = match pair {
            Some(handler) => (handler.plugin_name, handler.handler_name),
            // No registration: fall back to a global function of the same
            // name in the main context. For text input that is the bare
            // handler name — the qualified lookup key is not a function.
            None if text_input_char.is_some() => {
                ("main".to_string(), "mode_text_input".to_string())
            }
            None => ("main".to_string(), lookup_name.to_string()),
        };

        let plugin_contexts = self.plugin_contexts.borrow();
        let context = plugin_contexts
            .get(&plugin_name)
            .unwrap_or(&self.main_context);

        // Track execution state for signal handler debugging
        self.services
            .set_js_execution_state(format!("action '{}' (fn: {})", action_name, function_name));

        // Every action — including each tick of a plugin's `setInterval` —
        // comes through here, so these lines are `trace` (#3899).
        tracing::trace!(
            "start_action: BEGIN '{}' -> function '{}'",
            action_name,
            function_name
        );

        // Just call the function - don't try to await or drive Promises.
        // For mode_text_input, pass the character as a JSON-encoded argument;
        // for a caller-supplied args object (the command channel), pass that.
        let call_args = if let Some(ref ch) = text_input_char {
            let escaped = ch.replace('\\', "\\\\").replace('\"', "\\\"");
            format!("({{text:\"{}\"}})", escaped)
        } else if let Some(json) = args_json {
            format!("({})", json)
        } else {
            "()".to_string()
        };

        // Look the handler up by *key*, not by property path: a handler name
        // is an arbitrary string a plugin chose, and plugin ids carry
        // hyphens (`_finder_git-grep_preview_tick`). Interpolated after a
        // dot, such a name parses as an expression — `git` minus
        // `grep_preview_tick` — and the call fails with a ReferenceError
        // naming half of it. `js_global_accessor` quotes it instead.
        let fn_ref = js_global_accessor(&function_name);

        let code = match request_id {
            // Answerable call: settle the request with whatever the handler
            // returns (awaiting a promise), or with its error.
            Some(rid) => format!(
                r#"
            (function() {{
                var __rid = {rid};
                var __done = function(ok, value, err) {{
                    var out = null;
                    if (ok && value !== undefined && value !== null) {{
                        try {{ out = JSON.stringify(value); }} catch (e) {{ out = String(value); }}
                    }}
                    editor.completeCommand(__rid, ok, out, err);
                }};
                try {{
                    if (typeof {fn} === 'function') {{
                        Promise.resolve({fn}{args}).then(
                            function(r) {{ __done(true, r, null); }},
                            function(e) {{ __done(false, null, (e && e.message) ? String(e.message) : String(e)); }}
                        );
                    }} else {{
                        __done(false, null, 'command handler {fn} is not defined');
                    }}
                }} catch (e) {{
                    __done(false, null, (e && e.message) ? String(e.message) : String(e));
                }}
            }})();
            "#,
                rid = rid,
                fn = fn_ref,
                args = call_args
            ),
            None => format!(
                r#"
            (function() {{
                try {{
                    if (typeof {fn} === 'function') {{
                        {fn}{args};
                    }} else {{
                        console.error('[JS] Action {action} is not defined as a global function');
                    }}
                }} catch (e) {{
                    console.error('[JS] Action {action} error:', e);
                }}
            }})();
            "#,
                fn = fn_ref,
                action = action_name,
                args = call_args
            ),
        };

        tracing::trace!("start_action: evaluating JS code");
        context.with(|ctx| {
            if let Err(e) = ctx.eval::<fresh_js::Value, _>(code.as_bytes()) {
                log_js_error(&ctx, e, &format!("action {}", action_name));
            }
            tracing::trace!("start_action: running pending microtasks");
            // Run any immediate microtasks
            run_pending_jobs_checked(&ctx, &format!("start_action {}", action_name));
        });

        tracing::trace!("start_action: END '{}'", action_name);

        // Clear execution state (action started, may still be running async)
        self.services.clear_js_execution_state();

        Ok(())
    }

    /// Execute a registered action by name
    pub async fn execute_action(&mut self, action_name: &str) -> Result<()> {
        // First check if there's a registered command mapping
        let pair = self.registered_actions.borrow().get(action_name).cloned();
        let (plugin_name, function_name) = match pair {
            Some(handler) => (handler.plugin_name, handler.handler_name),
            None => ("main".to_string(), action_name.to_string()),
        };

        let plugin_contexts = self.plugin_contexts.borrow();
        let context = plugin_contexts
            .get(&plugin_name)
            .unwrap_or(&self.main_context);

        tracing::debug!(
            "execute_action: '{}' -> function '{}'",
            action_name,
            function_name
        );

        // Call the function and await if it returns a Promise
        // We use a global _executeActionResult to pass the result back
        let code = format!(
            r#"
            (async function() {{
                try {{
                    if (typeof {fn} === 'function') {{
                        const result = {fn}();
                        // If it's a Promise, await it
                        if (result && typeof result.then === 'function') {{
                            await result;
                        }}
                    }} else {{
                        console.error('Action {action} is not defined as a global function');
                    }}
                }} catch (e) {{
                    console.error('Action {action} error:', e);
                }}
            }})();
            "#,
            fn = js_global_accessor(&function_name),
            action = action_name
        );

        context.with(|ctx| {
            // Eval returns a Promise for the async IIFE, which we need to drive
            match ctx.eval::<fresh_js::Value, _>(code.as_bytes()) {
                Ok(value) => {
                    // If it's a Promise, we need to drive the runtime to completion
                    if value.is_object() {
                        if let Some(obj) = value.as_object() {
                            // Check if it's a Promise by looking for 'then' method
                            if obj.get::<_, fresh_js::Function>("then").is_ok() {
                                // Drive the runtime to process the promise
                                // QuickJS processes promises synchronously when we drain the job queue
                                run_pending_jobs_checked(
                                    &ctx,
                                    &format!("execute_action {} promise", action_name),
                                );
                            }
                        }
                    }
                }
                Err(e) => {
                    log_js_error(&ctx, e, &format!("action {}", action_name));
                }
            }
        });

        Ok(())
    }

    /// Poll the event loop once to run any pending microtasks
    /// Wake the editor if commands went to it since the last call, so it
    /// carries them out now: once per turn of the plugin thread, not per
    /// command.
    pub fn wake_editor_if_sent(&self) {
        if self.command_sender.sent.replace(false) {
            self.services.wake_editor();
        }
    }

    pub fn poll_event_loop_once(&mut self) -> bool {
        // The job queue belongs to the runtime, not to a context, so this
        // covers every plugin's jobs.
        let had_work = self.runtime.is_job_pending();

        // Poll main context
        self.main_context.with(|ctx| {
            run_pending_jobs_checked(&ctx, "poll_event_loop main");
        });

        // Poll all plugin contexts
        let contexts = self.plugin_contexts.borrow().clone();
        for (name, context) in contexts {
            context.with(|ctx| {
                run_pending_jobs_checked(&ctx, &format!("poll_event_loop {}", name));
            });
        }
        had_work
    }

    /// Send a status message to the editor
    pub fn send_status(&self, message: String) {
        let _ = self
            .command_sender
            .send(PluginCommand::SetStatus { message });
    }

    /// Send a hook-completed sentinel to the editor.
    /// This signals that all commands from the hook have been sent,
    /// allowing the render loop to wait deterministically.
    pub fn send_hook_completed(&self, hook_name: String) {
        let _ = self
            .command_sender
            .send(PluginCommand::HookCompleted { hook_name });
    }

    /// Resolve a pending async callback with a result (called from Rust when async op completes)
    ///
    /// Takes a JSON string which is parsed and converted to a proper JS value.
    /// This avoids string interpolation with eval for better type safety.
    pub fn resolve_callback(
        &mut self,
        callback_id: fresh_core::api::JsCallbackId,
        result_json: &str,
    ) {
        let id = callback_id.as_u64();
        // Every awaited host call resolves here: `trace` (#3899).
        tracing::trace!("resolve_callback: starting for callback_id={}", id);

        // Find the plugin name and then context for this callback
        let plugin_name = {
            let mut contexts = self.callback_contexts.borrow_mut();
            contexts.remove(&id)
        };

        let Some(name) = plugin_name else {
            tracing::warn!("resolve_callback: No plugin found for callback_id={}", id);
            return;
        };

        // A background process's id is its callback id; its callback
        // settling means the process has exited.
        forget_background_process(&self.plugin_tracked_state, id);

        // Record a virtual buffer against the plugin that asked for it, so
        // unload can close it.
        //
        // This has to happen here rather than in the `PluginResponse`
        // handler, because every `createVirtualBuffer*` path answers by
        // resolving the callback directly and never emits
        // `PluginResponse::VirtualBufferCreated` — so the tracking that
        // cleanup relies on was never populated, and `virtual_buffer_ids`
        // stayed empty. The visible cost was that `edit → reload → run`, the
        // documented plugin dev loop, left the previous panel open and
        // stacked a new one every iteration.
        //
        // `async_resource_owners` holds an entry only for the calls that
        // create a tracked resource, and the kinds that *do* answer through
        // `PluginResponse` have already removed theirs by now — so an entry
        // still present here, whose result carries a `bufferId`, is a
        // virtual buffer.
        let owned_resource = self
            .async_resource_owners
            .lock()
            .ok()
            .and_then(|mut owners| owners.remove(&id));
        if owned_resource.is_some() {
            if let Some(buffer_id) = serde_json::from_str::<serde_json::Value>(result_json)
                .ok()
                .and_then(|v| v.get("bufferId").and_then(serde_json::Value::as_u64))
            {
                self.plugin_tracked_state
                    .borrow_mut()
                    .entry(name.clone())
                    .or_default()
                    .virtual_buffer_ids
                    .push(BufferId(buffer_id as usize));
            }
        }

        let plugin_contexts = self.plugin_contexts.borrow();
        let Some(context) = plugin_contexts.get(&name) else {
            tracing::warn!("resolve_callback: Context lost for plugin {}", name);
            return;
        };

        context.with(|ctx| {
            // Parse JSON string to serde_json::Value
            let json_value: serde_json::Value = match serde_json::from_str(result_json) {
                Ok(v) => v,
                Err(e) => {
                    tracing::error!(
                        "resolve_callback: failed to parse JSON for callback_id={}: {}",
                        id,
                        e
                    );
                    return;
                }
            };

            // Convert to JS value using rquickjs_serde
            let js_value = match fresh_js::serde::to_value(ctx.clone(), &json_value) {
                Ok(v) => v,
                Err(e) => {
                    tracing::error!(
                        "resolve_callback: failed to convert to JS value for callback_id={}: {}",
                        id,
                        e
                    );
                    return;
                }
            };

            // Get _resolveCallback function from globalThis
            let globals = ctx.globals();
            let resolve_fn: fresh_js::Function = match globals.get("_resolveCallback") {
                Ok(f) => f,
                Err(e) => {
                    tracing::error!(
                        "resolve_callback: _resolveCallback not found for callback_id={}: {:?}",
                        id,
                        e
                    );
                    return;
                }
            };

            // Call the function with callback_id (as u64) and the JS value
            if let Err(e) = resolve_fn.call::<_, ()>((id, js_value)) {
                log_js_error(&ctx, e, &format!("resolving callback {}", id));
            }

            // IMPORTANT: Run pending jobs to process Promise continuations
            run_pending_jobs_checked(&ctx, &format!("resolve_callback {}", id));
        });
    }

    /// Reject a pending async callback with an error (called from Rust when async op fails)
    pub fn reject_callback(&mut self, callback_id: fresh_core::api::JsCallbackId, error: &str) {
        let id = callback_id.as_u64();

        // Find the plugin name and then context for this callback
        let plugin_name = {
            let mut contexts = self.callback_contexts.borrow_mut();
            contexts.remove(&id)
        };

        let Some(name) = plugin_name else {
            tracing::warn!("reject_callback: No plugin found for callback_id={}", id);
            return;
        };

        forget_background_process(&self.plugin_tracked_state, id);

        let plugin_contexts = self.plugin_contexts.borrow();
        let Some(context) = plugin_contexts.get(&name) else {
            tracing::warn!("reject_callback: Context lost for plugin {}", name);
            return;
        };

        context.with(|ctx| {
            // Get _rejectCallback function from globalThis
            let globals = ctx.globals();
            let reject_fn: fresh_js::Function = match globals.get("_rejectCallback") {
                Ok(f) => f,
                Err(e) => {
                    tracing::error!(
                        "reject_callback: _rejectCallback not found for callback_id={}: {:?}",
                        id,
                        e
                    );
                    return;
                }
            };

            // Call the function with callback_id (as u64) and error string
            if let Err(e) = reject_fn.call::<_, ()>((id, error)) {
                log_js_error(&ctx, e, &format!("rejecting callback {}", id));
            }

            // IMPORTANT: Run pending jobs to process Promise continuations
            run_pending_jobs_checked(&ctx, &format!("reject_callback {}", id));
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use fresh_core::api::{BufferInfo, CursorInfo};
    use std::sync::mpsc;

    /// Helper to create a backend with a command receiver for testing
    fn create_test_backend() -> (QuickJsBackend, mpsc::Receiver<PluginCommand>) {
        let (tx, rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        let services = Arc::new(TestServiceBridge::new());
        let backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();
        (backend, rx)
    }

    struct TestServiceBridge {
        en_strings: std::sync::Mutex<HashMap<String, String>>,
        fs: Arc<dyn fresh_core::services::PluginFilesystem>,
    }

    impl TestServiceBridge {
        fn new() -> Self {
            Self {
                en_strings: std::sync::Mutex::new(HashMap::new()),
                fs: Arc::new(StdTestFilesystem),
            }
        }

        /// Build a bridge whose plugin filesystem is `fs`, to assert that the
        /// file-I/O plugin APIs route through the bridge rather than `std::fs`.
        fn with_fs(fs: Arc<dyn fresh_core::services::PluginFilesystem>) -> Self {
            Self {
                en_strings: std::sync::Mutex::new(HashMap::new()),
                fs,
            }
        }
    }

    /// A `std::fs`-backed [`PluginFilesystem`](fresh_core::services::PluginFilesystem)
    /// used only by these unit tests. It stands in for the editor's authority
    /// filesystem so the file-I/O plugin APIs can be exercised against real
    /// temp paths without an `Editor`.
    struct StdTestFilesystem;

    impl fresh_core::services::PluginFilesystem for StdTestFilesystem {
        fn read_file(&self, path: &Path) -> Option<Vec<u8>> {
            std::fs::read(path).ok()
        }
        fn write_file(&self, path: &Path, contents: &[u8]) -> bool {
            if let Some(parent) = path.parent() {
                if !parent.as_os_str().is_empty()
                    && !parent.exists()
                    && std::fs::create_dir_all(parent).is_err()
                {
                    return false;
                }
            }
            std::fs::write(path, contents).is_ok()
        }
        fn replace_file(&self, path: &Path, contents: &[u8]) -> bool {
            self.write_file(path, contents)
        }
        fn exists(&self, path: &Path) -> bool {
            path.exists()
        }
        fn read_dir(&self, path: &Path) -> Vec<fresh_core::api::DirEntry> {
            match std::fs::read_dir(path) {
                Ok(entries) => entries
                    .filter_map(|e| e.ok())
                    .map(|entry| {
                        let meta = entry.metadata().ok();
                        fresh_core::api::DirEntry {
                            name: entry.file_name().to_string_lossy().to_string(),
                            is_file: meta.as_ref().map(|m| m.is_file()).unwrap_or(false),
                            is_dir: meta.as_ref().map(|m| m.is_dir()).unwrap_or(false),
                        }
                    })
                    .collect(),
                Err(_) => Vec::new(),
            }
        }
        fn create_dir_all(&self, path: &Path) -> bool {
            path.is_dir() || std::fs::create_dir_all(path).is_ok()
        }
        fn stat(&self, path: &Path) -> Option<fresh_core::services::PluginFileStat> {
            let m = std::fs::metadata(path).ok()?;
            Some(fresh_core::services::PluginFileStat {
                is_file: m.is_file(),
                is_dir: m.is_dir(),
                size: m.len(),
                readonly: m.permissions().readonly(),
            })
        }
        fn canonicalize(&self, path: &Path) -> Option<PathBuf> {
            std::fs::canonicalize(path).ok()
        }
    }

    impl fresh_core::services::PluginServiceBridge for TestServiceBridge {
        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
        fn authority_filesystem(
            &self,
            _window: Option<&fresh_core::WindowId>,
        ) -> Arc<dyn fresh_core::services::PluginFilesystem> {
            Arc::clone(&self.fs)
        }
        fn local_filesystem(&self) -> Arc<dyn fresh_core::services::PluginFilesystem> {
            Arc::new(StdTestFilesystem)
        }
        fn translate(
            &self,
            _plugin_name: &str,
            key: &str,
            _args: &HashMap<String, String>,
        ) -> String {
            self.en_strings
                .lock()
                .unwrap()
                .get(key)
                .cloned()
                .unwrap_or_else(|| key.to_string())
        }
        fn current_locale(&self) -> String {
            "en".to_string()
        }
        fn set_js_execution_state(&self, _state: String) {}
        fn clear_js_execution_state(&self) {}
        fn get_theme_schema(&self) -> serde_json::Value {
            serde_json::json!({})
        }
        fn get_builtin_themes(&self) -> serde_json::Value {
            serde_json::json!([])
        }
        fn get_all_themes(&self) -> serde_json::Value {
            serde_json::json!({})
        }
        fn register_command(&self, _command: fresh_core::command::Command) {}
        fn unregister_command(&self, _name: &str) {}
        fn unregister_commands_by_prefix(&self, _prefix: &str) {}
        fn unregister_commands_by_plugin(&self, _plugin_name: &str) {}
        fn plugins_dir(&self) -> std::path::PathBuf {
            std::path::PathBuf::from("/tmp/plugins")
        }
        fn config_dir(&self) -> std::path::PathBuf {
            std::path::PathBuf::from("/tmp/config")
        }
        fn data_dir(&self) -> std::path::PathBuf {
            std::path::PathBuf::from("/tmp/data")
        }
        fn get_theme_data(&self, _name: &str) -> Option<serde_json::Value> {
            None
        }
        fn save_theme_file(&self, _name: &str, _content: &str) -> Result<String, String> {
            Err("not implemented in test".to_string())
        }
        fn theme_file_exists(&self, _name: &str) -> bool {
            false
        }
    }

    #[test]
    fn test_quickjs_backend_creation() {
        let backend = QuickJsBackend::new();
        assert!(backend.is_ok());
    }

    #[test]
    fn test_execute_simple_js() {
        let mut backend = QuickJsBackend::new().unwrap();
        let result = backend.execute_js("const x = 1 + 2;", "test.js");
        assert!(result.is_ok());
    }

    /// A plugin named like a file (`init.ts`) is reported under that name,
    /// not `init.ts.ts` (#3788).
    #[test]
    fn test_execute_source_error_names_init_ts_once() {
        let mut backend = QuickJsBackend::new().unwrap();
        let err = backend
            .execute_source("throw new Error('boom');", "init.ts", true)
            .unwrap_err()
            .to_string();
        assert!(err.contains("init.ts"), "{err}");
        assert!(!err.contains("init.ts.ts"), "{err}");
        assert!(backend.plugin_contexts.borrow().contains_key("init.ts"));
    }

    #[test]
    fn test_event_handler_registration() {
        let backend = QuickJsBackend::new().unwrap();

        // Initially no handlers
        assert!(!backend.has_handlers("test_event"));

        // Register a handler
        backend
            .event_handlers
            .write()
            .unwrap()
            .entry("test_event".to_string())
            .or_default()
            .push(PluginHandler {
                plugin_name: "test".to_string(),
                handler_name: "testHandler".to_string(),
            });

        // Now has handlers
        assert!(backend.has_handlers("test_event"));
    }

    // ==================== API Tests ====================

    #[test]
    fn test_api_set_status() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setStatus("Hello from test");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert_eq!(message, "Hello from test");
            }
            _ => panic!("Expected SetStatus command, got {:?}", cmd),
        }
    }

    /// `getPluginDir()` answers with the folder recorded as the plugin
    /// loaded. It used to be built from the plugin's name,
    /// `<plugins>/packages/<name>`, which for a bundle's plugin (in
    /// `<bundle>/plugins/`) does not exist.
    #[test]
    fn test_api_get_plugin_dir_is_the_recorded_folder() {
        let (mut backend, rx) = create_test_backend();
        let report = "getEditor().setStatus(getEditor().getPluginDir());";
        let answer = |backend: &mut QuickJsBackend| {
            backend.execute_js(report, "/x/helper.js").unwrap();
            match rx.try_recv().unwrap() {
                PluginCommand::SetStatus { message } => PathBuf::from(message),
                cmd => panic!("Expected SetStatus command, got {:?}", cmd),
            }
        };

        backend.set_plugin_dir("helper", Some(PathBuf::from("/config/bundles/packages/b")));
        assert_eq!(
            answer(&mut backend),
            PathBuf::from("/config/bundles/packages/b")
        );

        // Not loaded from a file: the name-based folder, as before.
        backend.set_plugin_dir("helper", None);
        assert!(answer(&mut backend).ends_with("packages/helper"));
    }

    /// `handle.kill()` on a `spawnProcess` / `spawnHostProcess` handle asks
    /// the editor to kill that very process. The wrappers look the binding
    /// up by name and quietly return `false` when it is missing, so a binding
    /// exposed under any other name turns every kill into a no-op that
    /// leaves the child running.
    #[test]
    fn test_api_process_handle_kill_reaches_the_editor() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.spawnProcess("git", ["status"], "/tmp").kill();
            editor.spawnHostProcess("git", ["status"], "/tmp").kill();
        "#,
                "test.js",
            )
            .unwrap();

        let spawned: Vec<PluginCommand> = rx.try_iter().collect();
        let started: Vec<u64> = spawned
            .iter()
            .filter_map(|cmd| match cmd {
                PluginCommand::SpawnProcess { callback_id, .. }
                | PluginCommand::SpawnHostProcess { callback_id, .. } => Some(callback_id.as_u64()),
                _ => None,
            })
            .collect();
        let killed: Vec<u64> = spawned
            .iter()
            .filter_map(|cmd| match cmd {
                PluginCommand::KillHostProcess { process_id } => Some(*process_id),
                _ => None,
            })
            .collect();
        assert_eq!(started.len(), 2, "both spawns should be sent: {spawned:?}");
        assert_eq!(
            killed, started,
            "each kill should name its spawn: {spawned:?}"
        );
    }

    /// `runOnTarget` (the active window's machine) returns a handle like
    /// `spawnProcess` does: it carries `stdoutTo` to the editor, and its
    /// `kill()` names that very run, so a superseded command can be stopped.
    #[test]
    fn test_api_run_on_target_streams_and_kills() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const run = editor.runOnTarget("rg", ["x"], "/src", "/tmp/out.txt");
            if (typeof run.then !== "function") throw new Error("not awaitable");
            run.kill();
        "#,
                "test.js",
            )
            .unwrap();

        let sent: Vec<PluginCommand> = rx.try_iter().collect();
        let run = sent.iter().find_map(|cmd| match cmd {
            PluginCommand::RunOnTarget {
                machine,
                program,
                cwd,
                stdout_to,
                callback_id,
                ..
            } => Some((
                *machine,
                program.clone(),
                cwd.clone(),
                stdout_to.clone(),
                callback_id.as_u64(),
            )),
            _ => None,
        });
        let Some((machine, program, cwd, stdout_to, id)) = run else {
            panic!("no RunOnTarget sent: {sent:?}");
        };
        assert_eq!(machine, None, "the active window's machine");
        assert_eq!(program, "rg");
        assert_eq!(cwd.as_deref(), Some("/src"));
        assert_eq!(stdout_to, Some(std::path::PathBuf::from("/tmp/out.txt")));
        assert!(
            sent.iter()
                .any(|cmd| matches!(cmd, PluginCommand::KillHostProcess { process_id } if *process_id == id)),
            "kill() should name the run: {sent:?}"
        );
    }

    #[test]
    fn test_api_register_command() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.myTestHandler = function() { };
            editor.registerCommand("Test Command", "A test command", "myTestHandler", null);
        "#,
                "test_plugin.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::RegisterCommand { command } => {
                assert_eq!(command.name, "Test Command");
                assert_eq!(command.description, "A test command");
                // Check that plugin_name contains the plugin name (derived from filename)
                assert_eq!(command.plugin_name, "test_plugin");
            }
            _ => panic!("Expected RegisterCommand, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_define_mode() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.defineMode("test-mode", [
                ["a", "action_a"],
                ["b", "action_b"]
            ]);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::DefineMode {
                name,
                bindings,
                read_only,
                allow_text_input,
                inherit_normal_bindings,
                plugin_name,
                ..
            } => {
                assert_eq!(name, "test-mode");
                assert_eq!(bindings.len(), 2);
                assert_eq!(bindings[0], ("a".to_string(), "action_a".to_string()));
                assert_eq!(bindings[1], ("b".to_string(), "action_b".to_string()));
                assert!(!read_only);
                assert!(!allow_text_input);
                assert!(!inherit_normal_bindings);
                assert!(plugin_name.is_some());
            }
            _ => panic!("Expected DefineMode, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_editor_mode() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setEditorMode("vi-normal");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetEditorMode { mode } => {
                assert_eq!(mode, Some("vi-normal".to_string()));
            }
            _ => panic!("Expected SetEditorMode, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_and_clear_input_mode() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setInputMode("vi-normal");
            editor.setInputMode(null);
        "#,
                "test.js",
            )
            .unwrap();

        match rx.try_recv().unwrap() {
            PluginCommand::SetInputMode { mode } => {
                assert_eq!(mode, Some("vi-normal".to_string()));
            }
            cmd => panic!("Expected SetInputMode, got {:?}", cmd),
        }
        match rx.try_recv().unwrap() {
            PluginCommand::SetInputMode { mode } => assert!(mode.is_none()),
            cmd => panic!("Expected SetInputMode with None, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_clear_editor_mode() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setEditorMode(null);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetEditorMode { mode } => {
                assert!(mode.is_none());
            }
            _ => panic!("Expected SetEditorMode with None, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_insert_at_cursor() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.insertAtCursor("Hello, World!");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::InsertAtCursor { text } => {
                assert_eq!(text, "Hello, World!");
            }
            _ => panic!("Expected InsertAtCursor, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_context() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setContext("myContext", true);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetContext { name, active } => {
                assert_eq!(name, "myContext");
                assert!(active);
            }
            _ => panic!("Expected SetContext, got {:?}", cmd),
        }
    }

    #[tokio::test]
    async fn test_execute_action_sync_function() {
        let (mut backend, rx) = create_test_backend();

        // Register the action explicitly so it knows to look in "test" plugin
        backend.registered_actions.borrow_mut().insert(
            "my_sync_action".to_string(),
            PluginHandler {
                plugin_name: "test".to_string(),
                handler_name: "my_sync_action".to_string(),
            },
        );

        // Define a sync function and register it
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.my_sync_action = function() {
                editor.setStatus("sync action executed");
            };
        "#,
                "test.js",
            )
            .unwrap();

        // Drain any setup commands
        while rx.try_recv().is_ok() {}

        // Execute the action
        backend.execute_action("my_sync_action").await.unwrap();

        // Check the command was sent
        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert_eq!(message, "sync action executed");
            }
            _ => panic!("Expected SetStatus from action, got {:?}", cmd),
        }
    }

    #[tokio::test]
    async fn test_execute_action_async_function() {
        let (mut backend, rx) = create_test_backend();

        // Register the action explicitly
        backend.registered_actions.borrow_mut().insert(
            "my_async_action".to_string(),
            PluginHandler {
                plugin_name: "test".to_string(),
                handler_name: "my_async_action".to_string(),
            },
        );

        // Define an async function
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.my_async_action = async function() {
                await Promise.resolve();
                editor.setStatus("async action executed");
            };
        "#,
                "test.js",
            )
            .unwrap();

        // Drain any setup commands
        while rx.try_recv().is_ok() {}

        // Execute the action
        backend.execute_action("my_async_action").await.unwrap();

        // Check the command was sent (async should complete)
        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert_eq!(message, "async action executed");
            }
            _ => panic!("Expected SetStatus from async action, got {:?}", cmd),
        }
    }

    #[tokio::test]
    async fn test_execute_action_with_registered_handler() {
        let (mut backend, rx) = create_test_backend();

        // Register an action with a different handler name
        backend.registered_actions.borrow_mut().insert(
            "my_action".to_string(),
            PluginHandler {
                plugin_name: "test".to_string(),
                handler_name: "actual_handler_function".to_string(),
            },
        );

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.actual_handler_function = function() {
                editor.setStatus("handler executed");
            };
        "#,
                "test.js",
            )
            .unwrap();

        // Drain any setup commands
        while rx.try_recv().is_ok() {}

        // Execute the action by name (should resolve to handler)
        backend.execute_action("my_action").await.unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert_eq!(message, "handler executed");
            }
            _ => panic!("Expected SetStatus, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_on_event_registration() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.myEventHandler = function() { };
            editor.on("bufferSave", "myEventHandler");
        "#,
                "test.js",
            )
            .unwrap();

        assert!(backend.has_handlers("bufferSave"));
    }

    #[test]
    fn test_api_off_event_unregistration() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.myEventHandler = function() { };
            editor.on("bufferSave", "myEventHandler");
            editor.off("bufferSave", "myEventHandler");
        "#,
                "test.js",
            )
            .unwrap();

        // Handler should be removed
        assert!(!backend.has_handlers("bufferSave"));
    }

    #[tokio::test]
    async fn test_emit_event() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.onSaveHandler = function(data) {
                editor.setStatus("saved: " + JSON.stringify(data));
            };
            editor.on("bufferSave", "onSaveHandler");
        "#,
                "test.js",
            )
            .unwrap();

        // Drain setup commands
        while rx.try_recv().is_ok() {}

        // Emit the event
        let event_data: serde_json::Value = serde_json::json!({"path": "/test.txt"});
        backend.emit("bufferSave", &event_data).await.unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert!(message.contains("/test.txt"));
            }
            _ => panic!("Expected SetStatus from event handler, got {:?}", cmd),
        }
    }

    #[tokio::test]
    async fn test_emit_to_targets_single_plugin() {
        // Two plugins register handlers for the same event. A targeted
        // emit must run only the named plugin's handler; an untargeted
        // emit reaches both.
        let (mut backend, rx) = create_test_backend();
        for name in ["alpha", "beta"] {
            backend
                .execute_js(
                    &format!(
                        r#"
                const editor = getEditor();
                globalThis.onWidget = function(data) {{
                    editor.setStatus("{name} got " + data.panel_id);
                }};
                editor.on("widget_event", "onWidget");
            "#
                    ),
                    &format!("{name}.js"),
                )
                .unwrap();
        }
        while rx.try_recv().is_ok() {}

        let event_data: serde_json::Value = serde_json::json!({ "panel_id": 7 });
        backend
            .emit_to("widget_event", &event_data, Some("beta"))
            .await
            .unwrap();
        match rx.try_recv().unwrap() {
            PluginCommand::SetStatus { message } => assert_eq!(message, "beta got 7"),
            cmd => panic!("Expected SetStatus, got {:?}", cmd),
        }
        assert!(
            rx.try_recv().is_err(),
            "targeted emit must not reach the other plugin"
        );

        backend
            .emit_to("widget_event", &event_data, None)
            .await
            .unwrap();
        let mut got: Vec<String> = Vec::new();
        while let Ok(cmd) = rx.try_recv() {
            let cmds = match cmd {
                PluginCommand::Batch { commands } => commands,
                cmd => vec![cmd],
            };
            for cmd in cmds {
                if let PluginCommand::SetStatus { message } = cmd {
                    got.push(message);
                }
            }
        }
        got.sort();
        assert_eq!(got, vec!["alpha got 7", "beta got 7"]);
    }

    /// What a hook's handlers send while they run reaches the editor as one
    /// batch, so it is applied whole. A handler awaiting the editor does not
    /// hold it up: the batch goes out when the handler returns, its request
    /// in it, and what comes after the `await` is sent on its own.
    #[tokio::test]
    async fn test_emit_sends_the_handlers_commands_as_one_batch() {
        let (mut backend, rx) = create_test_backend();
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.onLines = function(data) {
                editor.setStatus("first");
                editor.setStatus("second");
            };
            globalThis.onLater = async function(data) {
                editor.setStatus("before");
                await editor.delay(10);
                editor.setStatus("after");
            };
            editor.on("lines_changed", "onLines");
            editor.on("lines_changed", "onLater");
        "#,
                "batch.js",
            )
            .unwrap();
        while rx.try_recv().is_ok() {}

        backend
            .emit_to("lines_changed", &serde_json::json!({}), None)
            .await
            .unwrap();
        let name = |cmd: &PluginCommand| match cmd {
            PluginCommand::SetStatus { message } => message.clone(),
            PluginCommand::Delay { .. } => "delay".to_string(),
            cmd => panic!("Unexpected {:?}", cmd),
        };
        match rx.try_recv().unwrap() {
            PluginCommand::Batch { commands } => assert_eq!(
                commands.iter().map(name).collect::<Vec<_>>(),
                ["first", "second", "before", "delay"]
            ),
            cmd => panic!("Expected a batch, got {:?}", cmd),
        }
        assert!(rx.try_recv().is_err());
    }

    #[tokio::test]
    async fn test_emit_event_preserves_integers_beyond_i32() {
        // Hook payloads carry u64s (timestamps, byte offsets, ids). The
        // JSON→JS bridge used to do `i as i32`, silently truncating
        // anything beyond i32 — this must round-trip unchanged.
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.onBigHandler = function(data) {
                editor.setStatus("big: " + data.big + " neg: " + data.neg + " small: " + data.small);
            };
            editor.on("bigEvent", "onBigHandler");
        "#,
                "test.js",
            )
            .unwrap();
        while rx.try_recv().is_ok() {}

        let event_data: serde_json::Value = serde_json::json!({
            "big": 4_503_599_627_370_001_i64, // beyond i32, below 2^53
            "neg": -4_503_599_627_370_001_i64,
            "small": 42,
        });
        backend.emit("bigEvent", &event_data).await.unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert_eq!(
                    message,
                    "big: 4503599627370001 neg: -4503599627370001 small: 42"
                );
            }
            _ => panic!("Expected SetStatus from event handler, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_copy_to_clipboard() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.copyToClipboard("clipboard text");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetClipboard { text } => {
                assert_eq!(text, "clipboard text");
            }
            _ => panic!("Expected SetClipboard, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_open_file() {
        let (mut backend, rx) = create_test_backend();

        // All three forms a caller actually writes must work: the trailing
        // arguments omitted, passed as explicit `null`, and passed as
        // numbers. Omitting them used to be an arity error (an exception
        // naming no function), and the obvious fix for that — a plain
        // `Opt<u32>` — breaks `null`, which is what every existing caller
        // passes. Both directions are pinned here.
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.openFile("/omitted.txt");
            editor.openFile("/explicit-null.txt", null, null);
            editor.openFile("/with-position.txt", 12, 3);
        "#,
                "test.js",
            )
            .unwrap();

        let expected = [
            ("/omitted.txt", None, None),
            ("/explicit-null.txt", None, None),
            ("/with-position.txt", Some(12), Some(3)),
        ];
        for (want_path, want_line, want_col) in expected {
            let cmd = rx.try_recv().unwrap();
            match cmd {
                PluginCommand::OpenFileAtLocation { path, line, column } => {
                    assert_eq!(path.to_str().unwrap(), want_path);
                    assert_eq!(line, want_line, "line for {want_path}");
                    assert_eq!(column, want_col, "column for {want_path}");
                }
                _ => panic!("Expected OpenFileAtLocation, got {:?}", cmd),
            }
        }
    }

    #[test]
    fn test_api_delete_range() {
        let (mut backend, rx) = create_test_backend();

        // deleteRange takes (buffer_id, start, end)
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.deleteRange(0, 10, 20);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::DeleteRange { range, .. } => {
                assert_eq!(range.start, 10);
                assert_eq!(range.end, 20);
            }
            _ => panic!("Expected DeleteRange, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_insert_text() {
        let (mut backend, rx) = create_test_backend();

        // insertText takes (buffer_id, position, text)
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.insertText(0, 5, "inserted");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::InsertText { position, text, .. } => {
                assert_eq!(position, 5);
                assert_eq!(text, "inserted");
            }
            _ => panic!("Expected InsertText, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_buffer_cursor() {
        let (mut backend, rx) = create_test_backend();

        // setBufferCursor takes (buffer_id, position)
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setBufferCursor(0, 100);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetBufferCursor { position, .. } => {
                assert_eq!(position, 100);
            }
            _ => panic!("Expected SetBufferCursor, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_get_cursor_position_from_state() {
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));

        // Set up cursor position in state
        {
            let mut state = state_snapshot.write().unwrap();
            state.primary_cursor = Some(CursorInfo {
                position: 42,
                selection: None,
                line: Some(0),
            });
        }

        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        // Execute JS that reads and stores cursor position
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const pos = editor.getCursorPosition();
            globalThis._testResult = pos;
        "#,
                "test.js",
            )
            .unwrap();

        // Verify by reading back - getCursorPosition returns byte offset as u32
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: u32 = global.get("_testResult").unwrap();
                assert_eq!(result, 42);
            });
    }

    /// Ad-hoc plugin probe for the cursor-line API (issue #2076).
    ///
    /// Exercises the real JS plugin surface (`getPrimaryCursor().line`,
    /// `getAllCursors()`, and the deprecated `getCursorLine()`) against a
    /// hand-built snapshot, covering both modes:
    ///   * "small file": the buffer has a line index, so `line` is a real
    ///     0-indexed number for every cursor.
    ///   * "large file": the line index is unavailable (`line == None`), so
    ///     `getPrimaryCursor().line` is `null` and the deprecated
    ///     `getCursorLine()` collapses to its `0` fallback.
    #[test]
    fn test_api_get_cursor_line_small_and_large_file() {
        // --- small-file mode: line index present -----------------------------
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        {
            let mut state = state_snapshot.write().unwrap();
            state.primary_cursor = Some(CursorInfo {
                position: 120,
                selection: None,
                line: Some(7),
            });
            state.all_cursors = vec![
                CursorInfo {
                    position: 120,
                    selection: None,
                    line: Some(7),
                },
                CursorInfo {
                    position: 200,
                    selection: None,
                    line: Some(12),
                },
            ];
        }

        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const primary = editor.getPrimaryCursor();
            globalThis._primaryLine = primary.line;
            globalThis._cursorLine = editor.getCursorLine();
            globalThis._allLines = editor.getAllCursors().map(c => c.line);
        "#,
                "probe_small.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("probe_small")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                // getPrimaryCursor().line is the real 0-indexed line.
                let primary_line: i32 = global.get("_primaryLine").unwrap();
                assert_eq!(primary_line, 7);
                // Deprecated getCursorLine() agrees in small-file mode.
                let cursor_line: u32 = global.get("_cursorLine").unwrap();
                assert_eq!(cursor_line, 7);
                // Every cursor carries its own line (multi-cursor support).
                let all_lines: Vec<i32> = global.get("_allLines").unwrap();
                assert_eq!(all_lines, vec![7, 12]);
            });

        // --- large-file mode: line index unavailable --------------------------
        let (tx2, _rx2) = mpsc::channel();
        let state_snapshot2 = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        {
            let mut state = state_snapshot2.write().unwrap();
            state.primary_cursor = Some(CursorInfo {
                position: 5_000_000,
                selection: None,
                line: None,
            });
            state.all_cursors = vec![CursorInfo {
                position: 5_000_000,
                selection: None,
                line: None,
            }];
        }

        let services2 = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend2 = QuickJsBackend::with_state(state_snapshot2, tx2, services2).unwrap();

        backend2
            .execute_js(
                r#"
            const editor = getEditor();
            const primary = editor.getPrimaryCursor();
            // null and undefined both serialize to JS null here; normalize to a
            // sentinel so the Rust side can assert "unknown" unambiguously.
            globalThis._primaryLineIsNull = (primary.line === null || primary.line === undefined);
            globalThis._cursorLineFallback = editor.getCursorLine();
            globalThis._allLineIsNull = (editor.getAllCursors()[0].line === null);
        "#,
                "probe_large.js",
            )
            .unwrap();

        backend2
            .plugin_contexts
            .borrow()
            .get("probe_large")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                // The honest API reports "unknown" as null in large-file mode.
                let primary_null: bool = global.get("_primaryLineIsNull").unwrap();
                assert!(
                    primary_null,
                    "primary.line should be null in large-file mode"
                );
                let all_null: bool = global.get("_allLineIsNull").unwrap();
                assert!(
                    all_null,
                    "getAllCursors()[0].line should be null in large-file mode"
                );
                // The deprecated accessor cannot express null; it collapses to 0.
                let fallback: u32 = global.get("_cursorLineFallback").unwrap();
                assert_eq!(fallback, 0);
            });
    }

    #[test]
    fn test_api_path_functions() {
        let (mut backend, _rx) = create_test_backend();

        // Use platform-appropriate absolute path for isAbsolute test
        // Note: On Windows, backslashes need to be escaped for JavaScript string literals
        #[cfg(windows)]
        let absolute_path = r#"C:\\foo\\bar"#;
        #[cfg(not(windows))]
        let absolute_path = "/foo/bar";

        // pathJoin takes an array of path parts
        let js_code = format!(
            r#"
            const editor = getEditor();
            globalThis._dirname = editor.pathDirname("/foo/bar/baz.txt");
            globalThis._basename = editor.pathBasename("/foo/bar/baz.txt");
            globalThis._extname = editor.pathExtname("/foo/bar/baz.txt");
            globalThis._isAbsolute = editor.pathIsAbsolute("{}");
            globalThis._isRelative = editor.pathIsAbsolute("foo/bar");
            globalThis._joined = editor.pathJoin("/foo", "bar", "baz");
        "#,
            absolute_path
        );
        backend.execute_js(&js_code, "test.js").unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                assert_eq!(global.get::<_, String>("_dirname").unwrap(), "/foo/bar");
                assert_eq!(global.get::<_, String>("_basename").unwrap(), "baz.txt");
                assert_eq!(global.get::<_, String>("_extname").unwrap(), ".txt");
                assert!(global.get::<_, bool>("_isAbsolute").unwrap());
                assert!(!global.get::<_, bool>("_isRelative").unwrap());
                assert_eq!(global.get::<_, String>("_joined").unwrap(), "/foo/bar/baz");
            });
    }

    /// Rust's `Path::canonicalize` returns `\\?\`-prefixed verbatim paths
    /// on Windows, which `editor.getCwd()` surfaces to plugins verbatim.
    /// `pathJoin` must preserve the leading `//` once slashes are
    /// normalized — otherwise `pathJoin(cwd, ".devcontainer", "devcontainer.json")`
    /// on Windows resolves to `/?/C:/.../devcontainer.json`, which every
    /// filesystem API rejects and every plugin-side `findConfig()` call
    /// silently fails.
    #[test]
    fn test_path_join_preserves_unc_prefix() {
        let (mut backend, _rx) = create_test_backend();
        backend
            .execute_js(
                r#"
                const editor = getEditor();
                globalThis._unc = editor.pathJoin("\\\\?\\C:\\workspace", ".devcontainer", "devcontainer.json");
                globalThis._unc_fwd = editor.pathJoin("//?/C:/workspace", ".devcontainer", "devcontainer.json");
                globalThis._posix = editor.pathJoin("/foo", "bar");
                globalThis._drive = editor.pathJoin("C:\\foo", "bar");
            "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                assert_eq!(
                    global.get::<_, String>("_unc").unwrap(),
                    "//?/C:/workspace/.devcontainer/devcontainer.json",
                    "UNC prefix `\\\\?\\` must survive pathJoin normalization",
                );
                assert_eq!(
                    global.get::<_, String>("_unc_fwd").unwrap(),
                    "//?/C:/workspace/.devcontainer/devcontainer.json",
                    "UNC prefix in forward-slash form stays as `//`",
                );
                assert_eq!(
                    global.get::<_, String>("_posix").unwrap(),
                    "/foo/bar",
                    "POSIX absolute paths keep their single leading slash",
                );
                assert_eq!(
                    global.get::<_, String>("_drive").unwrap(),
                    "C:/foo/bar",
                    "Windows drive-letter paths have no leading slash",
                );
            });
    }

    #[test]
    fn test_file_uri_to_path_and_back() {
        let (mut backend, _rx) = create_test_backend();

        // Test Unix-style paths
        #[cfg(not(windows))]
        let js_code = r#"
            const editor = getEditor();
            // Basic file URI to path
            globalThis._path1 = editor.fileUriToPath("file:///home/user/file.txt");
            // Percent-encoded characters
            globalThis._path2 = editor.fileUriToPath("file:///home/user/my%20file.txt");
            // Invalid URI returns empty string
            globalThis._path3 = editor.fileUriToPath("not-a-uri");
            // Path to file URI
            globalThis._uri1 = editor.pathToFileUri("/home/user/file.txt");
            // Round-trip
            globalThis._roundtrip = editor.fileUriToPath(
                editor.pathToFileUri("/home/user/file.txt")
            );
        "#;

        #[cfg(windows)]
        let js_code = r#"
            const editor = getEditor();
            // Windows URI with encoded colon (the bug from issue #1071)
            globalThis._path1 = editor.fileUriToPath("file:///C%3A/Users/admin/Repos/file.cs");
            // Windows URI with normal colon
            globalThis._path2 = editor.fileUriToPath("file:///C:/Users/admin/Repos/file.cs");
            // Invalid URI returns empty string
            globalThis._path3 = editor.fileUriToPath("not-a-uri");
            // Path to file URI
            globalThis._uri1 = editor.pathToFileUri("C:\\Users\\admin\\Repos\\file.cs");
            // Round-trip
            globalThis._roundtrip = editor.fileUriToPath(
                editor.pathToFileUri("C:\\Users\\admin\\Repos\\file.cs")
            );
        "#;

        backend.execute_js(js_code, "test.js").unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();

                #[cfg(not(windows))]
                {
                    assert_eq!(
                        global.get::<_, String>("_path1").unwrap(),
                        "/home/user/file.txt"
                    );
                    assert_eq!(
                        global.get::<_, String>("_path2").unwrap(),
                        "/home/user/my file.txt"
                    );
                    assert_eq!(global.get::<_, String>("_path3").unwrap(), "");
                    assert_eq!(
                        global.get::<_, String>("_uri1").unwrap(),
                        "file:///home/user/file.txt"
                    );
                    assert_eq!(
                        global.get::<_, String>("_roundtrip").unwrap(),
                        "/home/user/file.txt"
                    );
                }

                #[cfg(windows)]
                {
                    // Issue #1071: encoded colon must be decoded to proper Windows path
                    assert_eq!(
                        global.get::<_, String>("_path1").unwrap(),
                        "C:\\Users\\admin\\Repos\\file.cs"
                    );
                    assert_eq!(
                        global.get::<_, String>("_path2").unwrap(),
                        "C:\\Users\\admin\\Repos\\file.cs"
                    );
                    assert_eq!(global.get::<_, String>("_path3").unwrap(), "");
                    assert_eq!(
                        global.get::<_, String>("_uri1").unwrap(),
                        "file:///C:/Users/admin/Repos/file.cs"
                    );
                    assert_eq!(
                        global.get::<_, String>("_roundtrip").unwrap(),
                        "C:\\Users\\admin\\Repos\\file.cs"
                    );
                }
            });
    }

    #[test]
    fn test_typescript_transpilation() {
        use fresh_parser_js::transpile_typescript;

        let (mut backend, rx) = create_test_backend();

        // TypeScript code with type annotations
        let ts_code = r#"
            const editor = getEditor();
            function greet(name: string): string {
                return "Hello, " + name;
            }
            editor.setStatus(greet("TypeScript"));
        "#;

        // Transpile to JavaScript first
        let js_code = transpile_typescript(ts_code, "test.ts").unwrap();

        // Execute the transpiled JavaScript
        backend.execute_js(&js_code, "test.js").unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetStatus { message } => {
                assert_eq!(message, "Hello, TypeScript");
            }
            _ => panic!("Expected SetStatus, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_get_buffer_text_sends_command() {
        let (mut backend, rx) = create_test_backend();

        // Call getBufferText - this returns a Promise and sends the command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            // Store the promise for later
            globalThis._textPromise = editor.getBufferText(0, 10, 20);
        "#,
                "test.js",
            )
            .unwrap();

        // Verify the GetBufferText command was sent
        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::GetBufferText {
                buffer_id,
                start,
                end,
                request_id,
            } => {
                assert_eq!(buffer_id.0, 0);
                assert_eq!(start, 10);
                assert_eq!(end, 20);
                assert!(request_id > 0); // Should have a valid request ID
            }
            _ => panic!("Expected GetBufferText, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_get_buffer_text_resolves_callback() {
        let (mut backend, rx) = create_test_backend();

        // Call getBufferText and set up a handler for when it resolves
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._resolvedText = null;
            editor.getBufferText(0, 0, 100).then(text => {
                globalThis._resolvedText = text;
            });
        "#,
                "test.js",
            )
            .unwrap();

        // Get the request_id from the command
        let request_id = match rx.try_recv().unwrap() {
            PluginCommand::GetBufferText { request_id, .. } => request_id,
            cmd => panic!("Expected GetBufferText, got {:?}", cmd),
        };

        // Simulate the editor responding with the text
        backend.resolve_callback(JsCallbackId::from(request_id), "\"hello world\"");

        // Drive the Promise to completion
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                run_pending_jobs_checked(&ctx, "test async getText");
            });

        // Verify the Promise resolved with the text
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: String = global.get("_resolvedText").unwrap();
                assert_eq!(result, "hello world");
            });
    }

    #[test]
    fn test_plugin_translation() {
        let (mut backend, _rx) = create_test_backend();

        // The t() function should work (returns key if translation not found)
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._translated = editor.t("test.key");
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                // Without actual translations, it returns the key
                let result: String = global.get("_translated").unwrap();
                assert_eq!(result, "test.key");
            });
    }

    #[test]
    fn test_plugin_translation_with_registered_strings() {
        let (mut backend, _rx) = create_test_backend();

        // Register translations for the test plugin
        let mut en_strings = std::collections::HashMap::new();
        en_strings.insert("greeting".to_string(), "Hello, World!".to_string());
        en_strings.insert("prompt.find_file".to_string(), "Find file: ".to_string());

        let mut strings = std::collections::HashMap::new();
        strings.insert("en".to_string(), en_strings);

        // Register for "test" plugin
        if let Some(bridge) = backend
            .services
            .as_any()
            .downcast_ref::<TestServiceBridge>()
        {
            let mut en = bridge.en_strings.lock().unwrap();
            en.insert("greeting".to_string(), "Hello, World!".to_string());
            en.insert("prompt.find_file".to_string(), "Find file: ".to_string());
        }

        // Test translation
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._greeting = editor.t("greeting");
            globalThis._prompt = editor.t("prompt.find_file");
            globalThis._missing = editor.t("nonexistent.key");
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let greeting: String = global.get("_greeting").unwrap();
                assert_eq!(greeting, "Hello, World!");

                let prompt: String = global.get("_prompt").unwrap();
                assert_eq!(prompt, "Find file: ");

                // Missing key should return the key itself
                let missing: String = global.get("_missing").unwrap();
                assert_eq!(missing, "nonexistent.key");
            });
    }

    // ==================== Line Indicator Tests ====================

    #[test]
    fn test_api_set_line_indicator() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setLineIndicator(1, 5, "test-ns", "●", 255, 0, 0, 10);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetLineIndicator {
                buffer_id,
                line,
                namespace,
                symbol,
                color,
                priority,
            } => {
                assert_eq!(buffer_id.0, 1);
                assert_eq!(line, 5);
                assert_eq!(namespace, "test-ns");
                assert_eq!(symbol, "●");
                assert_eq!(color, (255, 0, 0));
                assert_eq!(priority, 10);
            }
            _ => panic!("Expected SetLineIndicator, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_clear_line_indicators() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.clearLineIndicators(1, "test-ns");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::ClearLineIndicators {
                buffer_id,
                namespace,
            } => {
                assert_eq!(buffer_id.0, 1);
                assert_eq!(namespace, "test-ns");
            }
            _ => panic!("Expected ClearLineIndicators, got {:?}", cmd),
        }
    }

    // ==================== Virtual Buffer Tests ====================

    #[test]
    fn test_api_create_virtual_buffer_sends_command() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.createVirtualBuffer({
                name: "*Test Buffer*",
                mode: "test-mode",
                readOnly: true,
                entries: [
                    { text: "Line 1\n", properties: { type: "header" } },
                    { text: "Line 2\n", properties: { type: "content" } }
                ],
                showLineNumbers: false,
                showCursors: true,
                editingDisabled: true
            });
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::CreateVirtualBufferWithContent {
                name,
                mode,
                read_only,
                entries,
                show_line_numbers,
                show_cursors,
                editing_disabled,
                ..
            } => {
                assert_eq!(name, "*Test Buffer*");
                assert_eq!(mode, "test-mode");
                assert!(read_only);
                assert_eq!(entries.len(), 2);
                assert_eq!(entries[0].text, "Line 1\n");
                assert!(!show_line_numbers);
                assert!(show_cursors);
                assert!(editing_disabled);
            }
            _ => panic!("Expected CreateVirtualBufferWithContent, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_virtual_buffer_content() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setVirtualBufferContent(5, [
                { text: "New content\n", properties: { type: "updated" } }
            ]);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetVirtualBufferContent { buffer_id, entries } => {
                assert_eq!(buffer_id.0, 5);
                assert_eq!(entries.len(), 1);
                assert_eq!(entries[0].text, "New content\n");
            }
            _ => panic!("Expected SetVirtualBufferContent, got {:?}", cmd),
        }
    }

    // ==================== Overlay Tests ====================

    /// Overlay commands a `lines_changed` handler sends for the hook's buffer
    /// carry the hook's epoch, as its conceals do, so the editor can remap
    /// their byte ranges past edits that landed while the handler ran. One
    /// for another buffer carries none: versions are per-buffer.
    #[tokio::test]
    async fn test_overlay_commands_carry_the_hook_epoch() {
        let (mut backend, rx) = create_test_backend();
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.onLines = function(data) {
                editor.clearOverlaysInRangeForNamespace(data.buffer_id, "md-emphasis", 0, 10);
                editor.clearOverlaysInRange(data.buffer_id, 0, 10);
                editor.addOverlay(data.buffer_id, "md-emphasis", 6, 10, { bold: true });
                editor.addOverlay(data.buffer_id + 1, "md-emphasis", 6, 10, { bold: true });
            };
            editor.on("lines_changed", "onLines");
        "#,
                "epoch.js",
            )
            .unwrap();
        while rx.try_recv().is_ok() {}

        backend
            .emit_to(
                "lines_changed",
                &serde_json::json!({ "buffer_id": 7, "epoch": 42 }),
                None,
            )
            .await
            .unwrap();
        let commands = match rx.try_recv().unwrap() {
            PluginCommand::Batch { commands } => commands,
            cmd => vec![cmd],
        };
        let epochs: Vec<(usize, Option<u64>)> = commands
            .iter()
            .map(|cmd| match cmd {
                PluginCommand::ClearOverlaysInRangeForNamespace {
                    buffer_id, epoch, ..
                }
                | PluginCommand::ClearOverlaysInRange {
                    buffer_id, epoch, ..
                }
                | PluginCommand::AddOverlay {
                    buffer_id, epoch, ..
                } => (buffer_id.0, *epoch),
                cmd => panic!("Unexpected {:?}", cmd),
            })
            .collect();
        assert_eq!(
            epochs,
            [(7, Some(42)), (7, Some(42)), (7, Some(42)), (8, None)]
        );
    }

    #[test]
    fn test_api_add_overlay() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.addOverlay(1, "highlight", 10, 20, {
                fg: [255, 128, 0],
                bg: [50, 50, 50],
                bold: true,
            });
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::AddOverlay {
                buffer_id,
                namespace,
                range,
                options,
                ..
            } => {
                use fresh_core::api::OverlayColorSpec;
                assert_eq!(buffer_id.0, 1);
                assert!(namespace.is_some());
                assert_eq!(namespace.unwrap().as_str(), "highlight");
                assert_eq!(range, 10..20);
                assert!(matches!(
                    options.fg,
                    Some(OverlayColorSpec::Rgb(255, 128, 0))
                ));
                assert!(matches!(
                    options.bg,
                    Some(OverlayColorSpec::Rgb(50, 50, 50))
                ));
                assert!(!options.underline);
                assert!(options.bold);
                assert!(!options.italic);
                assert!(!options.extend_to_line_end);
            }
            _ => panic!("Expected AddOverlay, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_add_overlay_with_theme_keys() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            // Test with theme keys for colors
            editor.addOverlay(1, "themed", 0, 10, {
                fg: "ui.status_bar_fg",
                bg: "editor.selection_bg",
            });
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::AddOverlay {
                buffer_id,
                namespace,
                range,
                options,
                ..
            } => {
                use fresh_core::api::OverlayColorSpec;
                assert_eq!(buffer_id.0, 1);
                assert!(namespace.is_some());
                assert_eq!(namespace.unwrap().as_str(), "themed");
                assert_eq!(range, 0..10);
                assert!(matches!(
                    &options.fg,
                    Some(OverlayColorSpec::ThemeKey(k)) if k == "ui.status_bar_fg"
                ));
                assert!(matches!(
                    &options.bg,
                    Some(OverlayColorSpec::ThemeKey(k)) if k == "editor.selection_bg"
                ));
                assert!(!options.underline);
                assert!(!options.bold);
                assert!(!options.italic);
                assert!(!options.extend_to_line_end);
            }
            _ => panic!("Expected AddOverlay, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_clear_namespace() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.clearNamespace(1, "highlight");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::ClearNamespace {
                buffer_id,
                namespace,
            } => {
                assert_eq!(buffer_id.0, 1);
                assert_eq!(namespace.as_str(), "highlight");
            }
            _ => panic!("Expected ClearNamespace, got {:?}", cmd),
        }
    }

    // ==================== Theme Tests ====================

    #[test]
    fn test_api_get_theme_schema() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const schema = editor.getThemeSchema();
            globalThis._isObject = typeof schema === 'object' && schema !== null;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_object: bool = global.get("_isObject").unwrap();
                // getThemeSchema should return an object
                assert!(is_object);
            });
    }

    #[test]
    fn test_api_get_builtin_themes() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const themes = editor.getBuiltinThemes();
            globalThis._isObject = typeof themes === 'object' && themes !== null;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_object: bool = global.get("_isObject").unwrap();
                // getBuiltinThemes should return an object
                assert!(is_object);
            });
    }

    #[test]
    fn test_api_apply_theme() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.applyTheme("dark");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::ApplyTheme { theme_name } => {
                assert_eq!(theme_name, "dark");
            }
            _ => panic!("Expected ApplyTheme, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_override_theme_colors_round_trip() {
        // Drives the JS → Rust deserialization path that regressed in
        // production: a plain object of "section.field" → [r,g,b] arrays.
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.overrideThemeColors({
                "editor.bg": [10, 20, 30],
                "editor.fg": [220, 221, 222],
            });
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::OverrideThemeColors { overrides } => {
                assert_eq!(overrides.get("editor.bg").copied(), Some([10, 20, 30]));
                assert_eq!(overrides.get("editor.fg").copied(), Some([220, 221, 222]));
                assert_eq!(overrides.len(), 2);
            }
            _ => panic!("Expected OverrideThemeColors, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_override_theme_colors_clamps_out_of_range() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.overrideThemeColors({
                "editor.bg": [-5, 300, 128],
            });
        "#,
                "test.js",
            )
            .unwrap();

        match rx.try_recv().unwrap() {
            PluginCommand::OverrideThemeColors { overrides } => {
                assert_eq!(overrides.get("editor.bg").copied(), Some([0, 255, 128]));
            }
            other => panic!("Expected OverrideThemeColors, got {other:?}"),
        }
    }

    #[test]
    fn test_api_override_theme_colors_drops_malformed_entries() {
        // Wrong-shape values should be ignored without erroring so a fast
        // animation loop with a single typo keeps running.
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.overrideThemeColors({
                "editor.bg": [1, 2, 3],
                "not_an_array": "oops",
                "wrong_length": [1, 2],
                "floats_are_fine": [10.7, 20.2, 30.9],
            });
        "#,
                "test.js",
            )
            .unwrap();

        match rx.try_recv().unwrap() {
            PluginCommand::OverrideThemeColors { overrides } => {
                assert_eq!(overrides.get("editor.bg").copied(), Some([1, 2, 3]));
                assert!(!overrides.contains_key("not_an_array"));
                assert!(!overrides.contains_key("wrong_length"));
                // serde_json::Number::as_i64 truncates floats toward zero.
                assert_eq!(
                    overrides.get("floats_are_fine").copied(),
                    Some([10, 20, 30])
                );
            }
            other => panic!("Expected OverrideThemeColors, got {other:?}"),
        }
    }

    #[test]
    fn test_api_get_theme_data_missing() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const data = editor.getThemeData("nonexistent");
            globalThis._isNull = data === null;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_null: bool = global.get("_isNull").unwrap();
                // getThemeData should return null for non-existent theme
                assert!(is_null);
            });
    }

    #[test]
    fn test_api_get_theme_data_present() {
        // Use a custom service bridge that returns theme data
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        let services = Arc::new(ThemeCacheTestBridge {
            inner: TestServiceBridge::new(),
        });
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const data = editor.getThemeData("test-theme");
            globalThis._hasData = data !== null && typeof data === 'object';
            globalThis._name = data ? data.name : null;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let has_data: bool = global.get("_hasData").unwrap();
                assert!(has_data, "getThemeData should return theme object");
                let name: String = global.get("_name").unwrap();
                assert_eq!(name, "test-theme");
            });
    }

    #[test]
    fn test_api_theme_file_exists() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._exists = editor.themeFileExists("anything");
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let exists: bool = global.get("_exists").unwrap();
                // TestServiceBridge returns false
                assert!(!exists);
            });
    }

    #[test]
    fn test_api_save_theme_file_error() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            let threw = false;
            try {
                editor.saveThemeFile("test", "{}");
            } catch (e) {
                threw = true;
            }
            globalThis._threw = threw;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let threw: bool = global.get("_threw").unwrap();
                // TestServiceBridge returns Err, so JS should throw
                assert!(threw);
            });
    }

    /// Test helper: a service bridge that provides theme data in the cache.
    struct ThemeCacheTestBridge {
        inner: TestServiceBridge,
    }

    impl fresh_core::services::PluginServiceBridge for ThemeCacheTestBridge {
        fn as_any(&self) -> &dyn std::any::Any {
            self
        }
        fn authority_filesystem(
            &self,
            window: Option<&fresh_core::WindowId>,
        ) -> Arc<dyn fresh_core::services::PluginFilesystem> {
            self.inner.authority_filesystem(window)
        }
        fn local_filesystem(&self) -> Arc<dyn fresh_core::services::PluginFilesystem> {
            self.inner.local_filesystem()
        }
        fn translate(
            &self,
            plugin_name: &str,
            key: &str,
            args: &HashMap<String, String>,
        ) -> String {
            self.inner.translate(plugin_name, key, args)
        }
        fn current_locale(&self) -> String {
            self.inner.current_locale()
        }
        fn set_js_execution_state(&self, state: String) {
            self.inner.set_js_execution_state(state);
        }
        fn clear_js_execution_state(&self) {
            self.inner.clear_js_execution_state();
        }
        fn get_theme_schema(&self) -> serde_json::Value {
            self.inner.get_theme_schema()
        }
        fn get_builtin_themes(&self) -> serde_json::Value {
            self.inner.get_builtin_themes()
        }
        fn get_all_themes(&self) -> serde_json::Value {
            self.inner.get_all_themes()
        }
        fn register_command(&self, command: fresh_core::command::Command) {
            self.inner.register_command(command);
        }
        fn unregister_command(&self, name: &str) {
            self.inner.unregister_command(name);
        }
        fn unregister_commands_by_prefix(&self, prefix: &str) {
            self.inner.unregister_commands_by_prefix(prefix);
        }
        fn unregister_commands_by_plugin(&self, plugin_name: &str) {
            self.inner.unregister_commands_by_plugin(plugin_name);
        }
        fn plugins_dir(&self) -> std::path::PathBuf {
            self.inner.plugins_dir()
        }
        fn config_dir(&self) -> std::path::PathBuf {
            self.inner.config_dir()
        }
        fn data_dir(&self) -> std::path::PathBuf {
            self.inner.data_dir()
        }
        fn get_theme_data(&self, name: &str) -> Option<serde_json::Value> {
            if name == "test-theme" {
                Some(serde_json::json!({
                    "name": "test-theme",
                    "editor": {},
                    "ui": {},
                    "syntax": {}
                }))
            } else {
                None
            }
        }
        fn save_theme_file(&self, _name: &str, _content: &str) -> Result<String, String> {
            Err("test bridge does not support save".to_string())
        }
        fn theme_file_exists(&self, name: &str) -> bool {
            name == "test-theme"
        }
    }

    // ==================== Buffer Operations Tests ====================

    #[test]
    fn test_api_close_buffer() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.closeBuffer(3);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::CloseBuffer { buffer_id, force } => {
                assert_eq!(buffer_id.0, 3);
                // The one-argument call must not silently discard edits.
                assert!(!force, "force defaults off when the caller omits it");
            }
            _ => panic!("Expected CloseBuffer, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_focus_split() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.focusSplit(2);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::FocusSplit { split_id } => {
                assert_eq!(split_id.0, 2);
            }
            _ => panic!("Expected FocusSplit, got {:?}", cmd),
        }
    }

    /// `editor.createWindow`, `setActiveWindow`, and `closeWindow`
    /// each dispatch the matching `PluginCommand`, with arguments
    /// preserved.
    #[test]
    fn test_api_session_lifecycle_dispatches_commands() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.createWindow("/tmp/wt-feat", "feat");
            editor.setActiveWindow("ws-7");
            editor.closeWindow("ws-3");
        "#,
                "test.js",
            )
            .unwrap();

        let create = rx.try_recv().unwrap();
        match create {
            fresh_core::api::PluginCommand::CreateWindow { root, label } => {
                assert_eq!(root, std::path::PathBuf::from("/tmp/wt-feat"));
                assert_eq!(label, "feat");
            }
            other => panic!("Expected CreateWindow, got {:?}", other),
        }

        let activate = rx.try_recv().unwrap();
        match activate {
            fresh_core::api::PluginCommand::SetActiveWindow { id } => {
                assert_eq!(id, fresh_core::WindowId::from_string("ws-7"));
            }
            other => panic!("Expected SetActiveWindow, got {:?}", other),
        }

        let close = rx.try_recv().unwrap();
        match close {
            fresh_core::api::PluginCommand::CloseWindow { id } => {
                assert_eq!(id, fresh_core::WindowId::from_string("ws-3"));
            }
            other => panic!("Expected CloseWindow, got {:?}", other),
        }
    }

    /// `editor.listWindows()` reads from the state snapshot and
    /// returns `WindowInfo` objects shaped for plugin consumption.
    /// `editor.activeWindow()` returns the snapshot's active id.
    #[test]
    fn test_api_list_sessions_reads_snapshot() {
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));

        {
            let mut state = state_snapshot.write().unwrap();
            state.windows = vec![
                fresh_core::api::WindowInfo {
                    id: fresh_core::WindowId::from_string("ws-main"),
                    base: true,
                    label: "main".into(),
                    root: std::path::PathBuf::from("/repo"),
                    project_path: std::path::PathBuf::from("/repo"),
                    shared_worktree: false,
                    remote: None,
                },
                fresh_core::api::WindowInfo {
                    id: fresh_core::WindowId::from_string("ws-feat-auth"),
                    base: false,
                    label: "feat-auth".into(),
                    root: std::path::PathBuf::from("/wt/feat-auth"),
                    project_path: std::path::PathBuf::from("/wt/feat-auth"),
                    shared_worktree: false,
                    remote: None,
                },
            ];
            state.active_window_id = Some(fresh_core::WindowId::from_string("ws-feat-auth"));
        }

        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const list = editor.listWindows();
            globalThis._sessionCount = list.length;
            globalThis._secondLabel = list[1].label;
            globalThis._secondRoot = list[1].root;
            globalThis._activeId = editor.activeWindow();
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let count: u32 = global.get("_sessionCount").unwrap();
                let label: String = global.get("_secondLabel").unwrap();
                let root: String = global.get("_secondRoot").unwrap();
                let active: String = global.get("_activeId").unwrap();
                assert_eq!(count, 2);
                assert_eq!(label, "feat-auth");
                assert_eq!(root, "/wt/feat-auth");
                assert_eq!(active, "ws-feat-auth");
            });
    }

    #[test]
    fn test_api_list_buffers() {
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));

        // Add some buffers to state
        {
            let mut state = state_snapshot.write().unwrap();
            state.buffers.insert(
                BufferId(0),
                BufferInfo {
                    id: BufferId(0),
                    window_id: fresh_core::WindowId::from_string("ws-1"),
                    path: Some(PathBuf::from("/test1.txt")),
                    name: "test1.txt".to_string(),
                    modified: false,
                    length: 100,
                    is_virtual: false,
                    is_terminal: false,
                    line_count: Some(1),
                    editing_disabled: false,
                    view_mode: "source".to_string(),
                    is_composing_in_any_split: false,
                    compose_width: None,
                    language: "text".to_string(),
                    tab_size: 4,
                    use_tabs: false,
                    paragraph_direction: "auto".to_string(),
                    is_preview: false,
                    splits: Vec::new(),
                },
            );
            state.buffers.insert(
                BufferId(1),
                BufferInfo {
                    id: BufferId(1),
                    window_id: fresh_core::WindowId::from_string("ws-1"),
                    path: Some(PathBuf::from("/test2.txt")),
                    name: "test2.txt".to_string(),
                    modified: true,
                    length: 200,
                    is_virtual: false,
                    is_terminal: false,
                    line_count: Some(1),
                    editing_disabled: false,
                    view_mode: "source".to_string(),
                    is_composing_in_any_split: false,
                    compose_width: None,
                    language: "text".to_string(),
                    tab_size: 4,
                    use_tabs: false,
                    paragraph_direction: "auto".to_string(),
                    is_preview: false,
                    splits: Vec::new(),
                },
            );
        }

        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const buffers = editor.listBuffers();
            globalThis._isArray = Array.isArray(buffers);
            globalThis._length = buffers.length;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_array: bool = global.get("_isArray").unwrap();
                let length: u32 = global.get("_length").unwrap();
                assert!(is_array);
                assert_eq!(length, 2);
            });
    }

    // ==================== Prompt Tests ====================

    #[test]
    fn test_api_start_prompt() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.startPrompt("Enter value:", "test-prompt");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::StartPrompt {
                label,
                prompt_type,
                floating_overlay,
            } => {
                assert_eq!(label, "Enter value:");
                assert_eq!(prompt_type, "test-prompt");
                assert!(!floating_overlay);
            }
            _ => panic!("Expected StartPrompt, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_start_prompt_with_initial() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.startPromptWithInitial("Enter value:", "test-prompt", "default");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::StartPromptWithInitial {
                label,
                prompt_type,
                initial_value,
                floating_overlay,
            } => {
                assert_eq!(label, "Enter value:");
                assert_eq!(prompt_type, "test-prompt");
                assert_eq!(initial_value, "default");
                assert!(!floating_overlay);
            }
            _ => panic!("Expected StartPromptWithInitial, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_prompt_suggestions() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setPromptSuggestions([
                { id: "opt1", text: "Option 1", value: "opt1" },
                { id: "opt2", text: "Option 2", value: "opt2" }
            ]);
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetPromptSuggestions { suggestions, .. } => {
                assert_eq!(suggestions.len(), 2);
                assert_eq!(suggestions[0].text, "Option 1");
                assert_eq!(suggestions[0].value, Some("opt1".to_string()));
            }
            _ => panic!("Expected SetPromptSuggestions, got {:?}", cmd),
        }
    }

    // ==================== State Query Tests ====================

    #[test]
    fn test_api_get_active_buffer_id() {
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));

        {
            let mut state = state_snapshot.write().unwrap();
            state.active_buffer_id = BufferId(42);
        }

        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._activeId = editor.getActiveBufferId();
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: u32 = global.get("_activeId").unwrap();
                assert_eq!(result, 42);
            });
    }

    #[test]
    fn test_api_get_active_split_id() {
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));

        {
            let mut state = state_snapshot.write().unwrap();
            state.active_split_id = 7;
        }

        let services = Arc::new(fresh_core::services::NoopServiceBridge);
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._splitId = editor.getActiveSplitId();
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: u32 = global.get("_splitId").unwrap();
                assert_eq!(result, 7);
            });
    }

    // ==================== File System Tests ====================

    #[test]
    fn test_api_file_exists() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            // Test with a path that definitely exists
            globalThis._exists = editor.fileExists("/");
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: bool = global.get("_exists").unwrap();
                assert!(result);
            });
    }

    /// The async forms answer what the sync calls answer, as promises, and
    /// a sync call's throw is a rejection.
    #[test]
    fn test_api_async_file_calls_answer_as_the_sync_ones() {
        let (mut backend, _rx) = create_test_backend();
        let dir = std::env::temp_dir().join(format!("fresh-async-fs-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("a.txt");
        std::fs::write(&file, "hello").unwrap();
        let file = file.to_string_lossy().replace('\\', "/");
        backend
            .execute_js(
                &format!(
                    r#"
            const editor = getEditor();
            globalThis._isPromise = editor.readFileAsync("{file}") instanceof Promise;
            editor.readFileAsync("{file}").then((t) => {{ globalThis._read = t; }});
            editor.fileExistsAsync("{file}").then((e) => {{ globalThis._exists = e; }});
            editor.readFileAsync("{file}.missing").then((t) => {{ globalThis._missing = t === null; }});
            editor.fileStatAsync(42).then(
                () => {{ globalThis._rejected = false; }},
                () => {{ globalThis._rejected = true; }},
            );
            globalThis._sameAsSync = editor.readFile("{file}");
            globalThis._allFormed = ASYNC_FILE_CALLS.length === 12 && ASYNC_FILE_CALLS.every(
                (n) => typeof editor[n] === "function" && typeof editor[n + "Async"] === "function");
            // (The sync call answers "none" as `undefined`; its async form
            // as the declared `null`.)
            globalThis._syncMissing = editor.readFile("{file}.missing") === undefined;
        "#
                ),
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                ctx.drain_jobs().unwrap();
                let global = ctx.globals();
                assert!(global.get::<_, bool>("_isPromise").unwrap());
                assert!(global.get::<_, bool>("_allFormed").unwrap());
                assert_eq!(global.get::<_, String>("_read").unwrap(), "hello");
                assert_eq!(global.get::<_, String>("_sameAsSync").unwrap(), "hello");
                assert!(global.get::<_, bool>("_exists").unwrap());
                assert!(global.get::<_, bool>("_syncMissing").unwrap());
                assert!(global.get::<_, bool>("_missing").unwrap());
                assert!(global.get::<_, bool>("_rejected").unwrap());
            });
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn test_api_replace_file_base64_round_trips_bytes() {
        let (mut backend, _rx) = create_test_backend();
        let dir = std::env::temp_dir().join(format!(
            "fresh-replace-b64-{}-{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let file = dir.join("out.bin");
        std::fs::write(&file, b"old").unwrap();
        let path = file.to_string_lossy().replace('\\', "/");

        backend
            .execute_js(
                &format!(
                    r#"
            const editor = getEditor();
            // Bytes that are not UTF-8: 0x00 0xFF 0x10 0x80.
            globalThis._wrote = editor.replaceFileBase64("{path}", "AP8QgA==");
            globalThis._back = editor.readFileBase64("{path}");
            globalThis._bad = editor.replaceFileBase64("{path}", "not base64!");
        "#
                ),
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                assert!(global.get::<_, bool>("_wrote").unwrap());
                assert_eq!(global.get::<_, String>("_back").unwrap(), "AP8QgA==");
                assert!(!global.get::<_, bool>("_bad").unwrap());
            });
        // What was not base64 left the file as it was.
        assert_eq!(std::fs::read(&file).unwrap(), vec![0x00, 0xff, 0x10, 0x80]);
        let _ = std::fs::remove_dir_all(&dir);
    }

    #[test]
    fn test_api_parse_jsonc() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            // Comments, trailing commas, and nested structures should all parse.
            const parsed = editor.parseJsonc(`{
                // name of the container
                "name": "test",
                "features": {
                    "docker-in-docker": {},
                },
                /* forwarded port list */
                "forwardPorts": [3000, 8080,],
            }`);
            globalThis._name = parsed.name;
            globalThis._featureCount = Object.keys(parsed.features).length;
            globalThis._portCount = parsed.forwardPorts.length;

            // Invalid JSONC should throw.
            try {
                editor.parseJsonc("{ broken");
                globalThis._threw = false;
            } catch (_e) {
                globalThis._threw = true;
            }
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let name: String = global.get("_name").unwrap();
                let feature_count: u32 = global.get("_featureCount").unwrap();
                let port_count: u32 = global.get("_portCount").unwrap();
                let threw: bool = global.get("_threw").unwrap();
                assert_eq!(name, "test");
                assert_eq!(feature_count, 1);
                assert_eq!(port_count, 2);
                assert!(threw, "Invalid JSONC should throw");
            });
    }

    #[test]
    fn test_api_get_cwd() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._cwd = editor.getCwd();
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: String = global.get("_cwd").unwrap();
                // Should return some path
                assert!(!result.is_empty());
            });
    }

    #[test]
    fn test_api_get_env() {
        let (mut backend, _rx) = create_test_backend();

        // Set a test environment variable
        std::env::set_var("TEST_PLUGIN_VAR", "test_value");

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._envVal = editor.getEnv("TEST_PLUGIN_VAR");
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: Option<String> = global.get("_envVal").unwrap();
                assert_eq!(result, Some("test_value".to_string()));
            });

        std::env::remove_var("TEST_PLUGIN_VAR");
    }

    #[test]
    fn test_api_get_config() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const config = editor.getConfig();
            globalThis._isObject = typeof config === 'object';
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_object: bool = global.get("_isObject").unwrap();
                // getConfig should return an object, not a string
                assert!(is_object);
            });
    }

    #[test]
    fn test_api_get_themes_dir() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._themesDir = editor.getThemesDir();
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: String = global.get("_themesDir").unwrap();
                // Should return some path
                assert!(!result.is_empty());
            });
    }

    // ==================== Read Dir Test ====================

    /// The file-I/O plugin APIs must route through the service bridge's
    /// filesystem (the active window's authority), never `std::fs` directly.
    /// A sentinel filesystem returns data for paths that do not exist on disk;
    /// if the backend still touched `std::fs` these reads would come back empty.
    #[test]
    fn fs_apis_route_through_bridge_filesystem() {
        struct SentinelFs;
        impl fresh_core::services::PluginFilesystem for SentinelFs {
            fn read_file(&self, _path: &Path) -> Option<Vec<u8>> {
                Some(b"SENTINEL".to_vec())
            }
            fn write_file(&self, _path: &Path, _contents: &[u8]) -> bool {
                true
            }
            fn replace_file(&self, _path: &Path, _contents: &[u8]) -> bool {
                true
            }
            fn exists(&self, _path: &Path) -> bool {
                true
            }
            fn read_dir(&self, _path: &Path) -> Vec<fresh_core::api::DirEntry> {
                vec![fresh_core::api::DirEntry {
                    name: "only.txt".to_string(),
                    is_file: true,
                    is_dir: false,
                }]
            }
            fn create_dir_all(&self, _path: &Path) -> bool {
                true
            }
            fn stat(&self, _path: &Path) -> Option<fresh_core::services::PluginFileStat> {
                None
            }
            fn canonicalize(&self, _path: &Path) -> Option<PathBuf> {
                None
            }
        }

        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        // Authority = sentinel (returns data for any path); local = real disk.
        let services = Arc::new(TestServiceBridge::with_fs(Arc::new(SentinelFs)));
        let mut backend = QuickJsBackend::with_state(state_snapshot, tx, services).unwrap();

        // A real file on the local host, for the LocalPath route to read back.
        let local_file =
            std::env::temp_dir().join(format!("fresh_ptp_route_{}.txt", std::process::id()));
        std::fs::write(&local_file, b"LOCALDATA").unwrap();
        let local_file_js = local_file.to_string_lossy().replace('\\', "\\\\");

        let js = format!(
            r#"
            const editor = getEditor();
            // Bare string → active-window authority (the sentinel), even for a
            // path that doesn't exist on disk — proving reads route through the
            // bridge, never std::fs.
            globalThis._authRead = editor.readFile("/definitely/not/on/disk/xyz");
            globalThis._authExists = editor.fileExists("/definitely/not/on/disk/xyz");
            globalThis._entries = editor.readDir("/whatever").map(e => e.name).join(",");
            // windowPath(id, ...) → that window's authority (still the sentinel).
            globalThis._winRead = editor.readFile(editor.windowPath("7", "/definitely/not/on/disk/xyz"));
            // localPath(...) → the local host, reading the real temp file.
            globalThis._localRead = editor.readFile(editor.localPath("{local}"));
        "#,
            local = local_file_js,
        );

        backend.execute_js(&js, "test.js").unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                // String and WindowPath both hit the authority (sentinel).
                assert_eq!(global.get::<_, String>("_authRead").unwrap(), "SENTINEL");
                assert!(global.get::<_, bool>("_authExists").unwrap());
                assert_eq!(global.get::<_, String>("_entries").unwrap(), "only.txt");
                assert_eq!(global.get::<_, String>("_winRead").unwrap(), "SENTINEL");
                // LocalPath hits the local host and reads the real file.
                assert_eq!(global.get::<_, String>("_localRead").unwrap(), "LOCALDATA");
            });

        std::fs::remove_file(&local_file).ok();
    }

    #[test]
    fn test_api_read_dir() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            const entries = editor.readDir("/tmp");
            globalThis._isArray = Array.isArray(entries);
            globalThis._length = entries.length;
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_array: bool = global.get("_isArray").unwrap();
                let length: u32 = global.get("_length").unwrap();
                // /tmp should exist and readDir should return an array
                assert!(is_array);
                // Length is valid (u32 always >= 0)
                let _ = length;
            });
    }

    // ==================== Execute Action Test ====================

    #[test]
    fn test_api_execute_action() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.executeAction("move_cursor_up");
        "#,
                "test.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::ExecuteAction { action_name } => {
                assert_eq!(action_name, "move_cursor_up");
            }
            _ => panic!("Expected ExecuteAction, got {:?}", cmd),
        }
    }

    // ==================== Debug Test ====================

    #[test]
    fn test_api_debug() {
        let (mut backend, _rx) = create_test_backend();

        // debug() should not panic and should work with any input
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.debug("Test debug message");
            editor.debug("Another message with special chars: <>&\"'");
        "#,
                "test.js",
            )
            .unwrap();
        // If we get here without panic, the test passes
    }

    // ==================== TypeScript Definitions Test ====================

    #[test]
    fn test_typescript_preamble_generated() {
        // Check that the TypeScript preamble constant exists and has content
        assert!(!JSEDITORAPI_TS_PREAMBLE.is_empty());
        assert!(JSEDITORAPI_TS_PREAMBLE.contains("declare function getEditor()"));
        assert!(JSEDITORAPI_TS_PREAMBLE.contains("ProcessHandle"));
        println!(
            "Generated {} bytes of TypeScript preamble",
            JSEDITORAPI_TS_PREAMBLE.len()
        );
    }

    #[test]
    fn test_typescript_editor_api_generated() {
        // Check that the EditorAPI interface is generated
        assert!(!JSEDITORAPI_TS_EDITOR_API.is_empty());
        assert!(JSEDITORAPI_TS_EDITOR_API.contains("interface EditorAPI"));
        println!(
            "Generated {} bytes of EditorAPI interface",
            JSEDITORAPI_TS_EDITOR_API.len()
        );
    }

    #[test]
    fn test_js_methods_list() {
        // Check that the JS methods list is generated
        assert!(!JSEDITORAPI_JS_METHODS.is_empty());
        println!("Generated {} API methods", JSEDITORAPI_JS_METHODS.len());
        // Print first 20 methods
        for (i, method) in JSEDITORAPI_JS_METHODS.iter().enumerate() {
            if i < 20 {
                println!("  - {}", method);
            }
        }
        if JSEDITORAPI_JS_METHODS.len() > 20 {
            println!("  ... and {} more", JSEDITORAPI_JS_METHODS.len() - 20);
        }
    }

    // ==================== Plugin Management API Tests ====================

    #[test]
    fn test_api_load_plugin_sends_command() {
        let (mut backend, rx) = create_test_backend();

        // Call loadPlugin - this returns a Promise and sends the command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._loadPromise = editor.loadPlugin("/path/to/plugin.ts");
        "#,
                "test.js",
            )
            .unwrap();

        // Verify the LoadPlugin command was sent
        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::LoadPlugin {
                path,
                package_dir,
                callback_id,
            } => {
                assert_eq!(path.to_str().unwrap(), "/path/to/plugin.ts");
                assert_eq!(package_dir, None);
                assert!(callback_id.0 > 0); // Should have a valid callback ID
            }
            _ => panic!("Expected LoadPlugin, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_unload_plugin_sends_command() {
        let (mut backend, rx) = create_test_backend();

        // Call unloadPlugin - this returns a Promise and sends the command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._unloadPromise = editor.unloadPlugin("my-plugin");
        "#,
                "test.js",
            )
            .unwrap();

        // Verify the UnloadPlugin command was sent
        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::UnloadPlugin { name, callback_id } => {
                assert_eq!(name, "my-plugin");
                assert!(callback_id.0 > 0); // Should have a valid callback ID
            }
            _ => panic!("Expected UnloadPlugin, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_reload_plugin_sends_command() {
        let (mut backend, rx) = create_test_backend();

        // Call reloadPlugin - this returns a Promise and sends the command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._reloadPromise = editor.reloadPlugin("my-plugin");
        "#,
                "test.js",
            )
            .unwrap();

        // Verify the ReloadPlugin command was sent
        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::ReloadPlugin { name, callback_id } => {
                assert_eq!(name, "my-plugin");
                assert!(callback_id.0 > 0); // Should have a valid callback ID
            }
            _ => panic!("Expected ReloadPlugin, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_load_plugin_resolves_callback() {
        let (mut backend, rx) = create_test_backend();

        // Call loadPlugin and set up a handler for when it resolves
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._loadResult = null;
            editor.loadPlugin("/path/to/plugin.ts").then(result => {
                globalThis._loadResult = result;
            });
        "#,
                "test.js",
            )
            .unwrap();

        // Get the callback_id from the command
        let callback_id = match rx.try_recv().unwrap() {
            PluginCommand::LoadPlugin { callback_id, .. } => callback_id,
            cmd => panic!("Expected LoadPlugin, got {:?}", cmd),
        };

        // Simulate the editor responding with success
        backend.resolve_callback(callback_id, "true");

        // Drive the Promise to completion
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                run_pending_jobs_checked(&ctx, "test async loadPlugin");
            });

        // Verify the Promise resolved with true
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: bool = global.get("_loadResult").unwrap();
                assert!(result);
            });
    }

    #[test]
    fn test_api_version() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._apiVersion = editor.apiVersion();
        "#,
                "test.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let version: u32 = ctx.globals().get("_apiVersion").unwrap();
                assert_eq!(version, 2);
            });
    }

    #[test]
    fn test_api_unload_plugin_rejects_on_error() {
        let (mut backend, rx) = create_test_backend();

        // Call unloadPlugin and set up handlers for resolve/reject
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._unloadError = null;
            editor.unloadPlugin("nonexistent-plugin").catch(err => {
                globalThis._unloadError = err.message || String(err);
            });
        "#,
                "test.js",
            )
            .unwrap();

        // Get the callback_id from the command
        let callback_id = match rx.try_recv().unwrap() {
            PluginCommand::UnloadPlugin { callback_id, .. } => callback_id,
            cmd => panic!("Expected UnloadPlugin, got {:?}", cmd),
        };

        // Simulate the editor responding with an error
        backend.reject_callback(callback_id, "Plugin 'nonexistent-plugin' not found");

        // Drive the Promise to completion
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                run_pending_jobs_checked(&ctx, "test async unloadPlugin");
            });

        // Verify the Promise rejected with the error
        backend
            .plugin_contexts
            .borrow()
            .get("test")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let error: String = global.get("_unloadError").unwrap();
                assert!(error.contains("nonexistent-plugin"));
            });
    }

    #[test]
    fn test_api_set_global_state() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setGlobalState("myKey", { enabled: true, count: 42 });
        "#,
                "test_plugin.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetGlobalState {
                plugin_name,
                key,
                value,
            } => {
                assert_eq!(plugin_name, "test_plugin");
                assert_eq!(key, "myKey");
                let v = value.unwrap();
                assert_eq!(v["enabled"], serde_json::json!(true));
                assert_eq!(v["count"], serde_json::json!(42));
            }
            _ => panic!("Expected SetGlobalState command, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_set_global_state_delete() {
        let (mut backend, rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setGlobalState("myKey", null);
        "#,
                "test_plugin.js",
            )
            .unwrap();

        let cmd = rx.try_recv().unwrap();
        match cmd {
            PluginCommand::SetGlobalState {
                plugin_name,
                key,
                value,
            } => {
                assert_eq!(plugin_name, "test_plugin");
                assert_eq!(key, "myKey");
                assert!(value.is_none(), "null should delete the key");
            }
            _ => panic!("Expected SetGlobalState command, got {:?}", cmd),
        }
    }

    #[test]
    fn test_api_get_global_state_roundtrip() {
        let (mut backend, _rx) = create_test_backend();

        // Set a value, then immediately read it back (write-through)
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setGlobalState("flag", true);
            globalThis._result = editor.getGlobalState("flag");
        "#,
                "test_plugin.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test_plugin")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let result: bool = global.get("_result").unwrap();
                assert!(
                    result,
                    "getGlobalState should return the value set by setGlobalState"
                );
            });
    }

    /// `setWindowState` writes through to the snapshot's
    /// active-session map; `getWindowState` reads it back.
    /// Mirrors the global-state roundtrip test — the only
    /// behavioural difference is the storage namespace.
    #[test]
    fn test_api_set_session_state_roundtrip() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setWindowState("draft", { count: 7 });
            globalThis._result = editor.getWindowState("draft");
            globalThis._missing = editor.getWindowState("absent");
        "#,
                "test_plugin.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test_plugin")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let count: i64 = global
                    .get::<_, fresh_js::Object>("_result")
                    .unwrap()
                    .get("count")
                    .unwrap();
                assert_eq!(
                    count, 7,
                    "getWindowState should return the value set by setWindowState"
                );
                let missing = global.get::<_, fresh_js::Value>("_missing").unwrap();
                assert!(
                    missing.is_undefined(),
                    "getWindowState for an unset key must be undefined"
                );
            });
    }

    #[test]
    fn test_api_get_global_state_missing_key() {
        let (mut backend, _rx) = create_test_backend();

        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._result = editor.getGlobalState("nonexistent");
            globalThis._isUndefined = (editor.getGlobalState("nonexistent") === undefined);
        "#,
                "test_plugin.js",
            )
            .unwrap();

        backend
            .plugin_contexts
            .borrow()
            .get("test_plugin")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let is_undefined: bool = global.get("_isUndefined").unwrap();
                assert!(
                    is_undefined,
                    "getGlobalState for missing key should return undefined"
                );
            });
    }

    #[test]
    fn test_api_global_state_isolation_between_plugins() {
        // Two plugins using the same key name should not see each other's state
        let (tx, _rx) = mpsc::channel();
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));
        let services = Arc::new(TestServiceBridge::new());

        // Plugin A sets "flag" = true
        let mut backend_a =
            QuickJsBackend::with_state(state_snapshot.clone(), tx.clone(), services.clone())
                .unwrap();
        backend_a
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setGlobalState("flag", "from_plugin_a");
        "#,
                "plugin_a.js",
            )
            .unwrap();

        // Plugin B sets "flag" = "from_plugin_b"
        let mut backend_b =
            QuickJsBackend::with_state(state_snapshot.clone(), tx.clone(), services.clone())
                .unwrap();
        backend_b
            .execute_js(
                r#"
            const editor = getEditor();
            editor.setGlobalState("flag", "from_plugin_b");
        "#,
                "plugin_b.js",
            )
            .unwrap();

        // Plugin A should still see its own value
        backend_a
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._aValue = editor.getGlobalState("flag");
        "#,
                "plugin_a.js",
            )
            .unwrap();

        backend_a
            .plugin_contexts
            .borrow()
            .get("plugin_a")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let a_value: String = global.get("_aValue").unwrap();
                assert_eq!(
                    a_value, "from_plugin_a",
                    "Plugin A should see its own value, not plugin B's"
                );
            });

        // Plugin B should see its own value
        backend_b
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis._bValue = editor.getGlobalState("flag");
        "#,
                "plugin_b.js",
            )
            .unwrap();

        backend_b
            .plugin_contexts
            .borrow()
            .get("plugin_b")
            .unwrap()
            .clone()
            .with(|ctx| {
                let global = ctx.globals();
                let b_value: String = global.get("_bValue").unwrap();
                assert_eq!(
                    b_value, "from_plugin_b",
                    "Plugin B should see its own value, not plugin A's"
                );
            });
    }

    #[test]
    fn test_register_command_collision_different_plugins() {
        let (mut backend, _rx) = create_test_backend();

        // Plugin A registers a command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerA = function() { };
            editor.registerCommand("My Command", "From A", "handlerA", null);
        "#,
                "plugin_a.js",
            )
            .unwrap();

        // Plugin B tries to register the same command name — should throw
        let result = backend.execute_js(
            r#"
            const editor = getEditor();
            globalThis.handlerB = function() { };
            editor.registerCommand("My Command", "From B", "handlerB", null);
        "#,
            "plugin_b.js",
        );

        assert!(
            result.is_err(),
            "Second plugin registering the same command name should fail"
        );
        let err_msg = result.unwrap_err().to_string();
        assert!(
            err_msg.contains("already registered"),
            "Error should mention collision: {}",
            err_msg
        );
    }

    #[test]
    fn test_register_command_same_plugin_allowed() {
        let (mut backend, _rx) = create_test_backend();

        // Plugin A registers a command, then re-registers it (hot-reload)
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handler1 = function() { };
            editor.registerCommand("My Command", "Version 1", "handler1", null);
            globalThis.handler2 = function() { };
            editor.registerCommand("My Command", "Version 2", "handler2", null);
        "#,
                "plugin_a.js",
            )
            .unwrap();
    }

    #[test]
    fn test_register_command_after_unregister() {
        let (mut backend, _rx) = create_test_backend();

        // Plugin A registers then unregisters
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerA = function() { };
            editor.registerCommand("My Command", "From A", "handlerA", null);
            editor.unregisterCommand("My Command");
        "#,
                "plugin_a.js",
            )
            .unwrap();

        // Plugin B can now register the same name
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerB = function() { };
            editor.registerCommand("My Command", "From B", "handlerB", null);
        "#,
                "plugin_b.js",
            )
            .unwrap();
    }

    #[test]
    fn test_register_command_collision_caught_in_try_catch() {
        let (mut backend, _rx) = create_test_backend();

        // Plugin A registers a command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerA = function() { };
            editor.registerCommand("My Command", "From A", "handlerA", null);
        "#,
                "plugin_a.js",
            )
            .unwrap();

        // Plugin B catches the collision error gracefully
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerB = function() { };
            let caught = false;
            try {
                editor.registerCommand("My Command", "From B", "handlerB", null);
            } catch (e) {
                caught = true;
            }
            if (!caught) throw new Error("Expected collision error");
        "#,
                "plugin_b.js",
            )
            .unwrap();
    }

    #[test]
    fn test_register_command_i18n_key_no_collision_across_plugins() {
        let (mut backend, _rx) = create_test_backend();

        // Plugin A registers a %-prefixed i18n command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerA = function() { };
            editor.registerCommand("%cmd.reload", "Reload A", "handlerA", null);
        "#,
                "plugin_a.js",
            )
            .unwrap();

        // Plugin B registers the same %-prefixed i18n key — should NOT collide
        // because %-prefixed names are scoped per plugin
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerB = function() { };
            editor.registerCommand("%cmd.reload", "Reload B", "handlerB", null);
        "#,
                "plugin_b.js",
            )
            .unwrap();
    }

    #[test]
    fn test_register_command_non_i18n_still_collides() {
        let (mut backend, _rx) = create_test_backend();

        // Plugin A registers a plain (non-%) command
        backend
            .execute_js(
                r#"
            const editor = getEditor();
            globalThis.handlerA = function() { };
            editor.registerCommand("My Reload", "Reload A", "handlerA", null);
        "#,
                "plugin_a.js",
            )
            .unwrap();

        // Plugin B tries the same plain name — should collide
        let result = backend.execute_js(
            r#"
            const editor = getEditor();
            globalThis.handlerB = function() { };
            editor.registerCommand("My Reload", "Reload B", "handlerB", null);
        "#,
            "plugin_b.js",
        );

        assert!(
            result.is_err(),
            "Non-%-prefixed names should still collide across plugins"
        );
    }

    /// A handler name is an arbitrary string, and every Finder-based plugin
    /// registers names built from a hyphenated plugin id
    /// (`_finder_git-grep_preview_tick`). Interpolated after a dot those
    /// parse as arithmetic and the call dies with a ReferenceError naming a
    /// function nobody wrote, so the accessor must quote the key.
    /// An exception left pending (here by an `eval` whose error was ignored,
    /// as `attach_promise_catch` does) is reported by the pending-job check,
    /// and taking it clears it. The check used to test `Value::is_exception`,
    /// which is never true for a caught value, so it reported nothing.
    #[test]
    fn pending_js_errors_are_reported_and_cleared() {
        let rt = Runtime::new().unwrap();
        let context = Context::full(&rt).unwrap();
        context.with(|ctx| {
            assert_eq!(take_pending_js_error(&ctx), None);
            let _ = ctx.eval::<(), _>("throw new TypeError('left behind')");
            let msg = take_pending_js_error(&ctx).expect("pending error reported");
            assert!(msg.starts_with("left behind: "), "{msg}");
            assert_eq!(take_pending_js_error(&ctx), None);
        });
    }

    #[test]
    fn a_hyphenated_handler_name_is_looked_up_by_key() {
        assert_eq!(
            js_global_accessor("_finder_git-grep_preview_tick"),
            "globalThis[\"_finder_git-grep_preview_tick\"]"
        );
        assert_eq!(js_global_accessor("plain"), "globalThis[\"plain\"]");
        // A name carrying a quote or a backslash must not end the literal.
        assert_eq!(
            js_global_accessor("odd\"name\\"),
            "globalThis[\"odd\\\"name\\\\\"]"
        );
    }
}
