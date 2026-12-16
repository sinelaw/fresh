//! Plugin Thread: Dedicated thread for TypeScript plugin execution
//!
//! This module implements a dedicated thread architecture for plugin execution,
//! using QuickJS as the JavaScript runtime with oxc for TypeScript transpilation.
//!
//! Architecture:
//! - Main thread (UI) sends requests to plugin thread via channel
//! - Plugin thread owns QuickJS runtime and persistent tokio runtime
//! - Results are sent back via the existing PluginCommand channel
//! - Async operations complete naturally without runtime destruction

use crate::backend::quickjs_backend::{AsyncResourceOwners, PendingResponses, TsPluginInfo};
use crate::backend::QuickJsBackend;
use anyhow::{anyhow, Result};
use fresh_core::api::{EditorStateSnapshot, JsCallbackId, PluginCommand, SearchHandleRegistry};
use fresh_core::hooks::HookArgs;
pub use fresh_core::plugin_source::PluginSource;
use std::cell::RefCell;
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::sync::{Arc, RwLock};
use std::thread::{self, JoinHandle};
use std::time::Duration;

// Re-export PluginConfig from fresh-core
pub use fresh_core::config::PluginConfig;

/// Consume and discard a `Result` from a fire-and-forget channel send.
///
/// Use when the receiver may have been dropped (e.g. during shutdown) and
/// failure is expected and non-actionable.
fn fire_and_forget<T, E: std::fmt::Debug>(result: std::result::Result<T, E>) {
    if let Err(e) = result {
        tracing::trace!(error = ?e, "fire-and-forget send failed");
    }
}

/// Result type for `LoadPluginsFromDirWithConfig`: `(load errors,
/// discovered plugins keyed by name)`. Aliased so the non-blocking
/// `_request` helpers can return a clippy-tractable receiver type.
pub type PluginsDirLoadResult = (Vec<String>, HashMap<String, PluginConfig>);

/// Request messages sent to the plugin thread
#[derive(Debug)]
pub enum PluginRequest {
    /// Load a plugin from a file; `package_dir` is the folder of the
    /// installed package it is an entry of, if it is one.
    LoadPlugin {
        path: PathBuf,
        package_dir: Option<PathBuf>,
        response: oneshot::Sender<Result<()>>,
    },

    /// Resolve an async callback with a result (for async operations like SpawnProcess, Delay)
    ResolveCallback {
        callback_id: fresh_core::api::JsCallbackId,
        result_json: String,
    },

    /// Reject an async callback with an error
    RejectCallback {
        callback_id: fresh_core::api::JsCallbackId,
        error: String,
    },

    /// Load the plugins of a source (a folder of loose plugins, or an
    /// installed package's entries) with config support.
    /// Returns (errors, discovered_plugins) where discovered_plugins contains
    /// all found plugins with their paths and enabled status
    LoadPluginsFromDirWithConfig {
        source: PluginSource,
        plugin_configs: HashMap<String, PluginConfig>,
        response: oneshot::Sender<(Vec<String>, HashMap<String, PluginConfig>)>,
    },

    /// Load a plugin from source code (no file I/O)
    LoadPluginFromSource {
        source: String,
        name: String,
        is_typescript: bool,
        response: oneshot::Sender<Result<()>>,
    },

    /// Unload a plugin by name
    UnloadPlugin {
        name: String,
        response: oneshot::Sender<Result<()>>,
    },

    /// Reload a plugin by name
    ReloadPlugin {
        name: String,
        response: oneshot::Sender<Result<()>>,
    },

    /// Execute a plugin action. `args_json`, when set, is a JSON object handed
    /// to the handler as its single argument — how the agent command channel
    /// passes `RunCommand.args` through to a plugin command. `None` calls the
    /// handler with no arguments (the keybinding / palette path).
    ExecuteAction {
        action_name: String,
        args_json: Option<String>,
        /// When set, the runtime reports the handler's return value (or its
        /// failure) back to the editor under this id once the handler settles —
        /// how a `RunCommand` over the agent command channel gets an answer.
        request_id: Option<u64>,
        response: oneshot::Sender<Result<()>>,
    },

    /// Typed fast lane for a text-input mode's printable characters:
    /// the mode and the typed text travel as structured fields instead
    /// of being spliced into an action-name string
    /// (`mode_text_input@<mode>:<char>`). Same channel as
    /// `ExecuteAction`, so a mode's other bindings and plain characters
    /// stay strictly ordered.
    ModeTextInput {
        mode: Option<String>,
        text: String,
        response: oneshot::Sender<Result<()>>,
    },

    /// Run a hook (fire-and-forget, no response needed). When `target`
    /// is set, only that plugin's handlers run — used for events that
    /// belong to one plugin, like a panel's `widget_event`.
    RunHook {
        hook_name: String,
        args: HookArgs,
        target: Option<String>,
    },

    /// List all loaded plugins
    ListPlugins {
        response: oneshot::Sender<Vec<TsPluginInfo>>,
    },

    /// Answer once everything queued ahead of this request has been handled
    /// and the JS job queue is empty.
    ///
    /// The request channel is FIFO, so every `ResolveCallback` sent earlier
    /// has run — including its JS continuation, which `resolve_callback`
    /// runs synchronously. So by the time this answers, any host call those
    /// continuations made is already on the command channel.
    ///
    /// This is a sync point, not a wait for the action to finish: a handler
    /// parked on `editor.getNextKey()` answers immediately.
    SyncRuntime { response: oneshot::Sender<()> },

    /// Track an async resource (buffer/terminal) that was just created.
    /// Sent by deliver_response when the editor confirms resource creation.
    TrackAsyncResource {
        plugin_name: String,
        resource: TrackedAsyncResource,
    },

    /// Shutdown the plugin thread
    Shutdown,
}

/// An async resource whose creation was confirmed by the editor.
/// Used to update plugin_tracked_state for cleanup on unload.
#[derive(Debug)]
pub enum TrackedAsyncResource {
    VirtualBuffer(fresh_core::BufferId),
    CompositeBuffer(fresh_core::BufferId),
    Terminal(fresh_core::TerminalId),
    WatchHandle(u64),
    /// A machine handle from `openMachine`, holding a connection open.
    Machine(u64),
}

/// Simple oneshot channel implementation
pub mod oneshot {
    use std::fmt;
    use std::sync::mpsc;

    /// So callers can match `try_recv`'s error without naming the backing
    /// channel type.
    pub use std::sync::mpsc::TryRecvError;

    pub struct Sender<T>(mpsc::SyncSender<T>);
    pub struct Receiver<T>(mpsc::Receiver<T>);

    use anyhow::Result;

    impl<T> fmt::Debug for Sender<T> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.debug_tuple("Sender").finish()
        }
    }

    impl<T> fmt::Debug for Receiver<T> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            f.debug_tuple("Receiver").finish()
        }
    }

    impl<T> Sender<T> {
        pub fn send(self, value: T) -> Result<(), T> {
            self.0.send(value).map_err(|e| e.0)
        }
    }

    impl<T> Receiver<T> {
        pub fn recv(self) -> Result<T, mpsc::RecvError> {
            self.0.recv()
        }

        pub fn recv_timeout(
            self,
            timeout: std::time::Duration,
        ) -> Result<T, mpsc::RecvTimeoutError> {
            self.0.recv_timeout(timeout)
        }

        pub fn try_recv(&self) -> Result<T, mpsc::TryRecvError> {
            self.0.try_recv()
        }
    }

    pub fn channel<T>() -> (Sender<T>, Receiver<T>) {
        let (tx, rx) = mpsc::sync_channel(1);
        (Sender(tx), Receiver(rx))
    }
}

/// Handle to the plugin thread for sending requests
pub struct PluginThreadHandle {
    /// Channel to send requests to the plugin thread
    /// Wrapped in Option so we can drop it to signal shutdown
    request_sender: Option<tokio::sync::mpsc::UnboundedSender<PluginRequest>>,

    /// Thread join handle
    thread_handle: Option<JoinHandle<()>>,

    /// State snapshot handle for editor to update
    state_snapshot: Arc<RwLock<EditorStateSnapshot>>,

    /// Pending response senders for async operations (shared with runtime)
    pending_responses: PendingResponses,

    /// Receiver for plugin commands (polled by editor directly)
    command_receiver: std::sync::mpsc::Receiver<PluginCommand>,

    /// Shared map of request_id → plugin_name for async resource creations.
    /// JsEditorApi inserts entries at creation time; deliver_response reads them
    /// when the editor confirms resource creation to track the actual IDs.
    async_resource_owners: AsyncResourceOwners,

    /// Streaming-search handle registry. JsEditorApi's `_beginSearch`
    /// inserts an `Arc<SearchHandleState>`; the editor's `BeginSearch`
    /// handler looks it up by handle id so its parallel searcher tasks
    /// write directly into the same shared state the JS side drains via
    /// `_searchHandleTake`.
    search_handles: SearchHandleRegistry,

    /// Shared registry of `event_handlers` so the editor thread can
    /// cheaply ask "does any plugin subscribe to hook X?" before doing
    /// expensive per-render work (e.g. building hook args). See
    /// `EventHandlerRegistry` in `quickjs_backend.rs`.
    event_handlers: crate::backend::quickjs_backend::EventHandlerRegistry,
}

impl PluginThreadHandle {
    /// Create a new plugin thread and return its handle
    pub fn spawn(services: Arc<dyn fresh_core::services::PluginServiceBridge>) -> Result<Self> {
        tracing::debug!("PluginThreadHandle::spawn: starting plugin thread creation");

        // Create channel for plugin commands
        let (command_sender, command_receiver) = std::sync::mpsc::channel();

        // Create editor state snapshot for query API
        let state_snapshot = Arc::new(RwLock::new(EditorStateSnapshot::new()));

        // Create pending responses map (shared between handle and runtime)
        let pending_responses: PendingResponses =
            Arc::new(std::sync::Mutex::new(std::collections::HashMap::new()));
        let thread_pending_responses = Arc::clone(&pending_responses);

        // Create async resource owners map (shared between handle and runtime)
        let async_resource_owners: AsyncResourceOwners =
            Arc::new(std::sync::Mutex::new(std::collections::HashMap::new()));
        let thread_async_resource_owners = Arc::clone(&async_resource_owners);

        // Streaming-search handle registry shared with the editor thread.
        let search_handles: SearchHandleRegistry =
            Arc::new(std::sync::Mutex::new(std::collections::HashMap::new()));
        let thread_search_handles = Arc::clone(&search_handles);

        // Plugin event-handler registry, shared with the editor thread so
        // the renderer can skip expensive hook arg building when no plugin
        // subscribes.
        let event_handlers: crate::backend::quickjs_backend::EventHandlerRegistry =
            Arc::new(RwLock::new(std::collections::HashMap::new()));
        let thread_event_handlers = Arc::clone(&event_handlers);

        // Create channel for requests (unbounded allows sync send, async recv)
        let (request_sender, request_receiver) = tokio::sync::mpsc::unbounded_channel();

        // Clone state snapshot for the thread
        let thread_state_snapshot = Arc::clone(&state_snapshot);

        // Spawn the plugin thread
        tracing::debug!("PluginThreadHandle::spawn: spawning OS thread for plugin runtime");
        let thread_handle = thread::spawn(move || {
            tracing::debug!("Plugin thread: OS thread started, creating tokio runtime");
            // Create tokio runtime for the plugin thread
            let rt = match tokio::runtime::Builder::new_current_thread()
                .enable_all()
                .build()
            {
                Ok(rt) => {
                    tracing::debug!("Plugin thread: tokio runtime created successfully");
                    rt
                }
                Err(e) => {
                    tracing::error!("Failed to create plugin thread runtime: {}", e);
                    return;
                }
            };

            // Create QuickJS runtime with state
            tracing::debug!("Plugin thread: creating QuickJS runtime");
            let runtime = match QuickJsBackend::with_state_responses_and_resources(
                Arc::clone(&thread_state_snapshot),
                command_sender,
                thread_pending_responses,
                services.clone(),
                thread_async_resource_owners,
                thread_search_handles,
                thread_event_handlers,
            ) {
                Ok(rt) => {
                    tracing::debug!("Plugin thread: QuickJS runtime created successfully");
                    rt
                }
                Err(e) => {
                    tracing::error!("Failed to create QuickJS runtime: {}", e);
                    return;
                }
            };

            // Create internal manager state
            let mut plugins: HashMap<String, TsPluginInfo> = HashMap::new();

            // Run the event loop with a LocalSet to allow concurrent task execution
            tracing::debug!("Plugin thread: starting event loop with LocalSet");
            let local = tokio::task::LocalSet::new();
            local.block_on(&rt, async {
                // Wrap runtime in RefCell for interior mutability during concurrent operations
                let runtime = Rc::new(RefCell::new(runtime));
                tracing::debug!("Plugin thread: entering plugin_thread_loop");
                plugin_thread_loop(runtime, &mut plugins, request_receiver).await;
            });

            tracing::info!("Plugin thread shutting down");
        });

        tracing::debug!("PluginThreadHandle::spawn: OS thread spawned, returning handle");
        tracing::info!("Plugin thread spawned");

        Ok(Self {
            request_sender: Some(request_sender),
            thread_handle: Some(thread_handle),
            state_snapshot,
            pending_responses,
            command_receiver,
            async_resource_owners,
            search_handles,
            event_handlers,
        })
    }

    /// Accessor for the streaming-search handle registry.
    pub fn search_handles_handle(&self) -> SearchHandleRegistry {
        Arc::clone(&self.search_handles)
    }

    /// Non-blocking check: does any loaded plugin subscribe to `hook_name`?
    /// Used by the renderer to skip building expensive hook args (e.g.
    /// the full tokenized viewport) when
    /// nothing would consume them. Reads from the shared
    /// `event_handlers` registry directly — no channel round-trip.
    pub fn has_subscribers(&self, hook_name: &str) -> bool {
        self.event_handlers
            .read()
            .map(|h| h.get(hook_name).is_some_and(|v| !v.is_empty()))
            .unwrap_or(false)
    }

    /// Check if the plugin thread is still alive
    pub fn is_alive(&self) -> bool {
        self.thread_handle
            .as_ref()
            .map(|h| !h.is_finished())
            .unwrap_or(false)
    }

    /// Check thread health and panic if the plugin thread died due to a panic.
    /// This propagates plugin thread panics to the calling thread.
    /// Call this periodically to detect plugin thread failures.
    pub fn check_thread_health(&mut self) {
        if let Some(handle) = &self.thread_handle {
            if handle.is_finished() {
                tracing::error!(
                    "check_thread_health: plugin thread is finished, checking for panic"
                );
                // Thread finished - take ownership and check result
                if let Some(handle) = self.thread_handle.take() {
                    match handle.join() {
                        Ok(()) => {
                            tracing::warn!("Plugin thread exited normally (unexpected)");
                        }
                        Err(panic_payload) => {
                            // Re-panic with the original panic message to propagate it
                            std::panic::resume_unwind(panic_payload);
                        }
                    }
                }
            }
        }
    }

    /// Deliver a response to a pending async operation in the plugin
    ///
    /// This is called by the editor after processing a command that requires a response.
    pub fn deliver_response(&self, response: fresh_core::api::PluginResponse) {
        // First try to find a pending Rust request (oneshot channel)
        if respond_to_pending(&self.pending_responses, response.clone()) {
            return;
        }

        // If not found, it must be a JS callback
        use fresh_core::api::PluginResponse;

        match response {
            PluginResponse::VirtualBufferCreated {
                request_id,
                buffer_id,
                split_id,
            } => {
                // Track the created buffer for cleanup on plugin unload
                self.track_async_resource(
                    request_id,
                    TrackedAsyncResource::VirtualBuffer(buffer_id),
                );
                // Return an object with bufferId and splitId (camelCase for JS)
                let result = serde_json::json!({
                    "bufferId": buffer_id.0,
                    "splitId": split_id.map(|s| s.0)
                });
                self.resolve_callback(JsCallbackId(request_id), result.to_string());
            }
            PluginResponse::LspRequest { request_id, result } => match result {
                Ok(value) => {
                    self.resolve_callback(JsCallbackId(request_id), value.to_string());
                }
                Err(e) => {
                    self.reject_callback(JsCallbackId(request_id), e);
                }
            },
            PluginResponse::HighlightsComputed { request_id, spans } => {
                self.resolve_json_callback(request_id, &spans, "[]");
            }
            PluginResponse::RenderedRows { request_id, pane } => {
                self.resolve_json_callback(request_id, &pane, "null");
            }
            PluginResponse::BufferText { request_id, text } => match text {
                Ok(content) => {
                    // JSON stringify the content string
                    let result =
                        serde_json::to_string(&content).unwrap_or_else(|_| "\"\"".to_string());
                    self.resolve_callback(JsCallbackId(request_id), result);
                }
                Err(e) => {
                    self.reject_callback(JsCallbackId(request_id), e);
                }
            },
            PluginResponse::SplitWindowCreated { request_id, result } => match result {
                Ok(split) => {
                    let json = serde_json::to_string(&split)
                        .unwrap_or_else(|e| format!("{{\"error\":\"{e}\"}}"));
                    self.resolve_callback(JsCallbackId(request_id), json);
                }
                // A failed split rejects rather than resolving to null: the
                // caller asked for a pane and there isn't one, which should
                // stop a script rather than have it carry on against an id
                // that was never created.
                Err(e) => self.reject_callback(JsCallbackId(request_id), e),
            },
            PluginResponse::SnapshotSynced { request_id } => {
                self.resolve_callback(JsCallbackId(request_id), "null".to_string());
            }
            PluginResponse::CompositeBufferCreated {
                request_id,
                buffer_id,
            } => {
                // Track the created buffer for cleanup on plugin unload
                self.track_async_resource(
                    request_id,
                    TrackedAsyncResource::CompositeBuffer(buffer_id),
                );
                // Return just the buffer_id number, not an object
                self.resolve_callback(JsCallbackId(request_id), buffer_id.0.to_string());
            }
            PluginResponse::LineStartPosition {
                request_id,
                position,
            } => {
                self.resolve_json_callback(request_id, position, "null");
            }
            PluginResponse::LineEndPosition {
                request_id,
                position,
            } => {
                self.resolve_json_callback(request_id, position, "null");
            }
            PluginResponse::BufferLineCount { request_id, count } => {
                self.resolve_json_callback(request_id, count, "null");
            }
            PluginResponse::TerminalCreated {
                request_id,
                buffer_id,
                terminal_id,
                split_id,
            } => {
                // Track the created terminal for cleanup on plugin unload
                self.track_async_resource(request_id, TrackedAsyncResource::Terminal(terminal_id));
                let result = serde_json::json!({
                    "bufferId": buffer_id.0,
                    "terminalId": terminal_id.0,
                    "splitId": split_id.map(|s| s.0)
                });
                self.resolve_callback(JsCallbackId(request_id), result.to_string());
            }
            PluginResponse::SplitByLabel {
                request_id,
                split_id,
            } => {
                self.resolve_json_callback(request_id, split_id.map(|s| s.0), "null");
            }
            PluginResponse::MachineOpened { request_id, info } => {
                if let Some(machine) = info.get("id").and_then(serde_json::Value::as_u64) {
                    self.track_async_resource(request_id, TrackedAsyncResource::Machine(machine));
                }
                self.resolve_callback(JsCallbackId(request_id), info.to_string());
            }
            PluginResponse::WatchPathRegistered { request_id, result } => match result {
                Ok(handle) => {
                    self.track_async_resource(
                        request_id,
                        TrackedAsyncResource::WatchHandle(handle),
                    );
                    self.resolve_callback(JsCallbackId(request_id), handle.to_string());
                }
                Err(e) => {
                    self.reject_callback(JsCallbackId(request_id), e);
                }
            },
        }
    }

    /// Serialize `value` to JSON and resolve a JS callback with the result.
    /// Uses `fallback` as the JSON string if serialization fails.
    fn resolve_json_callback(&self, request_id: u64, value: impl serde::Serialize, fallback: &str) {
        let result = serde_json::to_string(&value).unwrap_or_else(|_| fallback.to_string());
        self.resolve_callback(JsCallbackId(request_id), result);
    }

    /// Look up the plugin that owns a request_id and send a TrackAsyncResource
    /// request to the plugin thread so it can update plugin_tracked_state.
    fn track_async_resource(&self, request_id: u64, resource: TrackedAsyncResource) {
        let plugin_name = self
            .async_resource_owners
            .lock()
            .ok()
            .and_then(|mut owners| owners.remove(&request_id));
        if let Some(plugin_name) = plugin_name {
            if let Some(sender) = self.request_sender.as_ref() {
                fire_and_forget(sender.send(PluginRequest::TrackAsyncResource {
                    plugin_name,
                    resource,
                }));
            }
        }
    }

    /// Load a plugin from a file (blocking); `package_dir` is the folder of
    /// the installed package it is an entry of, if it is one.
    pub fn load_plugin(&self, path: &Path, package_dir: Option<&Path>) -> Result<()> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::LoadPlugin {
                path: path.to_path_buf(),
                package_dir: package_dir.map(Path::to_path_buf),
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;

        rx.recv().map_err(|_| anyhow!("Plugin thread closed"))?
    }

    /// Load all plugins from a directory with config support (blocking)
    /// Returns (errors, discovered_plugins) where discovered_plugins is a map of
    /// plugin name -> PluginConfig with paths populated.
    pub fn load_plugins_from_dir_with_config(
        &self,
        source: &PluginSource,
        plugin_configs: &HashMap<String, PluginConfig>,
    ) -> (Vec<String>, HashMap<String, PluginConfig>) {
        let (tx, rx) = oneshot::channel();
        let Some(sender) = self.request_sender.as_ref() else {
            return (vec!["Plugin thread shut down".to_string()], HashMap::new());
        };
        if sender
            .send(PluginRequest::LoadPluginsFromDirWithConfig {
                source: source.clone(),
                plugin_configs: plugin_configs.clone(),
                response: tx,
            })
            .is_err()
        {
            return (
                vec!["Plugin thread not responding".to_string()],
                HashMap::new(),
            );
        }

        rx.recv()
            .unwrap_or_else(|_| (vec!["Plugin thread closed".to_string()], HashMap::new()))
    }

    /// Load a plugin from source code directly (blocking).
    ///
    /// If a plugin with the same name is already loaded, it will be unloaded first
    /// (hot-reload semantics).
    pub fn load_plugin_from_source(
        &self,
        source: &str,
        name: &str,
        is_typescript: bool,
    ) -> Result<()> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::LoadPluginFromSource {
                source: source.to_string(),
                name: name.to_string(),
                is_typescript,
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;

        rx.recv().map_err(|_| anyhow!("Plugin thread closed"))?
    }

    /// Unload a plugin (blocking)
    pub fn unload_plugin(&self, name: &str) -> Result<()> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::UnloadPlugin {
                name: name.to_string(),
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;

        rx.recv().map_err(|_| anyhow!("Plugin thread closed"))?
    }

    /// Reload a plugin (blocking)
    pub fn reload_plugin(&self, name: &str) -> Result<()> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::ReloadPlugin {
                name: name.to_string(),
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;

        rx.recv().map_err(|_| anyhow!("Plugin thread closed"))?
    }

    /// Execute a plugin action (non-blocking)
    ///
    /// Returns a receiver that will receive the result when the action completes.
    /// The caller should poll this while processing commands to avoid deadlock.
    pub fn execute_action_async(
        &self,
        action_name: &str,
        args_json: Option<String>,
        request_id: Option<u64>,
    ) -> Result<oneshot::Receiver<Result<()>>> {
        tracing::trace!("execute_action_async: starting action '{}'", action_name);
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::ExecuteAction {
                action_name: action_name.to_string(),
                args_json,
                request_id,
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;

        tracing::trace!("execute_action_async: request sent for '{}'", action_name);
        Ok(rx)
    }

    /// Dispatch a text-input mode's typed character through the typed
    /// fast lane (see [`PluginRequest::ModeTextInput`]). FIFO with
    /// `execute_action_async` — both ride the same request channel.
    pub fn mode_text_input_async(
        &self,
        mode: Option<&str>,
        text: &str,
    ) -> Result<oneshot::Receiver<Result<()>>> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::ModeTextInput {
                mode: mode.map(str::to_string),
                text: text.to_string(),
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;
        Ok(rx)
    }

    /// Run a hook (non-blocking, fire-and-forget)
    ///
    /// This is the key improvement: hooks are now non-blocking.
    /// The plugin thread will execute them asynchronously and
    /// any results will come back via the PluginCommand channel.
    pub fn run_hook(&self, hook_name: &str, args: HookArgs) {
        if let Some(sender) = self.request_sender.as_ref() {
            fire_and_forget(sender.send(PluginRequest::RunHook {
                hook_name: hook_name.to_string(),
                args,
                target: None,
            }));
        }
    }

    /// Run a hook in a single plugin's context only (non-blocking,
    /// fire-and-forget). Handlers registered by other plugins are
    /// skipped.
    pub fn run_hook_for_plugin(&self, plugin: &str, hook_name: &str, args: HookArgs) {
        if let Some(sender) = self.request_sender.as_ref() {
            fire_and_forget(sender.send(PluginRequest::RunHook {
                hook_name: hook_name.to_string(),
                args,
                target: Some(plugin.to_string()),
            }));
        }
    }

    /// See [`PluginRequest::SyncRuntime`]. `None` if there is no plugin
    /// thread.
    ///
    /// Non-blocking on purpose: the plugin thread may be parked on a host
    /// round-trip queued ahead of this request, so a caller that blocked on
    /// the answer instead of servicing the command channel would deadlock.
    pub fn sync_runtime(&self) -> Option<oneshot::Receiver<()>> {
        let (tx, rx) = oneshot::channel();
        let sender = self.request_sender.as_ref()?;
        sender
            .send(PluginRequest::SyncRuntime { response: tx })
            .ok()?;
        Some(rx)
    }

    /// List all loaded plugins (blocking)
    pub fn list_plugins(&self) -> Vec<TsPluginInfo> {
        let (tx, rx) = oneshot::channel();
        let Some(sender) = self.request_sender.as_ref() else {
            return vec![];
        };
        if sender
            .send(PluginRequest::ListPlugins { response: tx })
            .is_err()
        {
            return vec![];
        }

        rx.recv().unwrap_or_default()
    }

    /// Submit a "load plugins from dir with config" request without blocking.
    /// Returns the response receiver for the caller to await elsewhere
    /// (typically a forwarder thread that bridges to `AsyncBridge`).
    pub fn load_plugins_from_dir_with_config_request(
        &self,
        source: &PluginSource,
        plugin_configs: &HashMap<String, PluginConfig>,
    ) -> Result<oneshot::Receiver<PluginsDirLoadResult>> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::LoadPluginsFromDirWithConfig {
                source: source.clone(),
                plugin_configs: plugin_configs.clone(),
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;
        Ok(rx)
    }

    /// Submit a "load plugin from source" request without blocking.
    /// Returns the response receiver.
    pub fn load_plugin_from_source_request(
        &self,
        source: &str,
        name: &str,
        is_typescript: bool,
    ) -> Result<oneshot::Receiver<Result<()>>> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::LoadPluginFromSource {
                source: source.to_string(),
                name: name.to_string(),
                is_typescript,
                response: tx,
            })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;
        Ok(rx)
    }

    /// Submit a "list plugins" request without blocking. The plugin thread
    /// processes requests FIFO, so submitting this immediately after a
    /// batch of `LoadPluginsFromDirWithConfig` guarantees the response
    /// reflects all of those loads having completed.
    pub fn list_plugins_request(&self) -> Result<oneshot::Receiver<Vec<TsPluginInfo>>> {
        let (tx, rx) = oneshot::channel();
        self.request_sender
            .as_ref()
            .ok_or_else(|| anyhow!("Plugin thread shut down"))?
            .send(PluginRequest::ListPlugins { response: tx })
            .map_err(|_| anyhow!("Plugin thread not responding"))?;
        Ok(rx)
    }

    /// Process pending plugin commands (non-blocking)
    ///
    /// Returns immediately with any pending commands by polling the command queue directly.
    /// This does not require the plugin thread to respond, avoiding deadlocks.
    pub fn process_commands(&mut self) -> Vec<PluginCommand> {
        let mut commands = Vec::new();
        while let Ok(cmd) = self.command_receiver.try_recv() {
            commands.push(cmd);
        }
        commands
    }

    /// Get the state snapshot handle for editor to update
    pub fn state_snapshot_handle(&self) -> Arc<RwLock<EditorStateSnapshot>> {
        Arc::clone(&self.state_snapshot)
    }

    /// Shutdown the plugin thread
    pub fn shutdown(&mut self) {
        tracing::debug!("PluginThreadHandle::shutdown: starting shutdown");

        // Drop all pending response senders - this wakes up any plugin code waiting for responses
        // by causing their oneshot receivers to return an error
        if let Ok(mut pending) = self.pending_responses.lock() {
            if !pending.is_empty() {
                tracing::warn!(
                    "PluginThreadHandle::shutdown: dropping {} pending responses: {:?}",
                    pending.len(),
                    pending.keys().collect::<Vec<_>>()
                );
                pending.clear(); // Drop all senders, waking up waiting receivers
            }
        }

        // First send a Shutdown request to allow clean processing of pending work
        if let Some(sender) = self.request_sender.as_ref() {
            tracing::debug!("PluginThreadHandle::shutdown: sending Shutdown request");
            fire_and_forget(sender.send(PluginRequest::Shutdown));
        }

        // Then drop the sender to close the channel - this reliably wakes the receiver
        // even when it's parked in a tokio LocalSet (the Shutdown message above may not wake it)
        tracing::debug!("PluginThreadHandle::shutdown: dropping request_sender to close channel");
        self.request_sender.take();

        if let Some(handle) = self.thread_handle.take() {
            tracing::debug!("PluginThreadHandle::shutdown: joining plugin thread");
            if handle.join().is_err() {
                tracing::trace!("plugin thread panicked during join");
            }
            tracing::debug!("PluginThreadHandle::shutdown: plugin thread joined");
        }

        tracing::debug!("PluginThreadHandle::shutdown: shutdown complete");
    }

    /// Resolve an async callback in the plugin runtime
    /// Called by the app when async operations (SpawnProcess, Delay) complete
    pub fn resolve_callback(
        &self,
        callback_id: fresh_core::api::JsCallbackId,
        result_json: String,
    ) {
        if let Some(sender) = self.request_sender.as_ref() {
            fire_and_forget(sender.send(PluginRequest::ResolveCallback {
                callback_id,
                result_json,
            }));
        }
    }

    /// Reject an async callback in the plugin runtime
    /// Called by the app when async operations fail
    pub fn reject_callback(&self, callback_id: fresh_core::api::JsCallbackId, error: String) {
        if let Some(sender) = self.request_sender.as_ref() {
            fire_and_forget(sender.send(PluginRequest::RejectCallback { callback_id, error }));
        }
    }
}

impl Drop for PluginThreadHandle {
    fn drop(&mut self) {
        self.shutdown();
    }
}

fn respond_to_pending(
    pending_responses: &PendingResponses,
    response: fresh_core::api::PluginResponse,
) -> bool {
    let request_id = response.request_id();
    let sender = {
        let mut pending = pending_responses.lock().unwrap();
        pending.remove(&request_id)
    };

    if let Some(tx) = sender {
        fire_and_forget(tx.send(response));
        true
    } else {
        false
    }
}

#[cfg(test)]
mod plugin_thread_tests {
    use super::*;
    use fresh_core::api::PluginResponse;
    use serde_json::json;
    use std::collections::HashMap;
    use std::sync::{Arc, Mutex};
    use tokio::sync::oneshot;

    #[test]
    fn respond_to_pending_sends_lsp_response() {
        let pending: PendingResponses = Arc::new(Mutex::new(HashMap::new()));
        let (tx, mut rx) = oneshot::channel();
        pending.lock().unwrap().insert(123, tx);

        respond_to_pending(
            &pending,
            PluginResponse::LspRequest {
                request_id: 123,
                result: Ok(json!({ "key": "value" })),
            },
        );

        let response = rx.try_recv().expect("expected response");
        match response {
            PluginResponse::LspRequest { result, .. } => {
                assert_eq!(result.unwrap(), json!({ "key": "value" }));
            }
            _ => panic!("unexpected variant"),
        }

        assert!(pending.lock().unwrap().is_empty());
    }

    #[test]
    fn respond_to_pending_handles_virtual_buffer_created() {
        let pending: PendingResponses = Arc::new(Mutex::new(HashMap::new()));
        let (tx, mut rx) = oneshot::channel();
        pending.lock().unwrap().insert(456, tx);

        respond_to_pending(
            &pending,
            PluginResponse::VirtualBufferCreated {
                request_id: 456,
                buffer_id: fresh_core::BufferId(7),
                split_id: Some(fresh_core::SplitId(1)),
            },
        );

        let response = rx.try_recv().expect("expected response");
        match response {
            PluginResponse::VirtualBufferCreated { buffer_id, .. } => {
                assert_eq!(buffer_id.0, 7);
            }
            _ => panic!("unexpected variant"),
        }

        assert!(pending.lock().unwrap().is_empty());
    }
}

/// How long the plugin thread must go without a request before it hands
/// freed memory back to the OS (see `release_freed_memory`).
const IDLE_TRIM_DELAY: Duration = Duration::from_secs(1);

/// Return memory the allocator has freed but still holds to the OS.
///
/// glibc gives each thread that allocates its own arena, and an arena only
/// shrinks from its top: what plugins free while reacting to the editor
/// (hooks over buffers, renders, git output) stays resident in the plugin
/// thread's arena between the chunks still in use. With ten large files
/// open and walked, that was 8 MB with plugins on and 2 MB with them off.
/// `malloc_trim` walks every arena, the editor's included, and releases the
/// whole free pages inside them. It is called on an idle plugin thread, a
/// second after its last request, so it never sits in the way of work.
///
/// Other allocators (musl, macOS, Windows) return memory on their own
/// terms and have no such call; there this does nothing.
fn release_freed_memory() {
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    // SAFETY: `malloc_trim` takes no pointers and only walks the
    // allocator's own free lists, under the allocator's locks.
    unsafe {
        libc::malloc_trim(0);
    }
}

/// Main loop for the plugin thread
///
/// Uses `tokio::select!` to interleave request handling with periodic event loop
/// polling. This allows long-running promises (like process spawns) to make progress
/// even when no requests are coming in, preventing the UI from getting stuck.
async fn plugin_thread_loop(
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    mut request_receiver: tokio::sync::mpsc::UnboundedReceiver<PluginRequest>,
) {
    tracing::info!("Plugin thread event loop started");

    // Interval for polling the JS event loop when there's pending work
    let poll_interval = Duration::from_millis(1);
    let mut has_pending_work = false;
    // When to hand memory freed by the last burst of work back to the OS:
    // `IDLE_TRIM_DELAY` after the last request. Each request moves it on, so
    // it runs once per quiet spell, never mid-burst; the event-loop polling
    // below does not move it, so a long-pending promise does not hold it off.
    let mut trim_at: Option<tokio::time::Instant> = None;

    loop {
        // Check for fatal JS errors (e.g., unhandled promise rejections in test mode)
        // These are set via set_fatal_js_error() because panicking inside FFI callbacks
        // is caught by rquickjs and doesn't terminate the thread.
        if crate::backend::has_fatal_js_error() {
            if let Some(error_msg) = crate::backend::take_fatal_js_error() {
                tracing::error!(
                    "Fatal JS error detected, terminating plugin thread: {}",
                    error_msg
                );
                panic!("Fatal plugin error: {}", error_msg);
            }
        }

        tokio::select! {
            biased; // Prefer handling requests over polling

            request = request_receiver.recv() => {
                trim_at = Some(tokio::time::Instant::now() + IDLE_TRIM_DELAY);
                match request {
                    Some(PluginRequest::ExecuteAction {
                        action_name,
                        args_json,
                        request_id,
                        response,
                    }) => {
                        // Start the action without blocking - this allows us to process
                        // ResolveCallback requests that the action may be waiting for.
                        let result = runtime.borrow_mut().start_action(
                            &action_name,
                            args_json.as_deref(),
                            request_id,
                        );
                        fire_and_forget(response.send(result));
                        has_pending_work = true; // Action may have started async work
                    }
                    Some(PluginRequest::ModeTextInput {
                        mode,
                        text,
                        response,
                    }) => {
                        // Same non-blocking treatment as ExecuteAction — the
                        // handler may await host calls resolved on later ticks.
                        let result = runtime
                            .borrow_mut()
                            .start_mode_text_input(mode.as_deref(), &text);
                        fire_and_forget(response.send(result));
                        has_pending_work = true;
                    }
                    Some(request) => {
                        let should_shutdown =
                            handle_request(request, Rc::clone(&runtime), plugins).await;

                        if should_shutdown {
                            break;
                        }
                        has_pending_work = true; // Request may have started async work
                    }
                    None => {
                        // Channel closed
                        tracing::info!("Plugin thread request channel closed");
                        break;
                    }
                }
            }

            // Poll the JS event loop periodically to make progress on pending promises
            _ = tokio::time::sleep(poll_interval), if has_pending_work => {
                has_pending_work = runtime.borrow_mut().poll_event_loop_once();
            }

            _ = tokio::time::sleep_until(trim_at.unwrap_or_else(tokio::time::Instant::now)), if trim_at.is_some() => {
                trim_at = None;
                release_freed_memory();
            }
        }
        runtime.borrow().wake_editor_if_sent();
    }
}

/// Run a hook with Rc<RefCell<QuickJsBackend>>
///
/// # Safety (clippy::await_holding_refcell_ref)
/// The RefCell borrow held across await is safe because:
/// - This runs on a single-threaded tokio runtime (no parallel task execution)
/// - No spawn_local calls exist that could create concurrent access to `runtime`
/// - The runtime Rc<RefCell<>> is never shared with other concurrent tasks
#[allow(clippy::await_holding_refcell_ref)]
async fn run_hook_internal_rc(
    runtime: Rc<RefCell<QuickJsBackend>>,
    hook_name: &str,
    args: &HookArgs,
    target: Option<&str>,
) -> Result<()> {
    // Convert HookArgs to serde_json::Value using hook_args_to_json which produces flat JSON
    // (not enum-tagged JSON from serde's default Serialize)
    let json_start = std::time::Instant::now();
    let json_data = fresh_core::hooks::hook_args_to_json(args)?;
    tracing::trace!(
        hook = hook_name,
        json_us = json_start.elapsed().as_micros(),
        "hook args serialized"
    );

    // Emit to TypeScript handlers
    let emit_start = std::time::Instant::now();
    runtime
        .borrow_mut()
        .emit_to(hook_name, &json_data, target)
        .await?;
    tracing::trace!(
        hook = hook_name,
        emit_ms = emit_start.elapsed().as_millis(),
        "emit completed"
    );

    Ok(())
}

/// Handle a single request in the plugin thread
#[allow(clippy::await_holding_refcell_ref)]
async fn handle_request(
    request: PluginRequest,
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
) -> bool {
    match request {
        PluginRequest::LoadPlugin {
            path,
            package_dir,
            response,
        } => {
            let result =
                load_plugin_internal(Rc::clone(&runtime), plugins, &path, package_dir.as_deref())
                    .await;
            fire_and_forget(response.send(result));
        }

        PluginRequest::LoadPluginsFromDirWithConfig {
            source,
            plugin_configs,
            response,
        } => {
            let (errors, discovered) = load_plugins_from_dir_with_config_internal(
                Rc::clone(&runtime),
                plugins,
                &source,
                &plugin_configs,
            )
            .await;
            fire_and_forget(response.send((errors, discovered)));
        }

        PluginRequest::LoadPluginFromSource {
            source,
            name,
            is_typescript,
            response,
        } => {
            let result = load_plugin_from_source_internal(
                Rc::clone(&runtime),
                plugins,
                &source,
                &name,
                is_typescript,
            );
            fire_and_forget(response.send(result));
        }

        PluginRequest::UnloadPlugin { name, response } => {
            let result = unload_plugin_internal(Rc::clone(&runtime), plugins, &name);
            fire_and_forget(response.send(result));
        }

        PluginRequest::ReloadPlugin { name, response } => {
            let result = reload_plugin_internal(Rc::clone(&runtime), plugins, &name).await;
            fire_and_forget(response.send(result));
        }

        PluginRequest::ModeTextInput { response, .. } => {
            // Handled in plugin_thread_loop's select! alongside ExecuteAction;
            // reaching here means a dispatch bug.
            let _ = response.send(Err(anyhow!(
                "ModeTextInput should be handled in plugin_thread_loop"
            )));
        }
        PluginRequest::ExecuteAction {
            action_name,
            response,
            ..
        } => {
            // This is handled in plugin_thread_loop with select! for concurrent processing
            // If we get here, it's an unexpected state
            tracing::error!(
                "ExecuteAction should be handled in main loop, not here: {}",
                action_name
            );
            fire_and_forget(response.send(Err(anyhow::anyhow!(
                "Internal error: ExecuteAction in wrong handler"
            ))));
        }

        PluginRequest::RunHook {
            hook_name,
            args,
            target,
        } => {
            // Fire-and-forget hook execution
            let hook_start = std::time::Instant::now();
            // Use info level for prompt hooks to aid debugging
            if hook_name == "prompt_confirmed" || hook_name == "prompt_cancelled" {
                tracing::info!(hook = %hook_name, ?args, "RunHook request received (prompt hook)");
            } else {
                tracing::trace!(hook = %hook_name, "RunHook request received");
            }
            if let Err(e) =
                run_hook_internal_rc(Rc::clone(&runtime), &hook_name, &args, target.as_deref())
                    .await
            {
                let error_msg = format!("Plugin error in '{}': {}", hook_name, e);
                tracing::error!("{}", error_msg);
                // Surface the error to the UI
                runtime.borrow_mut().send_status(error_msg);
            }
            // Send sentinel so the main thread can wait deterministically
            // for all commands from this hook to be available.
            runtime.borrow().send_hook_completed(hook_name.clone());
            if hook_name == "prompt_confirmed" || hook_name == "prompt_cancelled" {
                tracing::info!(
                    hook = %hook_name,
                    elapsed_ms = hook_start.elapsed().as_millis(),
                    "RunHook completed (prompt hook)"
                );
            } else {
                tracing::trace!(
                    hook = %hook_name,
                    elapsed_ms = hook_start.elapsed().as_millis(),
                    "RunHook completed"
                );
            }
        }

        PluginRequest::ListPlugins { response } => {
            let plugin_list: Vec<TsPluginInfo> = plugins.values().cloned().collect();
            fire_and_forget(response.send(plugin_list));
        }

        PluginRequest::SyncRuntime { response } => {
            // Reaching this arm means earlier requests are handled, but a
            // continuation that needed only a microtask to reach its next
            // host call would otherwise wait for the loop's 1ms poll. Run
            // the job queue out instead. It terminates: a promise waiting on
            // the host is not a job.
            while runtime.borrow_mut().poll_event_loop_once() {}
            fire_and_forget(response.send(()));
        }

        PluginRequest::ResolveCallback {
            callback_id,
            result_json,
        } => {
            // One callback resolves per async op completion; a plugin that
            // fires async calls in bulk (or a feedback loop) drives this at
            // high frequency, and `result_json` can be large. Keep both at
            // `trace` so it's off by default and not amplifying log volume.
            tracing::trace!(
                "ResolveCallback: resolving callback_id={} with result_json={}",
                callback_id,
                result_json
            );
            runtime
                .borrow_mut()
                .resolve_callback(callback_id, &result_json);
            // resolve_callback now runs execute_pending_job() internally
            tracing::trace!(
                "ResolveCallback: done resolving callback_id={}",
                callback_id
            );
        }

        PluginRequest::RejectCallback { callback_id, error } => {
            runtime.borrow_mut().reject_callback(callback_id, &error);
            // reject_callback now runs execute_pending_job() internally
        }

        PluginRequest::TrackAsyncResource {
            plugin_name,
            resource,
        } => {
            let rt = runtime.borrow();
            let mut tracked = rt.plugin_tracked_state.borrow_mut();
            let state = tracked.entry(plugin_name).or_default();
            match resource {
                TrackedAsyncResource::VirtualBuffer(buffer_id) => {
                    state.virtual_buffer_ids.push(buffer_id);
                }
                TrackedAsyncResource::CompositeBuffer(buffer_id) => {
                    state.composite_buffer_ids.push(buffer_id);
                }
                TrackedAsyncResource::Terminal(terminal_id) => {
                    state.terminal_ids.push(terminal_id);
                }
                TrackedAsyncResource::WatchHandle(handle) => {
                    state.watch_handles.push(handle);
                }
                TrackedAsyncResource::Machine(machine) => {
                    state.machine_ids.push(machine);
                }
            }
        }

        PluginRequest::Shutdown => {
            tracing::info!("Plugin thread received shutdown request");
            return true;
        }
    }

    false
}

/// Result of the parallel preparation phase for a single plugin.
/// Contains everything needed to execute the plugin — no further I/O or transpilation required.
pub struct PreparedPlugin {
    pub name: String,
    pub path: PathBuf,
    /// The folder of the installed package the plugin is an entry of, if
    /// it is one.
    pub package_dir: Option<PathBuf>,
    /// The plugin compiled to one script (its imports bundled in).
    pub js_code: String,
    /// Its strings, `{ locale: { key: template } }`.
    pub i18n: Option<HashMap<String, HashMap<String, String>>>,
    pub dependencies: Vec<String>,
    /// `.d.ts` emit for the plugin source, produced by oxc's
    /// isolated-declarations transformer. Present on every successful
    /// TS/JS prepare; callers can use it to assemble a consolidated
    /// plugins.d.ts so init.ts/other plugins can reach each plugin's
    /// public types without manual `as`-casts. `None` only when
    /// isolated-declarations emit failed outright — the plugin still
    /// loads at runtime.
    pub declarations: Option<String>,
}

/// Prepare a plugin for execution: read source, transpile, extract dependencies.
///
/// This function does I/O and CPU-bound work only — no QuickJS interaction.
/// It is safe to call from any thread (all inputs/outputs are Send).
fn prepare_plugin(path: &Path) -> Result<PreparedPlugin> {
    let plugin_name = path
        .file_stem()
        .and_then(|s| s.to_str())
        .ok_or_else(|| anyhow!("Invalid plugin filename"))?
        .to_string();

    let source = std::fs::read_to_string(path)
        .map_err(|e| anyhow!("Failed to read plugin {}: {}", path.display(), e))?;

    let filename = path
        .file_name()
        .and_then(|s| s.to_str())
        .unwrap_or("plugin.ts");

    // Compiled when Fresh was built, with what would be derived from the source.
    // An edited extracted `.js` misses and compiles as plain JS, so it loses
    // its `fresh:plugin/` dependencies and its declarations.
    let precompiled = fresh_parser_js::precompiled::lookup(path, &source);

    // Extract dependencies before transpilation
    let dependencies = match precompiled {
        Some(plugin) => plugin.dependencies.iter().map(|d| d.to_string()).collect(),
        None => fresh_parser_js::extract_plugin_dependencies(&source),
    };

    // Emit `.d.ts` via oxc's isolated-declarations before the
    // transpile step consumes `source`. We want the raw TS (every
    // `export type`, `export interface`, and `declare global` block
    // the plugin author wrote) so downstream plugins and init.ts
    // reach the plugin's public types without casts. Failures are
    // non-fatal — the plugin still runs.
    // Only the oxc backend can emit declarations; without it (an esbuild
    // build) plugins simply export no types.
    let declarations = if let Some(plugin) = precompiled {
        plugin.declarations.map(str::to_string)
    } else if filename.ends_with(".ts") && fresh_parser_js::CAN_EMIT_DECLARATIONS {
        match fresh_parser_js::emit_isolated_declarations(&source, filename) {
            Ok(dts) => Some(dts),
            Err(e) => {
                tracing::warn!(
                    "Plugin {} isolated-declarations emit failed: {}",
                    path.display(),
                    e
                );
                None
            }
        }
    } else {
        None
    };

    // Compile to JS (as QuickJsBackend::load_module_with_source does), unless
    // this build compiled the plugin already.
    let js_code = match precompiled {
        Some(_) => source,
        None => match fresh_parser_js::compile_plugin(path, &source) {
            Ok(js) => js,
            Err(e) if fresh_parser_js::has_es_imports(&source) => {
                tracing::warn!(
                    "Plugin {} uses ES imports but bundling failed: {}. Skipping.",
                    path.display(),
                    e
                );
                return Err(anyhow!("Bundling failed for {}: {}", plugin_name, e));
            }
            Err(e) => return Err(e),
        },
    };

    // Load accompanying .i18n.json file
    let i18n_path = path.with_extension("i18n.json");
    let i18n = if i18n_path.exists() {
        std::fs::read_to_string(&i18n_path)
            .ok()
            .and_then(|content| serde_json::from_str(&content).ok())
    } else {
        None
    };

    Ok(PreparedPlugin {
        name: plugin_name,
        path: path.to_path_buf(),
        package_dir: None,
        js_code,
        i18n,
        dependencies,
        declarations,
    })
}

/// Execute a pre-prepared plugin in QuickJS. This is the serial phase —
/// must run on the plugin thread.
/// What a plugin's `getPluginDir()` answers: the folder of the package it
/// is an entry of, else the folder its file is in.
fn plugin_dir(path: &Path, package_dir: Option<&Path>) -> Option<PathBuf> {
    package_dir.or_else(|| path.parent()).map(Path::to_path_buf)
}

fn execute_prepared_plugin(
    runtime: &Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    prepared: &PreparedPlugin,
) -> Result<()> {
    // Register i18n strings
    if let Some(ref i18n) = prepared.i18n {
        runtime.borrow_mut().services.register_plugin_strings_from(
            &prepared.name,
            i18n.clone(),
            &prepared.path.with_extension("i18n.json"),
        );
        tracing::debug!("Loaded i18n strings for plugin '{}'", prepared.name);
    }

    let path_str = prepared
        .path
        .to_str()
        .ok_or_else(|| anyhow!("Invalid path encoding"))?;

    let already_loaded = plugins.contains_key(&prepared.name);
    runtime.borrow().set_plugin_dir(
        &prepared.name,
        plugin_dir(&prepared.path, prepared.package_dir.as_deref()),
    );
    let exec_start = std::time::Instant::now();
    let executed = runtime.borrow_mut().execute_js(&prepared.js_code, path_str);
    if let Err(e) = executed {
        if !already_loaded {
            discard_failed_plugin(runtime, &prepared.name);
        }
        return Err(e);
    }
    let exec_elapsed = exec_start.elapsed();

    tracing::debug!(
        "execute_prepared_plugin: plugin '{}' executed in {:?}",
        prepared.name,
        exec_elapsed
    );

    plugins.insert(
        prepared.name.clone(),
        TsPluginInfo {
            name: prepared.name.clone(),
            path: prepared.path.clone(),
            package_dir: prepared.package_dir.clone(),
            enabled: true,
            declarations: prepared.declarations.clone(),
        },
    );

    Ok(())
}

#[allow(clippy::await_holding_refcell_ref)]
async fn load_plugin_internal(
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    path: &Path,
    package_dir: Option<&Path>,
) -> Result<()> {
    let plugin_name = path
        .file_stem()
        .and_then(|s| s.to_str())
        .ok_or_else(|| anyhow!("Invalid plugin filename"))?
        .to_string();

    tracing::info!("Loading TypeScript plugin: {} from {:?}", plugin_name, path);
    tracing::debug!(
        "load_plugin_internal: starting module load for plugin '{}'",
        plugin_name
    );

    // Load and execute the module, passing plugin name for command registration
    let path_str = path
        .to_str()
        .ok_or_else(|| anyhow!("Invalid path encoding"))?;

    // Try to load accompanying .i18n.json file
    let i18n_path = path.with_extension("i18n.json");
    if i18n_path.exists() {
        if let Ok(content) = std::fs::read_to_string(&i18n_path) {
            if let Ok(strings) = serde_json::from_str::<
                std::collections::HashMap<String, std::collections::HashMap<String, String>>,
            >(&content)
            {
                runtime.borrow_mut().services.register_plugin_strings_from(
                    &plugin_name,
                    strings,
                    &i18n_path,
                );
                tracing::debug!("Loaded i18n strings for plugin '{}'", plugin_name);
            }
        }
    }

    let already_loaded = plugins.contains_key(&plugin_name);
    runtime
        .borrow()
        .set_plugin_dir(&plugin_name, plugin_dir(path, package_dir));
    let load_start = std::time::Instant::now();
    let loaded = runtime
        .borrow_mut()
        .load_module_with_source(path_str, &plugin_name)
        .await;
    if let Err(e) = loaded {
        if !already_loaded {
            discard_failed_plugin(&runtime, &plugin_name);
        }
        return Err(e);
    }
    let load_elapsed = load_start.elapsed();

    tracing::debug!(
        "load_plugin_internal: plugin '{}' loaded successfully in {:?}",
        plugin_name,
        load_elapsed
    );

    // Store plugin info
    plugins.insert(
        plugin_name.clone(),
        TsPluginInfo {
            name: plugin_name.clone(),
            path: path.to_path_buf(),
            package_dir: package_dir.map(Path::to_path_buf),
            enabled: true,
            // `load_plugin_internal` is the hot-reload path (single
            // file, no prepare-then-execute split). Skip the emit
            // here; the full directory scan picks it up next time.
            declarations: None,
        },
    );

    tracing::debug!(
        "load_plugin_internal: plugin '{}' registered, total plugins loaded: {}",
        plugin_name,
        plugins.len()
    );

    Ok(())
}

/// Load all plugins from a directory with config support
/// Returns (errors, discovered_plugins) where discovered_plugins contains all
/// found plugin files with their configs (respecting enabled state from provided configs)
/// A plugin directory's enabled plugins, each read and compiled to
/// JavaScript with its strings and dependencies, in the order they load
/// (dependencies first): what the editor runs, and what the workspace server
/// gives a client that runs the editor's plugins itself (`plugins.list`).
pub struct PreparedDir {
    pub plugins: Vec<PreparedPlugin>,
    /// Why a plugin could not be prepared, one line each.
    pub errors: Vec<String>,
    /// Every plugin found in the directory, enabled or not, with its config.
    pub discovered: HashMap<String, PluginConfig>,
}

/// Prepare a source's plugins (see [`PreparedDir`]): every script in a
/// folder of loose plugins, or the entries of an installed package.
/// `plugin_configs` says which are disabled. Reading and compiling run in
/// parallel, one thread a plugin.
pub fn prepare_source(
    source: &PluginSource,
    plugin_configs: &HashMap<String, PluginConfig>,
) -> PreparedDir {
    match source {
        PluginSource::Folder(dir) => prepare_dir(dir, plugin_configs),
        PluginSource::Package { dir, entries } => {
            let files = entries
                .iter()
                .map(|path| (plugin_name_of(path), path.clone()))
                .collect();
            prepare_files(files, Some(dir), plugin_configs, Vec::new())
        }
    }
}

/// A plugin's name: its file's name without the extension.
fn plugin_name_of(path: &Path) -> String {
    path.file_stem()
        .and_then(|s| s.to_str())
        .unwrap_or("unknown")
        .to_string()
}

/// Prepare every plugin in the folder `dir` (see [`prepare_source`]).
pub fn prepare_dir(dir: &Path, plugin_configs: &HashMap<String, PluginConfig>) -> PreparedDir {
    tracing::debug!("prepare_dir: scanning directory {:?}", dir);
    let mut errors = Vec::new();

    if !dir.exists() {
        tracing::warn!("Plugin directory does not exist: {:?}", dir);
        return PreparedDir {
            plugins: Vec::new(),
            errors,
            discovered: HashMap::new(),
        };
    }

    // First pass: scan directory and collect all plugin files
    let mut plugin_files: Vec<(String, std::path::PathBuf)> = Vec::new();
    match std::fs::read_dir(dir) {
        Ok(entries) => {
            for entry in entries.flatten() {
                let path = entry.path();
                let ext = path.extension().and_then(|s| s.to_str());
                if ext == Some("ts") || ext == Some("js") {
                    // Skip .i18n.json files (they're not plugins)
                    if path.to_string_lossy().contains(".i18n.") {
                        continue;
                    }
                    plugin_files.push((plugin_name_of(&path), path));
                }
            }
        }
        Err(e) => {
            let err = format!("Failed to read plugin directory: {}", e);
            tracing::error!("{}", err);
            errors.push(err);
            return PreparedDir {
                plugins: Vec::new(),
                errors,
                discovered: HashMap::new(),
            };
        }
    }
    prepare_files(plugin_files, None, plugin_configs, errors)
}

/// Prepare the plugin files `plugin_files` (name, path), of the installed
/// package `package_dir` if they are one's; `errors` are those found so far.
fn prepare_files(
    plugin_files: Vec<(String, PathBuf)>,
    package_dir: Option<&Path>,
    plugin_configs: &HashMap<String, PluginConfig>,
    mut errors: Vec<String>,
) -> PreparedDir {
    let mut discovered_plugins: HashMap<String, PluginConfig> = HashMap::new();

    // Second pass: build discovered_plugins map, collect enabled plugins with paths
    let mut enabled_plugins: Vec<(String, std::path::PathBuf)> = Vec::new();
    for (plugin_name, path) in plugin_files {
        // Check if we have an existing config for this plugin
        let config = if let Some(existing_config) = plugin_configs.get(&plugin_name) {
            // Use existing config but ensure path is set
            PluginConfig {
                enabled: existing_config.enabled,
                path: Some(path.clone()),
                settings: existing_config.settings.clone(),
            }
        } else {
            // Create new config with default enabled = true
            PluginConfig::new_with_path(path.clone())
        };

        // Add to discovered plugins
        discovered_plugins.insert(plugin_name.clone(), config.clone());

        if config.enabled {
            enabled_plugins.push((plugin_name, path));
        } else {
            tracing::info!("prepare_dir: skipping disabled plugin '{}'", plugin_name);
        }
    }

    // Phase 1: Parallel preparation — read files, transpile TS→JS, extract deps
    // All I/O and CPU-bound work happens here, concurrently across threads.
    let prep_start = std::time::Instant::now();
    let paths: Vec<std::path::PathBuf> = enabled_plugins.iter().map(|(_, p)| p.clone()).collect();
    let prepared_results: Vec<(String, std::path::PathBuf, Result<PreparedPlugin>)> =
        std::thread::scope(|scope| {
            let handles: Vec<_> = paths
                .iter()
                .map(|path| {
                    let path = path.clone();
                    scope.spawn(move || {
                        let name = path
                            .file_stem()
                            .and_then(|s| s.to_str())
                            .unwrap_or("unknown")
                            .to_string();
                        let result = prepare_plugin(&path);
                        (name, path, result)
                    })
                })
                .collect();
            handles.into_iter().map(|h| h.join().unwrap()).collect()
        });
    let prep_elapsed = prep_start.elapsed();

    // Collect successful preparations and errors
    let mut prepared_map: std::collections::HashMap<String, PreparedPlugin> =
        std::collections::HashMap::new();
    for (name, path, result) in prepared_results {
        match result {
            Ok(mut prepared) => {
                prepared.package_dir = package_dir.map(Path::to_path_buf);
                prepared_map.insert(name, prepared);
            }
            Err(e) => {
                // With its path: a package's entry file is often `main.ts`,
                // and "plugin 'main'" doesn't say which package failed.
                let err = format!(
                    "Failed to prepare plugin '{}' ({}): {}",
                    name,
                    path.display(),
                    e
                );
                tracing::error!("{}", err);
                errors.push(err);
            }
        }
    }

    tracing::info!(
        "Parallel plugin preparation completed in {:?} ({} plugins)",
        prep_elapsed,
        prepared_map.len()
    );

    // Build dependency map from prepared plugins
    let mut dependency_map: std::collections::HashMap<String, Vec<String>> =
        std::collections::HashMap::new();
    for (name, prepared) in &prepared_map {
        if !prepared.dependencies.is_empty() {
            tracing::debug!(
                "Plugin '{}' declares dependencies: {:?}",
                name,
                prepared.dependencies
            );
            dependency_map.insert(name.clone(), prepared.dependencies.clone());
        }
    }

    // Topologically sort by dependencies
    let plugin_names: Vec<String> = prepared_map.keys().cloned().collect();
    let load_order = match fresh_parser_js::topological_sort_plugins(&plugin_names, &dependency_map)
    {
        Ok(order) => order,
        Err(e) => {
            let err = format!("Plugin dependency resolution failed: {}", e);
            tracing::error!("{}", err);
            errors.push(err);
            // Fall back to alphabetical order
            let mut names = plugin_names;
            names.sort();
            names
        }
    };

    let plugins = load_order
        .into_iter()
        .filter_map(|name| prepared_map.remove(&name))
        .collect();
    PreparedDir {
        plugins,
        errors,
        discovered: discovered_plugins,
    }
}

async fn load_plugins_from_dir_with_config_internal(
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    source: &PluginSource,
    plugin_configs: &HashMap<String, PluginConfig>,
) -> (Vec<String>, HashMap<String, PluginConfig>) {
    let prepared = prepare_source(source, plugin_configs);
    let mut errors = prepared.errors;
    let discovered_plugins = prepared.discovered;

    // Serial execution: run prepared JS in QuickJS (must be single-threaded)
    let exec_start = std::time::Instant::now();
    for prepared in &prepared.plugins {
        tracing::debug!(
            "load_plugins_from_dir_with_config_internal: executing plugin '{}'",
            prepared.name
        );
        if let Err(e) = execute_prepared_plugin(&runtime, plugins, prepared) {
            let err = format!(
                "Failed to execute plugin '{}' ({}): {}",
                prepared.name,
                prepared.path.display(),
                e
            );
            tracing::error!("{}", err);
            errors.push(err);
        }
    }
    let exec_elapsed = exec_start.elapsed();

    tracing::info!(
        "Serial plugin execution completed in {:?} ({} plugins)",
        exec_elapsed,
        plugins.len()
    );

    tracing::debug!(
        "load_plugins_from_dir_with_config_internal: finished. Discovered {} plugins, {} errors (exec: {:?})",
        discovered_plugins.len(),
        errors.len(),
        exec_elapsed
    );

    (errors, discovered_plugins)
}

/// Load a plugin from source code directly (no file I/O).
///
/// If a plugin with the same name is already loaded, it will be unloaded first
/// (hot-reload semantics).
fn load_plugin_from_source_internal(
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    source: &str,
    name: &str,
    is_typescript: bool,
) -> Result<()> {
    // Hot-reload: unload previous version if it exists
    if plugins.contains_key(name) {
        tracing::info!(
            "Hot-reloading buffer plugin '{}' — unloading previous version",
            name
        );
        unload_plugin_internal(Rc::clone(&runtime), plugins, name)?;
    }

    tracing::info!("Loading plugin from source: {}", name);

    runtime.borrow().set_plugin_dir(name, None);
    runtime
        .borrow_mut()
        .execute_source(source, name, is_typescript)?;

    // Register in plugins map with a synthetic path
    plugins.insert(
        name.to_string(),
        TsPluginInfo {
            name: name.to_string(),
            path: PathBuf::from(format!("<buffer:{}>", name)),
            package_dir: None,
            enabled: true,
            // "Load from buffer" is a developer convenience — the
            // source doesn't live on disk, so we skip isolated-
            // declarations emit. Users editing real plugin files
            // still get types on the next full scan.
            declarations: None,
        },
    );

    tracing::info!(
        "Buffer plugin '{}' loaded successfully, total plugins: {}",
        name,
        plugins.len()
    );

    Ok(())
}

/// Undo what a plugin registered before its code threw. Everything up to the
/// throw has run, so the commands, handlers and strings it set up are live,
/// but the plugin is not recorded as loaded, so nothing could unload them:
/// a failed install or upgrade left the broken code's commands in the
/// palette next to (or in place of) the working version's.
///
/// Skipped when a plugin of the same name is already loaded, whose
/// registrations are indistinguishable from the failed one's.
fn discard_failed_plugin(runtime: &Rc<RefCell<QuickJsBackend>>, name: &str) {
    tracing::info!(
        "Discarding the registrations of plugin '{}', which failed to load",
        name
    );
    runtime
        .borrow_mut()
        .services
        .unregister_plugin_strings(name);
    runtime.borrow().unregister_plugin_commands_queued(name);
    runtime.borrow().cleanup_plugin(name);
}

/// Unload a plugin
fn unload_plugin_internal(
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    name: &str,
) -> Result<()> {
    if plugins.remove(name).is_some() {
        tracing::info!("Unloading TypeScript plugin: {}", name);

        // Unregister i18n strings
        runtime
            .borrow_mut()
            .services
            .unregister_plugin_strings(name);

        // Remove all commands registered by this plugin
        runtime
            .borrow()
            .services
            .unregister_commands_by_plugin(name);

        // Clean up plugin runtime state (context, event handlers, actions, callbacks)
        runtime.borrow().cleanup_plugin(name);

        Ok(())
    } else {
        Err(anyhow!("Plugin '{}' not found", name))
    }
}

/// Reload a plugin
async fn reload_plugin_internal(
    runtime: Rc<RefCell<QuickJsBackend>>,
    plugins: &mut HashMap<String, TsPluginInfo>,
    name: &str,
) -> Result<()> {
    let info = plugins
        .get(name)
        .ok_or_else(|| anyhow!("Plugin '{}' not found", name))?;
    let (path, package_dir) = (info.path.clone(), info.package_dir.clone());

    unload_plugin_internal(Rc::clone(&runtime), plugins, name)?;
    load_plugin_internal(runtime, plugins, &path, package_dir.as_deref()).await?;

    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use fresh_core::hooks::hook_args_to_json;

    /// A package's plugins are its entries, each knowing the package's
    /// folder; another script beside them is not prepared.
    #[test]
    fn test_prepare_source_package_prepares_its_entries_only() {
        let root =
            std::env::temp_dir().join(format!("fresh-prepare-source-test-{}", std::process::id()));
        let plugins = root.join("plugins");
        std::fs::create_dir_all(&plugins).unwrap();
        std::fs::write(plugins.join("entry.js"), "const a = 1;").unwrap();
        std::fs::write(plugins.join("helper.js"), "#!/usr/bin/env node\n#private").unwrap();

        let source = PluginSource::Package {
            dir: root.clone(),
            entries: vec![plugins.join("entry.js")],
        };
        let prepared = prepare_source(&source, &HashMap::new());
        std::fs::remove_dir_all(&root).ok();

        assert!(prepared.errors.is_empty(), "{:?}", prepared.errors);
        let names: Vec<_> = prepared.plugins.iter().map(|p| p.name.as_str()).collect();
        assert_eq!(names, ["entry"]);
        assert_eq!(
            prepared.plugins[0].package_dir.as_deref(),
            Some(root.as_path())
        );
        assert_eq!(prepared.discovered.keys().collect::<Vec<_>>(), ["entry"]);
    }

    #[test]
    fn test_oneshot_channel() {
        let (tx, rx) = oneshot::channel::<i32>();
        assert!(tx.send(42).is_ok());
        assert_eq!(rx.recv().unwrap(), 42);
    }

    #[test]
    fn test_hook_args_to_json_editor_initialized() {
        let args = HookArgs::EditorInitialized {};
        let json = hook_args_to_json(&args).unwrap();
        assert_eq!(json, serde_json::json!({}));
    }

    #[test]
    fn test_hook_args_to_json_prompt_changed() {
        let args = HookArgs::PromptChanged {
            prompt_type: "search".to_string(),
            input: "test".to_string(),
        };
        let json = hook_args_to_json(&args).unwrap();
        assert_eq!(json["prompt_type"], "search");
        assert_eq!(json["input"], "test");
    }
}
