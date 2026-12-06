//! The editor's side of the workspace registry
//! ([`crate::workspace_server::host::registry`]): the rest of it brought in
//! as windows when something first needs it, and where a bare `fresh`
//! opens.

use crate::workspace_server::editor_client::process_server;
use crate::workspace_server::host::registry::{canonical_key, WorkspaceScope};
use crate::workspace_server::protocol::client::Client;
use crate::workspace_server::protocol::msg::Event;
use std::path::PathBuf;

use super::Editor;

/// The editor's plugins as a client of the process's workspace server:
/// they make the requests a browser makes, and are told what it is told
/// (the `workspace_server_event` hook).
pub(super) struct ServerClient {
    client: Client,
    events: tokio::sync::mpsc::UnboundedReceiver<Event>,
}

impl Editor {
    /// See [`crate::workspace_server::host::orchestrator::Orchestrator::last_used_root`]. For the launch paths, which decide
    /// the working directory before an editor exists.
    pub fn last_used_workspace_root(
        dir_context: &crate::config_io::DirectoryContext,
    ) -> Option<PathBuf> {
        process_server(&dir_context.data_dir).last_used_root()
    }

    /// Bring every persisted workspace into the editor, once. A launch starts
    /// with only its own directory's workspaces (Orchestrator mode adds the
    /// one it reopens, the last used anywhere); the rest of the registry is
    /// read the first time something uses it — the
    /// Orchestrator listing workspaces (`editor.loadWorkspaces()`), or a
    /// window being created, which must see an existing workspace for its
    /// root rather than mint a duplicate.
    ///
    /// Each newly found workspace becomes an inert shell, exactly as at boot,
    /// under its own id.
    pub fn ensure_all_workspaces_loaded(&mut self) {
        if self.all_workspaces_loaded {
            return;
        }
        self.all_workspaces_loaded = true;
        let start = std::time::Instant::now();
        let Some(env) = process_server(&self.dir_context.data_dir)
            .registered(self.working_dir(), WorkspaceScope::All)
        else {
            return;
        };
        let added = self.add_workspace_windows(env).len();
        tracing::info!(
            added,
            elapsed = ?start.elapsed(),
            "loaded the rest of the workspace registry"
        );
    }

    /// The workspaces of `env` no window is yet, each as an inert shell
    /// under its id; their ids.
    fn add_workspace_windows(
        &mut self,
        mut env: crate::workspace_server::host::registry::PersistedWindows,
    ) -> Vec<fresh_core::WindowId> {
        // Already here: the launch directory's workspaces, and any window
        // created since. Matched by id; a legacy file the registry minted an
        // id for as it read it is the one a window at its root adopted.
        let live_ids: std::collections::HashSet<fresh_core::WindowId> = self
            .windows
            .keys()
            .chain(self.dormant_remote.keys())
            .cloned()
            .collect();
        let live_roots: std::collections::HashSet<PathBuf> = self
            .windows
            .values()
            .map(|w| canonical_key(&w.root))
            .collect();
        env.windows.retain(|ps| {
            if ps.durable {
                !live_ids.contains(&ps.id)
            } else {
                !live_roots.contains(&canonical_key(&ps.root))
            }
        });
        let added: Vec<fresh_core::WindowId> = env.windows.iter().map(|ps| ps.id.clone()).collect();

        let mut shell_resources = self.window_resources();
        shell_resources.fs_manager = std::sync::Arc::new(crate::services::fs::FsManager::new(
            std::sync::Arc::new(crate::model::filesystem::StdFileSystem),
        ));
        let (shells, dormant) = super::editor_init::build_persisted_window_shells(
            Some(&env),
            false,
            self.active_window.clone(),
            self.terminal_width,
            self.terminal_height,
            &self.dir_context,
            &shell_resources,
        );
        for (id, shell) in shells {
            self.windows.insert(id.clone(), shell);
            // Renderable before the first dive, as boot's shells are.
            if let Some((buf, state, metadata, event_log, mgr, vs)) =
                self.build_fresh_layout_if_needed(id.clone())
            {
                if let Some(s) = self.windows.get_mut(&id) {
                    s.buffers.set_splits((mgr, vs));
                    s.buffers.insert(buf, state);
                    s.buffer_metadata.insert(buf, metadata);
                    s.event_logs.insert(buf, event_log);
                }
            }
            self.materialize_pending.insert(id);
        }
        self.dormant_remote.extend(dormant);
        self.adopt_existing_window_connections();
        self.mark_plugin_snapshot_dirty();
        added
    }

    /// A client of the workspace server (a browser) opened a workspace the
    /// registry keeps: it is a window here too, as the ones read at launch
    /// are.
    fn window_for_opened_workspace(&mut self, ev: &serde_json::Value) {
        if ev["ev"] != "workspace.added" {
            return;
        }
        let w = &ev["workspace"];
        let (Some(id), Some(root)) = (w["id"].as_str(), w["root"].as_str()) else {
            return;
        };
        let id = fresh_core::WindowId::from_string(id);
        // A window's own workspace (it brought it to the server).
        if self.windows.contains_key(&id) || self.dormant_remote.contains_key(&id) {
            return;
        }
        let Some(mut env) = process_server(&self.dir_context.data_dir)
            .registered(std::path::Path::new(root), WorkspaceScope::LaunchDir)
        else {
            return;
        };
        env.windows.retain(|ps| ps.durable && ps.id == id);
        if env.windows.is_empty() {
            return;
        }
        for id in self.add_workspace_windows(env) {
            #[cfg(feature = "plugins")]
            if let Some(win) = self.windows.get(&id) {
                let (label, root) = (win.label.clone(), win.root.to_string_lossy().into_owned());
                self.plugin_manager.read().unwrap().run_hook(
                    "window_created",
                    fresh_core::hooks::HookArgs::WindowCreated {
                        id: id.clone(),
                        label,
                        root,
                    },
                );
            }
            #[cfg(not(feature = "plugins"))]
            let _ = id;
        }
    }

    /// The editor as a client of the process's workspace server.
    fn server_client(&mut self) -> &mut ServerClient {
        self.workspace_server_client.get_or_insert_with(|| {
            let client = Client::attach(process_server(&self.dir_context.data_dir));
            let events = client.events();
            ServerClient { client, events }
        })
    }

    /// Request `op` of the process's workspace server for the plugins
    /// (`editor.workspaceServer`), as its client.
    #[cfg(feature = "plugins")]
    pub(crate) fn workspace_server_request(
        &mut self,
        op: &str,
        args: &serde_json::Value,
    ) -> anyhow::Result<serde_json::Value> {
        self.server_client().client.request_here(op, args)
    }

    /// Take what the workspace server told its clients since: a workspace
    /// a browser opened becomes a window, and the plugins are told
    /// (`workspace_server_event`). True when there was something.
    pub(crate) fn pump_workspace_server_events(&mut self) -> bool {
        let client = self.server_client();
        client.client.pump();
        let mut events = Vec::new();
        while let Ok(ev) = client.events.try_recv() {
            // A client of no workspace hears of none of its pipes,
            // terminals or documents: what comes is the server's own.
            if let Event::Other(v) = ev {
                events.push(v);
            }
        }
        for ev in &events {
            self.window_for_opened_workspace(ev);
        }
        #[cfg(feature = "plugins")]
        for ev in events.iter().cloned() {
            self.plugin_manager.read().unwrap().run_hook(
                "workspace_server_event",
                fresh_core::hooks::HookArgs::WorkspaceServerEvent { event: ev },
            );
        }
        !events.is_empty()
    }
}
