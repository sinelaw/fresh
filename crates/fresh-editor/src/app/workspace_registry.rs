//! The editor's side of the workspace registry
//! ([`crate::workspace_server::host::registry`]): the rest of it brought in
//! as windows when something first needs it, and where a bare `fresh`
//! opens.

use crate::workspace_server::editor_client::process_server;
use crate::workspace_server::host::orchestrator::Orchestrator;
use crate::workspace_server::host::registry::{canonical_key, WorkspaceScope};
use std::path::PathBuf;
use std::sync::Arc;

use super::Editor;

/// The editor's plugins as a client of the process's workspace server:
/// they make the requests a browser makes, and are told what it is told
/// (the `workspace_server_event` hook).
pub(super) struct ServerClient {
    // What the plugins' requests go to (none without plugins).
    #[cfg_attr(not(feature = "plugins"), allow(dead_code))]
    orch: Arc<Orchestrator>,
    #[cfg_attr(not(feature = "plugins"), allow(dead_code))]
    id: u64,
    events: tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>,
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
    /// under a fresh window id: ids carry no meaning across launches (boot
    /// assigns them by sorted root), so continuing from `next_window_id`
    /// never collides with a window the plugins already know.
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
    /// under a new window id; their ids.
    fn add_workspace_windows(
        &mut self,
        mut env: crate::workspace_server::host::registry::PersistedWindows,
    ) -> Vec<fresh_core::WindowId> {
        // Already here: the launch directory's workspaces, and any window
        // created since. Matched by durable identity; an id-less legacy file
        // is the one a window at its root adopted.
        let live_ids: std::collections::HashSet<String> = self
            .windows
            .values()
            .map(|w| w.stable_id.clone())
            .chain(
                self.dormant_remote
                    .values()
                    .filter_map(|d| d.stable_id.clone()),
            )
            .collect();
        let live_roots: std::collections::HashSet<PathBuf> = self
            .windows
            .values()
            .map(|w| canonical_key(&w.root))
            .collect();
        env.windows.retain(|ps| match &ps.stable_id {
            Some(id) => !live_ids.contains(id),
            None => !live_roots.contains(&canonical_key(&ps.root)),
        });
        let mut next = self.next_window_id;
        for ps in &mut env.windows {
            ps.id = next;
            next += 1;
        }
        env.next_id = next;
        let added: Vec<fresh_core::WindowId> = env
            .windows
            .iter()
            .map(|ps| fresh_core::WindowId(ps.id))
            .collect();

        let mut shell_resources = self.window_resources();
        shell_resources.fs_manager = std::sync::Arc::new(crate::services::fs::FsManager::new(
            std::sync::Arc::new(crate::model::filesystem::StdFileSystem),
        ));
        let (shells, dormant) = super::editor_init::build_persisted_window_shells(
            Some(&env),
            false,
            self.active_window,
            self.terminal_width,
            self.terminal_height,
            &self.dir_context,
            &shell_resources,
        );
        self.next_window_id = self.next_window_id.max(next);
        for (id, shell) in shells {
            self.windows.insert(id, shell);
            // Renderable before the first dive, as boot's shells are.
            if let Some((buf, state, metadata, event_log, mgr, vs)) =
                self.build_fresh_layout_if_needed(id)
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
        let (Some(sid), Some(root)) = (w["stable_id"].as_str(), w["root"].as_str()) else {
            return;
        };
        // A window's own workspace (it brought it to the server).
        if self.windows.values().any(|w| w.stable_id == sid)
            || self
                .dormant_remote
                .values()
                .any(|d| d.stable_id.as_deref() == Some(sid))
        {
            return;
        }
        let Some(mut env) = process_server(&self.dir_context.data_dir)
            .registered(std::path::Path::new(root), WorkspaceScope::LaunchDir)
        else {
            return;
        };
        env.windows
            .retain(|ps| ps.stable_id.as_deref() == Some(sid));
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
                        id: id.0,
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
            let orch = process_server(&self.dir_context.data_dir);
            let id = orch.hub.register(None);
            let events = orch
                .hub
                .take_stream(id)
                .expect("a client just registered has its stream");
            ServerClient { orch, id, events }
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
        let client = self.server_client();
        client.orch.dispatch(client.id, op, args)
    }

    /// The server's id of the open workspace `stable_id`.
    pub(crate) fn server_workspace_of(&mut self, stable_id: &str) -> Option<u64> {
        self.server_client().orch.workspace_id_of(stable_id)
    }

    /// Take what the workspace server told its clients since: a workspace
    /// a browser opened becomes a window, and the plugins are told
    /// (`workspace_server_event`). True when there was something.
    pub(crate) fn pump_workspace_server_events(&mut self) -> bool {
        let client = self.server_client();
        let mut events = Vec::new();
        while let Ok(ev) = client.events.try_recv() {
            events.push(ev);
        }
        for ev in &events {
            self.window_for_opened_workspace(ev);
        }
        #[cfg(feature = "plugins")]
        for ev in &events {
            self.plugin_manager.read().unwrap().run_hook(
                "workspace_server_event",
                fresh_core::hooks::HookArgs::WorkspaceServerEvent {
                    event: (**ev).clone(),
                },
            );
        }
        !events.is_empty()
    }
}
