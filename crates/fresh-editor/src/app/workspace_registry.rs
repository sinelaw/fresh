//! The editor's side of the workspace registry
//! ([`crate::workspace_server::host::registry`]): the rest of it brought in
//! as windows when something first needs it, and where a bare `fresh`
//! opens.

use crate::workspace_server::host::registry::{
    canonical_key, read_persisted_windows, WorkspaceScope,
};
use std::path::PathBuf;

use super::Editor;

impl Editor {
    /// See [`last_used_workspace_root`]. For the launch paths, which decide
    /// the working directory before an editor exists.
    pub fn last_used_workspace_root(
        dir_context: &crate::config_io::DirectoryContext,
    ) -> Option<PathBuf> {
        crate::workspace_server::host::registry::last_used_workspace_root(
            &crate::model::filesystem::StdFileSystem,
            &dir_context.data_dir,
        )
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
        let local = crate::model::filesystem::StdFileSystem;
        let Some(mut env) = read_persisted_windows(
            &local,
            &self.dir_context.data_dir,
            self.working_dir(),
            WorkspaceScope::All,
        ) else {
            return;
        };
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
        let added = env.windows.len();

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
        tracing::info!(
            added,
            elapsed = ?start.elapsed(),
            "loaded the rest of the workspace registry"
        );
    }
}
