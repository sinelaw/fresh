//! Plugin global state: editor-wide, one file per plugin,
//! `<data_dir>/orchestrator/state/<plugin>.json` under the platform data
//! dir (never a working tree, issue #1991), not per project.

use fresh_editor_core::model::host_path::AsHostPath;
use std::collections::HashMap;
use std::path::{Path, PathBuf};

use super::Editor;

/// Read every `state/<plugin>.json` into a flat
/// `plugin → key → value` map. Skips files with unsafe names,
/// non-JSON extensions, parse errors, and empty maps. Same
/// motivations as [`read_persisted_windows`] — used by the
/// editor factory pre-construction.
///
/// Reads from the global `<data>/orchestrator/state/` directory.
/// The legacy per-cwd plugin state files (under
/// `<data>/orchestrator/<encoded_cwd>/state/`) are folded into
/// the global directory the first time we encounter no global
/// state and at least one legacy file — see
/// `migrate_legacy_plugin_state`.
pub(crate) fn read_persisted_plugin_state(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
    _working_dir: &Path,
) -> HashMap<String, HashMap<String, serde_json::Value>> {
    let mut out: HashMap<String, HashMap<String, serde_json::Value>> = HashMap::new();
    let state_dir = global_state_dir(data_dir);
    if !filesystem.exists(state_dir.as_host()) {
        migrate_legacy_plugin_state(filesystem, data_dir);
    }
    if !filesystem.exists(state_dir.as_host()) {
        return out;
    }
    let entries = match filesystem.read_dir(state_dir.as_host()) {
        Ok(es) => es,
        Err(e) => {
            tracing::warn!("orchestrator persistence: failed to read {state_dir:?}: {e}");
            return out;
        }
    };
    for entry in entries {
        let path = entry.path;
        let Some(stem) = filesystem.at(&path).file_stem().and_then(|s| s.to_str()) else {
            continue;
        };
        if !plugin_name_is_safe(stem) {
            continue;
        }
        if filesystem.at(&path).extension().and_then(|e| e.to_str()) != Some("json") {
            continue;
        }
        match filesystem.read_file(&path) {
            Ok(bytes) => {
                match serde_json::from_slice::<HashMap<String, serde_json::Value>>(&bytes) {
                    Ok(map) if !map.is_empty() => {
                        out.insert(stem.to_owned(), map);
                    }
                    Ok(_) => {}
                    Err(e) => {
                        tracing::warn!("orchestrator persistence: failed to parse {path:?}: {e}");
                    }
                }
            }
            Err(e) => {
                tracing::warn!("orchestrator persistence: failed to read {path:?}: {e}");
            }
        }
    }
    out
}

fn global_state_dir(data_dir: &Path) -> PathBuf {
    data_dir.join("orchestrator").join("state")
}

fn global_plugin_state_path(data_dir: &Path, plugin: &str) -> PathBuf {
    // Plugin names are short identifiers (`orchestrator`,
    // `live_grep`, …) so no escaping is needed for typical
    // input. Reject anything that would escape the state dir to
    // avoid `../`-style traversal in case a plugin picks a
    // pathological name.
    global_state_dir(data_dir).join(format!("{plugin}.json"))
}

fn plugin_name_is_safe(name: &str) -> bool {
    !name.is_empty()
        && name
            .chars()
            .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-' || c == '.')
        && !name.starts_with('.')
}

/// Fold legacy per-cwd plugin state into the global
/// `<data>/orchestrator/state/` directory. Per-plugin files
/// with the same name are merged key-by-key; the most recently
/// modified cwd's file wins on conflict. Legacy files are
/// renamed to `<plugin>.json.migrated.bak`. Best-effort: any
/// filesystem error logs WARN and continues.
fn migrate_legacy_plugin_state(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
) {
    let orch_root = data_dir.join("orchestrator");
    if !filesystem.exists(orch_root.as_host()) {
        return;
    }
    let cwd_entries = match filesystem.read_dir(orch_root.as_host()) {
        Ok(es) => es,
        Err(_) => return,
    };
    let mut merged: HashMap<String, HashMap<String, serde_json::Value>> = HashMap::new();
    let mut legacy_to_rename: Vec<PathBuf> = Vec::new();
    for cwd_entry in cwd_entries {
        let dir = cwd_entry.path;
        if !filesystem.is_dir(&dir).unwrap_or(false) {
            continue;
        }
        let dir_name = match filesystem.at(&dir).file_name().and_then(|s| s.to_str()) {
            Some(n) => n.to_string(),
            None => continue,
        };
        if dir_name == "state" {
            continue;
        }
        let state_dir = filesystem.at(&dir).join_name(std::ffi::OsStr::new("state"));
        if !filesystem.exists(&state_dir) {
            continue;
        }
        let plugin_entries = match filesystem.read_dir(&state_dir) {
            Ok(es) => es,
            Err(_) => continue,
        };
        for pe in plugin_entries {
            let p = pe.path;
            let Some(stem) = filesystem.at(&p).file_stem().and_then(|s| s.to_str()) else {
                continue;
            };
            if !plugin_name_is_safe(stem) {
                continue;
            }
            if filesystem.at(&p).extension().and_then(|e| e.to_str()) != Some("json") {
                continue;
            }
            let bytes = match filesystem.read_file(&p) {
                Ok(b) => b,
                Err(_) => continue,
            };
            let map: HashMap<String, serde_json::Value> = match serde_json::from_slice(&bytes) {
                Ok(m) => m,
                Err(_) => continue,
            };
            let slot = merged.entry(stem.to_owned()).or_default();
            for (k, v) in map {
                slot.insert(k, v);
            }
            legacy_to_rename.push((p).into_path_buf());
        }
    }
    if merged.is_empty() {
        return;
    }
    let target_state_dir = global_state_dir(data_dir);
    if let Err(e) = filesystem.create_dir_all(target_state_dir.as_host()) {
        tracing::warn!("orchestrator migration: failed to create {target_state_dir:?}: {e}");
        return;
    }
    for (plugin, map) in &merged {
        let path = global_plugin_state_path(data_dir, plugin);
        let bytes = match serde_json::to_vec_pretty(map) {
            Ok(b) => b,
            Err(e) => {
                tracing::warn!("orchestrator migration: failed to serialise plugin {plugin}: {e}");
                continue;
            }
        };
        if let Err(e) = filesystem.write_file(path.as_host(), &bytes) {
            tracing::warn!("orchestrator migration: failed to write {path:?}: {e}");
        }
    }
    for legacy_p in legacy_to_rename {
        let backup = legacy_p.with_extension("json.migrated.bak");
        if let Err(e) = filesystem.rename(legacy_p.as_host(), backup.as_host()) {
            tracing::warn!(
                "orchestrator migration: failed to rename {legacy_p:?} → {backup:?}: {e}"
            );
        }
    }
    tracing::info!(
        "orchestrator persistence: migrated plugin state for {} plugins",
        merged.len()
    );
}

impl Editor {
    /// Persist `sessions` + `plugin_global_state` to disk. Best-
    /// effort: filesystem errors are logged at WARN and swallowed
    /// so a transient permission glitch doesn't block quit.
    pub fn save_orchestrator_state(&mut self) {
        // Sessions are no longer written to a central windows.json:
        // each window's identity (label, per-session plugin_state) is
        // persisted in its own per-dir workspace file by
        // `save_all_windows_workspaces` (called just before this on
        // quit), and the session list is rediscovered from those files
        // at boot. Only editor-global plugin state is written here.
        //
        // Every change is already flushed eagerly by `handle_set_global_state`,
        // so this quit-time pass is a backstop for keys whose eager flush
        // failed (they stay dirty). Plugins with no locally-changed keys are
        // deliberately NOT written: their in-memory map is a boot-time
        // snapshot, and rewriting it would revert anything a concurrently
        // running editor process saved since this one started.
        let plugins: Vec<String> = self.plugin_global_dirty.keys().cloned().collect();
        for plugin in plugins {
            self.persist_plugin_global_state(&plugin);
        }
    }

    /// Flush one plugin's locally-changed global-state keys (atomic
    /// tmp+rename). Called eagerly from `handle_set_global_state` on every
    /// mutation — not just at clean quit — so a killed or crashed editor
    /// doesn't forget editor-global plugin state (e.g. the Orchestrator
    /// dock's folders and session→folder assignments; issue #2703). Mirrors
    /// the eager per-session workspace checkpointing
    /// (`checkpoint_window_workspace`). Best-effort: errors are logged at
    /// WARN and swallowed (failed keys stay dirty for the next attempt).
    ///
    /// The state file is shared with any concurrently running editor
    /// process, and each process only loads it once at boot — so this MERGES
    /// rather than snapshots: it re-reads the file and overlays exactly the
    /// keys this instance changed (`plugin_global_dirty`), leaving keys other
    /// instances wrote in the meantime intact. Writing the whole in-memory
    /// map here used to let a stale instance's fold-toggle (or quit) silently
    /// revert another instance's entire dock organisation.
    ///
    /// Same-key writes remain last-writer-wins, and a deletion still writes
    /// the file even when the result is empty (`{}`) so clearing a plugin's
    /// last key survives a crash too.
    pub(crate) fn persist_plugin_global_state(&mut self, plugin: &str) {
        let Some(dirty) = self.plugin_global_dirty.get(plugin) else {
            return;
        };
        if dirty.is_empty() {
            return;
        }
        let mem = self.plugin_global_state.get(plugin);
        let changes: Vec<(String, Option<serde_json::Value>)> = dirty
            .iter()
            .map(|key| (key.clone(), mem.and_then(|m| m.get(key)).cloned()))
            .collect();
        let data_dir = self.dir_context.data_dir.clone();
        match write_plugin_state_keys(&*self.authority().filesystem, &data_dir, plugin, changes) {
            // Flushed: these keys are on disk now. Clearing them keeps a
            // later flush from re-imposing old values over a concurrent
            // instance's newer write of the same key.
            Ok(()) => {
                self.plugin_global_dirty.remove(plugin);
            }
            Err(e) => tracing::warn!("orchestrator persistence: {e}"),
        }
    }
}

/// Write `changes` (a key's new value, or none to delete it) into
/// `plugin`'s global state file under `data_dir`, as the editor flushes the
/// keys it changed: the file is read again and only those keys overlaid,
/// so keys another process wrote in the meantime stay (atomic tmp+rename).
/// A deletion still writes the file, even when that leaves it empty (`{}`).
/// The editor's own flush and the workspace server's `global_state.set`
/// (a web client's plugins) both write through here.
pub(crate) fn write_plugin_state_keys(
    filesystem: &(dyn crate::model::filesystem::FileSystem + Send + Sync),
    data_dir: &Path,
    plugin: &str,
    changes: impl IntoIterator<Item = (String, Option<serde_json::Value>)>,
) -> Result<(), String> {
    // One read-merge-write at a time in this process: the workspace server
    // writes for its clients from several threads, and two writes made
    // together would otherwise lose one's keys, or rename away the other's
    // temp file.
    static WRITING: std::sync::Mutex<()> = std::sync::Mutex::new(());
    let _writing = WRITING.lock().unwrap_or_else(|e| e.into_inner());
    if !plugin_name_is_safe(plugin) {
        return Err(format!("unsafe plugin name {plugin:?}"));
    }
    // Plugin global state — one file per plugin. Single global
    // directory (no per-cwd split), so two editor processes writing
    // the same plugin's state still need atomic-rename safety.
    let state_dir = global_state_dir(data_dir);
    filesystem
        .create_dir_all(state_dir.as_host())
        .map_err(|e| format!("failed to create {state_dir:?}: {e}"))?;
    // Merge base: the file's current content. Absent → empty; unparseable
    // → warn and start empty (the boot loader skips such files too).
    let path = global_plugin_state_path(data_dir, plugin);
    let mut merged: HashMap<String, serde_json::Value> = match filesystem.read_file(path.as_host())
    {
        Ok(bytes) => match serde_json::from_slice(&bytes) {
            Ok(map) => map,
            Err(e) => {
                tracing::warn!(
                    "orchestrator persistence: failed to parse {path:?}, rewriting: {e}"
                );
                HashMap::new()
            }
        },
        Err(_) => HashMap::new(),
    };
    for (key, value) in changes {
        match value {
            Some(v) => {
                merged.insert(key, v);
            }
            None => {
                merged.remove(&key);
            }
        }
    }
    let bytes = serde_json::to_vec_pretty(&merged)
        .map_err(|e| format!("failed to serialise plugin {plugin}: {e}"))?;
    let tmp = path.with_extension("json.tmp");
    filesystem
        .write_file(tmp.as_host(), &bytes)
        .map_err(|e| format!("failed to write {tmp:?}: {e}"))?;
    filesystem
        .rename(tmp.as_host(), path.as_host())
        .map_err(|e| format!("failed to rename {tmp:?} → {path:?}: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn paths_live_under_data_dir_not_working_dir() {
        // Regression test for issue #1991: orchestrator persistence
        // must never write inside the user's working tree.
        let data_dir = Path::new("/tmp/fresh-data");
        let working_dir = Path::new("/home/user/project");

        let sd = global_state_dir(data_dir);
        let psp = global_plugin_state_path(data_dir, "orchestrator");

        assert!(
            sd.starts_with(data_dir),
            "state_dir must live under data_dir, got {sd:?}"
        );
        assert!(
            psp.starts_with(data_dir),
            "plugin_state_path must live under data_dir, got {psp:?}"
        );

        for p in [&sd, &psp] {
            assert!(
                !p.starts_with(working_dir),
                "orchestrator path must not be inside the working tree: {p:?}"
            );
            for component in p.components() {
                if let std::path::Component::Normal(c) = component {
                    assert_ne!(
                        c, ".fresh",
                        "orchestrator path must not contain a `.fresh` component: {p:?}"
                    );
                }
            }
        }
    }
}
