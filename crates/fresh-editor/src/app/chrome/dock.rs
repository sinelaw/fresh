//! The left dock column (orchestrator sessions panel).
//!
//! The dock's *content* is a plugin's; the column is the editor's. Whether
//! the slot is open and how wide is decided here at construction, from the
//! plugin's manifest, what the user left, and the launch mode; kept in
//! `Editor::{dock_reserved, dock_width, dock_width_rule}`; and remembered
//! across launches in `<data>/chrome.json`.

use fresh_editor_core::model::host_path::AsHostPath;
use std::collections::HashMap;
use std::path::{Path, PathBuf};

use serde::{Deserialize, Serialize};

use super::Editor;
use crate::model::filesystem::FileSystem;
use crate::services::plugins::manifest::PluginManifest;

/// What `chrome.json` remembers about the dock. Any may be unknown.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct DockChromeState {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) open: Option<bool>,
    /// The width as a percent of the frame.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) width_percent: Option<u8>,
    /// The width in columns, as an older Fresh wrote it. Read once, as a
    /// share of the terminal it is read on, and dropped at the next write.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) width: Option<u16>,
}

/// The file: editor-global, shared by every editor this data directory serves.
#[derive(Clone, Debug, Default, Serialize, Deserialize)]
struct ChromeState {
    #[serde(default)]
    dock: DockChromeState,
}

/// The narrowest a drag (or a plugin's `dock_width`) may make the dock.
/// Below `DOCK_MIN` on purpose: that floor is where the dock stops being
/// opened by default, not where the user stops being allowed to squeeze it.
const DOCK_DRAG_MIN: u16 = crate::view::shell::frame::DOCK_NARROWEST;

fn chrome_state_path(data_dir: &Path) -> PathBuf {
    data_dir.join("chrome.json")
}

/// Read the remembered chrome. A missing or unreadable file is a first launch.
pub(crate) fn read_dock_chrome_state(fs: &dyn FileSystem, data_dir: &Path) -> DockChromeState {
    let path = chrome_state_path(data_dir);
    match fs.read_file(path.as_host()) {
        Ok(bytes) => match serde_json::from_slice::<ChromeState>(&bytes) {
            Ok(state) => state.dock,
            Err(e) => {
                tracing::warn!("chrome state: ignoring unparseable {path:?}: {e}");
                DockChromeState::default()
            }
        },
        Err(_) => DockChromeState::default(),
    }
}

/// What the plugin's `open_setting` asks for. It replaced a boolean whose
/// `true` meant "allow", not "open".
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum DockOpenPolicy {
    /// Closed, ignoring what was remembered.
    Never,
    /// Open, ignoring what was remembered.
    Always,
    /// The manifest's `open`, unless the dock was closed at the last quit.
    /// A dock remembered as *open* does not come back on its own: older
    /// builds opened it by default and the plugin opens it for its own
    /// reasons, so only the user's own open (written as `Always`) does.
    Auto,
}

impl DockOpenPolicy {
    fn as_str(self) -> &'static str {
        match self {
            Self::Never => "never",
            Self::Always => "always",
            Self::Auto => "auto",
        }
    }

    /// Booleans are the pre-#3442 spelling and are always accepted, so
    /// nothing depends on the rewrite below having run.
    ///
    /// Anything unrecognised is `Auto`, which is also what the Settings UI
    /// falls back to showing, so the two agree.
    fn read(value: Option<&serde_json::Value>) -> Self {
        match value {
            Some(serde_json::Value::String(s)) => match s.as_str() {
                "never" => Self::Never,
                "always" => Self::Always,
                _ => Self::Auto,
            },
            Some(serde_json::Value::Bool(false)) => Self::Never,
            Some(serde_json::Value::Bool(true)) => Self::Auto,
            _ => Self::Auto,
        }
    }

    fn is_legacy(value: Option<&serde_json::Value>) -> bool {
        matches!(value, Some(serde_json::Value::Bool(_)))
    }
}

/// How a launch finds the dock: the plugin that declared it, its
/// declaration, and whether the slot opens.
pub(crate) struct DockStart<'a> {
    pub(crate) plugin: &'a str,
    pub(crate) decl: &'a crate::services::plugins::manifest::DockDeclaration,
    policy: DockOpenPolicy,
    legacy: bool,
    pub(crate) open: bool,
}

/// Whether a launch opens the dock slot (see
/// [`Editor::apply_startup_dock_chrome`]): the one decision, for the editor
/// and for the server's other clients. None: no plugin declares a dock.
pub(crate) fn dock_at_start<'a>(
    manifests: &'a HashMap<String, PluginManifest>,
    plugins: &HashMap<String, crate::config::PluginConfig>,
    remembered_open: Option<bool>,
    file_launch: bool,
) -> Option<DockStart<'a>> {
    // One slot, so one declaration: the lowest name wins, deterministically.
    let docks = || {
        manifests
            .iter()
            .filter_map(|(name, m)| m.chrome.dock.as_ref().map(|d| (name, d)))
    };
    let (name, decl) = docks().min_by_key(|(name, _)| *name)?;
    let claimants = docks().count();
    if claimants > 1 {
        tracing::warn!("plugin manifest: {claimants} plugins declare the dock; {name} wins");
    }
    let stored = decl
        .open_setting
        .as_deref()
        .and_then(|key| plugins.get(name.as_str()).and_then(|c| c.settings.get(key)));
    let policy = DockOpenPolicy::read(stored);
    let open = match policy {
        _ if file_launch => false,
        DockOpenPolicy::Never => false,
        DockOpenPolicy::Always => true,
        DockOpenPolicy::Auto => decl.open && remembered_open != Some(false),
    };
    Some(DockStart {
        plugin: name,
        decl,
        policy,
        legacy: DockOpenPolicy::is_legacy(stored),
        open,
    })
}

/// Remember whether the dock was open when a session ended (`chrome.json`,
/// keeping what else it holds).
pub(crate) fn remember_dock_open(fs: &dyn FileSystem, data_dir: &Path, open: bool) {
    let mut dock = read_dock_chrome_state(fs, data_dir);
    dock.open = Some(open);
    write_dock_chrome_state(fs, data_dir, dock);
}

/// Write `chrome.json` as `dock`. Atomic (tmp + rename), best-effort.
fn write_dock_chrome_state(fs: &dyn FileSystem, data_dir: &Path, dock: DockChromeState) {
    let path = chrome_state_path(data_dir);
    let bytes = match serde_json::to_vec_pretty(&ChromeState { dock }) {
        Ok(b) => b,
        Err(e) => {
            tracing::warn!("chrome state: failed to serialise: {e}");
            return;
        }
    };
    if let Some(dir) = path.parent() {
        if let Err(e) = fs.create_dir_all(dir.as_host()) {
            tracing::warn!("chrome state: failed to create {dir:?}: {e}");
            return;
        }
    }
    let tmp = path.with_extension("json.tmp");
    if let Err(e) = fs.write_file(tmp.as_host(), &bytes) {
        tracing::warn!("chrome state: failed to write {tmp:?}: {e}");
        return;
    }
    if let Err(e) = fs.rename(tmp.as_host(), path.as_host()) {
        tracing::warn!("chrome state: failed to rename {tmp:?} → {path:?}: {e}");
    }
}

impl Editor {
    /// Decide the dock's startup chrome, before the first frame. No dock
    /// declared, no column.
    ///
    /// The width rule and a remembered width are adopted even when the slot
    /// stays closed, so a dock toggled open later comes up the right size.
    ///
    /// The launch mode plays no part: a bare `fresh` (Orchestrator mode)
    /// starts with the dock closed like any other launch until the user opens
    /// it, and from then on it comes back the way they left it. Under `auto`
    /// a remembered open is not enough (see [`DockOpenPolicy::Auto`]).
    ///
    /// A file launch (`Editor::file_launch`: `fresh FILE`, `--simple`) is not
    /// a session, so the dock stays closed whatever the setting says or was
    /// remembered — `always` included. Nothing is written back: the next
    /// session launch still finds the dock the way the user left it.
    pub(crate) fn apply_startup_dock_chrome(
        &mut self,
        manifests: &HashMap<String, PluginManifest>,
    ) {
        let remembered =
            read_dock_chrome_state(&*self.local_filesystem, &self.dir_context.data_dir);
        self.dock_width_percent = remembered.width_percent;
        if let (None, Some(cols)) = (self.dock_width_percent, remembered.width) {
            self.set_dock_width_cols(cols);
        }

        let Some(start) = dock_at_start(
            manifests,
            &self.config.plugins,
            remembered.open,
            self.file_launch,
        ) else {
            return;
        };
        self.dock_width_rule = start.decl.width;
        self.dock_reserved = start.open;
        let (name, policy, legacy) = (start.plugin.to_string(), start.policy, start.legacy);
        let setting = start.decl.open_setting.clone();
        tracing::debug!(
            plugin = %name,
            reserved = self.dock_reserved,
            width_percent = ?self.dock_width_percent,
            ?policy,
            "startup dock chrome"
        );

        if legacy {
            let plugin = name.clone();
            if let Some(key) = setting {
                self.rewrite_legacy_dock_open_setting(&plugin, &key, policy);
            }
        }
    }

    /// Rewrite a pre-#3442 boolean as the mode it meant, in memory and on
    /// disk.
    ///
    /// Needed because the plugin's field registration only fills in a value
    /// that is *absent* (`handle_add_plugin_config_field` uses `or_insert`):
    /// a boolean would survive under the enum's schema, and the Settings UI
    /// would show the enum default while startup honoured the boolean.
    ///
    /// Best-effort — `DockOpenPolicy::read` still accepts booleans, so a
    /// failed write just retries next launch.
    fn rewrite_legacy_dock_open_setting(
        &mut self,
        plugin: &str,
        setting: &str,
        policy: DockOpenPolicy,
    ) {
        let value = serde_json::Value::String(policy.as_str().to_string());
        let cfg = std::sync::Arc::make_mut(&mut self.config);
        if let Some(entry) = cfg.plugins.get_mut(plugin) {
            if let serde_json::Value::Object(map) = &mut entry.settings {
                map.insert(setting.to_string(), value.clone());
            }
        }
        tracing::info!(
            plugin,
            setting,
            mode = policy.as_str(),
            "migrating a boolean dock open_setting to its mode"
        );
        self.persist_config_pointer(&format!("/plugins/{plugin}/settings/{setting}"), value);
    }

    /// Hand back a column held open at startup that nothing mounted into;
    /// returns whether there was one. Called when the `ready` hook's
    /// sentinel lands (every mount it sent is ahead of it in the channel),
    /// or by a test harness that runs no startup hooks. Reflows the chrome;
    /// the caller decides whether a full repaint is needed too. Nothing is
    /// remembered: the column going away is not the user's doing.
    pub fn release_startup_dock_reservation(&mut self) -> bool {
        let released = std::mem::take(&mut self.dock_reserved) && self.dock.is_none();
        if released {
            self.relayout();
        }
        released
    }

    /// Whether the slot is held open for a panel that has not arrived.
    pub(crate) fn dock_slot_reserved(&self) -> bool {
        self.dock_reserved && self.dock.is_none()
    }

    /// The width the dock asks for on a frame `frame_width` wide: the
    /// explicit width if there is one, else the rule. The one derivation —
    /// do not recompute it elsewhere. Whether a column is carved at all is
    /// `frame::dock_width`'s call.
    pub(crate) fn requested_dock_width(&self, frame_width: u16) -> u16 {
        match self.dock_width_percent {
            Some(pct) => crate::config::ExplorerWidth::Percent(pct).to_cols(frame_width),
            None => self.dock_width_rule.width(frame_width),
        }
    }

    /// Make the dock `cols` wide on the terminal as it is now, kept as the
    /// share of it that renders nearest — so it narrows and widens with the
    /// terminal from here on, as the file explorer does.
    pub(crate) fn set_dock_width_cols(&mut self, cols: u16) {
        if self.terminal_width == 0 {
            return; // no terminal yet to take a share of
        }
        let crate::config::ExplorerWidth::Percent(pct) =
            crate::config::ExplorerWidth::Percent(0).with_cols(cols, self.terminal_width)
        else {
            unreachable!("with_cols keeps the variant")
        };
        self.dock_width_percent = Some(pct);
    }

    /// Clamp an explicit width so the editor keeps its `EDITOR_MIN` columns.
    /// Shared by the drag and the `dock_width` op.
    pub(crate) fn clamp_dock_width(&self, cols: u16) -> u16 {
        let max = self
            .terminal_width
            .saturating_sub(crate::view::shell::frame::EDITOR_MIN)
            .max(DOCK_DRAG_MIN);
        cols.clamp(DOCK_DRAG_MIN, max)
    }

    /// Remember whether the dock is open. Called at quit, not on every mount
    /// and unmount: the plugin closes and reopens the dock on its own (a
    /// dive into a worktree), and writing those would remember a transient
    /// as the user's decision. A column merely held open at quit says
    /// nothing and leaves the file as it was.
    pub fn save_dock_chrome(&self) {
        let open = (!self.dock_slot_reserved()).then_some(self.dock.is_some());
        self.persist_dock_chrome(open);
    }

    /// Remember the dock's explicit width now (a drag's end, or a plugin's
    /// `dock_width` op). A no-op with no dock mounted.
    pub(crate) fn persist_dock_width(&self) {
        if self.dock.is_some() {
            self.persist_dock_chrome(None);
        }
    }

    /// Write `chrome.json`: the width as it stands, and `open` when given.
    /// Read-merge-write, atomic (tmp + rename), best-effort.
    fn persist_dock_chrome(&self, open: Option<bool>) {
        let fs = &*self.local_filesystem;
        let mut dock = read_dock_chrome_state(fs, &self.dir_context.data_dir);
        dock.width_percent = self.dock_width_percent;
        dock.width = None;
        if let Some(open) = open {
            dock.open = Some(open);
        }
        write_dock_chrome_state(fs, &self.dir_context.data_dir, dock);
    }

    /// The dock column's width as the host would carve it now, mounted or
    /// not; `0` when the terminal is too narrow for one. What the plugin
    /// lays its content out to.
    #[cfg(feature = "plugins")]
    pub(crate) fn dock_cols_if_open(&self) -> u16 {
        let requested = self.requested_dock_width(self.terminal_width);
        crate::view::shell::frame::dock_width(Some(requested), self.terminal_width).unwrap_or(0)
    }

    /// Dock resize drag (`PointerGrab::DockResize`): the pointer column is
    /// the new width, clamped. Disk waits for the release
    /// (`persist_dock_width`).
    pub(crate) fn handle_dock_resize_drag(&mut self, col: u16) {
        if self.dock.is_none() {
            return;
        }
        let before = self.dock_width_percent;
        // The dock hangs off the start edge: the right one in a mirrored UI.
        let want = if fresh_core::bidi::ui_rtl() {
            self.terminal_width.saturating_sub(col)
        } else {
            col.saturating_add(1)
        };
        self.set_dock_width_cols(self.clamp_dock_width(want));
        if self.dock_width_percent != before {
            self.relayout();
        }
    }
}
