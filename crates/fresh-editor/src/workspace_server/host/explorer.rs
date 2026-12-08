//! A client's file-explorer decorations and slot overrides — what its
//! plugins give through `setFileExplorerDecorations` and
//! `setFileExplorerSlots`, by namespace — kept for it as the editor's
//! window keeps them, and its explorer's rows resolved with them
//! (`explorer.rows`) by the editor's own slot resolver: the decoration and
//! override caches, the bubbling of a decoration to the folders above it,
//! the default leading slot (the file-type icon while
//! `editor.nerd_font_icons` is on) and the badge and name colour a
//! decoration gives, in the client's theme. The client only draws the slots
//! it is answered.

use crate::view::file_tree::{
    default_slot_providers, ExplorerSlotContext, FileExplorerDecoration,
    FileExplorerDecorationCache, FileExplorerSlotOverrideCache,
};
use crate::view::theme::Theme;
use crate::workspace_server::host::root::{host, Fs};
use crate::workspace_server::protocol::msg;
use fresh_core::file_explorer::FileExplorerSlotEntry;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::Mutex;

use fresh_core::WindowId;

#[derive(Default)]
pub struct Explorers {
    /// By client and the workspace its entries are for.
    clients: Mutex<HashMap<(u64, WindowId), Kept>>,
}

/// One client's entries, by namespace, their paths admitted under its
/// workspace's root as the window admits them.
#[derive(Default)]
struct Kept {
    decorations: HashMap<String, Vec<FileExplorerDecoration>>,
    slots: HashMap<String, Vec<FileExplorerSlotEntry>>,
}

/// A namespace's entries in namespace order, as the window gathers them
/// before building its caches.
fn gathered<T: Clone>(by_namespace: &HashMap<String, Vec<T>>) -> Vec<T> {
    let mut namespaces: Vec<&String> = by_namespace.keys().collect();
    namespaces.sort();
    namespaces
        .into_iter()
        .flat_map(|n| by_namespace[n].iter().cloned())
        .collect()
}

impl Explorers {
    /// `explorer.decorations`: namespace `namespace` of `client`'s
    /// decorations replaced (`None`: cleared).
    pub fn decorations(
        &self,
        client: (u64, WindowId),
        fs: &Fs,
        root: &Path,
        namespace: String,
        decorations: Option<Vec<FileExplorerDecoration>>,
    ) {
        let mut clients = self.clients.lock().unwrap();
        let kept = clients.entry(client).or_default();
        match decorations {
            None => {
                kept.decorations.remove(&namespace);
            }
            Some(d) => {
                let admitted = crate::app::admit_explorer_paths(&**fs, root, d, |d| &mut d.path);
                kept.decorations.insert(namespace, admitted);
            }
        }
    }

    /// `explorer.slots`: namespace `namespace` of `client`'s slot
    /// overrides replaced (`None`: cleared).
    pub fn slots(
        &self,
        client: (u64, WindowId),
        fs: &Fs,
        root: &Path,
        namespace: String,
        slots: Option<Vec<FileExplorerSlotEntry>>,
    ) {
        let mut clients = self.clients.lock().unwrap();
        let kept = clients.entry(client).or_default();
        match slots {
            None => {
                kept.slots.remove(&namespace);
            }
            Some(s) => {
                let admitted = crate::app::admit_explorer_paths(&**fs, root, s, |s| &mut s.path);
                kept.slots.insert(namespace, admitted);
            }
        }
    }

    /// `explorer.rows`: each of `client`'s explorer rows with the slots the
    /// editor's resolver gives it in `theme`. A symbolic link to a folder
    /// among the rows takes the decorations of where it points, as the
    /// editor's tree maps its visible links.
    pub fn rows(
        &self,
        client: (u64, WindowId),
        fs: &Fs,
        root: &Path,
        theme: &Theme,
        r: msg::ExplorerRows,
    ) -> msg::ExplorerRowSlots {
        let links: HashMap<PathBuf, PathBuf> = r
            .rows
            .iter()
            .filter(|row| row.symlink && row.dir)
            .filter_map(|row| {
                let p = PathBuf::from(&row.path);
                let canonical = fs.canonicalize(host(&p).as_host_path()).ok()?;
                let canonical = canonical.into_path_buf();
                (canonical != p).then_some((p, canonical))
            })
            .collect();
        let (decorations, overrides) = {
            let clients = self.clients.lock().unwrap();
            let kept = clients.get(&client);
            (
                FileExplorerDecorationCache::rebuild(
                    kept.map(|k| gathered(&k.decorations)).unwrap_or_default(),
                    root,
                    &links,
                ),
                FileExplorerSlotOverrideCache::rebuild(
                    kept.map(|k| gathered(&k.slots)).unwrap_or_default(),
                    root,
                    &links,
                ),
            )
        };
        let unsaved: HashSet<PathBuf> = r.unsaved.iter().map(PathBuf::from).collect();
        let resolver = default_slot_providers().resolver();
        let rows = r
            .rows
            .iter()
            .map(|row| {
                let path = PathBuf::from(&row.path);
                let has_unsaved = if row.dir {
                    crate::view::ui::file_explorer::folder_has_modified_files(&path, &unsaved)
                } else {
                    unsaved.contains(&path)
                };
                let neutral = crate::view::shell::file_explorer::neutral_key(
                    row.hidden,
                    row.symlink,
                    row.dir,
                );
                let s = resolver.resolve(&ExplorerSlotContext {
                    path: &path,
                    is_dir: row.dir,
                    is_expanded: row.expanded,
                    has_unsaved,
                    is_symlink: row.symlink,
                    is_hidden: row.hidden,
                    decorations: &decorations,
                    slot_overrides: &overrides,
                    theme,
                    neutral_fg: theme.resolve_theme_key(neutral).unwrap_or(theme.editor_fg),
                });
                msg::ExplorerRowSlot {
                    leading: s.leading.map(|l| msg::ExplorerSlotText {
                        width: l.width(),
                        fg: colour(l.fg),
                        text: l.text,
                    }),
                    tooltip: s
                        .trailing
                        .as_ref()
                        .and_then(|t| t.tooltip.clone())
                        .map(|t| msg::ExplorerTooltip {
                            title: t.title,
                            lines: t.lines,
                        }),
                    trailing: s.trailing.map(|t| msg::ExplorerSlotText {
                        width: t.width(),
                        fg: colour(t.fg),
                        text: t.text,
                    }),
                    name: s.name_color_hint.and_then(colour),
                }
            })
            .collect();
        msg::ExplorerRowSlots { rows }
    }

    /// A client's event stream ended: its entries go.
    pub fn drop_client(&self, client: u64) {
        self.clients
            .lock()
            .unwrap()
            .retain(|(c, _), _| *c != client);
    }
}

/// A cell's colour as `#rrggbb`; `None` for the ground's own (`Reset`).
fn colour(c: ratatui::style::Color) -> Option<String> {
    use fresh_editor_core::color_support::{painted_rgb, ColorCapability};
    if c == ratatui::style::Color::Reset {
        return None;
    }
    let (r, g, b) = painted_rgb(c, ColorCapability::TrueColor)
        .or_else(|| fresh_editor_core::theme::color_to_rgb(c))?;
    Some(format!("#{r:02x}{g:02x}{b:02x}"))
}
