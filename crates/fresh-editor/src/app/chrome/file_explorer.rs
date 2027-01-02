//! The file explorer sidebar: its hover reactions, and the handlers the
//! tree's messages land in.

use crate::app::types::HoverTarget;
use crate::view::theme::ThemeStyle;
use anyhow::Result as AnyhowResult;

use super::Editor;

/// Per-file ceiling on the blob `git diff` will expand, as a top-level `git`
/// override.
///
/// `--numstat` prints two numbers, but git still has to diff the blob in full
/// to produce them, and this runs on hover. Above the threshold git reports
/// `-`/`-` instead — which the caller already renders as "Binary file
/// changed" — for the cost of reading the blob's size.
///
/// This is the same cap the plugins pin in `plugins/lib/git_repo.ts`
/// (`BIG_FILE_THRESHOLD`), which documents the reasoning behind the value.
/// The two runtimes cannot share a constant; keep them in sync.
const BIG_FILE_ARGS: [&str; 2] = ["-c", "core.bigFileThreshold=1m"];

/// What a right-press on the explorer named: a row, or the panel's empty space.
enum ExplorerContextTarget {
    Row {
        /// By index in the tree's display order, not on screen.
        index: usize,
        /// The folded directory of a compact row's label the press landed
        /// on, `None` for the row's own name.
        segment: Option<std::path::PathBuf>,
    },
    Body,
}

/// Behavior owned by this surface (moved from mouse_input.rs —
/// the handlers its arms dispatch to).
impl Editor {
    /// The explorer's hover REACTION: a git-status indicator shows its
    /// tooltip while the pointer is on it. Returns true when that changed
    /// something beyond the target diff itself.
    ///
    /// Leaving an indicator dismisses its tooltip; entering one shows it.
    /// Independent of any other surface's reaction — the central ladder this
    /// replaced could skip the dismiss when a menu reaction returned early.
    pub(crate) fn explorer_hover_reaction(
        &mut self,
        old: Option<&HoverTarget>,
        new: Option<&HoverTarget>,
        col: u16,
        row: u16,
    ) -> bool {
        if matches!(old, Some(HoverTarget::FileExplorerStatusIndicator(_))) {
            self.dismiss_file_explorer_status_tooltip();
        }
        if let Some(HoverTarget::FileExplorerStatusIndicator(path)) = new {
            self.show_file_explorer_status_tooltip(path.clone(), col, row);
            return true;
        }
        false
    }
    /// A left press on a tree row, by its index in the tree's display order.
    ///
    /// This is `handle_file_explorer_click` minus its geometry: the row is
    /// named rather than derived from `row - (area.y + 1)`, and the title-bar
    /// and close-button branches are gone because the title line is its own
    /// node in the tree. The name is the row's own index, not its screen
    /// row, so a pinned ancestor drawn at the top of the window names itself
    /// with nothing in between to disagree.
    ///
    /// It also absorbs the old `Double` arm. `clicks` is which press of a run
    /// this is, carried on the event from the editor's own multi-click
    /// detector — so one fact covers both routes, and they cannot disagree
    /// about which row they mean.
    ///
    /// Reports whether a directory is waiting to be opened or closed by the
    /// release. Expanding one re-lays out every row below it, so doing it
    /// under a pointer that is still down would slide a different row beneath
    /// the drag the press just lifted — press `chain/one`, drag one row down,
    /// and the entry lands wherever the rows happened to shift to. So the
    /// press selects and the release toggles, which is what a *click* on a
    /// directory has always meant anyway.
    #[must_use]
    pub(crate) fn explorer_row_pressed(
        &mut self,
        index: usize,
        segment: Option<std::path::PathBuf>,
        clicks: u8,
    ) -> bool {
        // Focus first. `open_file_preview` below routes through
        // `set_active_buffer`, which detects "leaving a terminal buffer while
        // terminal_mode is on" and resets `key_context = Normal`
        // (active_focus.rs) — clobbering our FileExplorer write and stealing
        // focus to the previewed buffer (issue #2029). Taking focus here
        // clears terminal_mode *before* the preview opens; the write is
        // re-asserted afterwards in case one of `set_active_buffer`'s other
        // branches reset it.
        self.take_focus_for_file_explorer();
        let double = clicks >= 2;
        // Everything the branches below need, read out under one borrow of
        // the tree so the editor is free again by the time a file is opened.
        let picked = self.file_explorer_mut().and_then(|explorer| {
            let node_id = explorer.press_target(index, segment.as_deref())?;
            explorer.set_selected_exact(Some(node_id));
            let node = explorer.tree().get_node(node_id)?;
            Some((
                node.is_dir(),
                node.is_file(),
                node.entry.path.clone(),
                node.entry.name.clone(),
            ))
        });
        let Some((is_dir, is_file, path, name)) = picked else {
            return false;
        };
        if double {
            // Open AND focus the editor — the old double-click arm.
            if let Err(e) = self.file_explorer_open_file() {
                tracing::warn!("file explorer open failed: {e}");
            }
            return false;
        }
        if is_dir {
            // The release does this. See the note on this function.
            return true;
        }
        if is_file {
            // Single click opens in *preview* mode and keeps focus on the
            // panel, so a string of exploratory clicks doesn't accumulate
            // tabs; the double above promotes it to a permanent one.
            match self.open_file_preview(path.as_path()) {
                Ok(_) => {
                    self.set_status_message(
                        fresh_i18n::t!("explorer.opened_file", name = &name).to_string(),
                    );
                }
                Err(e) => {
                    if let Some(confirmation) =
                        e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
                    {
                        self.start_large_file_encoding_confirmation(confirmation);
                    } else {
                        self.set_status_message(
                            fresh_i18n::t!("file.error_opening", error = e.to_string()).to_string(),
                        );
                    }
                }
            }
            self.active_window_mut().key_context =
                crate::input::keybindings::KeyContext::FileExplorer;
        }
        false
    }

    /// A right press on a tree row: select what the press named, then open its
    /// context menu just below the pointer.
    pub(crate) fn explorer_row_context(
        &mut self,
        index: usize,
        segment: Option<std::path::PathBuf>,
        x: u16,
        y: u16,
    ) {
        self.explorer_context_for(ExplorerContextTarget::Row { index, segment }, x, y);
    }

    /// The menu, for whatever the press named.
    ///
    /// The selection always moves first, because every item in this menu acts
    /// on the selection: a menu opened without moving it is about some other
    /// entry. The multi-selection is left alone, as a press on a row leaves it
    /// alone — it is the reader's set, not this menu's.
    fn explorer_context_for(&mut self, target: ExplorerContextTarget, x: u16, y: u16) {
        let (is_multi, is_root_selected) = if let Some(explorer) = self.file_explorer_mut().as_mut()
        {
            let root_id = explorer.tree().root_id();
            let named = match target {
                ExplorerContextTarget::Body => None,
                ExplorerContextTarget::Row { index, segment } => {
                    explorer.press_target(index, segment.as_deref())
                }
            };
            // Nothing named: the blank area, or a row index the tree no longer
            // has — the press carries the index of the frame it was drawn in,
            // and a reload can shorten the tree in between. Both are the root's.
            let picked = named.unwrap_or(root_id);
            // `set_selected_exact`, not `set_selected`: the latter promotes a
            // segment to its chain anchor, which is the bug.
            explorer.set_selected_exact(Some(picked));
            (explorer.has_multi_selection(), picked == root_id)
        } else {
            (false, false)
        };
        // Plugins' items act on one entry: the one just selected, when it is
        // neither the root nor one of several. Its path is the explorer's own:
        // nothing is asked of the filesystem to open a menu, which on a remote
        // window would be a round trip per right-click.
        let plugin_items = self
            .file_explorer()
            .and_then(|explorer| explorer.get_selected_entry())
            .filter(|_| !is_multi && !is_root_selected)
            .map(|entry| {
                let kind = if entry.is_dir() {
                    fresh_core::api::FileExplorerEntryKind::Directory
                } else {
                    fresh_core::api::FileExplorerEntryKind::File
                };
                (kind, entry.path.to_wire_string().into_owned())
            })
            .map(|(kind, value)| self.explorer_plugin_items(kind, value))
            .filter(|plugin| !plugin.items.is_empty());
        self.active_window_mut().key_context = crate::input::keybindings::KeyContext::FileExplorer;
        self.active_window_mut().tab_context_menu = None;
        self.active_window_mut().file_explorer_context_menu =
            Some(crate::app::types::FileExplorerContextMenu::new(
                x,
                y + 1,
                is_multi,
                is_root_selected,
                plugin_items,
            ));
    }

    /// Plugins' items for an explorer entry (a file or a folder, by its
    /// path as the explorer spells it), and the target they act on. The
    /// terminal's explorer menu shows them after its own; the web's explorer
    /// asks for them (`menu.rows`).
    pub(crate) fn explorer_plugin_items(
        &self,
        kind: fresh_core::api::FileExplorerEntryKind,
        value: String,
    ) -> crate::app::types::ExplorerPluginItems {
        crate::app::types::ExplorerPluginItems {
            target: fresh_core::api::FileExplorerMenuTarget {
                kind,
                path: fresh_core::api::WindowPath {
                    window: self.active_window_id(),
                    value,
                },
            },
            items: self.plugin_menu_entries(|placement| {
                matches!(placement,
                    fresh_core::api::PluginContextMenuPlacement::FileExplorer(scope)
                        if scope.offers(kind))
            }),
        }
    }

    /// A right-press on the panel that no row claimed — the empty space under
    /// the last entry.
    ///
    /// It selects the project root and opens the root's menu, which is what the
    /// root row gives and what VS Code does. The title row opens nothing.
    pub(crate) fn explorer_body_context(&mut self, x: u16, y: u16) {
        let area = self.shell_region_now(crate::view::shell::frame::HostRegion::Explorer);
        // The title row is not a right-click target.
        if area.height == 0 || y <= area.y {
            return;
        }
        self.explorer_context_for(ExplorerContextTarget::Body, x, y);
    }

    /// Show a tooltip for a file explorer status indicator
    pub(super) fn show_file_explorer_status_tooltip(
        &mut self,
        path: std::path::PathBuf,
        col: u16,
        row: u16,
    ) {
        use crate::view::popup::{Popup, PopupPosition};
        use ratatui::style::Style;

        let is_directory = path.is_dir();
        let has_unsaved_changes = self.file_explorer_node_has_unsaved_changes(&path, is_directory);

        let node_metadata = self
            .file_explorer()
            .and_then(|explorer| explorer.tree().get_node_by_path(&path))
            .and_then(|node| node.entry.metadata.as_ref());
        let is_hidden = node_metadata.map(|m| m.is_hidden).unwrap_or(false);
        let is_symlink = path.is_symlink();
        let theme = self.theme.read().unwrap();
        let neutral_fg = if is_hidden {
            theme.line_number_fg
        } else if is_symlink {
            theme.syntax_type
        } else if is_directory {
            theme.syntax_keyword
        } else {
            theme.editor_fg
        };
        let slot_resolver = self.file_explorer_slot_resolver();
        let slot_context = crate::view::file_tree::ExplorerSlotContext {
            path: &path,
            is_dir: is_directory,
            // Read for the slot's tooltip and status, which do not depend on
            // the folder's icon.
            is_expanded: false,
            has_unsaved: has_unsaved_changes,
            is_symlink,
            is_hidden,
            decorations: &self.active_window().file_explorer_decoration_cache,
            slot_overrides: &self.active_window().file_explorer_slot_override_cache,
            theme: &theme,
            neutral_fg,
        };
        let slot_resolution = slot_resolver.resolve(&slot_context);

        // Build tooltip content
        let Some(summary) = slot_resolution.trailing.and_then(|slot| slot.tooltip) else {
            return; // No status to show
        };
        let mut lines = summary.lines;
        let has_custom_trailing_override = self
            .active_window()
            .file_explorer_slot_override_cache
            .has_trailing_override_for_path(&path);

        if !has_custom_trailing_override {
            // Compatibility tooltips enrich native git/status content with
            // directory child summaries and file diff stats. Explicit slot
            // overrides own their hover content end-to-end.
            if is_directory {
                if let Some(modified_files) = self.get_modified_files_in_directory(&path) {
                    lines.push(String::new()); // Empty line separator
                    lines.push("Modified files:".to_string());
                    const MAX_FILES: usize = 8;
                    for (i, file) in modified_files.iter().take(MAX_FILES).enumerate() {
                        // Show relative path from the directory
                        let display_name = file
                            .strip_prefix(&path)
                            .unwrap_or(file)
                            .to_string_lossy()
                            .to_string();
                        lines.push(format!("  {}", display_name));
                        if i == MAX_FILES - 1 && modified_files.len() > MAX_FILES {
                            lines.push(format!(
                                "  ... and {} more",
                                modified_files.len() - MAX_FILES
                            ));
                            break;
                        }
                    }
                }
            } else if let Some(stats) = self.get_git_diff_stats(&path) {
                // For files, try to get git diff stats
                lines.push(String::new()); // Empty line separator
                lines.push(stats);
            }
        }

        if lines.is_empty() {
            return;
        }

        // Create popup
        let mut popup = Popup::text(lines, &self.theme.read().unwrap());
        popup.title = Some(summary.title);
        popup.transient = true;
        popup.position = PopupPosition::Fixed { x: col, y: row + 1 };
        popup.width = 50;
        popup.max_height = 15;
        popup.border_style =
            Style::default().theme_fg(&self.theme.read().unwrap(), "ui.popup_border_fg");
        popup.background_style =
            Style::default().theme_bg(&self.theme.read().unwrap(), "ui.popup_bg");

        // Show the popup
        let __buffer_id = self.active_buffer();
        if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&__buffer_id)
        {
            state.popups.show(popup);
        }
    }

    fn file_explorer_node_has_unsaved_changes(
        &self,
        path: &std::path::Path,
        is_directory: bool,
    ) -> bool {
        if is_directory {
            self.windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .iter()
                .any(|(buffer_id, state)| {
                    if state.buffer.is_modified() {
                        if let Some(metadata) = self.active_window().buffer_metadata.get(buffer_id)
                        {
                            if let Some(file_path) = metadata.file_path() {
                                return file_path.starts_with(path);
                            }
                        }
                    }
                    false
                })
        } else {
            self.windows
                .get(&self.active_window)
                .map(|w| &w.buffers)
                .expect("active window present")
                .iter()
                .any(|(buffer_id, state)| {
                    if state.buffer.is_modified() {
                        if let Some(metadata) = self.active_window().buffer_metadata.get(buffer_id)
                        {
                            return metadata.file_path().map(|p| p.as_path()) == Some(path);
                        }
                    }
                    false
                })
        }
    }

    /// Dismiss the file explorer status tooltip
    pub(super) fn dismiss_file_explorer_status_tooltip(&mut self) {
        // Dismiss any transient popups
        let __buffer_id = self.active_buffer();
        if let Some(state) = self
            .windows
            .get_mut(&self.active_window)
            .map(|w| &mut w.buffers)
            .expect("active window present")
            .get_mut(&__buffer_id)
        {
            state.popups.dismiss_transient();
        }
    }

    /// Get git diff stats for a file (insertions/deletions)
    fn get_git_diff_stats(&self, path: &std::path::Path) -> Option<String> {
        use crate::services::process_hidden::HideWindow;
        use std::process::Command;

        // By itself, on hover: nothing of a project's nobody trusted, whose
        // repository config names programs git runs.
        let cwd = self.working_dir().to_string_lossy().into_owned();
        let trust = &self.authority().workspace_trust;
        if trust.decide("git", Some(&cwd)) != crate::services::workspace_trust::SpawnDecision::Allow
        {
            return None;
        }

        // Run git diff --numstat for the file
        let output = Command::new("git")
            .args(BIG_FILE_ARGS)
            .args(["diff", "--numstat", "--"])
            .arg(path)
            .current_dir(self.working_dir())
            .hide_window()
            .output()
            .ok()?;

        if !output.status.success() {
            return None;
        }

        let stdout = String::from_utf8_lossy(&output.stdout);
        let line = stdout.lines().next()?;
        let parts: Vec<&str> = line.split('\t').collect();

        if parts.len() >= 2 {
            let insertions = parts[0];
            let deletions = parts[1];

            // Handle binary files (shows as -)
            if insertions == "-" && deletions == "-" {
                return Some("Binary file changed".to_string());
            }

            let ins: i32 = insertions.parse().unwrap_or(0);
            let del: i32 = deletions.parse().unwrap_or(0);

            if ins > 0 || del > 0 {
                return Some(format!("+{} -{} lines", ins, del));
            }
        }

        // Also check staged changes
        let staged_output = Command::new("git")
            .args(BIG_FILE_ARGS)
            .args(["diff", "--numstat", "--cached", "--"])
            .arg(path)
            .current_dir(self.working_dir())
            .hide_window()
            .output()
            .ok()?;

        if staged_output.status.success() {
            let staged_stdout = String::from_utf8_lossy(&staged_output.stdout);
            if let Some(line) = staged_stdout.lines().next() {
                let parts: Vec<&str> = line.split('\t').collect();
                if parts.len() >= 2 {
                    let insertions = parts[0];
                    let deletions = parts[1];

                    if insertions == "-" && deletions == "-" {
                        return Some("Binary file staged".to_string());
                    }

                    let ins: i32 = insertions.parse().unwrap_or(0);
                    let del: i32 = deletions.parse().unwrap_or(0);

                    if ins > 0 || del > 0 {
                        return Some(format!("+{} -{} lines (staged)", ins, del));
                    }
                }
            }
        }

        None
    }

    /// Get list of modified files in a directory
    fn get_modified_files_in_directory(
        &self,
        dir_path: &std::path::Path,
    ) -> Option<Vec<std::path::PathBuf>> {
        let modified_files = self
            .active_window()
            .file_explorer_decoration_cache
            .direct_paths_under(dir_path);

        (!modified_files.is_empty()).then_some(modified_files)
    }
    pub(super) fn execute_file_explorer_context_menu_action(
        &mut self,
        item: crate::app::types::FileExplorerContextMenuItem,
    ) {
        use crate::app::types::FileExplorerContextMenuItem;
        match item {
            FileExplorerContextMenuItem::NewFile => self.file_explorer_new_file(),
            FileExplorerContextMenuItem::NewDirectory => self.file_explorer_new_directory(),
            FileExplorerContextMenuItem::Rename => self.file_explorer_rename(),
            FileExplorerContextMenuItem::Cut => self.active_window_mut().file_explorer_cut(),
            FileExplorerContextMenuItem::Copy => self.active_window_mut().file_explorer_copy(),
            FileExplorerContextMenuItem::Paste => self.file_explorer_paste(),
            FileExplorerContextMenuItem::Duplicate => self.file_explorer_duplicate(),
            FileExplorerContextMenuItem::Delete => self.file_explorer_delete(),
            FileExplorerContextMenuItem::CopyFullPath => self.file_explorer_copy_path(false),
            FileExplorerContextMenuItem::CopyRelativePath => self.file_explorer_copy_path(true),
        }
    }

    /// Handle file explorer border drag for resizing
    pub(crate) fn handle_file_explorer_border_drag(&mut self, col: u16) -> AnyhowResult<()> {
        let Some(crate::app::types::PointerDrag::ExplorerBorder {
            press_x: start_col,
            start_width,
        }) = self.active_window().mouse_state.drag
        else {
            return Ok(());
        };

        // Dragging toward the editor widens the column: rightward when it
        // sits on the left, leftward when it sits on the right.
        let delta = match self.active_window().file_explorer_side {
            crate::config::FileExplorerSide::Left => col as i32 - start_col as i32,
            crate::config::FileExplorerSide::Right => start_col as i32 - col as i32,
        };
        // A right-to-left UI mirrors the frame: the explorer's configured
        // side is drawn on the other edge, so the drag runs the other way.
        let delta = if fresh_core::bidi::ui_rtl() {
            -delta
        } else {
            delta
        };
        // **Measured against the width the explorer is sized from.** A
        // percent is a percent of the chrome left after the dock
        // (`to_cols(terminal_width - dock_cols)`, as the renderer and
        // `editor_content_area` apply it), so converting the pointer's cells
        // with the full terminal width moved the divider short of the
        // pointer — by more the wider the dock. And it went through percent
        // deltas truncated toward zero, then truncated again by `to_cols`.
        // Working in cells and converting once, at the end, is exact
        // wherever a percent can be.
        let chrome = self.terminal_width.saturating_sub(self.dock_cols());

        // Drag preserves the variant the user chose. A user editing
        // columns doesn't want their mode silently flipped to percent
        // just because they grabbed the divider.
        if chrome > 0 {
            let start_cols = start_width.to_cols(chrome) as i32;
            let target = (start_cols + delta).clamp(0, chrome as i32) as u16;
            let new_width = start_width.with_cols(target, chrome);
            // **Only a width that actually moved reflows**, the way the dock's
            // grip has always guarded its own drag. A grip's `Move` fires for
            // every motion report the pointer produces while it holds the
            // capture — including the ones that only travel *along* the
            // divider, and the ones a percent width rounds back to the column
            // it was already at. `relayout` is a full geometry pass (every
            // window's panes placed, every visible PTY resized) and it was
            // being paid for each of those, for no visible change.
            if self.active_window().file_explorer_width == new_width {
                return Ok(());
            }
            self.active_window_mut().file_explorer_width = new_width;
            // The sidebar width changed: reflow terminals/viewports/panels
            // through the single layout funnel.
            self.relayout();
        }

        Ok(())
    }
}
