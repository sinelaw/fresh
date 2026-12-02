use anyhow::Result as AnyhowResult;
use fresh_editor_core::model::host_path::{AsHostPath, HostPathBuf, PathStyle};
use fresh_i18n::t;

use super::buffer_close::CloseCause;
use super::*;
use crate::app::path_utils::explorer_path_under_root;
use crate::services::async_bridge::AsyncMessage;
use crate::view::file_tree::TreeNode;
use std::path::{Path, PathBuf};

#[derive(Debug, Clone)]
pub struct FileExplorerClipboard {
    pub paths: Vec<PathBuf>,
    pub is_cut: bool,
}

/// Config-derived defaults handed to `Window::install_initialized_file_explorer`
/// so the apply logic lives on `Window` without it borrowing the editor's
/// `Config` (which would clash with the `&mut Window` borrow).
#[derive(Debug, Clone)]
pub(crate) struct FileExplorerViewDefaults {
    pub show_hidden: bool,
    pub show_gitignored: bool,
    pub respect_gitignore: bool,
    pub compact_directories: bool,
    pub custom_ignore_patterns: Vec<String>,
}

/// Outcome of a single filesystem-level paste op (`paste_one_fs_op`).
/// The `SourceRemovalFailed` variant is a partial success: the destination
/// exists but the original source could not be removed, so the file is
/// effectively at both locations. Callers must surface this to the user —
/// returning just an `Err` would hide the fact that the copy landed.
#[derive(Debug)]
enum PasteOpOutcome {
    /// Move / copy completed end-to-end.
    Ok,
    /// Cross-filesystem cut: copy succeeded, but removing the source failed.
    /// The file now exists at both `dst` and the original location.
    SourceRemovalFailed { dst: PathBuf, err: std::io::Error },
    /// Any other failure. Destination (if partially created) has already
    /// been cleaned up by `paste_one_fs_op`.
    Failed(std::io::Error),
}

/// Get the parent directory path from a file tree node.
/// If the node is a directory, returns its path. If it's a file, returns the parent directory.
fn get_parent_dir_path(style: PathStyle, node: &TreeNode) -> PathBuf {
    if node.is_dir() {
        (node.entry.path.clone()).into_path_buf()
    } else {
        node.entry
            .path
            .as_host_path()
            .under(style)
            .parent()
            .map(|p| p.to_host_path_buf().into_path_buf())
            .unwrap_or_else(|| node.entry.path.clone().into_path_buf())
    }
}

/// Generate a timestamp suffix for naming new files/directories.
fn timestamp_suffix() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_secs()
}

/// Get the parent node ID for refreshing after file operations.
/// If the node is a directory, the node itself is the parent. Otherwise, look up the actual parent.
fn get_parent_node_id(
    tree: &crate::view::file_tree::FileTree,
    selected_id: crate::view::file_tree::NodeId,
    node_is_dir: bool,
) -> crate::view::file_tree::NodeId {
    if node_is_dir {
        selected_id
    } else {
        tree.get_node(selected_id)
            .and_then(|n| n.parent)
            .unwrap_or(selected_id)
    }
}

/// What `Window::sync_file_explorer_to_active_file` did, so the paths a user
/// drives can say why the tree did not move.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RevealOutcome {
    Revealed,
    /// The sidebar is hidden; nothing to move.
    Hidden,
    /// The active buffer has no file behind it.
    NoFile,
    /// The active file is outside the window's root.
    OutsideRoot(std::path::PathBuf),
}

/// A move a drag in the explorer is showing, from the moment it is over a
/// directory it would move into until its drop is answered.
///
/// While the drag is held it shows the move a release would make — an empty
/// row opening in `dest`, each source's name typed into it while the same
/// characters ghost out of the source's own row (`view::move_preview`) — and
/// a new target starts it over. Released, it holds the question until the
/// name is across, then keeps the finished picture on screen for as long as
/// the question is open, so what is being asked about stays in sight behind
/// the dialog.
pub(crate) struct ExplorerMovePreview {
    pub clock: crate::view::move_preview::MovePreview,
    /// The directory the entries would land in.
    pub dest: PathBuf,
    /// What would move: the rows whose names ghost out.
    pub source_set: std::rc::Rc<std::collections::HashSet<PathBuf>>,
    /// The entry of the row the drag was over when the preview opened: its
    /// empty rows open right under that row, so none of the rows above the
    /// pointer move and it stays over the row it was on.
    over: Option<PathBuf>,
    /// The names typed across, in the order the directory will list them.
    names: Vec<String>,
    pub stage: MovePreviewStage,
    /// [`ExplorerPreviewLayout`] for the projection it was made from — the
    /// rows only change when the tree does, not every frame.
    layout: std::cell::RefCell<Option<(usize, std::rc::Rc<ExplorerPreviewLayout>)>>,
}

/// Where a move preview's empty rows sit among the explorer's rows.
///
/// The rows the window shows are the projection's with these spliced in
/// (`view::move_preview::Splice`). Every index a row *says* — its hit answer,
/// its parent, the selection — stays the projection's, so a press during the
/// preview means what it would have meant without one; only the window's own
/// counting is spliced.
pub(crate) struct ExplorerPreviewLayout {
    pub splice: crate::view::move_preview::Splice,
    /// Per empty row, in splice order: the hit answer it gives (the target
    /// directory's row, and the directory itself when it is a folded part of
    /// that row), the indent a child of the directory has, and the name typed
    /// in.
    pub inserted: Vec<(usize, Option<PathBuf>, usize, String)>,
    /// The target directory's row, drawn open while rows open under it.
    pub dest_row: Option<usize>,
}

/// Where an [`ExplorerMovePreview`] is in its drag.
pub(crate) enum MovePreviewStage {
    /// The drag is still held over `dest`.
    Dragging,
    /// Dropped: the confirmation to open once the preview has played out.
    Dropped(Box<(String, PromptType, crate::view::confirm::Confirm)>),
    /// The confirmation is open.
    Asked,
}

impl ExplorerMovePreview {
    fn new(
        dest: PathBuf,
        sources: Vec<PathBuf>,
        over: Option<PathBuf>,
        stage: MovePreviewStage,
        tree: Option<&crate::view::file_tree::FileTree>,
        now: std::time::Instant,
    ) -> Self {
        use crate::view::file_tree::tree::entry_order;
        let is_dir = |p: &Path| {
            tree.and_then(|t| t.get_node_by_path(p))
                .is_some_and(|n| n.entry.is_dir())
        };
        let mut moving: Vec<(bool, String)> = sources
            .iter()
            .filter_map(|src| Some((is_dir(src), src.file_name()?.to_string_lossy().into_owned())))
            .collect();
        // In the order the directory will list them, so several rows opening
        // in one place open in that order too.
        moving.sort_by(|a, b| entry_order((a.0, &a.1), (b.0, &b.1)));
        let names: Vec<String> = moving.into_iter().map(|(_, n)| n).collect();
        Self {
            clock: crate::view::move_preview::MovePreview::new(
                names.iter().map(String::as_str),
                now,
            ),
            dest,
            source_set: std::rc::Rc::new(sources.into_iter().collect()),
            over,
            names,
            stage,
            layout: std::cell::RefCell::new(None),
        }
    }

    /// How many characters of each name have moved across at `now`: all of
    /// them once the question is up.
    pub fn typed(&self, now: std::time::Instant) -> usize {
        match self.stage {
            MovePreviewStage::Asked => usize::MAX,
            _ => self.clock.typed(now),
        }
    }

    /// Where the empty rows sit in `projection`, made once per projection.
    pub fn layout(
        &self,
        projection: &std::sync::Arc<crate::view::file_tree::view::Projection>,
        tree: &crate::view::file_tree::FileTree,
    ) -> std::rc::Rc<ExplorerPreviewLayout> {
        let key = std::sync::Arc::as_ptr(projection) as usize;
        if let Some((k, layout)) = self.layout.borrow().as_ref() {
            if *k == key {
                return layout.clone();
            }
        }
        let layout = std::rc::Rc::new(self.lay_out(projection, tree));
        *self.layout.borrow_mut() = Some((key, layout.clone()));
        layout
    }

    fn lay_out(
        &self,
        projection: &crate::view::file_tree::view::Projection,
        tree: &crate::view::file_tree::FileTree,
    ) -> ExplorerPreviewLayout {
        let row_of = |p: &Path| {
            tree.get_node_by_path(p)
                .and_then(|n| projection.index_of(n.id))
        };
        // The directory's own row; a folded part of a compact row has none,
        // so the row that folds it in — the one place this walks the rows.
        let (dest_row, segment) = match row_of(&self.dest) {
            Some(d) => (Some(d), None),
            None => (
                projection
                    .rows
                    .iter()
                    .position(|r| r.chain.iter().any(|c| c.path == self.dest)),
                Some(self.dest.clone()),
            ),
        };
        let Some(d) = dest_row else {
            return ExplorerPreviewLayout {
                splice: Default::default(),
                inserted: Vec::new(),
                dest_row: None,
            };
        };
        // Under the row the drag was over — the directory's own, or one of
        // its children's — and never above it.
        let under = self
            .over
            .as_deref()
            .and_then(row_of)
            .filter(|&h| h >= d)
            .unwrap_or(d);
        let indent = projection.rows[d].indent + 1;
        ExplorerPreviewLayout {
            splice: crate::view::move_preview::Splice::new(vec![under + 1; self.names.len()]),
            inserted: self
                .names
                .iter()
                .map(|n| (d, segment.clone(), indent, n.clone()))
                .collect(),
            dest_row: Some(d),
        }
    }
}

impl Editor {
    pub fn file_explorer_visible(&self) -> bool {
        self.active_window().file_explorer_visible
    }

    /// Transfer keyboard focus from whatever owns it (most importantly:
    /// a live terminal) to the file explorer.
    ///
    /// `dispatch_terminal_input` routes keys to the PTY whenever
    /// `terminal_mode` is set, regardless of `key_context`. So just
    /// writing `key_context = FileExplorer` is not enough — if the user
    /// was in a terminal, every keystroke would still be swallowed by
    /// the PTY and the explorer would only *look* focused (issue #2029).
    /// Moving the key context off the editor pane stops PTY routing; the
    /// terminal keeps its per-split live/scrollback state, so re-focusing it
    /// later restores it.
    pub(super) fn take_focus_for_file_explorer(&mut self) {
        // Exactly one chrome region wears the accent: a focused plugin
        // section gives the keyboard up to the tree.
        self.blur_sidebar_panels();
        // A visible column is not a visible tree: open the explorer's own
        // section if the reader had collapsed it, so the keyboard does not
        // land in a section with no rows on screen.
        self.reveal_explorer_section();
        let win = self.active_window_mut();
        // Stop routing keys to the PTY while the explorer holds focus:
        // `focused_terminal_live()` is false in any non-editor key context.
        // The terminal's per-split scrollback set is untouched, so re-focusing
        // the pane restores each split's live/scrollback state.
        win.key_context = KeyContext::FileExplorer;
    }

    pub fn toggle_file_explorer(&mut self) {
        let new_visible = !self.active_window().file_explorer_visible;
        self.active_window_mut().file_explorer_visible = new_visible;
        self.active_window_mut().file_explorer_closed_by_user = !new_visible;

        if new_visible {
            if self.file_explorer().is_none() {
                self.init_file_explorer();
            }
            self.take_focus_for_file_explorer();
            self.set_status_message(t!("explorer.focused").to_string());
            self.active_window_mut()
                .sync_file_explorer_to_active_file_with_feedback();
        } else {
            self.active_window_mut().key_context = KeyContext::Normal;
            self.set_status_message(t!("explorer.closed").to_string());
        }

        // Showing/hiding the sidebar changes the editor's available width.
        // Route through the single layout funnel so split viewports and
        // terminal PTYs reflow and plugins get the (deduped) resize hook.
        self.relayout();
    }

    pub fn show_file_explorer(&mut self) {
        if !self.file_explorer_visible() {
            self.toggle_file_explorer();
        } else {
            // Already showing the column — but the tree is only on screen if
            // its section is open, so say the second half out loud too.
            self.reveal_explorer_section();
        }
    }

    pub fn focus_file_explorer(&mut self) {
        if self.file_explorer_visible() {
            // Dismiss transient popups and clear hover state when focusing file explorer
            self.active_window_mut().on_editor_focus_lost();

            // Cancel search/replace prompts when switching focus away from editor
            self.active_window_mut().cancel_search_prompt_if_active();

            self.take_focus_for_file_explorer();
            self.set_status_message(t!("explorer.focused").to_string());
            self.active_window_mut()
                .sync_file_explorer_to_active_file_with_feedback();
        } else {
            self.toggle_file_explorer();
        }
    }

    // `focus_editor` lives on `impl Window` — call it via
    // `self.active_window_mut().focus_editor()`.

    /// Thin delegator: building the file explorer is a per-window
    /// operation that lives on `Window` and roots at `self.root`. The
    /// editor just forwards to the active window (issue #2056 defect #3).
    pub(crate) fn init_file_explorer(&mut self) {
        self.active_window_mut().init_file_explorer();
    }

    // The selection moves; the window follows it on its own, because the
    // list that draws the tree shows a selection that moved.

    pub fn file_explorer_navigate_up(&mut self) {
        if let Some(explorer) = self.file_explorer_mut() {
            explorer.select_prev_match();
        }
        self.file_explorer_preview_selected();
    }

    pub fn file_explorer_navigate_down(&mut self) {
        if let Some(explorer) = self.file_explorer_mut() {
            explorer.select_next_match();
        }
        self.file_explorer_preview_selected();
    }

    pub fn file_explorer_page_up(&mut self) {
        self.file_explorer_page(-1);
    }

    pub fn file_explorer_page_down(&mut self) {
        self.file_explorer_page(1);
    }

    /// Move the selection `pages` pages, by the window the tree was last
    /// laid out with. Before the tree has been laid out there is no page,
    /// and nothing moves. With nothing selected, a page key selects the
    /// first row.
    fn file_explorer_page(&mut self, pages: i32) {
        let pager = self.active_window().file_explorer_pager.clone();
        if let Some(explorer) = self.file_explorer_mut() {
            let count = explorer.visible_count();
            match explorer.get_selected_index() {
                _ if count == 0 => {}
                None => explorer.select_index(0),
                Some(from) => {
                    if let Some(to) = pager.target(from, pages, count) {
                        explorer.select_index(to);
                    }
                }
            }
        }
        self.file_explorer_preview_selected();
    }

    /// Open the currently selected file in preview mode, mirroring the
    /// single-click flow in `handle_file_explorer_click`. No-op if the
    /// selection is a directory, preview-tabs are disabled, or the open
    /// would surface an interactive prompt (e.g. large-file encoding
    /// confirmation) — the user can still commit with Enter to get the
    /// full error flow. Keeps focus on the file explorer so further
    /// keyboard navigation continues to update the preview.
    fn file_explorer_preview_selected(&mut self) {
        // Avoid turning every arrow press into a permanent tab when the
        // user has opted out of preview tabs.
        if !self.config.file_explorer.preview_tabs {
            return;
        }

        let path = match self
            .file_explorer()
            .as_ref()
            .and_then(|explorer| explorer.get_selected_entry())
        {
            Some(entry) if !entry.is_dir() => entry.path.clone(),
            _ => return,
        };

        if let Err(e) = self.open_file_preview(path.as_path()) {
            tracing::debug!(
                "file_explorer_preview_selected: skipping preview for {:?}: {}",
                path,
                e
            );
        }
    }

    /// Collapse behavior for left arrow:
    /// - If on expanded directory: collapse it
    /// - If on file or collapsed directory: select parent directory
    pub fn file_explorer_collapse(&mut self) {
        let Some(explorer) = self.file_explorer() else {
            return;
        };

        let Some(selected_id) = explorer.get_selected() else {
            return;
        };

        let Some(node) = explorer.tree().get_node(selected_id) else {
            return;
        };

        // If expanded directory, collapse it
        if node.is_dir() && node.is_expanded() {
            self.file_explorer_toggle_expand();
            return;
        }

        // Otherwise, select parent
        if let Some(explorer) = self.file_explorer_mut() {
            explorer.select_parent();
        }
    }

    pub fn file_explorer_toggle_expand(&mut self) {
        let selected_id = if let Some(explorer) = self.file_explorer() {
            explorer.get_selected()
        } else {
            return;
        };

        let Some(selected_id) = selected_id else {
            return;
        };

        let (is_dir, is_expanded, name) = if let Some(explorer) = self.file_explorer() {
            let node = explorer.tree().get_node(selected_id);
            if let Some(node) = node {
                (node.is_dir(), node.is_expanded(), node.entry.name.clone())
            } else {
                return;
            }
        } else {
            return;
        };

        if !is_dir {
            return;
        }

        let status_msg = if is_expanded {
            t!("explorer.collapsing").to_string()
        } else {
            t!("explorer.loading_dir", name = &name).to_string()
        };
        self.set_status_message(status_msg);

        let active_id = self.active_window;
        // The active backend's filesystem, captured before the mutable
        // window borrow below: `self.authority()` now reads the active
        // window's owned authority, so it can't be read while
        // `self.windows.get_mut(...)` holds a mutable borrow.
        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        if let (Some(runtime), Some(explorer)) = (
            self.tokio_runtime.as_ref(),
            self.windows
                .get_mut(&active_id)
                .and_then(|w| w.file_explorer.as_mut()),
        ) {
            let result = runtime.block_on(explorer.toggle_with_chain(selected_id));

            let final_name = explorer
                .tree()
                .get_node(selected_id)
                .map(|n| n.entry.name.clone());
            let final_expanded = explorer
                .tree()
                .get_node(selected_id)
                .map(|n| n.is_expanded())
                .unwrap_or(false);

            // Track if we need to rebuild decoration cache (for symlink directories)
            let mut needs_decoration_rebuild = false;

            match result {
                Ok(()) => {
                    if final_expanded {
                        let node_info = explorer
                            .tree()
                            .get_node(selected_id)
                            .map(|n| (n.entry.path.clone(), n.entry.is_symlink()));

                        if let Some((dir_path, is_symlink)) = node_info {
                            crate::app::file_operations::load_gitignore_via_fs(
                                fs.as_ref(),
                                explorer,
                                dir_path.as_path(),
                            );

                            // If a symlink directory was just expanded, we need to rebuild
                            // the decoration cache so decorations under the canonical target
                            // also appear under the symlink path
                            if is_symlink {
                                tracing::debug!(
                                    "Symlink directory expanded, will rebuild decoration cache: {:?}",
                                    dir_path
                                );
                                needs_decoration_rebuild = true;
                            }
                        }
                    }

                    if let Some(name) = final_name {
                        let msg = if final_expanded {
                            t!("explorer.expanded", name = &name).to_string()
                        } else {
                            t!("explorer.collapsed", name = &name).to_string()
                        };
                        self.set_status_message(msg);
                    }
                }
                Err(e) => {
                    self.set_status_message(
                        t!("explorer.error", error = e.to_string()).to_string(),
                    );
                }
            }

            // Rebuild per-path explorer caches outside the explorer borrow so
            // symlink-alias lookups stay in sync with the current tree shape.
            if needs_decoration_rebuild {
                let window = self.active_window_mut();
                window.rebuild_file_explorer_decoration_cache();
                window.rebuild_file_explorer_slot_override_cache();
            }
        }
    }

    pub fn file_explorer_open_file(&mut self) -> AnyhowResult<()> {
        let entry_type = self
            .file_explorer()
            .as_ref()
            .and_then(|explorer| explorer.get_selected_entry())
            .map(|entry| (entry.is_dir(), entry.path.clone(), entry.name.clone()));

        if let Some((is_dir, path, name)) = entry_type {
            if is_dir {
                self.file_explorer_toggle_expand();
            } else {
                tracing::info!("[SYNTAX DEBUG] file_explorer opening file: {:?}", path);
                match self.open_file(path.as_path()) {
                    Ok(id) => {
                        // Double-click / Enter is the "I mean it" gesture — always
                        // promote the tab out of preview mode so subsequent clicks
                        // on *other* files don't replace this one.
                        self.active_window_mut().promote_buffer_from_preview(id);
                        self.set_status_message(
                            t!("explorer.opened_file", name = &name).to_string(),
                        );
                        self.active_window_mut().focus_editor();
                    }
                    Err(e) => {
                        // Check if this is a large file encoding confirmation error
                        // These should be shown as prompts in the UI, not as fatal errors
                        if let Some(confirmation) =
                            e.downcast_ref::<crate::model::buffer::LargeFileEncodingConfirmation>()
                        {
                            self.start_large_file_encoding_confirmation(confirmation);
                        } else {
                            self.set_status_message(
                                t!("file.error_opening", error = e.to_string()).to_string(),
                            );
                        }
                    }
                }
            }
        }
        Ok(())
    }

    /// Re-read the tree from disk.
    ///
    /// The whole tree, not the selected node: a reader reaching for refresh
    /// wants what changed outside the editor, and the explorer only notices
    /// that on a three-second directory-mtime poll of the directories it has
    /// open (`poll_file_tree_changes`), which sees nothing in a collapsed
    /// subtree and nothing on a filesystem with coarse directory mtimes.
    ///
    /// It also used to need a selection — it returned in silence without one,
    /// and reported an error when the selection was a file, since a file
    /// cannot be expanded. The panel's refresh button has no selection to
    /// offer, and neither has a reader who has not clicked anything yet.
    pub fn file_explorer_refresh(&mut self) {
        let Some(root) = self
            .file_explorer()
            .map(|explorer| explorer.tree().root_path().to_path_buf())
        else {
            return;
        };
        // `refresh_file_tree_dirs` reloads each directory's expanded subtree in
        // place and then re-resolves the cursor by path, which is what keeps a
        // refresh from dropping the reader where they were standing. It also
        // says whether it managed it: a directory that has become unreadable
        // must not report as refreshed.
        let message = match self.refresh_file_tree_dirs(&[root]) {
            None => t!("explorer.refreshed_default").to_string(),
            Some(e) => t!("explorer.error_refreshing", error = e).to_string(),
        };
        self.set_status_message(message);
    }

    /// Ask for the new entry's name. Nothing is written until the prompt is
    /// confirmed, and `perform_file_explorer_create` does the writing.
    ///
    /// The entry used to be created immediately under a generated name and
    /// renamed afterwards, which left that placeholder behind whenever the
    /// naming did not complete — on Escape, and on Enter with the name
    /// unchanged, both of which took the "rename cancelled" exit.
    fn file_explorer_new_entry(&mut self, is_dir: bool) {
        let style = self.authority().filesystem.style();
        let Some(parent) = self.file_explorer().and_then(|explorer| {
            let node = explorer.tree().get_node(explorer.get_selected()?)?;
            Some(get_parent_dir_path(style, node))
        }) else {
            return;
        };
        let message = match is_dir {
            true => t!("explorer.new_directory_prompt"),
            false => t!("explorer.new_file_prompt"),
        };
        self.set_prompt(crate::view::prompt::Prompt::new(
            message.to_string(),
            crate::view::prompt::PromptType::FileExplorerCreate { parent, is_dir },
        ));
    }

    pub fn file_explorer_new_file(&mut self) {
        self.file_explorer_new_entry(false);
    }

    /// Create the entry a `FileExplorerCreate` prompt named, under `parent`.
    ///
    /// The name may be a relative path; `entry_path_for_name` decides what it
    /// points at and refuses what it may not.
    pub fn perform_file_explorer_create(&mut self, parent: PathBuf, is_dir: bool, name: String) {
        let name = name.trim().to_string();
        if name.is_empty() {
            self.set_status_message(t!("explorer.create_cancelled").to_string());
            return;
        }
        let Some(path) = self.entry_path_for_name(&parent, &name, None) else {
            return;
        };

        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        // `create_dir_all` covers the directories a relative name asked for,
        // and is also what makes the directory case a one-liner.
        let result = match is_dir {
            true => fs.create_dir_all(path.as_host()),
            false => path
                .parent()
                .map_or(Ok(()), |p| fs.create_dir_all(p.as_host()))
                .and_then(|()| fs.create_file(path.as_host()).map(|_| ())),
        };
        if let Err(e) = result {
            let key = match is_dir {
                true => "explorer.error_creating_dir",
                false => "explorer.error_creating_file",
            };
            self.set_status_message(t!(key, error = e.to_string()).to_string());
            return;
        }

        let shown = path
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_else(|| name.clone());
        self.reveal_created_entry(&path);
        let key = match is_dir {
            true => "explorer.created_dir",
            false => "explorer.created_file",
        };
        self.set_status_message(t!(key, name = &shown).to_string());
        if !is_dir {
            match self.open_file(&path) {
                // A file is created to be written in, so the keyboard follows
                // it — which is what the create-then-rename flow did when the
                // rename landed, and what a reader pressing Ctrl+N expects.
                Ok(_) => self.active_window_mut().key_context = KeyContext::Normal,
                Err(e) => tracing::warn!("Failed to open new file: {}", e),
            }
        }
    }

    /// Show a just-created entry: re-read the directory it landed in, open the
    /// way down to it, and put the cursor on it.
    ///
    /// Two steps because the name may be a relative path. Reloading alone
    /// cannot show `deep/named.txt`: the tree has no node for `deep`, so there
    /// is nothing to reload and nothing for `navigate_to_path` to find. So the
    /// deepest directory the tree *does* know is reloaded — which is what
    /// makes the new entry visible to a walk at all — and then
    /// `expand_and_select_file` walks down to it, loading as it goes.
    fn reveal_created_entry(&mut self, path: &Path) {
        let active_id = self.active_window;
        if let (Some(runtime), Some(explorer)) = (
            self.tokio_runtime.as_ref(),
            self.windows
                .get_mut(&active_id)
                .and_then(|w| w.file_explorer.as_mut()),
        ) {
            let known = path
                .ancestors()
                .skip(1)
                .find_map(|p| explorer.tree().get_node_by_path(p).map(|n| n.id));
            if let Some(parent_id) = known {
                if let Err(e) =
                    runtime.block_on(explorer.tree_mut().reload_expanded_node(parent_id))
                {
                    tracing::warn!("Failed to refresh file tree: {}", e);
                }
            }
            if !runtime.block_on(explorer.expand_and_select_file(path)) {
                tracing::warn!("Created entry is not in the tree: {:?}", path);
            }
        }
        self.notify_file_explorer_change(path);
    }

    pub fn file_explorer_new_directory(&mut self) {
        self.file_explorer_new_entry(true);
    }

    pub fn file_explorer_delete(&mut self) {
        let Some(explorer) = self.file_explorer() else {
            return;
        };
        let root_id = explorer.tree().root_id();
        let selected_ids = explorer.effective_selection();

        let paths: Vec<(PathBuf, bool)> = selected_ids
            .iter()
            .filter(|&&id| id != root_id)
            .filter_map(|&id| {
                explorer
                    .tree()
                    .get_node(id)
                    .map(|n| (n.entry.path.clone().into_path_buf(), n.is_dir()))
            })
            .collect();

        if paths.is_empty() {
            self.set_status_message(t!("explorer.cannot_delete_root").to_string());
            return;
        }

        if paths.len() == 1 {
            let (path, is_dir) = paths.into_iter().next().unwrap();
            let name = path
                .file_name()
                .unwrap_or_default()
                .to_string_lossy()
                .to_string();
            let type_str = if is_dir { "directory" } else { "file" };
            let confirm = crate::app::confirm_dialog::delete(
                t!("explorer.delete_confirm", "type" = type_str, name = &name).to_string(),
            )
            .detail(path.display().to_string());
            self.start_confirm_prompt(
                confirm.body.clone(),
                PromptType::ConfirmDeleteFile { path, is_dir },
                confirm,
            );
        } else {
            let count = paths.len();
            let all_paths: Vec<PathBuf> = paths.into_iter().map(|(p, _)| p).collect();
            // Preview the first few names so the user can eyeball what's
            // about to be deleted. Include '…' when there are more than
            // fit in the minibuffer budget.
            let names = format_path_preview_for_prompt(&all_paths, 3);
            let confirm = crate::app::confirm_dialog::delete(
                t!(
                    "explorer.delete_multi_confirm",
                    count = count,
                    names = &names
                )
                .to_string(),
            );
            self.start_confirm_prompt(
                confirm.body.clone(),
                PromptType::ConfirmMultiDelete { paths: all_paths },
                confirm,
            );
        }
    }

    /// Perform the actual file explorer delete operation (called after prompt confirmation)
    /// For local files: moves to system trash/recycle bin
    /// For remote files: moves to ~/.local/share/fresh/trash/ on remote
    pub fn perform_file_explorer_delete(&mut self, path: std::path::PathBuf, _is_dir: bool) {
        let name = path
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_default();

        let delete_result = self.trash_path(&path);

        match delete_result {
            Ok(_) => {
                // Close any open buffers backed by the deleted path (or
                // any file that lived under it, for a directory delete).
                // Without this, the tab keeps rendering with stale
                // content and `Ctrl+S` would write the buffer right back
                // to the trashed path, silently resurrecting the file
                // the user just deleted. The user confirmed the trash
                // action, which implies discarding unsaved edits to the
                // doomed file too — `force_close_buffer` skips the
                // modified-check so the buffer really goes away.
                // Not offered by Recent Files: the file is gone.
                let to_close = self.buffer_ids_under_path(&path);
                for id in to_close {
                    if let Err(e) = self.force_close_buffer_by(id, CloseCause::Editor) {
                        tracing::warn!(
                            "Failed to close buffer {:?} after delete of {:?}: {}",
                            id,
                            path,
                            e
                        );
                    }
                }

                self.active_window_mut().closed_files.remove_under(&path);

                // Refresh the parent directory in the file explorer
                let active_id = self.active_window;
                if let Some(explorer) = self
                    .windows
                    .get_mut(&active_id)
                    .and_then(|w| w.file_explorer.as_mut())
                {
                    if let Some(runtime) = &self.tokio_runtime {
                        // Find the node for the deleted path and get its parent
                        if let Some(node) = explorer.tree().get_node_by_path(&path) {
                            let node_id = node.id;
                            let parent_id = get_parent_node_id(explorer.tree(), node_id, false);

                            // Remember the index of the deleted node in the visible list
                            let deleted_index = explorer.get_selected_index();

                            if let Err(e) = runtime
                                .block_on(explorer.tree_mut().reload_expanded_node(parent_id))
                            {
                                tracing::warn!("Failed to refresh file tree after delete: {}", e);
                            }

                            // The deleted node's NodeId (and any siblings
                            // that went away with the parent refresh) can
                            // still be in multi_selection. Drop the stale
                            // entries so the next op targets the fresh cursor.
                            explorer.clear_multi_selection();

                            // After refresh, select the next best node:
                            // Try to stay at the same index, or select the last visible item
                            let count = explorer.visible_count();
                            if count > 0 {
                                let new_index = if let Some(idx) = deleted_index {
                                    idx.min(count.saturating_sub(1))
                                } else {
                                    0
                                };
                                if let Some(node_id) = explorer.get_node_at_index(new_index) {
                                    explorer.set_selected(Some(node_id));
                                }
                            } else {
                                // No visible nodes, select parent
                                explorer.set_selected(Some(parent_id));
                            }
                            explorer.show_selection();
                        }
                    }
                }
                self.set_status_message(t!("explorer.moved_to_trash", name = &name).to_string());
                self.notify_file_explorer_change(&path);

                // Ensure focus remains on file explorer
                self.active_window_mut().key_context = KeyContext::FileExplorer;
            }
            Err(e) => {
                self.set_status_message(
                    t!("explorer.error_trash", error = e.to_string()).to_string(),
                );
            }
        }
    }

    /// Move a file/directory to the remote trash directory (~/.local/share/fresh/trash/)
    /// Remove one side of a cross-filesystem move: the source once its copy
    /// has landed, or a half-written destination being rolled back.
    ///
    /// A file is unlinked through the authority filesystem, exactly as it
    /// always was — one `unlink`, no tree to walk, and no way for a symlink
    /// to lead it anywhere. A directory has no such operation any more, so it
    /// goes to the trash instead: that is one move of the whole entry rather
    /// than a walk, and it leaves the user able to undo a move that was not
    /// what they meant.
    ///
    /// Keeping files on the filesystem handle also keeps them injectable,
    /// which is what lets a test arm a removal failure and check that the
    /// "copy landed but the original is still there" outcome is reported.
    fn remove_moved_source(&self, path: &Path, is_dir: bool) -> std::io::Result<()> {
        if is_dir {
            self.trash_path(path)
        } else {
            self.authority().filesystem.remove_file(path.as_host())
        }
    }

    /// Move a path to the trash — the system trash locally, a trash directory
    /// under the remote home for a remote authority.
    ///
    /// This is the only removal the file explorer performs, and it is why
    /// there is no recursive delete on the `FileSystem` trait any more. The
    /// one that existed walked the tree itself, which meant it could be
    /// pointed at a symlink and walk out of the tree it was asked to remove.
    /// Nothing here walks anything: the entry is moved, whole, in one
    /// operation, and the user can get it back.
    fn trash_path(&self, path: &std::path::Path) -> std::io::Result<()> {
        if self
            .authority()
            .filesystem
            .remote_connection_info()
            .is_some()
        {
            self.move_to_remote_trash(path)
        } else {
            trash::delete(path).map_err(std::io::Error::other)
        }
    }

    fn move_to_remote_trash(&self, path: &std::path::Path) -> std::io::Result<()> {
        // Get remote home directory
        let fs = &self.authority().filesystem;
        let home = fs.home_dir()?;
        let trash_dir = fs.at(&home).join_rel(".local/share/fresh/trash");

        // Create trash directory if it doesn't exist
        if !self.authority().filesystem.exists(&trash_dir) {
            self.authority().filesystem.create_dir_all(&trash_dir)?;
        }

        // Generate unique name with timestamp to avoid collisions
        let file_name = path
            .file_name()
            .unwrap_or_else(|| std::ffi::OsStr::new("unnamed"));
        let timestamp = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_secs())
            .unwrap_or(0);
        let trash_name = format!("{}.{}", file_name.to_string_lossy(), timestamp);
        let trash_path = fs
            .at(&trash_dir)
            .join_name(std::ffi::OsStr::new(&trash_name));

        match self
            .authority()
            .filesystem
            .rename(path.as_host(), trash_path.as_host_path())
        {
            Ok(()) => Ok(()),
            Err(e) => {
                // A trash directory under the remote home only works for
                // paths on the same filesystem as that home: a rename cannot
                // cross a mount point. That is not a corner case here — the
                // cut/paste fallback that calls this only runs *because* a
                // rename already reported `CrossesDevices`, so a second mount
                // is known to be in play.
                //
                // Fall back to a trash directory beside the entry itself,
                // which is on its filesystem by construction. This is what
                // the freedesktop spec does for the same reason, with its
                // `.Trash-$uid` at the mount root; a sibling is simpler and
                // has the same property.
                let Some(parent) = path.parent() else {
                    return Err(e);
                };
                let local_trash = self
                    .authority()
                    .filesystem
                    .at(parent.as_host())
                    .join_name(std::ffi::OsStr::new(".fresh-trash"));
                if !self
                    .authority()
                    .filesystem
                    .exists(local_trash.as_host_path())
                {
                    self.authority()
                        .filesystem
                        .create_dir_all(local_trash.as_host_path())?;
                }
                let style = self.authority().filesystem.style();
                let target = local_trash
                    .as_host_path()
                    .under(style)
                    .join_name(std::ffi::OsStr::new(&trash_name));
                self.authority()
                    .filesystem
                    .rename(path.as_host(), target.as_host_path())
            }
        }
    }

    /// Move `from` to `to`: through the workspace server when this window
    /// works through one (it moves its documents of them too), else on the
    /// filesystem.
    fn move_path(&self, from: &Path, to: &Path) -> std::io::Result<()> {
        #[cfg(feature = "runtime")]
        if let Some(docs) = &self.authority().shared_docs {
            return docs.rename(from, to);
        }
        self.authority()
            .filesystem
            .rename(from.as_host(), to.as_host())
    }

    pub fn file_explorer_rename(&mut self) {
        if let Some(explorer) = self.file_explorer() {
            if let Some(selected_id) = explorer.get_selected() {
                // Don't allow renaming the root directory
                if selected_id == explorer.tree().root_id() {
                    self.set_status_message(t!("explorer.cannot_rename_root").to_string());
                    return;
                }

                let node = explorer.tree().get_node(selected_id);
                if let Some(node) = node {
                    let old_path = node.entry.path.clone();
                    let old_name = node.entry.name.clone();

                    // Create a prompt for the new name, pre-filled with the
                    // old name and cursor at the end — the user typically
                    // edits a suffix or extension rather than replacing the
                    // whole name, so keep the prefill and let them type.
                    let prompt = crate::view::prompt::Prompt::with_initial_text_for_edit(
                        t!("explorer.rename_prompt").to_string(),
                        crate::view::prompt::PromptType::FileExplorerRename {
                            original_path: (old_path).into_path_buf(),
                            original_name: old_name.clone(),
                        },
                        old_name,
                    );
                    self.set_prompt(prompt);
                }
            }
        }
    }

    /// Where a typed name points, under `base` — or `None` once the reason it
    /// does not has been reported to the reader.
    ///
    /// Creating and renaming ask the same question, so they ask it here. A name
    /// may be a relative path, `..` included, which is what lets a rename move
    /// an entry; the result is normalised, has to stay inside the project, and
    /// must not already exist, because `rename` would replace it in silence.
    ///
    /// `moving` is the entry a rename is moving, and `None` when the name is
    /// for something that does not exist yet. It is what tells a rename onto
    /// its own path apart from a rename onto somebody else's: on a
    /// case-insensitive filesystem `README.md` and `readme.md` are the same
    /// path, so `exists` is true for a rename that only changes case.
    fn entry_path_for_name(
        &mut self,
        base: &Path,
        name: &str,
        moving: Option<&Path>,
    ) -> Option<PathBuf> {
        if name == "." || name == ".." {
            self.set_status_message(t!("explorer.rename_invalid_dot").to_string());
            return None;
        }
        // Joining an absolute/rooted path would discard `base` entirely. Prefix
        // components cover Windows drive and UNC paths; RootDir covers `/foo`
        // and `\foo`. Tilde and environment variable syntax remain ordinary,
        // literal relative components.
        if !is_relative_creation_path(Path::new(name)) {
            self.set_status_message(t!("explorer.new_item_path_must_be_relative").to_string());
            return None;
        }

        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        let joined = fs.at(base.as_host()).join_rel(name);
        let path = fs.at(&joined).normalize().into_path_buf();
        // **Only a name that traverses is checked against the project.** A
        // plain one stays in the directory the reader was already looking at,
        // and that directory is theirs even when the explorer lists it through
        // a symlink leading out of the project — refusing it there would say
        // no to a tree the explorer itself showed them.
        if name.chars().any(std::path::is_separator) {
            match creation_path_is_within_project(fs.as_ref(), self.working_dir(), &path) {
                Ok(true) => {}
                Ok(false) => {
                    self.set_status_message(
                        t!("explorer.new_item_path_outside_project").to_string(),
                    );
                    return None;
                }
                Err(e) => {
                    let key = match moving {
                        Some(_) => "explorer.error_renaming",
                        None => "explorer.error_creating_file",
                    };
                    self.set_status_message(t!(key, error = e.to_string()).to_string());
                    return None;
                }
            }
        }
        // `rename` replaces its destination without a word, so a name that
        // lands on something else is refused. The entry being renamed is not
        // something else — which is the only way to change a name's case on a
        // filesystem that does not distinguish them.
        if fs.exists(path.as_host())
            && !moving.is_some_and(|src| same_entry(fs.as_ref(), src, &path))
        {
            let shown = truncate_name_for_prompt(name, 40);
            self.set_status_message(t!("explorer.new_item_path_exists", name = &shown).to_string());
            return None;
        }
        Some(path)
    }

    /// Rename the entry, or move it: the name may be a relative path, so
    /// `../elsewhere.txt` takes the entry up a directory.
    pub fn perform_file_explorer_rename(
        &mut self,
        original_path: std::path::PathBuf,
        original_name: String,
        new_name: String,
    ) {
        let new_name = new_name.trim().to_string();
        if new_name.is_empty() || new_name == original_name {
            self.set_status_message(t!("explorer.rename_cancelled").to_string());
            return;
        }
        let Some(parent) = original_path.parent().map(|p| p.to_path_buf()) else {
            return;
        };
        let Some(new_path) = self.entry_path_for_name(&parent, &new_name, Some(&original_path))
        else {
            return;
        };

        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        // `create_dir_all` covers the directories a relative name asked for and
        // is safe when they already exist. Both operations stay on the active
        // filesystem so local, virtual and remote workspaces behave alike.
        let result = new_path
            .parent()
            .map_or(Ok(()), |p| fs.create_dir_all(p.as_host()))
            .and_then(|()| self.move_path(&original_path, &new_path));
        if let Err(e) = result {
            self.set_status_message(
                t!("explorer.error_renaming", error = e.to_string()).to_string(),
            );
            return;
        }

        // Every buffer at or under the old path follows it: for a file that is
        // its own buffer, for a directory every buffer inside it. Without this,
        // saving one would recreate the old path beside the renamed entry.
        self.relocate_buffers_for_rename(&original_path, &new_path);
        // A name that moved the entry leaves two directories to reload, which
        // is what the paste path already does for a cut.
        let moved = new_path.parent() != Some(parent.as_path());
        self.refresh_tree_after_paste(&original_path, &new_path, moved);
        self.set_status_message(
            t!("explorer.renamed", old = &original_name, new = &new_name).to_string(),
        );
    }

    /// Point Quick Open's file list at the active window's Show Hidden Files
    /// and whether its explorer shows gitignored files.
    ///
    /// These live on each window's explorer, but Quick Open is editor-wide, so
    /// every change of active window (and every change to the settings)
    /// re-syncs it from here. A window whose explorer has not been built yet
    /// uses the values its explorer will start with: a restored one, else the
    /// config default.
    pub(crate) fn sync_quick_open_file_visibility(&self) {
        let window = self.active_window();
        let config = &self.config.file_explorer;
        let (show_hidden, show_gitignored, respect_gitignore) = match &window.file_explorer {
            Some(explorer) => {
                let patterns = explorer.ignore_patterns();
                (
                    patterns.show_hidden(),
                    patterns.show_gitignored(),
                    patterns.respect_gitignore(),
                )
            }
            None => (
                window
                    .pending_file_explorer_show_hidden
                    .unwrap_or(config.show_hidden),
                window
                    .pending_file_explorer_show_gitignored
                    .unwrap_or(config.show_gitignored),
                config.respect_gitignore,
            ),
        };
        self.quick_open_registry.set_file_visibility(show_hidden);
        self.quick_open_registry
            .set_file_include_gitignored(show_gitignored || !respect_gitignore);
    }

    pub fn file_explorer_toggle_hidden(&mut self) {
        let show_hidden = if let Some(explorer) = self.file_explorer_mut() {
            explorer.toggle_show_hidden();
            explorer.ignore_patterns().show_hidden()
        } else {
            return;
        };

        let msg = if show_hidden {
            t!("explorer.showing_hidden")
        } else {
            t!("explorer.hiding_hidden")
        };
        self.set_status_message(msg.to_string());

        // Persist to config so the setting survives across sessions
        self.config_mut().file_explorer.show_hidden = show_hidden;
        self.sync_quick_open_file_visibility();
        self.persist_config_change(crate::config_keys::FILE_EXPLORER_SHOW_HIDDEN, show_hidden);
    }

    pub fn file_explorer_toggle_gitignored(&mut self) {
        let show_gitignored = if let Some(explorer) = self.file_explorer_mut() {
            explorer.toggle_show_gitignored();
            explorer.ignore_patterns().show_gitignored()
        } else {
            return;
        };

        let msg = if show_gitignored {
            t!("explorer.showing_gitignored")
        } else {
            t!("explorer.hiding_gitignored")
        };
        self.set_status_message(msg.to_string());

        // Persist to config so the setting survives across sessions
        self.config_mut().file_explorer.show_gitignored = show_gitignored;
        self.sync_quick_open_file_visibility();
        self.persist_config_change(
            crate::config_keys::FILE_EXPLORER_SHOW_GITIGNORED,
            show_gitignored,
        );
    }

    // Clear the file explorer search (or multi-selection, pending cut, or transfer focus).
    // `file_explorer_search_clear` lives on `impl Window` — call it via
    // `self.active_window_mut().file_explorer_search_clear()`.

    // `file_explorer_extend_selection_up/down`,
    // `file_explorer_toggle_select`, `file_explorer_select_all`,
    // `file_explorer_search_push_char`, `file_explorer_search_pop_char`
    // moved to `impl Window`. Editor callers reach them via
    // `self.active_window_mut().file_explorer_X(...)`.

    // `handle_set_file_explorer_decorations`,
    // `handle_clear_file_explorer_decorations`, and
    // `handle_set_file_explorer_slots`,
    // `handle_clear_file_explorer_slots`,
    // `rebuild_file_explorer_decoration_cache`, and
    // `rebuild_file_explorer_slot_override_cache` live on `impl Window` —
    // call them via `self.active_window_mut()`.

    // `file_explorer_clipboard`, `file_explorer_copy`, `file_explorer_cut`
    // and the shared `set_explorer_clipboard` helper live on `impl Window`
    // — call them via `self.active_window()` / `self.active_window_mut()`.

    pub fn file_explorer_paste(&mut self) {
        let clipboard = match self.active_window().file_explorer_clipboard.clone() {
            Some(c) => c,
            None => {
                self.set_status_message(t!("explorer.paste_no_source").to_string());
                return;
            }
        };

        let style = self.authority().filesystem.style();
        let dst_dir = if let Some(explorer) = self.file_explorer() {
            if let Some(selected_id) = explorer.get_selected() {
                if let Some(node) = explorer.tree().get_node(selected_id) {
                    get_parent_dir_path(style, node)
                } else {
                    return;
                }
            } else {
                return;
            }
        } else {
            return;
        };

        let is_cut = clipboard.is_cut;

        if clipboard.paths.len() == 1 {
            let src = clipboard.paths[0].clone();
            let file_name = match src.file_name() {
                Some(n) => n.to_os_string(),
                None => return,
            };
            let dst_path = dst_dir.join(&file_name);

            if src.parent().map(|p| p == dst_dir).unwrap_or(false) {
                if is_cut {
                    // Same-dir paste of a cut is effectively "changed my
                    // mind": treat it as a cancel rather than surfacing a
                    // scary error. Must clear the clipboard, otherwise a
                    // later paste elsewhere would silently move the file.
                    self.active_window_mut().file_explorer_clipboard = None;
                    self.set_status_message(t!("explorer.cut_cancelled").to_string());
                    return;
                } else {
                    let unique = unique_paste_name(
                        &*self.authority().filesystem,
                        &dst_dir,
                        &file_name.to_string_lossy(),
                    );
                    self.perform_file_explorer_paste(src, unique, false);
                    return;
                }
            }

            if self.authority().filesystem.exists(dst_path.as_host()) {
                self.confirm_paste_conflict(src, dst_path, is_cut, true);
            } else {
                self.perform_file_explorer_paste(src, dst_path, is_cut);
            }
        } else {
            // One style for the whole paste: the destination filesystem's.
            let paste_style = self.authority().filesystem.style();
            // Multi-path: categorize into safe and conflicting destinations
            let mut safe: Vec<(PathBuf, PathBuf)> = Vec::new();
            let mut conflicts: Vec<(PathBuf, PathBuf)> = Vec::new();

            for src in &clipboard.paths {
                let file_name = match src.file_name() {
                    Some(n) => n.to_os_string(),
                    None => continue,
                };
                let dst_path = dst_dir
                    .as_host()
                    .under(paste_style)
                    .join_name(&file_name)
                    .into_path_buf();
                let is_same_location = src.parent().map(|p| p == dst_dir).unwrap_or(false);

                if is_same_location {
                    if !is_cut {
                        // Copy to same dir: auto-rename so it lands in safe
                        let unique = unique_paste_name(
                            &*self.authority().filesystem,
                            &dst_dir,
                            &file_name.to_string_lossy(),
                        );
                        safe.push((src.clone(), unique));
                    }
                    // Cut to same dir: skip — nothing to do
                } else if self.authority().filesystem.exists(dst_path.as_host()) {
                    conflicts.push((src.clone(), dst_path));
                } else {
                    safe.push((src.clone(), dst_path));
                }
            }

            if safe.is_empty() && conflicts.is_empty() {
                // For cut, an all-same-dir paste is a cancel (see the
                // single-path branch above). Clear the clipboard so a
                // later paste can't silently move the files after all.
                if is_cut {
                    self.active_window_mut().file_explorer_clipboard = None;
                    self.set_status_message(t!("explorer.cut_cancelled").to_string());
                } else {
                    self.set_status_message(t!("explorer.paste_same_location").to_string());
                }
                return;
            }

            if conflicts.is_empty() {
                self.execute_resolved_multi_paste(safe, vec![], is_cut);
            } else {
                self.confirm_multi_paste_conflicts(safe, conflicts, is_cut, true);
            }
        }
    }

    /// Ask about one taken destination: overwrite it, keep both under another
    /// name, or stop. A drop of one entry asks it the same way a paste of one
    /// does, down to `from_clipboard` deciding who may empty the clipboard.
    pub(super) fn confirm_paste_conflict(
        &mut self,
        src: PathBuf,
        dst: PathBuf,
        is_cut: bool,
        from_clipboard: bool,
    ) {
        let name =
            truncate_name_for_prompt(&dst.file_name().unwrap_or_default().to_string_lossy(), 40);
        let confirm = crate::app::confirm_dialog::paste_conflict(&name);
        self.start_confirm_prompt(
            confirm.body.clone(),
            crate::view::prompt::PromptType::ConfirmPasteConflict {
                src,
                dst,
                is_cut,
                from_clipboard,
            },
            confirm,
        );
    }

    /// Ask about the destinations that are already taken, carrying the rest to
    /// be done either way. A drop asks it the same way a paste does.
    fn confirm_multi_paste_conflicts(
        &mut self,
        safe: Vec<(PathBuf, PathBuf)>,
        conflicts: Vec<(PathBuf, PathBuf)>,
        is_cut: bool,
        from_clipboard: bool,
    ) {
        let Some(first) = conflicts.first() else {
            return;
        };
        let name = truncate_name_for_prompt(
            &first.1.file_name().unwrap_or_default().to_string_lossy(),
            40,
        );
        let confirm = crate::app::confirm_dialog::multi_paste_conflict(&name);
        self.start_confirm_prompt(
            confirm.body.clone(),
            crate::view::prompt::PromptType::ConfirmMultiPasteConflict {
                safe,
                confirmed: Vec::new(),
                pending: conflicts,
                is_cut,
                from_clipboard,
            },
            confirm,
        );
    }

    /// Finish a resolved batch, emptying the clipboard only if that is where
    /// the batch came from.
    ///
    /// `is_cut` says the entries are being moved; `from_clipboard` says a cut
    /// is what is holding them. A drag moves without either filling the
    /// clipboard or being entitled to empty it.
    pub(super) fn finish_resolved_paste(
        &mut self,
        safe: Vec<(PathBuf, PathBuf)>,
        to_overwrite: Vec<(PathBuf, PathBuf)>,
        is_cut: bool,
        from_clipboard: bool,
    ) {
        let clean = self.relocate_entries(safe, to_overwrite, is_cut);
        if clean && is_cut && from_clipboard {
            self.active_window_mut().file_explorer_clipboard = None;
        }
    }

    /// Paste all resolved items (safe + confirmed-overwrite) from a multi-conflict flow.
    ///
    /// Runs every filesystem op first, then does a single tree refresh and
    /// a single navigate to the first successfully pasted item. Each paste
    /// inside `perform_file_explorer_paste` would otherwise re-reload the
    /// same parent directories N times and flash N different status
    /// messages, with only the last one ever being visible.
    pub(super) fn execute_resolved_multi_paste(
        &mut self,
        safe: Vec<(PathBuf, PathBuf)>,
        to_overwrite: Vec<(PathBuf, PathBuf)>,
        is_cut: bool,
    ) {
        self.finish_resolved_paste(safe, to_overwrite, is_cut, true);
    }

    /// Move or copy several entries, with one tree refresh for the lot.
    /// Reports whether every one of them arrived whole.
    ///
    /// The clipboard is the caller's business, as in [`Self::relocate_entry`]:
    /// a paste empties it, a drag never filled it.
    fn relocate_entries(
        &mut self,
        safe: Vec<(PathBuf, PathBuf)>,
        to_overwrite: Vec<(PathBuf, PathBuf)>,
        is_cut: bool,
    ) -> bool {
        let total = safe.len() + to_overwrite.len();
        if total == 0 {
            return false;
        }

        let mut succeeded: Vec<(PathBuf, PathBuf)> = Vec::with_capacity(total);
        // Clean moves are those that actually relocated the file off of
        // `src`. Partial moves (copy landed, source delete failed)
        // appear in `succeeded` so the tree refresh picks up the new
        // dst, but are intentionally NOT in `clean_moves`: their
        // sources still exist, so open buffers for them should keep
        // pointing at `src`, not follow the copy.
        let mut clean_moves: Vec<(PathBuf, PathBuf)> = Vec::with_capacity(total);
        let mut first_error: Option<std::io::Error> = None;
        let mut partial_moves: Vec<(PathBuf, std::io::Error)> = Vec::new();
        for (src, dst) in safe.into_iter().chain(to_overwrite) {
            match self.paste_one_fs_op(&src, &dst, is_cut) {
                PasteOpOutcome::Ok => {
                    clean_moves.push((src.clone(), dst.clone()));
                    succeeded.push((src, dst));
                }
                PasteOpOutcome::SourceRemovalFailed {
                    dst: landed_dst,
                    err,
                } => {
                    // Copy landed; count the dst as visible in the tree
                    // (so the refresh below picks it up), but track the
                    // partial state so the status message calls it out.
                    succeeded.push((src, landed_dst.clone()));
                    partial_moves.push((landed_dst, err));
                }
                PasteOpOutcome::Failed(e) => {
                    if first_error.is_none() {
                        first_error = Some(e);
                    }
                }
            }
        }

        // For cut (move), re-point any open buffer whose file was
        // among the clean moves to its new on-disk home. Without this,
        // saving such a buffer would recreate the file at its old
        // source path. Copies don't need this — they create a new
        // file at dst without disturbing the source buffer.
        if is_cut {
            for (src, dst) in &clean_moves {
                self.relocate_buffers_for_rename(src, dst);
            }
        }

        if !succeeded.is_empty() {
            let first_dst = succeeded[0].1.clone();
            let any_src = succeeded[0].0.clone();
            self.refresh_tree_after_paste(&any_src, &first_dst, is_cut);
        }

        if !partial_moves.is_empty() {
            // Partial-move always wins the status line: the user needs to
            // know some sources are still present.
            let (first_dst, first_err) = &partial_moves[0];
            let name = first_dst
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_default();
            let msg = if partial_moves.len() == 1 {
                t!(
                    "explorer.move_source_removal_failed",
                    name = &name,
                    error = first_err.to_string()
                )
                .to_string()
            } else {
                t!(
                    "explorer.move_source_removal_failed_n",
                    count = partial_moves.len()
                )
                .to_string()
            };
            self.set_status_message(msg);
        } else if let Some(e) = &first_error {
            let msg = if is_cut {
                t!("explorer.error_moving", error = e.to_string()).to_string()
            } else {
                t!("explorer.error_copying", error = e.to_string()).to_string()
            };
            self.set_status_message(msg);
        } else if total > 1 {
            let msg = if is_cut {
                t!("explorer.pasted_moved_n", count = total).to_string()
            } else {
                t!("explorer.pasted_n", count = total).to_string()
            };
            self.set_status_message(msg);
        } else if let Some((_, dst)) = succeeded.first() {
            let name = dst
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_default();
            let msg = if is_cut {
                t!("explorer.pasted_moved", name = &name).to_string()
            } else {
                t!("explorer.pasted", name = &name).to_string()
            };
            self.set_status_message(msg);
        }

        self.active_window_mut().key_context = KeyContext::FileExplorer;
        // Fully clean: nothing failed and no source is still sitting where it
        // was. A caller that owns a clipboard keeps it in any other case, so
        // the reader can retry with the right paths still in it.
        first_error.is_none() && partial_moves.is_empty()
    }

    /// Move or copy a single item at the filesystem level. No tree or UI
    /// state is touched — callers are responsible for refreshing the
    /// explorer afterwards.
    fn paste_one_fs_op(&self, src: &Path, dst: &Path, is_cut: bool) -> PasteOpOutcome {
        let src_is_dir = self
            .authority()
            .filesystem
            .is_dir(src.as_host())
            .unwrap_or(false);

        // Guard against pasting a directory into itself or into one of its
        // own descendants. Without this, `copy_dir_all(/d, /d/d)` would
        // create `/d/d`, then iterate `/d` — which now contains the
        // just-created `/d/d` — and recurse forever until stack overflow
        // or disk-full. The check applies only when the source is a
        // directory; file-into-itself is already handled by the
        // same-location check in `file_explorer_paste`.
        if src_is_dir && dst.starts_with(src) {
            return PasteOpOutcome::Failed(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                "Cannot paste a directory into itself",
            ));
        }

        if is_cut {
            // Try rename first (works if same filesystem). Only fall back to
            // copy+delete for cross-device errors — any other rename failure
            // (permission denied, etc.) must surface as-is so we don't
            // silently succeed via a different codepath.
            match self.move_path(&src, &dst) {
                Ok(()) => PasteOpOutcome::Ok,
                Err(e) if e.kind() == std::io::ErrorKind::CrossesDevices => {
                    let copy_result = if src_is_dir {
                        self.authority()
                            .filesystem
                            .copy_dir_all(src.as_host(), dst.as_host())
                    } else {
                        self.authority()
                            .filesystem
                            .copy(src.as_host(), dst.as_host())
                            .map(|_| ())
                    };
                    match copy_result {
                        Ok(()) => {
                            // Copy landed. Now remove the source to complete
                            // the move. If that fails, surface it as a
                            // distinct outcome — the user needs to know the
                            // copy is at `dst` AND the original is still at
                            // `src`, so they can decide what to do.
                            match self.remove_moved_source(src, src_is_dir) {
                                Ok(()) => PasteOpOutcome::Ok,
                                Err(remove_err) => PasteOpOutcome::SourceRemovalFailed {
                                    dst: dst.to_path_buf(),
                                    err: remove_err,
                                },
                            }
                        }
                        Err(copy_err) => {
                            // Roll back the half-written destination so the
                            // user isn't left with a partial copy alongside
                            // the intact source. Cleanup errors are
                            // swallowed — the copy error is the interesting
                            // one to surface — but logged.
                            if let Err(cleanup_err) = self.remove_moved_source(dst, src_is_dir) {
                                tracing::warn!(
                                    "Failed to roll back partial destination {:?} after copy \
                                     fallback failed: {}",
                                    dst,
                                    cleanup_err
                                );
                            }
                            PasteOpOutcome::Failed(copy_err)
                        }
                    }
                }
                Err(e) => PasteOpOutcome::Failed(e),
            }
        } else if src_is_dir {
            match self
                .authority()
                .filesystem
                .copy_dir_all(src.as_host(), dst.as_host())
            {
                Ok(()) => PasteOpOutcome::Ok,
                Err(e) => PasteOpOutcome::Failed(e),
            }
        } else {
            match self
                .authority()
                .filesystem
                .copy(src.as_host(), dst.as_host())
            {
                Ok(_) => PasteOpOutcome::Ok,
                Err(e) => PasteOpOutcome::Failed(e),
            }
        }
    }

    /// Refresh the destination (and source parent, if this was a cut) in
    /// the explorer tree after paste operations land on disk, then navigate
    /// the cursor to `dst`. Factored out so multi-paste can invoke it
    /// exactly once for a whole batch rather than N times.
    fn refresh_tree_after_paste(&mut self, src: &Path, dst: &Path, is_cut: bool) {
        let active_id = self.active_window;
        // Disjoint borrow on `self.windows` so the body can also read
        // `self.tokio_runtime`.
        let Some(explorer) = self
            .windows
            .get_mut(&active_id)
            .and_then(|w| w.file_explorer.as_mut())
        else {
            return;
        };
        if let Some(runtime) = &self.tokio_runtime {
            // Refresh destination parent in-place to avoid collapsing it
            if let Some(dst_parent) = dst.parent() {
                if let Some(dst_parent_node) = explorer.tree().get_node_by_path(dst_parent) {
                    let pid = dst_parent_node.id;
                    if let Err(e) = runtime.block_on(explorer.tree_mut().reload_expanded_node(pid))
                    {
                        tracing::warn!("Failed to reload destination directory after paste: {}", e);
                    }
                }
            }
            // Refresh source parent too (if cut). Using `reload_expanded_node`
            // here rather than `refresh_node` is important: refresh_node
            // collapses and re-expands the source parent, which wipes out
            // every descendant NodeId — including the destination directory
            // that was just expanded above. That in turn invalidates the
            // cursor (`selected_node`) and any NodeIds held elsewhere
            // (e.g. hover, decorations). The in-place reload keeps
            // unchanged siblings intact and only drops the nodes that
            // really went away.
            if is_cut {
                if let Some(src_parent) = src.parent() {
                    if let Some(src_parent_node) = explorer.tree().get_node_by_path(src_parent) {
                        let pid = src_parent_node.id;
                        if let Err(e) =
                            runtime.block_on(explorer.tree_mut().reload_expanded_node(pid))
                        {
                            tracing::warn!("Failed to refresh source directory after move: {}", e);
                        }
                    }
                }
            }
        }
        // Any source NodeIds that were in the multi-selection are now stale
        // (the tree was reloaded / source parent refreshed). Drop the
        // selection so subsequent actions act on the fresh cursor, not
        // ghost IDs.
        explorer.clear_multi_selection();
        explorer.navigate_to_path(dst);

        self.notify_file_explorer_change(dst);
    }

    /// Fire the `after_file_explorer_change` plugin hook for an
    /// explorer-driven on-disk mutation (create / rename / delete /
    /// paste / duplicate / ...). Plugins that surface filesystem-derived
    /// state — git status badges, etc. — subscribe to this in addition
    /// to `after_file_save`, since explorer-driven changes never fire
    /// the buffer-save hooks.
    ///
    /// `path` is one of the affected paths (destination for move/copy,
    /// the deleted path for delete, the new path for create/rename).
    /// Multi-target operations call this once per refresh, not once per
    /// file.
    pub(super) fn notify_file_explorer_change(&mut self, path: &Path) {
        self.plugin_manager.read().unwrap().run_hook(
            "after_file_explorer_change",
            crate::services::plugins::hooks::HookArgs::AfterFileExplorerChange {
                path: path.to_path_buf(),
            },
        );
    }

    pub fn perform_file_explorer_paste(&mut self, src: PathBuf, dst: PathBuf, is_cut: bool) {
        // A completed move empties the clipboard; anything else leaves it, so
        // the reader can try again. That is the *paste's* business — a drag
        // never touched the clipboard — which is why it lives out here and
        // `relocate_entry` is free of it.
        if self.relocate_entry(&src, &dst, is_cut) && is_cut {
            self.active_window_mut().file_explorer_clipboard = None;
        }
    }

    /// Move or copy one entry to `dst`, a full destination path including the
    /// name it lands under. Reports whether it arrived whole.
    ///
    /// Everything a reader sees afterwards is here: open buffers follow a
    /// move, both directories are reloaded, the cursor lands on the entry at
    /// its new path, and the status line says which of the three things
    /// happened.
    fn relocate_entry(&mut self, src: &Path, dst: &Path, is_cut: bool) -> bool {
        let src = src.to_path_buf();
        let dst = dst.to_path_buf();
        let name = dst
            .file_name()
            .map(|n| n.to_string_lossy().to_string())
            .unwrap_or_default();

        match self.paste_one_fs_op(&src, &dst, is_cut) {
            PasteOpOutcome::Ok => {
                // For cut (move), re-point any open buffer at src to
                // its new home at dst — before the tree refresh, since
                // the refresh re-resolves the cursor by path and we
                // want the buffer state consistent with the tree at
                // all observation points. A pure copy doesn't disturb
                // source buffers.
                if is_cut {
                    self.relocate_buffers_for_rename(&src, &dst);
                }
                self.refresh_tree_after_paste(&src, &dst, is_cut);
                let key = match is_cut {
                    true => "explorer.pasted_moved",
                    false => "explorer.pasted",
                };
                self.set_status_message(t!(key, name = &name).to_string());
                self.active_window_mut().key_context = KeyContext::FileExplorer;
                true
            }
            PasteOpOutcome::SourceRemovalFailed {
                dst: landed_dst,
                err,
            } => {
                // The copy is at landed_dst; the source is still at src.
                // Refresh the tree so both are visible, keep the clipboard
                // populated so the user can retry, and spell out both
                // sides of the partial state in the status line.
                self.refresh_tree_after_paste(&src, &landed_dst, is_cut);
                self.set_status_message(
                    t!(
                        "explorer.move_source_removal_failed",
                        name = &name,
                        error = err.to_string()
                    )
                    .to_string(),
                );
                self.active_window_mut().key_context = KeyContext::FileExplorer;
                false
            }
            PasteOpOutcome::Failed(e) => {
                let msg = if is_cut {
                    t!("explorer.error_moving", error = e.to_string()).to_string()
                } else {
                    t!("explorer.error_copying", error = e.to_string()).to_string()
                };
                self.set_status_message(msg);
                false
            }
        }
    }

    /// The entry a row (and optionally one of its folded directories) names.
    pub(crate) fn explorer_entry_path(
        &self,
        index: usize,
        segment: Option<&Path>,
    ) -> Option<PathBuf> {
        let explorer = self.file_explorer()?;
        let id = explorer.press_target(index, segment)?;
        Some((explorer.tree().get_node(id)?.entry.path.clone()).into_path_buf())
    }

    /// The directory a drop on that row would land in: the entry itself when it
    /// is a directory, otherwise the directory holding it — the same rule paste
    /// uses for the selected entry.
    pub(crate) fn explorer_drop_dir(
        &self,
        index: usize,
        segment: Option<&Path>,
    ) -> Option<PathBuf> {
        let explorer = self.file_explorer()?;
        let id = explorer.press_target(index, segment)?;
        Some(get_parent_dir_path(
            self.authority().filesystem.style(),
            explorer.tree().get_node(id)?,
        ))
    }

    /// The moves dropping the held drag into `dest` would make: what it
    /// lifted, each paired with where it would land.
    ///
    /// The whole multi-selection when the lifted entry is part of one, which
    /// is what dragging one of several highlighted rows means; otherwise the
    /// one entry. Empty when nothing would move.
    fn explorer_drag_moves(&self, dest: &Path) -> Vec<(PathBuf, PathBuf)> {
        let Some(drag) = self.explorer_drag.as_ref() else {
            return Vec::new();
        };
        let Some(lifted) = self.explorer_entry_path(drag.index, drag.segment.as_deref()) else {
            return Vec::new();
        };
        let mut sources = self
            .file_explorer()
            .map(|e| e.effective_selection())
            .unwrap_or_default()
            .into_iter()
            .filter_map(|id| {
                self.file_explorer()
                    .and_then(|e| e.tree().get_node(id))
                    .map(|n| n.entry.path.clone().into_path_buf())
            })
            .collect::<Vec<_>>();
        if !sources.contains(&lifted) {
            sources = vec![lifted];
        }
        let style = self.authority().filesystem.style();
        sources
            .into_iter()
            .filter_map(|src| {
                let name = src.file_name()?;
                let dst = dest.as_host().under(style).join_name(name).into_path_buf();
                // Nothing to do, and not an error either: the entry is already
                // in `dest`, or `dest` is the entry itself or something inside
                // it — which a directory dragged onto its own row or one of
                // its own children means, and which `paste_one_fs_op` would
                // otherwise report as a failed move.
                let pointless = dst == src || dest.starts_with(&src);
                (!pointless).then_some((src, dst))
            })
            .collect()
    }

    /// Keep the drag's preview on the directory it is over: a new target
    /// drops the old preview and starts one there; no target (off every row,
    /// or back where it started) drops it; a drag that ended without a drop
    /// leaves nothing behind. Called after every dispatch, so the leave from
    /// one row and the enter on the next — one pointer move — are seen as
    /// the one change they are, and two rows of the same directory do not
    /// restart it.
    pub(crate) fn sync_explorer_drag_preview(&mut self) {
        let dragging = matches!(
            self.explorer_move_preview.as_ref().map(|p| &p.stage),
            None | Some(MovePreviewStage::Dragging)
        );
        if !dragging {
            return;
        }
        let target = self
            .explorer_drag
            .as_ref()
            .filter(|d| d.strayed)
            .and_then(|d| d.target.clone())
            .filter(|_| self.config.editor.animations);
        let Some(dest) = target else {
            if self.explorer_move_preview.take().is_some() {
                self.shell_description_stale = true;
            }
            return;
        };
        if self
            .explorer_move_preview
            .as_ref()
            .is_some_and(|p| p.dest == dest)
        {
            return;
        }
        let sources: Vec<PathBuf> = self
            .explorer_drag_moves(&dest)
            .into_iter()
            .map(|(src, _)| src)
            .collect();
        let over = self.explorer_drag.as_ref().and_then(|d| d.over.clone());
        let now = self.time_source().now();
        self.explorer_move_preview = (!sources.is_empty()).then(|| {
            ExplorerMovePreview::new(
                dest,
                sources,
                over,
                MovePreviewStage::Dragging,
                self.file_explorer().map(|e| e.tree()),
                now,
            )
        });
        self.shell_description_stale = true;
    }

    /// Ask to move what the held drag lifted into `dest`.
    ///
    /// Nothing moves on the release itself: a drag is easy to end over the
    /// wrong row, and a move it did not mean takes a reader's files out from
    /// under them, so it is asked about first, and done by
    /// [`Self::perform_explorer_move`] once the answer is yes. With animations
    /// on, the question waits for the drag's preview to finish playing.
    pub(crate) fn explorer_drop_into(&mut self, dest: &Path) {
        let pairs = self.explorer_drag_moves(dest);
        if pairs.is_empty() {
            return;
        }

        let dest_name = truncate_name_for_prompt(
            &dest
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_else(|| dest.display().to_string()),
            40,
        );
        let body = match pairs.as_slice() {
            [(src, _)] => t!(
                "explorer.move_confirm",
                name = truncate_name_for_prompt(
                    &src.file_name().unwrap_or_default().to_string_lossy(),
                    40
                ),
                dest = &dest_name
            )
            .to_string(),
            _ => {
                let srcs: Vec<PathBuf> = pairs.iter().map(|(src, _)| src.clone()).collect();
                t!(
                    "explorer.move_multi_confirm",
                    count = pairs.len(),
                    names = format_path_preview_for_prompt(&srcs, 3),
                    dest = &dest_name
                )
                .to_string()
            }
        };
        let confirm =
            crate::app::confirm_dialog::move_entries(body).detail(dest.display().to_string());
        let sources: Vec<PathBuf> = pairs.iter().map(|(src, _)| src.clone()).collect();
        let ask = Box::new((
            confirm.body.clone(),
            PromptType::ConfirmExplorerMove { pairs },
            confirm,
        ));
        // With animations off the question is asked at once, as it always
        // was; with them on, it waits for the preview the drag has been
        // playing (`step_explorer_move_preview`) — at once if that is done.
        if !self.config.editor.animations {
            let (message, prompt_type, confirm) = *ask;
            self.start_confirm_prompt(message, prompt_type, confirm);
            return;
        }
        match self.explorer_move_preview.as_mut() {
            Some(p) if p.dest == dest && matches!(p.stage, MovePreviewStage::Dragging) => {
                p.stage = MovePreviewStage::Dropped(ask);
            }
            // An earlier drop is still playing out before its question: this
            // one does not take its place, or that move would never be asked.
            Some(p) if matches!(p.stage, MovePreviewStage::Dropped(_)) => {
                self.set_status_message(t!("explorer.move_cancelled").to_string());
                return;
            }
            _ => {
                let over = self.explorer_drag.as_ref().and_then(|d| d.over.clone());
                let now = self.time_source().now();
                self.explorer_move_preview = Some(ExplorerMovePreview::new(
                    dest.to_path_buf(),
                    sources,
                    over,
                    MovePreviewStage::Dropped(ask),
                    self.file_explorer().map(|e| e.tree()),
                    now,
                ));
            }
        }
        self.shell_description_stale = true;
        self.step_explorer_move_preview();
    }

    /// Move the explorer's move preview along: once a dropped one's name is
    /// across, ask the question it was holding; once that question is
    /// answered (either way) or replaced, let the preview go. True when it
    /// owes a frame.
    pub(crate) fn step_explorer_move_preview(&mut self) -> bool {
        let now = self.time_source().now();
        let prompt_open = self.active_window().prompt.is_some();
        let Some(preview) = self.explorer_move_preview.as_mut() else {
            return false;
        };
        match &preview.stage {
            // Every tick of the typing is a frame, as an animation's is.
            MovePreviewStage::Dragging => preview.clock.next_deadline(now).is_some(),
            MovePreviewStage::Dropped(_) => {
                if !preview.clock.finished(now) {
                    return true;
                }
                // Something else was opened while the move played out: it is
                // not replaced by a question the reader may no longer expect.
                // The move is let go, and said so.
                if prompt_open {
                    self.explorer_move_preview = None;
                    self.shell_description_stale = true;
                    self.set_status_message(t!("explorer.move_cancelled").to_string());
                    return true;
                }
                let MovePreviewStage::Dropped(ask) =
                    std::mem::replace(&mut preview.stage, MovePreviewStage::Asked)
                else {
                    unreachable!("matched above");
                };
                let (message, prompt_type, confirm) = *ask;
                self.start_confirm_prompt(message, prompt_type, confirm);
                true
            }
            MovePreviewStage::Asked => {
                let asking = self.active_window().prompt.as_ref().is_some_and(|p| {
                    matches!(p.prompt_type, PromptType::ConfirmExplorerMove { .. })
                });
                if asking {
                    return false;
                }
                self.explorer_move_preview = None;
                self.shell_description_stale = true;
                true
            }
        }
    }

    /// When the explorer's move preview next changes, for the loop to wake.
    pub(crate) fn explorer_move_preview_deadline(&self) -> Option<std::time::Instant> {
        let preview = self.explorer_move_preview.as_ref()?;
        if matches!(preview.stage, MovePreviewStage::Asked) {
            return None;
        }
        preview.clock.next_deadline(self.time_source().now())
    }

    /// Move entries a confirmed drop asked for, each to the full path paired
    /// with it.
    ///
    /// This is the clipboard's move path with the clipboard left out of it, so
    /// a drag gets the cross-device fallback, the buffer relocation and the
    /// reload of both directories for free.
    pub(super) fn perform_explorer_move(&mut self, pairs: Vec<(PathBuf, PathBuf)>) {
        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        // The same split paste makes: what can land untouched goes now, and a
        // collision asks, through the prompt paste already uses for it — the
        // one-entry question for one entry, so a drag is offered the same
        // "keep both" a paste is. The clipboard is not where any of this came
        // from and must come out of none of it.
        let (clashing, safe): (Vec<_>, Vec<_>) = pairs
            .into_iter()
            .partition(|(_, dst)| fs.exists(dst.as_host()));
        if clashing.is_empty() {
            self.relocate_entries(safe, Vec::new(), true);
            return;
        }
        if let ([(src, dst)], true) = (clashing.as_slice(), safe.is_empty()) {
            let (src, dst) = (src.clone(), dst.clone());
            self.confirm_paste_conflict(src, dst, true, false);
            return;
        }
        self.confirm_multi_paste_conflicts(safe, clashing, true, false);
    }

    /// Duplicate the selected file/directory in-place, naming the new copy
    /// using the same `name copy[.ext]` convention as Paste's auto-rename.
    ///
    /// Multi-selection duplicates each item independently; the project
    /// root is skipped (you can't duplicate the project root itself).
    pub fn file_explorer_duplicate(&mut self) {
        let Some(explorer) = self.file_explorer() else {
            return;
        };
        let root_id = explorer.tree().root_id();
        let selected_ids = explorer.effective_selection();
        let sources: Vec<PathBuf> = selected_ids
            .iter()
            .filter(|&&id| id != root_id)
            .filter_map(|&id| {
                explorer
                    .tree()
                    .get_node(id)
                    .map(|n| n.entry.path.clone().into_path_buf())
            })
            .collect();

        if sources.is_empty() {
            self.set_status_message(t!("explorer.cannot_duplicate_root").to_string());
            return;
        }

        // Resolve destination paths up front so we don't observe an
        // intermediate filesystem state for siblings duplicated in the
        // same parent directory.
        let mut ops: Vec<(PathBuf, PathBuf)> = Vec::with_capacity(sources.len());
        for src in &sources {
            let Some(parent) = src.parent() else {
                continue;
            };
            let Some(file_name) = src.file_name() else {
                continue;
            };
            let dst = unique_paste_name(
                &*self.authority().filesystem,
                parent,
                &file_name.to_string_lossy(),
            );
            ops.push((src.clone(), dst));
        }

        if ops.is_empty() {
            return;
        }

        let mut succeeded: Vec<(PathBuf, PathBuf)> = Vec::with_capacity(ops.len());
        let mut first_error: Option<std::io::Error> = None;
        for (src, dst) in ops {
            match self.paste_one_fs_op(&src, &dst, false) {
                PasteOpOutcome::Ok => succeeded.push((src, dst)),
                PasteOpOutcome::SourceRemovalFailed { .. } => {
                    // is_cut=false above; this variant is unreachable for copies.
                    unreachable!("paste_one_fs_op returned SourceRemovalFailed for a non-cut op");
                }
                PasteOpOutcome::Failed(e) => {
                    if first_error.is_none() {
                        first_error = Some(e);
                    }
                }
            }
        }

        if !succeeded.is_empty() {
            let (first_src, first_dst) = succeeded[0].clone();
            self.refresh_tree_after_paste(&first_src, &first_dst, false);
        }

        let msg = if let Some(e) = &first_error {
            t!("explorer.error_copying", error = e.to_string()).to_string()
        } else if succeeded.len() == 1 {
            let name = succeeded[0]
                .1
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_default();
            t!("explorer.duplicated", name = &name).to_string()
        } else {
            t!("explorer.duplicated_n", count = succeeded.len()).to_string()
        };
        self.set_status_message(msg);
        self.active_window_mut().key_context = KeyContext::FileExplorer;
    }

    /// Copy the selected node's path(s) to the clipboard.
    ///
    /// `relative=true` strips `working_dir` from each path when it is a
    /// prefix; otherwise the absolute path is used. Multiple selections
    /// are joined by newlines, in the same visible order shown by the
    /// tree, so the result is friendly for pasting into a shell or list.
    pub fn file_explorer_copy_path(&mut self, relative: bool) {
        let Some(explorer) = self.file_explorer() else {
            return;
        };
        let selected_ids = explorer.effective_selection();
        let paths: Vec<PathBuf> = selected_ids
            .iter()
            .filter_map(|&id| {
                explorer
                    .tree()
                    .get_node(id)
                    .map(|n| n.entry.path.clone().into_path_buf())
            })
            .collect();

        if paths.is_empty() {
            self.set_status_message(t!("clipboard.no_file_path").to_string());
            return;
        }

        let working_dir =
            crate::primitives::path_utils::strip_verbatim_prefix(self.working_dir()).into_owned();
        let rendered: Vec<String> = paths
            .iter()
            .map(|p| {
                // Tree nodes hold canonicalized paths, verbatim (`\\?\...`) on
                // Windows; strip the prefix for user-facing strings (#3296).
                let p = crate::primitives::path_utils::strip_verbatim_prefix(p);
                if relative {
                    p.strip_prefix(&working_dir)
                        .unwrap_or(p.as_ref())
                        .to_string_lossy()
                        .into_owned()
                } else {
                    p.to_string_lossy().into_owned()
                }
            })
            .collect();

        let joined = rendered.join("\n");
        self.clipboard.copy(joined.clone());

        let msg = if rendered.len() == 1 {
            t!("clipboard.copied_path", path = &rendered[0]).to_string()
        } else {
            t!("clipboard.copied_paths_n", count = rendered.len()).to_string()
        };
        self.set_status_message(msg);
    }
}

impl crate::app::window::Window {
    /// Build this window's file explorer, rooted at the window's own
    /// `root`. A `Window` has no access to any other project's path, so
    /// the explorer is correct-by-construction (issue #2056 defect #3):
    /// it spawns the tree build on the window's own runtime/bridge using
    /// `self.resources`. For remote mode, fall back to the remote home
    /// dir only when `root` doesn't exist on the remote filesystem.
    pub(crate) fn init_file_explorer(&mut self) {
        let is_remote = self
            .authority()
            .filesystem
            .remote_connection_info()
            .is_some();
        let root_exists = self
            .authority()
            .filesystem
            .is_dir(self.root.as_host())
            .unwrap_or(false);
        let root_path = if is_remote && !root_exists {
            match self.authority().filesystem.home_dir() {
                Ok(home) => home,
                Err(e) => {
                    tracing::error!("Failed to get remote home directory: {}", e);
                    self.set_status_message(format!("Failed to get remote home: {}", e));
                    return;
                }
            }
        } else {
            HostPathBuf::from_path_buf(self.root.clone())
        };

        let Some(runtime) = self.resources.tokio_runtime.clone() else {
            return;
        };
        let fs_manager = Arc::clone(&self.resources.fs_manager);
        let sender = self.bridge.sender();
        // Tag the result with *this* window so it lands here even if another
        // window is active by the time the async build finishes.
        let window_id = self.id;
        // Reserve the sidebar column for the duration of the (potentially slow,
        // e.g. remote-SSH) build. Without this the layout only allocates the
        // explorer once `file_explorer` is `Some`, so toggling it on a remote
        // workspace shows *nothing* until the round-trip completes — the user
        // sees a toggle that did nothing. The flag is cleared when the build
        // lands (`install_initialized_file_explorer`) or fails
        // (`FileExplorerInitFailed`). Mirrors `sync_file_explorer_to_active_file`.
        self.file_explorer_sync_in_progress = true;
        runtime.spawn(async move {
            match FileTree::new((root_path).into_path_buf(), fs_manager).await {
                Ok(mut tree) => {
                    let root_id = tree.root_id();
                    if let Err(e) = tree.expand_node(root_id).await {
                        tracing::warn!("Failed to expand root directory: {}", e);
                    }
                    let view = FileTreeView::new(tree);
                    // Receiver may have been dropped during shutdown.
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = sender.send(AsyncMessage::FileExplorerInitialized {
                        window: window_id,
                        view,
                    });
                }
                Err(e) => {
                    tracing::error!("Failed to initialize file explorer: {}", e);
                    // Release the reserved column so it doesn't stay blank
                    // forever on a build failure (mid-build connection drop,
                    // vanished dir). Narrow recovery: only this failure path.
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = sender.send(AsyncMessage::FileExplorerInitFailed { window: window_id });
                }
            }
        });
        self.set_status_message(t!("explorer.initializing").to_string());
    }

    /// Install a freshly-built file tree (from `init_file_explorer`) onto
    /// *this* window. The editor's async dispatch routes the result back to the
    /// requesting window and calls this — so a tree built for a backgrounded
    /// (e.g. previewed) window can never land on whatever window happens to be
    /// active, which previously clobbered the active window's explorer.
    pub(crate) fn install_initialized_file_explorer(
        &mut self,
        mut view: FileTreeView,
        defaults: FileExplorerViewDefaults,
    ) {
        let root_id = view.tree().root_id();
        if let Some(root_path) = view.tree().get_node(root_id).map(|n| n.entry.path.clone()) {
            crate::app::file_operations::load_gitignore_via_fs(
                self.authority().filesystem.as_ref(),
                &mut view,
                root_path.as_path(),
            );
            crate::app::file_operations::load_git_exclude_via_fs(
                self.authority().filesystem.as_ref(),
                &mut view,
                root_path.as_path(),
            );
        }
        // Pending session-restore values win; otherwise fall back to config so
        // the setting survives across sessions (fixes #569).
        let show_hidden = self
            .pending_file_explorer_show_hidden
            .take()
            .unwrap_or(defaults.show_hidden);
        view.ignore_patterns_mut().set_show_hidden(show_hidden);
        let show_gitignored = self
            .pending_file_explorer_show_gitignored
            .take()
            .unwrap_or(defaults.show_gitignored);
        view.ignore_patterns_mut()
            .set_show_gitignored(show_gitignored);
        // Not session-restorable: unlike `show_gitignored` (a runtime toggle),
        // this one only ever comes from config.
        view.ignore_patterns_mut()
            .set_respect_gitignore(defaults.respect_gitignore);
        let root = view.tree().root_path().to_path_buf();
        view.ignore_patterns_mut()
            .set_custom_patterns(&root, &defaults.custom_ignore_patterns);
        view.set_compact_directories(defaults.compact_directories);
        self.file_explorer = Some(view);
        // The initial build is done; release the column reservation set in
        // `init_file_explorer`. Clear it *before* the expand-to-path sync below
        // so that sync can re-acquire it (it early-returns if it's still set).
        self.file_explorer_sync_in_progress = false;
        // A follow request deferred while the build ran goes first: it names
        // the file the user was actually sent to, which the active buffer may
        // no longer be. It is re-gated on the way through (see
        // `resume_deferred_file_explorer_expand`).
        self.resume_deferred_file_explorer_expand();
        // Auto-expand to reveal the active file on first open (issue #1569),
        // but only when this window is actually showing the explorer. Skipped
        // when the replay above already claimed the tree — this reveal is
        // ungated, so running it on top would drag the selection off the file
        // the deferred request was sent to.
        if !self.file_explorer_sync_in_progress && self.file_explorer_visible {
            let _ = self.sync_file_explorer_to_active_file();
        }
    }

    /// Release the sidebar-column reservation after a failed initial build
    /// (see `init_file_explorer`). The explorer stays `None`, so the column
    /// collapses back to the editor rather than hanging blank forever.
    pub(crate) fn file_explorer_init_failed(&mut self) {
        self.file_explorer_sync_in_progress = false;
        // Nothing to retry against: there is no tree to expand.
        self.file_explorer_sync_deferred = None;
    }

    /// Install an async expand-to-path result onto *this* window (routed
    /// per-window for the same reason as `install_initialized_file_explorer`).
    pub(crate) fn install_expanded_file_explorer(&mut self, view: FileTreeView) {
        // A replay that would land exactly where this expand already did is
        // pure churn — and not free churn: replaying hands the tree straight
        // back out, so `self.file_explorer` returns to `None` and the sidebar
        // paints blank until the second expand lands. One frame locally; over
        // SSH the user watches it populate, blank, and populate again.
        if self.file_explorer_sync_deferred.as_deref()
            == view.get_selected_entry().map(|entry| entry.path.as_path())
        {
            self.file_explorer_sync_deferred = None;
        }
        self.file_explorer = Some(view);
        self.file_explorer_sync_in_progress = false;
        self.resume_deferred_file_explorer_expand();
    }

    /// Re-run the follow request that was deferred while an expand held the
    /// tree, if there was one.
    ///
    /// The deferred *path* is replayed rather than re-read from the active
    /// buffer: by the time an expand lands the active buffer is often no
    /// longer a file at all. A code tour, for instance, opens the step's
    /// file and then hands the keyboard straight back to its own panel — a
    /// pathless virtual buffer — so re-reading would silently find nothing
    /// to reveal (issue #2988).
    ///
    /// The replay goes back through [`Window::follow_path_in_explorer`]
    /// rather than straight to the spawn, because the conditions it was
    /// queued under can have gone false in the meantime: an expand takes
    /// seconds on a remote filesystem, and the user is free to take the
    /// keyboard into the tree while it runs. Re-checking there keeps those
    /// conditions at a single fork.
    fn resume_deferred_file_explorer_expand(&mut self) {
        let Some(target_path) = self.file_explorer_sync_deferred.take() else {
            return;
        };
        self.follow_path_in_explorer(target_path);
    }

    /// Shift focus back to the editor pane (away from the file explorer)
    /// and post a per-window "Editor focused" status message.
    pub fn focus_editor(&mut self) {
        self.key_context = KeyContext::Normal;
        self.set_status_message(t!("editor.focused").to_string());
    }

    /// Clear file-explorer state in priority order:
    ///   1. If a pending cut sits in the clipboard, just cancel it (so a
    ///      forgotten cut can't silently move a file on the next paste).
    ///   2. If the explorer has a multi-selection, clear it.
    ///   3. If the explorer's search input is active, clear the query.
    ///   4. Otherwise, transfer focus back to the editor.
    pub fn file_explorer_search_clear(&mut self) {
        if matches!(
            self.file_explorer_clipboard,
            Some(FileExplorerClipboard { is_cut: true, .. })
        ) {
            self.file_explorer_clipboard = None;
            self.set_status_message(t!("explorer.cut_cancelled").to_string());
            return;
        }
        let action = self.file_explorer.as_mut().map(|explorer| {
            if explorer.has_multi_selection() {
                explorer.clear_multi_selection();
                None
            } else if explorer.is_search_active() {
                explorer.search_clear();
                None
            } else {
                Some(())
            }
        });
        if let Some(Some(())) = action {
            self.focus_editor();
        }
    }

    /// Install (or replace) a namespace of plugin-supplied file-explorer
    /// decorations for this window. Paths outside the window root are
    /// dropped silently. Triggers a rebuild of the per-path decoration
    /// cache the renderer reads.
    pub fn handle_set_file_explorer_decorations(
        &mut self,
        namespace: String,
        decorations: Vec<crate::view::file_tree::FileExplorerDecoration>,
    ) {
        let root = self.root.clone();
        // One root for the whole batch: its canonical spelling is the same
        // answer for every path, and resolving it per path was two
        // `canonicalize` syscalls per decoration.
        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        let explorer_root = crate::app::ExplorerRoot::new(&*fs, &root);
        let normalized: Vec<crate::view::file_tree::FileExplorerDecoration> = decorations
            .into_iter()
            .filter_map(|mut decoration| {
                // A plugin's path is the *workspace's*, so the workspace's
                // filesystem says whether it is rooted and how to join it.
                let path = if fs.at(decoration.path.as_host()).is_absolute() {
                    std::mem::take(&mut decoration.path)
                } else {
                    fs.at(root.as_host())
                        .join_rel(&decoration.path.to_string_lossy())
                        .into_path_buf()
                };
                decoration.path = explorer_root.admit(&path)?;
                Some(decoration)
            })
            .collect();

        self.file_explorer_decorations.insert(namespace, normalized);
        self.rebuild_file_explorer_decoration_cache();
    }

    /// Drop a namespace of plugin-supplied decorations and rebuild the
    /// per-path cache without it.
    pub fn handle_clear_file_explorer_decorations(&mut self, namespace: &str) {
        self.file_explorer_decorations.remove(namespace);
        self.rebuild_file_explorer_decoration_cache();
    }

    /// Install (or replace) a namespace of plugin-supplied file-explorer slot
    /// overrides for this window. Any omitted slot fields continue to fall back
    /// to the editor's default compatibility providers.
    pub fn handle_set_file_explorer_slots(
        &mut self,
        namespace: String,
        slots: Vec<fresh_core::file_explorer::FileExplorerSlotEntry>,
    ) {
        let root = self.root.clone();
        // One root for the whole batch, as in the decoration handler above,
        // and the same filesystem answering for the plugin's paths.
        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        let explorer_root = crate::app::ExplorerRoot::new(&*fs, &root);
        let normalized: Vec<fresh_core::file_explorer::FileExplorerSlotEntry> = slots
            .into_iter()
            .filter_map(|mut slot| {
                let path = if fs.at(slot.path.as_host()).is_absolute() {
                    std::mem::take(&mut slot.path)
                } else {
                    fs.at(root.as_host())
                        .join_rel(&slot.path.to_string_lossy())
                        .into_path_buf()
                };
                slot.path = explorer_root.admit(&path)?;
                Some(slot)
            })
            .collect();

        self.file_explorer_slot_overrides
            .insert(namespace, normalized);
        self.rebuild_file_explorer_slot_override_cache();
    }

    /// Drop a namespace of plugin-supplied file-explorer slot overrides and
    /// rebuild the per-path cache without it.
    pub fn handle_clear_file_explorer_slots(&mut self, namespace: &str) {
        self.file_explorer_slot_overrides.remove(namespace);
        self.rebuild_file_explorer_slot_override_cache();
    }

    /// Recompute the `file_explorer_decoration_cache` from the current
    /// per-namespace decoration entries + the explorer's symlink
    /// mappings. Called after any decoration-mutating operation.
    pub fn rebuild_file_explorer_decoration_cache(&mut self) {
        let mut namespaces: Vec<_> = self.file_explorer_decorations.keys().cloned().collect();
        namespaces.sort();
        let decorations: Vec<_> = namespaces
            .into_iter()
            .flat_map(|namespace| {
                self.file_explorer_decorations
                    .get(&namespace)
                    .into_iter()
                    .flat_map(|entries| entries.iter().cloned())
            })
            .collect();

        let symlink_mappings = self
            .file_explorer
            .as_ref()
            .map(|fe| fe.collect_symlink_mappings(&*self.authority().filesystem))
            .unwrap_or_default();

        self.file_explorer_decoration_cache = std::rc::Rc::new(
            crate::view::file_tree::FileExplorerDecorationCache::rebuild(
                decorations,
                &self.root,
                &symlink_mappings,
            ),
        );
    }

    /// Recompute the `file_explorer_slot_override_cache` from the current
    /// per-namespace slot overrides + the explorer's symlink mappings.
    pub fn rebuild_file_explorer_slot_override_cache(&mut self) {
        let mut namespaces: Vec<_> = self.file_explorer_slot_overrides.keys().cloned().collect();
        namespaces.sort();
        let slots: Vec<_> = namespaces
            .into_iter()
            .flat_map(|namespace| {
                self.file_explorer_slot_overrides
                    .get(&namespace)
                    .into_iter()
                    .flat_map(|entries| entries.iter().cloned())
            })
            .collect();

        let symlink_mappings = self
            .file_explorer
            .as_ref()
            .map(|fe| fe.collect_symlink_mappings(&*self.authority().filesystem))
            .unwrap_or_default();

        self.file_explorer_slot_override_cache = std::rc::Rc::new(
            crate::view::file_tree::FileExplorerSlotOverrideCache::rebuild(
                slots,
                &self.root,
                &symlink_mappings,
            ),
        );
    }

    /// Read-only access to this window's file-explorer cut/copy clipboard.
    pub fn file_explorer_clipboard(&self) -> Option<&FileExplorerClipboard> {
        self.file_explorer_clipboard.as_ref()
    }

    /// Copy the file-explorer selection to this window's clipboard.
    pub fn file_explorer_copy(&mut self) {
        self.set_explorer_clipboard(false);
    }

    /// Cut the file-explorer selection to this window's clipboard.
    pub fn file_explorer_cut(&mut self) {
        self.set_explorer_clipboard(true);
    }

    /// Shared body of `file_explorer_copy` and `file_explorer_cut`: read
    /// the explorer's selection, derive the path list, and prime the
    /// window's clipboard slot with a `FileExplorerClipboard`. Posts a
    /// status message summarising what got stashed.
    fn set_explorer_clipboard(&mut self, is_cut: bool) {
        let Some(explorer) = self.file_explorer.as_ref() else {
            return;
        };
        let root_id = explorer.tree().root_id();
        let selected_ids = explorer.effective_selection();
        let paths: Vec<PathBuf> = selected_ids
            .iter()
            .filter(|&&id| id != root_id)
            .filter_map(|&id| {
                explorer
                    .tree()
                    .get_node(id)
                    .map(|n| n.entry.path.clone().into_path_buf())
            })
            .collect();
        if paths.is_empty() {
            let msg = if is_cut {
                t!("explorer.cannot_cut_root").to_string()
            } else {
                t!("explorer.cannot_copy_root").to_string()
            };
            self.set_status_message(msg);
            return;
        }
        let msg = if paths.len() == 1 {
            let name = paths[0]
                .file_name()
                .unwrap_or_default()
                .to_string_lossy()
                .to_string();
            if is_cut {
                t!("explorer.cut", name = &name).to_string()
            } else {
                t!("explorer.copied", name = &name).to_string()
            }
        } else {
            let count = paths.len();
            if is_cut {
                t!("explorer.cut_n", count = count).to_string()
            } else {
                t!("explorer.copied_n", count = count).to_string()
            }
        };
        self.file_explorer_clipboard = Some(FileExplorerClipboard { paths, is_cut });
        self.set_status_message(msg);
    }

    /// The single fork the tree-following conditions are enforced at.
    ///
    /// Everything that follows the user around the tree — the active-buffer
    /// change raised by [`Window::follow_file_explorer_to_active_file`], and
    /// the deferred requests replayed by
    /// [`Window::resume_deferred_file_explorer_expand`] — passes its
    /// conditions here rather than re-deriving them, so a replay cannot slip
    /// past a condition that has gone false since it was queued. An expand
    /// takes seconds on a remote filesystem, and every one of the conditions
    /// below is something the user can change while it runs: they can turn
    /// the setting off, hide the sidebar, or take the keyboard into the tree.
    /// The replay is therefore re-gated *here*, when it actually runs, not
    /// only when it was raised.
    ///
    /// The conditions, and why each one is a condition:
    ///
    /// - **`file_explorer.follow_active_buffer` is on.** Following is opt-in;
    ///   off by default.
    /// - **The sidebar is showing.** There is no tree to move a highlight on.
    /// - **The keyboard is not inside the tree.** The user is navigating it,
    ///   and yanking the selection to the editor's file under them would
    ///   fight their own cursor.
    /// - **The file is under the project root.** The tree is rooted there and
    ///   cannot reveal what it does not contain. Asked through
    ///   [`explorer_path_under_root`], which tolerates the separator and
    ///   extended-prefix spellings a path can arrive in.
    ///
    /// The explicit "show me where I am" reveal that opening or focusing the
    /// sidebar performs does *not* come through here — see
    /// [`Window::sync_file_explorer_to_active_file`]. That one is deliberate
    /// and runs regardless of the setting.
    fn follow_path_in_explorer(&mut self, target_path: PathBuf) {
        let fs = std::sync::Arc::clone(&self.authority().filesystem);
        if !self.config().file_explorer.follow_active_buffer
            || !self.file_explorer_visible
            || self.key_context == crate::input::keybindings::KeyContext::FileExplorer
            || !explorer_path_under_root(&*fs, &target_path, &self.root)
        {
            tracing::trace!(
                "follow_path_in_explorer: gate closed, not following {:?}",
                target_path
            );
            return;
        }

        self.expand_file_explorer_to_path(target_path);
    }

    /// Follow the active buffer's file in the tree, if following is on.
    ///
    /// Raised where "which file the user is looking at" changes — see
    /// [`Window::set_pane_buffer`]. Every condition, the setting included, is
    /// checked in [`Window::follow_path_in_explorer`]; this only supplies the
    /// path, and has none of its own to state beyond "the active buffer is a
    /// file at all".
    pub(crate) fn follow_file_explorer_to_active_file(&mut self) {
        let active_buf = self.active_buffer();
        let Some(file_path) = self
            .buffer_metadata
            .get(&active_buf)
            .and_then(|metadata| metadata.file_path())
            .cloned()
        else {
            return;
        };
        self.follow_path_in_explorer(file_path);
    }

    /// Expand this window's file-explorer tree to the active buffer's file,
    /// *ungated*: this is the explicit "show me where I am" reveal that
    /// opening or focusing the sidebar performs (issue #1569), so it runs
    /// even with the tree focused.
    ///
    /// No-op when the explorer isn't visible, the active buffer has no file
    /// behind it, or that file is outside the window's root.
    pub fn sync_file_explorer_to_active_file(&mut self) -> RevealOutcome {
        if !self.file_explorer_visible {
            return RevealOutcome::Hidden;
        }

        let active_buf = self.active_buffer();
        let Some(metadata) = self.buffer_metadata.get(&active_buf) else {
            return RevealOutcome::NoFile;
        };
        // An unnamed buffer is file-backed with an empty path: no file yet.
        let Some(file_path) = metadata.file_path().filter(|p| !p.as_os_str().is_empty()) else {
            return RevealOutcome::NoFile;
        };
        let target_path = file_path.clone();

        if !target_path.starts_with(&self.root) {
            return RevealOutcome::OutsideRoot(target_path);
        }

        self.expand_file_explorer_to_path(target_path);
        RevealOutcome::Revealed
    }

    /// The reveal a user asked for by opening or focusing the explorer, with
    /// the reason said out loud when the tree cannot move: an unnamed buffer
    /// has no file to find, and a file outside the project is not in the
    /// tree. Before this the tree sat on its root row and the status said
    /// only that the explorer was focused (sinelaw/fresh#3326, H).
    pub fn sync_file_explorer_to_active_file_with_feedback(&mut self) {
        match self.sync_file_explorer_to_active_file() {
            RevealOutcome::NoFile => {
                self.set_status_message(t!("explorer.nothing_to_reveal").to_string());
            }
            RevealOutcome::OutsideRoot(path) => {
                let name = path
                    .file_name()
                    .map(|n| n.to_string_lossy().into_owned())
                    .unwrap_or_else(|| path.display().to_string());
                self.set_status_message(t!("explorer.outside_project", name = name).to_string());
            }
            RevealOutcome::Revealed | RevealOutcome::Hidden => {}
        }
    }

    /// Spawn the async expand-to-path that reveals and selects `target_path`.
    ///
    /// While an earlier expand holds the tree the request is *deferred*, not
    /// dropped: whichever install lands next replays it (see
    /// [`Window::resume_deferred_file_explorer_expand`]). Dropping it outright
    /// meant any pair of opens fast enough to overlap left the tree parked on
    /// the first one forever, with nothing to retry it (issue #2988).
    fn expand_file_explorer_to_path(&mut self, target_path: PathBuf) {
        if !self.file_explorer_visible {
            tracing::trace!(
                "expand_file_explorer_to_path: sidebar hidden, dropping {:?}",
                target_path
            );
            return;
        }

        if self.file_explorer_sync_in_progress {
            tracing::trace!(
                "expand_file_explorer_to_path: expand in flight, deferring {:?}",
                target_path
            );
            self.file_explorer_sync_deferred = Some(target_path);
            return;
        }

        let Some(mut view) = self.file_explorer.take() else {
            tracing::trace!(
                "expand_file_explorer_to_path: no tree to expand, dropping {:?}",
                target_path
            );
            return;
        };
        tracing::trace!(
            "expand_file_explorer_to_path: taking file_explorer for async expand to {:?}",
            target_path
        );
        let runtime = self.resources.tokio_runtime.clone();
        let sender = self.resources.async_bridge.as_ref().map(|b| b.sender());
        let window_id = self.id;
        if let (Some(runtime), Some(sender)) = (runtime, sender) {
            // Mark sync as in progress so render knows to keep the layout
            self.file_explorer_sync_in_progress = true;

            runtime.spawn(async move {
                let _success = view.expand_and_select_file(&target_path).await;
                // Receiver may have been dropped during shutdown.
                #[allow(clippy::let_underscore_must_use)]
                let _ = sender.send(
                    crate::services::async_bridge::AsyncMessage::FileExplorerExpandedToPath {
                        window: window_id,
                        view,
                    },
                );
            });
        } else {
            // No async plumbing on this window (headless/unit contexts). The
            // tree goes back untouched; say so rather than losing the request
            // without a trace.
            tracing::trace!(
                "expand_file_explorer_to_path: no runtime/bridge, dropping {:?}",
                target_path
            );
            self.file_explorer = Some(view);
        }
    }
}

/// Generate a unique non-conflicting paste name in dst_dir for a file/dir named `name`.
/// Returns `dst_dir/name copy.ext`, `dst_dir/name copy 2.ext`, etc.
fn unique_paste_name(
    fs: &dyn crate::model::filesystem::FileSystem,
    dst_dir: &Path,
    name: &str,
) -> PathBuf {
    let (stem, ext) = split_stem_ext(name);
    let mut n = 1u32;
    loop {
        let candidate = if n == 1 {
            if ext.is_empty() {
                format!("{} copy", stem)
            } else {
                format!("{} copy.{}", stem, ext)
            }
        } else if ext.is_empty() {
            format!("{} copy {}", stem, n)
        } else {
            format!("{} copy {}.{}", stem, n, ext)
        };
        let path = fs
            .at(dst_dir.as_host())
            .join_name(std::ffi::OsStr::new(&candidate))
            .into_path_buf();
        if !fs.exists(path.as_host()) {
            return path;
        }
        n += 1;
        if n > 1000 {
            // Fallback: use a timestamp-based name to avoid an infinite loop
            return dst_dir.join(format!("{} copy {}", stem, timestamp_suffix()));
        }
    }
}

/// Truncate a filename to at most `max` Unicode chars for display in a minibuffer prompt.
pub(super) fn truncate_name_for_prompt(name: &str, max: usize) -> String {
    if name.chars().count() <= max {
        name.to_string()
    } else {
        let truncated: String = name.chars().take(max.saturating_sub(1)).collect();
        format!("{}\u{2026}", truncated)
    }
}

/// Build a short, comma-separated preview of file names for a bulk-operation
/// prompt — e.g. `'foo.rs', 'bar.rs', 'baz.rs'` or `'a.rs', 'b.rs', … (5 more)`.
/// Each individual name is truncated at 24 unicode chars to keep the
/// preview on one minibuffer row.
pub(super) fn format_path_preview_for_prompt(paths: &[PathBuf], max_shown: usize) -> String {
    let names: Vec<String> = paths
        .iter()
        .map(|p| {
            let raw = p
                .file_name()
                .map(|n| n.to_string_lossy().to_string())
                .unwrap_or_default();
            format!("'{}'", truncate_name_for_prompt(&raw, 24))
        })
        .collect();
    if names.len() <= max_shown {
        names.join(", ")
    } else {
        let shown = names[..max_shown].join(", ");
        let more = names.len() - max_shown;
        format!("{}, \u{2026} ({} more)", shown, more)
    }
}

fn split_stem_ext(name: &str) -> (&str, &str) {
    // Hidden files like ".gitignore" have no extension; treat the whole name as stem
    if let Some(dot_pos) = name.rfind('.') {
        if dot_pos > 0 {
            return (&name[..dot_pos], &name[dot_pos + 1..]);
        }
    }
    (name, "")
}

/// Whether two paths name the same entry on the filesystem in front of us.
///
/// By what the filesystem says, not by comparing the strings: a
/// case-insensitive or otherwise normalising filesystem answers `README.md`
/// and `readme.md` with one entry, and a rename between the two has to be
/// allowed through rather than read as a collision.
fn same_entry(fs: &dyn crate::model::filesystem::FileSystem, a: &Path, b: &Path) -> bool {
    match (fs.canonicalize(a.as_host()), fs.canonicalize(b.as_host())) {
        (Ok(a), Ok(b)) => a == b,
        // One of them does not resolve, so they are not the same thing. The
        // caller has already established that `b` exists, so this is a path
        // the filesystem will not answer for — treat it as somebody else's.
        _ => false,
    }
}

/// Whether a user-entered creation path stays relative to the selected
/// directory. `Path::is_absolute` is insufficient on Windows because a drive
/// prefix can replace the base path without being absolute (for example
/// `C:foo`), so reject both root and prefix components explicitly.
fn is_relative_creation_path(path: &Path) -> bool {
    !matches!(
        path.components().next(),
        Some(std::path::Component::RootDir | std::path::Component::Prefix(_))
    )
}

/// Check a not-yet-created target against the project root without creating
/// any of its missing parents first.
///
/// The lexical check catches `..` escaping through missing directories. The
/// canonical check resolves the deepest existing ancestor, catching paths
/// that leave the project through a symlink. Reattaching the missing tail is
/// safe because none of those components exist yet and therefore none can be
/// symlinks at the time of this check.
fn creation_path_is_within_project(
    fs: &dyn crate::model::filesystem::FileSystem,
    project_root: &Path,
    target: &Path,
) -> std::io::Result<bool> {
    let style = fs.style();
    let lexical_root = crate::app::normalize_path(style, project_root);
    let lexical_target = crate::app::normalize_path(style, target);
    // Under the project's own rules: `Path::starts_with` splits both paths on
    // the client's separator, so on a Windows client a remote
    // `/srv/proj/../etc/passwd` and the root `/srv/proj` were each a single
    // component and the lexical escape check could not see past them.
    if !fs
        .at(lexical_target.as_host())
        .starts_with(lexical_root.as_host())
    {
        return Ok(false);
    }

    let canonical_root = fs.canonicalize(project_root.as_host())?;
    let canonical_target = crate::app::path_utils::canonicalize_deepest_existing(fs, target)?;
    Ok(fs.at(&canonical_target).starts_with(&canonical_root))
}

#[cfg(test)]
mod creation_path_tests {
    use super::{creation_path_is_within_project, is_relative_creation_path};
    use crate::model::filesystem::StdFileSystem;
    use std::path::Path;

    #[test]
    fn nested_and_parent_relative_creation_paths_are_allowed() {
        assert!(is_relative_creation_path(Path::new(
            "src/components/app.rs"
        )));
        assert!(is_relative_creation_path(Path::new("../shared/app.rs")));
        assert!(is_relative_creation_path(Path::new("./app.rs")));
        assert!(is_relative_creation_path(Path::new("~/app.rs")));
        assert!(is_relative_creation_path(Path::new("$HOME/app.rs")));
    }

    #[test]
    fn rooted_creation_paths_are_rejected() {
        assert!(!is_relative_creation_path(Path::new("/tmp/app.rs")));

        #[cfg(windows)]
        {
            assert!(!is_relative_creation_path(Path::new(r"C:\tmp\app.rs")));
            assert!(!is_relative_creation_path(Path::new(r"C:app.rs")));
            assert!(!is_relative_creation_path(Path::new(r"\tmp\app.rs")));
        }
    }

    #[test]
    fn creation_path_cannot_escape_project_with_parent_components() {
        let project = tempfile::tempdir().unwrap();
        let fs = StdFileSystem;

        assert!(creation_path_is_within_project(
            &fs,
            project.path(),
            &project.path().join("src/../app.rs")
        )
        .unwrap());
        assert!(!creation_path_is_within_project(
            &fs,
            project.path(),
            &project.path().join("../escaped.rs")
        )
        .unwrap());
    }

    /// A canonicalize failure that does not mean "missing" must reach the
    /// caller. Folding it into the not-yet-created case would leave only the
    /// lexical check, which cannot see through symlinks.
    #[cfg(unix)]
    #[test]
    fn creation_path_check_propagates_non_missing_errors() {
        let project = tempfile::tempdir().unwrap();
        // A symlink pointing at itself resolves to ELOOP, not ENOENT.
        std::os::unix::fs::symlink("loop", project.path().join("loop")).unwrap();
        let fs = StdFileSystem;

        let error =
            creation_path_is_within_project(&fs, project.path(), &project.path().join("loop/a.rs"))
                .expect_err("a symlink loop must not be reported as a usable creation path");
        assert_ne!(error.kind(), std::io::ErrorKind::NotFound);
    }

    #[cfg(unix)]
    #[test]
    fn creation_path_cannot_escape_project_through_symlink() {
        let container = tempfile::tempdir().unwrap();
        let project = container.path().join("project");
        let outside = container.path().join("outside");
        std::fs::create_dir(&project).unwrap();
        std::fs::create_dir(&outside).unwrap();
        std::os::unix::fs::symlink(&outside, project.join("link")).unwrap();
        let fs = StdFileSystem;

        assert!(
            !creation_path_is_within_project(&fs, &project, &project.join("link/escaped.rs"))
                .unwrap()
        );
    }
}
