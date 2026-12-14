//! Active-buffer / active-split focus management.
//!
//! `set_active_buffer` and `focus_split` are the centralized methods
//! for switching what the user is looking at. The Window-side methods
//! own the per-window state mutation (split manager, view states, tab
//! list, terminal-mode toggles, focus history); the thin `impl Editor`
//! wrappers orchestrate the editor-scoped side-effects that can't yet
//! be expressed without an `Editor` reference (terminal-buffer sync,
//! file-explorer follow, plugin state snapshot, plugin hook).
//!
//! ## Pane-buffer invariant
//!
//! "Which buffer is displayed in leaf split S" is stored in two places
//! for historical reasons: `split_manager`'s tree (as the leaf node's
//! `buffer_id`) and `split_view_states[S]` (as `active_buffer` plus an
//! entry in `keyed_states`). These must agree — callers downstream
//! (notably `apply_event_to_active_buffer`) index one using the other
//! without re-validating.
//!
//! All writes to this fact MUST go through [`Window::set_pane_buffer`]
//! (or the higher-level wrappers `set_active_buffer` / `focus_split`
//! that call it). Raw `split_manager.set_split_buffer` /
//! `split_manager.set_active_buffer_id` calls updated only one side,
//! which caused issue #1620 (a `None.unwrap()` panic when clicking
//! after a buffer was closed from another split).

use super::window::Window;
use super::*;

/// Result of [`Window::focus_split`].
#[must_use]
pub(super) enum FocusSplitOutcome {
    /// Click was on a non-scrollable buffer-group panel, or the
    /// inner-leaf focus path completed without changing the active
    /// pane-buffer. No further work for Editor.
    Handled,
    /// "Same split, different buffer" — fall through to the full
    /// active-buffer orchestration (`Editor::set_active_buffer`) so
    /// the editor-wide plugin snapshot + hook fire.
    DelegateToActiveBuffer(BufferId),
}

impl Editor {
    /// Set the active buffer and trigger all necessary side effects.
    ///
    /// The per-window state mutation lives on
    /// [`Window::set_active_buffer`] (and the per-window terminal /
    /// file-explorer sync calls now nested inside it). This thin
    /// wrapper only adds the editor-wide plugin state snapshot
    /// refresh + the `buffer_activated` plugin hook.
    pub(super) fn set_active_buffer(&mut self, buffer_id: BufferId) {
        if !self.active_window_mut().set_active_buffer(buffer_id) {
            return;
        }
        // The Window body already synced the `terminal_mode` flag; finish
        // the restored-terminal transition (re-enable editing, drop the
        // stale screen tail, resize the PTY) that only the Editor level can.
        self.complete_terminal_mode_side_effects();
        // The snapshot refresh and the `buffer_activated` hook are the
        // announcer's (`app::focus_announcer`), which fires them off the
        // change it observes rather than off this call.
        self.announce_focus();
    }

    /// Focus a split and its buffer, handling all side effects including
    /// terminal mode. Window-side body in [`Window::focus_split`].
    pub(super) fn focus_split(&mut self, split_id: LeafId, buffer_id: BufferId) {
        match self.active_window_mut().focus_split(split_id, buffer_id) {
            FocusSplitOutcome::Handled => {
                // Window body synced the flag; finish any restored-terminal
                // transition.
                self.complete_terminal_mode_side_effects();
            }
            FocusSplitOutcome::DelegateToActiveBuffer(target) => {
                self.set_active_buffer(target);
            }
        }
    }

    /// Focus `pane` on `target` — the one fork that turns a tab into focus.
    ///
    /// A group's tab is activated through the split manager and a buffer's
    /// through the buffer-focus path, and that split is written out by hand
    /// wherever a tab is activated. Each copy is a chance for one arm to owe
    /// something the other does not: the key-context sync was missing from
    /// the group arm at five of seven sites, which is how typing into a
    /// comparison could end up in a shell.
    ///
    /// Two callers that activate a tab still do their own dispatch —
    /// `cycle_tab` and the previous-tab handler — because their buffer arm
    /// calls `set_active_buffer` directly, which deliberately skips
    /// `focus_split`'s swallow of a non-scrollable buffer. Routing them
    /// through here would change that, so they stay as they are.
    pub(crate) fn focus_tab(&mut self, pane: LeafId, target: crate::view::split::TabTarget) {
        use crate::view::split::TabTarget;
        match target {
            // Both arms leave the key context in line with what the pane
            // shows: the buffer arm inside `focus_split`, the group arm
            // inside `activate_group_tab`.
            TabTarget::Group(group_leaf) => self.activate_group_tab(pane, group_leaf),
            TabTarget::Buffer(buffer_id) => self.focus_split(pane, buffer_id),
        }
    }

    /// Focus `split_id` as it stands: make it the active pane without
    /// changing which tab it shows. `false` when there was no tab to focus.
    ///
    /// For the callers that mean "work in this pane" — the `+` menu's new
    /// file or terminal, a plugin's `focusSplit`, the pane left behind by a
    /// closed split — rather than "switch to this buffer". They used to name
    /// the pane's buffer from the split tree, which is the pane's
    /// housekeeping buffer and not what the pane displays while it shows a
    /// buffer group: in a `fresh --diff` comparison it is a file the group
    /// borrowed without a tab, and focusing *it* gives it one. That left a
    /// stray file tab beside the comparison, whose close took the comparison
    /// down with it (issues #3688, #3960).
    ///
    /// [`Window::shown_tab`] answers for both cases — a group-showing pane
    /// answers with its group — so route the focus through that.
    pub(crate) fn focus_split_active_tab(&mut self, split_id: LeafId) -> bool {
        use crate::view::split::TabTarget;
        let Some((mgr, vs_map)) = self.active_window().buffers.splits() else {
            return false;
        };
        let target = vs_map
            .get(&split_id)
            .map(|vs| vs.active_target())
            // A pane with no view state has no tab to preserve; the split
            // tree's own answer is all there is, as `tab_strips` also falls
            // back to for a strip it has to draw.
            .or_else(|| mgr.buffer_for_split(split_id).map(TabTarget::Buffer));
        match target {
            Some(target) => {
                self.focus_tab(split_id, target);
                true
            }
            None => false,
        }
    }

    /// Restore `terminal_mode`/`key_context` after a focus change that bypassed
    /// [`Editor::set_active_buffer`] (split focus/nav, split-collapse on close,
    /// opening a terminal split). The single restore authority: a terminal
    /// resumes the mode it had when it lost focus. Issue #2485.
    pub(crate) fn sync_terminal_mode_to_active_buffer(&mut self) {
        self.active_window_mut().sync_terminal_mode_flags();
        self.complete_terminal_mode_side_effects();
    }

    /// Finish entering live mode for a terminal that loaded with editing
    /// disabled (restored / read-only): only [`Editor::enter_terminal_mode`]
    /// can re-enable editing, truncate the stale screen tail, and resize the
    /// PTY. No-op otherwise.
    pub(super) fn complete_terminal_mode_side_effects(&mut self) {
        if self.active_window().focused_terminal_live()
            && self.active_window().is_editing_disabled()
        {
            self.enter_terminal_mode();
        }
    }
}

impl Window {
    /// Window-side body of `set_active_buffer`. Mutates per-window state
    /// (focus loss, prompt cancel, split manager, view-state, terminal
    /// mode toggle, tab visibility, and the dependent terminal-sync /
    /// file-explorer-follow per-window side effects).
    ///
    /// Returns `true` when the active buffer actually changed (so the
    /// caller fires the editor-wide plugin snapshot + hook), `false`
    /// if the requested buffer was already active.
    pub(super) fn set_active_buffer(&mut self, buffer_id: BufferId) -> bool {
        // Nothing to do when the pane is already on the buffer's tab. A
        // pane on a group's own tab is not, even when the group's focused
        // panel is on the buffer (a file a panel borrowed): switching to the
        // buffer's own tab leaves the group.
        let active = {
            let (mgr, vs) = self.splits();
            vs.get(&mgr.active_split()).map(|v| v.active_target())
        };
        if active == Some(crate::view::split::TabTarget::Buffer(buffer_id)) {
            return false;
        }

        // Dismiss transient popups and clear hover state when switching buffers
        self.on_editor_focus_lost();

        // Cancel search/replace prompts when switching buffers
        // (they are buffer-specific and don't make sense across buffers)
        self.cancel_search_prompt_if_active();

        // Capture the previous focus target BEFORE set_pane_buffer runs,
        // so the LRU records the right thing.
        let (mgr, vs) = self.splits();
        let active_split = mgr.active_split();
        let previous_target = vs.get(&active_split).map(|vs| vs.active_target());

        // Atomic pane-buffer update: tree + SVS in lockstep.
        self.set_pane_buffer(active_split, buffer_id);

        if let Some(view_state) = self.split_view_states_mut().get_mut(&active_split) {
            view_state.add_buffer(buffer_id);
            view_state.show_buffer(buffer_id);
            if let Some(previous_target) = previous_target {
                view_state.push_focus(previous_target);
            }
        }

        self.sync_terminal_mode_flags();

        // Window resize events only resize terminals that are currently the
        // active tab in their split (see `resize_visible_terminals`). A
        // terminal hidden behind another tab when the host was resized never
        // sees the new size, so its PTY child keeps reporting stale
        // dimensions when the user switches back. Re-running the visible
        // resize here picks up the now-revealed terminal. Issue #1795.
        if self.is_terminal_buffer(buffer_id) {
            self.resize_visible_terminals();
        }

        // Ensure the newly active tab is visible. No width is needed and none
        // is right: the strip is a window and it knows its own.
        self.reveal_active_tab(active_split);

        true
    }

    /// Project the `key_context` Terminal↔Normal edge from the per-split
    /// live↔scrollback source of truth for the *focused* split. The one place
    /// the key context follows focus — every focus path routes through it, so
    /// none can leave a re-focused terminal in the wrong context (issue #2485).
    /// The Editor-level finish for entering live mode is
    /// [`Editor::complete_terminal_mode_side_effects`].
    ///
    /// Owns only the Terminal↔Normal edge: while another surface holds focus
    /// (file explorer, prompt, popup) `key_context` is one of their values, so
    /// the guard below leaves it untouched.
    pub(super) fn sync_terminal_mode_flags(&mut self) {
        use crate::input::keybindings::KeyContext;
        if !matches!(self.key_context, KeyContext::Normal | KeyContext::Terminal) {
            return;
        }
        let active = self.active_buffer();
        let leaf = self.effective_active_split();
        if self.is_terminal_buffer(active) {
            if self.split_terminal_scrollback(leaf, active) {
                // Refresh the file-backed scrollback view (also marks the
                // buffer read-only) before keys stop routing to the PTY.
                self.sync_terminal_to_buffer(active);
                self.key_context = KeyContext::Normal;
            } else {
                self.key_context = KeyContext::Terminal;
            }
        } else if self.key_context == KeyContext::Terminal {
            self.key_context = KeyContext::Normal;
        }
    }

    /// Window-side body of `focus_split`. Returns a [`FocusSplitOutcome`]
    /// indicating whether the caller should fall through to the full
    /// active-buffer orchestration (for the "same split, different
    /// buffer" branch which needs the deferred Editor side-effects).
    pub(super) fn focus_split(
        &mut self,
        split_id: LeafId,
        buffer_id: BufferId,
    ) -> FocusSplitOutcome {
        // Fixed buffer-group panels (toolbars, headers, footers) aren't focus
        // targets: focusing them would route keyboard input at an invisible
        // cursor. Plugins can still detect clicks via the mouse_click hook,
        // which fires in the click handlers before reaching here. Scrollable
        // panels still receive focus even with a hidden cursor.
        //
        // A non-scrollable *widget* panel (one that owns its own scroll
        // window, e.g. Search & Replace) is still an interactive focus
        // target — it needs keyboard focus for navigation — so it is
        // exempt from this swallow.
        let is_interactive_widget_panel = self
            .buffers
            .get(&buffer_id)
            .map(|s| s.interactive_widget_panel)
            .unwrap_or(false);
        if self.is_non_scrollable_buffer(buffer_id) && !is_interactive_widget_panel {
            return FocusSplitOutcome::Handled;
        }

        // Clicking a buffer pane (e.g. a tab) explicitly moves focus to
        // the editor. If the key context was still on the file explorer
        // (because the user's previous click landed there), reset it so
        // subsequent keystrokes target the buffer. The terminal branch
        // below can still upgrade to KeyContext::Terminal when needed.
        // Issue #1540.
        if self.key_context == crate::input::keybindings::KeyContext::FileExplorer {
            self.key_context = crate::input::keybindings::KeyContext::Normal;
        }

        let previous_split = self.splits().0.active_split();
        let previous_buffer = self.active_buffer(); // Get BEFORE changing split
        let split_changed = previous_split != split_id;

        // Preview is anchored to the split it was opened in. Moving focus to
        // a different split commits the preview — walking away is commitment.
        if split_changed {
            self.promote_preview_if_not_in_split(split_id);
        }

        // If `split_id` is not in the main split tree, it must be an inner
        // leaf of a Grouped subtree stashed in `grouped_subtrees`. For those
        // we don't change `split_manager.active_split` (the group's host
        // split remains active). Instead, find the host split and update
        // its shown group's focused panel so `active_buffer()` routes to
        // the clicked inner panel buffer.
        let in_main_tree = self.splits().0.root().leaf_split_ids().contains(&split_id);
        if !in_main_tree {
            // Find which group contains this inner leaf.
            let group_leaf_id = self
                .grouped_subtrees
                .iter()
                .find(|(_, node)| {
                    if let crate::view::split::SplitNode::Grouped { layout, .. } = node {
                        layout.find(split_id.into()).is_some()
                    } else {
                        false
                    }
                })
                .map(|(group_leaf_id, _)| *group_leaf_id);
            let host_split = group_leaf_id.and_then(|group_leaf_id| {
                // Find the split whose open_buffers has this group tab.
                self.splits()
                    .1
                    .iter()
                    .find(|(_, vs)| vs.has_group(group_leaf_id))
                    .map(|(sid, _)| (*sid, group_leaf_id))
            });

            if let Some((host, group_leaf_id)) = host_split {
                self.split_manager_mut().set_active_split(host);
                // Remembered as well as shown, so a tab-away/back round trip
                // comes back to the panel this click focused.
                self.show_group_panel(host, group_leaf_id, split_id);
                if let Some(inner_vs) = self.split_view_states_mut().get_mut(&split_id) {
                    inner_vs.set_buffer_tab(buffer_id);
                }
                self.key_context = crate::input::keybindings::KeyContext::Normal;
                return FocusSplitOutcome::Handled;
            }
            // Fall through: we couldn't find the group; the original path
            // will set_active_split which will fail silently.
        }

        if split_changed {
            // The tab this split was showing before we point it at
            // `buffer_id`. Captured before `set_pane_buffer` overwrites it,
            // and read from *this* split rather than from the editor-wide
            // active buffer: `focus_history` is a per-split tab LRU, and
            // `previous_buffer` belongs to the split we are leaving. Pushing
            // that instead made a buffer that was never a tab here the top
            // LRU candidate, so the next close in this split adopted it —
            // which is how closing a file the code tour opened pulled the
            // dock's tour panel up into the editor split.
            let previous_target = self.splits().1.get(&split_id).map(|vs| vs.active_target());

            // Update split manager to focus this split
            self.split_manager_mut().set_active_split(split_id);

            // Atomic pane-buffer update: tree + SVS in lockstep. Replaces
            // the previous pair of split_manager.set_active_buffer_id +
            // view_state.set_buffer_tab that could desync if either leg
            // silently no-op'd (issue #1620).
            self.set_pane_buffer(split_id, buffer_id);

            // Bring terminal mode in line with the now-active buffer and its
            // remembered live/scrollback mode — the single flag authority.
            self.sync_terminal_mode_flags();

            // Handle buffer change side effects
            if previous_buffer != buffer_id {
                self.position_history.commit_pending_movement();
                if let Some(view_state) = self.split_view_states_mut().get_mut(&split_id) {
                    view_state.add_buffer(buffer_id);
                    if let Some(previous_target) = previous_target {
                        if previous_target != crate::view::split::TabTarget::Buffer(buffer_id) {
                            view_state.push_focus(previous_target);
                        }
                    }
                }
                // Note: We don't sync file explorer here to avoid flicker during split focus changes.
                // File explorer syncs when explicitly focused via focus_file_explorer().
            }
            FocusSplitOutcome::Handled
        } else {
            // Same split, different buffer (tab switch) — defer to the
            // full set_active_buffer orchestration so the deferred deps
            // (terminal sync, file-explorer follow, plugin snapshot/hook)
            // run.
            FocusSplitOutcome::DelegateToActiveBuffer(buffer_id)
        }
    }
}
