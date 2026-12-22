//! The editor content as the keyboard owner of last resort.
//!
//! The base surface had a pointer half, and both halves of it are in the
//! shell's tree now. The **tab-menu dismissal** — a right-click anywhere
//! clears the transient menus — is a capture-phase listener on the frame
//! (`shell::splits::tab_menu_guard`), which is where "anywhere" can mean it:
//! this walk only ever ran for the events the tree declined. The **wheel's
//! drop floor** — chrome owning no scrollable content drops the notch rather
//! than handing it to the focused pane (sinelaw/fresh#2969) — is the same
//! statement made by nothing claiming: every scrollable surface claims its own
//! wheel in the tree, and a notch nothing claimed simply ends.

use anyhow::Result as AnyhowResult;
use fresh_i18n::t;

use super::Editor;
use crate::input::keybindings::Action;

/// How often `window_interaction` may fire for the same window. The
/// Orchestrator dates workspaces by the day, so a half-minute is far finer
/// than anything reads it, and coarse enough that typing costs nothing.
const INTERACTION_HOOK_EVERY: std::time::Duration = std::time::Duration::from_secs(30);

/// Behavior owned by this component: the key pipeline's tail (moved
/// verbatim from `handle_key` — the editor content's own keyboard
/// handling, reached when every layer above has declined).
impl Editor {
    /// Tell plugins the user did something in the active window
    /// (`window_interaction`), at most once per window per
    /// [`INTERACTION_HOOK_EVERY`].
    pub(crate) fn note_window_interaction(&mut self) {
        let window = self.active_window_id();
        let now = self.time_source.now();
        if let Some((w, at)) = &self.last_interaction_hook {
            if *w == window && now.saturating_duration_since(*at) < INTERACTION_HOOK_EVERY {
                return;
            }
        }
        self.last_interaction_hook = Some((window.clone(), now));
        #[cfg(feature = "plugins")]
        self.plugin_manager.read().unwrap().run_hook(
            "window_interaction",
            fresh_core::hooks::HookArgs::WindowInteraction { window_id: window },
        );
    }

    /// Mode bindings, composite-buffer routing, then chord/keybinding
    /// resolution against the current context. The context is derived
    /// fresh from the layer stack here: a rung above may have
    /// dismissed a popup (completion returning `Ignored` closes it via
    /// deferred actions), and the old pipeline's post-modal recalc is
    /// exactly this.
    pub(crate) fn dispatch_base_key(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> AnyhowResult<()> {
        // In a buffer, only a key that changed it is the user *doing*
        // something there: moving the cursor or pressing Esc is reading, and
        // must not make a workspace look recent. (A terminal key is noted
        // where it is forwarded, below.)
        let before = self.active_edit_mark();
        let r = self.dispatch_base_key_inner(code, modifiers);
        let after = self.active_edit_mark();
        // The same buffer, a new version. A key that switched buffer or
        // window changed what is active, not what is in it.
        if before.0 == after.0 && before.1 != after.1 {
            self.note_window_interaction();
        }
        r
    }

    /// Which buffer of which window is active, and that buffer's version.
    fn active_edit_mark(&self) -> ((fresh_core::WindowId, fresh_core::BufferId), u64) {
        (
            (self.active_window_id(), self.active_buffer()),
            self.active_state().buffer.version(),
        )
    }

    fn dispatch_base_key_inner(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> AnyhowResult<()> {
        use crate::input::router;
        let key_event = crossterm::event::KeyEvent::new(code, modifiers);

        // **The unfocused-popup interception, first.** A merely-visible popup
        // holds no focus, so nothing in the tree is listening for it, and the
        // user's bound popup-cancel (default Esc) and popup-focus (default
        // Alt+T) are ordinary editor bindings that must still find it — which
        // makes this a rung of the keymap rather than a layer's dispatch. It
        // rode `chrome::Popups::on_layer_key` at `layer_rank::POPUP` only
        // because the ranked walk was the one place a rung could sit; the two
        // ranks between it and this one are off the walk now, so running it
        // here is the same order it always had.
        if let Some(r) = self.dispatch_popup_keys(&key_event) {
            return r.map(|_| ());
        }

        let context = self.get_key_context();

        // **The PTY is the leaf's.** The context is `Terminal` only when the
        // active pane's leaf — whose settled fact it is — holds the
        // keyboard, so a key that resolves here was routed to the terminal
        // by the tree; the forwarding checks the tree's own gate
        // (`Ui::raw_input`) and takes the key raw, save the bypass and UI
        // actions it lets through. A terminal parked in scroll-back is the
        // plain content (`Normal`), and a key that re-enters terminal mode
        // is answered there, by the same dispatch.
        if matches!(
            context,
            crate::input::keybindings::KeyContext::Terminal
                | crate::input::keybindings::KeyContext::Normal
        ) && self.dispatch_terminal_input(&key_event, &context).is_some()
        {
            // Every key a program in the terminal receives is input to it — an
            // agent's TUI is driven by arrows and Enter as much as by text.
            self.note_window_interaction();
            return Ok(());
        }

        // Only check buffer mode keybindings when the editor buffer has focus.
        // FileExplorer, Menu, Prompt, Popup contexts should not trigger mode bindings
        // (e.g. a plugin mode's Enter binding should not fire while the explorer is focused).
        //
        // CompositeBuffer is included so a composite buffer's plugin-defined
        // mode (e.g. the review-diff `diff-view` mode) can bind keys the core
        // composite handling leaves free — like Enter / Alt+O to open the file
        // under the cursor. Keys the mode does not bind fall through unchanged
        // to the composite router and the CompositeBuffer keymap below, so
        // built-in hunk navigation (n/p/]/[) and close (q) are unaffected.
        let should_check_mode_bindings = matches!(
            context,
            crate::input::keybindings::KeyContext::Normal
                | crate::input::keybindings::KeyContext::CompositeBuffer
        );

        if should_check_mode_bindings {
            if let Some(result) = self.dispatch_mode_bindings(&key_event, code, modifiers) {
                return result;
            }
        }

        // --- Composite buffer input routing ---
        // If the active buffer is a composite buffer (side-by-side diff),
        // route remaining composite-specific keys (scroll, pane switch, close)
        // through CompositeInputRouter before falling through to regular
        // keybinding resolution. Hunk navigation (n/p/]/[) is handled by the
        // Action system via CompositeBuffer context bindings.
        {
            let active_buf = self.active_buffer();
            let active_split = self.effective_active_split();
            if self.active_window().is_composite_buffer(active_buf) {
                if let Some(handled) =
                    self.try_route_composite_key(active_split, active_buf, &key_event)
                {
                    return handled;
                }
            }
        }

        // Resolve the key against the current context, chords first —
        // the decision is [`router::chord_or_key`]. An abandoned chord
        // prefix is cleared so it can't poison the next key.
        let disposition = {
            let keybindings = self.keybindings.read().unwrap();
            router::chord_or_key(
                &self.active_window().chord_state,
                &keybindings,
                &key_event,
                context.clone(),
            )
        };
        match disposition {
            router::ChordDisposition::Chord(action) => {
                // Complete chord match - execute action and clear chord state
                tracing::debug!("Complete chord match -> Action: {:?}", action);
                self.active_window_mut().chord_state.clear();
                self.handle_action(action)
            }
            router::ChordDisposition::Pending => {
                // Partial match - add to chord state and wait for more keys
                tracing::debug!("Partial chord match - waiting for next key");
                self.active_window_mut().chord_state.push((code, modifiers));
                Ok(())
            }
            router::ChordDisposition::Resolved(action) => {
                self.active_window_mut().chord_state.clear();
                tracing::trace!("Context: {:?} -> Action: {:?}", context, action);
                // Cancel pending LSP requests on user actions (except LSP
                // actions themselves) so stale completions don't show up
                // after the user has moved on.
                if router::cancels_pending_lsp(&action) {
                    self.active_window_mut().cancel_pending_lsp_requests();
                }
                // Keys the file browser ignores (its Alt+letter toggles) resolve
                // here in the Prompt context; the resulting prompt/file-browser
                // actions belong to the browser's state machine, not the generic
                // handler.
                if self.is_file_open_active() && self.handle_file_open_action(&action) {
                    return Ok(());
                }
                // All remaining actions delegate to handle_action.
                // Ctrl+H that took text away: said, the first time.
                let ctrl_h = (matches!(action, Action::DeleteWordBackward)
                    && code == crossterm::event::KeyCode::Char('h')
                    && modifiers == crossterm::event::KeyModifiers::CONTROL)
                    .then(|| self.active_state().buffer.len());
                self.handle_action(action)?;
                if ctrl_h.is_some_and(|len| self.active_state().buffer.len() < len) {
                    self.explain_ctrl_h();
                }
                Ok(())
            }
        }
    }

    /// Ctrl+H is the byte a terminal sends for Ctrl+Backspace (and PuTTY's
    /// for Backspace), so it deletes the word before the cursor and can't
    /// be Replace, as it is in other editors. A writer who presses it for
    /// Replace sees text go without a word: the first time in a session, a
    /// notice says what happened, with Undo and Replace in it. It doesn't
    /// take the keyboard.
    fn explain_ctrl_h(&mut self) {
        if std::mem::replace(&mut self.ctrl_h_explained, true) {
            return;
        }
        let with_key = |label: String, key: Option<String>| match key {
            Some(k) => format!("{label} ({k})"),
            None => label,
        };
        let rows = vec![
            (
                "undo".to_string(),
                with_key(
                    t!("menu.edit.undo").to_string(),
                    self.get_keybinding_for_action("undo"),
                ),
            ),
            (
                "replace".to_string(),
                with_key(
                    t!("menu.edit.replace").to_string(),
                    self.get_keybinding_for_action("replace"),
                ),
            ),
            (String::new(), t!("warning.dismiss").to_string()),
        ];
        let popup = self.action_popup(
            t!("notice.ctrl_h.title").to_string(),
            t!("notice.ctrl_h.message").to_string(),
            rows,
            crate::view::popup::PopupResolver::EditorAction,
            false,
            None,
        );
        self.global_popups.show(popup);
    }
}
