//! Editor-side input orchestration: the imperative shell of key handling.
//!
//! The layering here is deliberate. `Editor` is the *high level*: it owns
//! the pipeline order and applies effects, but the decisions — what a key
//! resolves to, which reading of a chord wins, what a keystroke aimed at
//! a widget panel means — live in Editor-free lower layers and never see
//! this struct:
//!
//!   - [`crate::input::router`] — pure decision functions over narrow
//!     views (this module builds the views and executes the outcomes);
//!   - [`crate::input::keybindings::KeybindingResolver`] — chord and
//!     binding resolution;
//!   - `app/overlay.rs` — the overlay `Layer` stack and its pure
//!     precedence functions.
//!
//! Executing a resolved [`Action`] is the editor's own high-level
//! behaviour and lives in `app/action_dispatch.rs`.

use super::panel_host::PanelHost as _;
use super::*;
use crate::input::router;
use anyhow::Result as AnyhowResult;
use fresh_i18n::t;

impl Editor {
    /// Dispatch a text-input mode's typed character to its plugin
    /// through the typed fast lane (`PluginRequest::ModeTextInput`) —
    /// same ordered queue as every other dispatched plugin action, so
    /// the mode's own bindings (Backspace, Space, …) and plain
    /// characters cannot reorder. Replaces the legacy
    /// `PluginAction("mode_text_input@<mode>:<char>")` string encoding.
    pub(crate) fn dispatch_mode_text_input(&mut self, mode: Option<&str>, ch: char) {
        #[cfg(feature = "plugins")]
        {
            let text = ch.to_string();
            let result = self
                .plugin_manager
                .read()
                .unwrap()
                .mode_text_input_async(mode, &text);
            match result {
                Some(Ok(receiver)) => {
                    // Same pending-action bookkeeping as the
                    // `Action::PluginAction` arm; the label is for
                    // logging only.
                    let label = match mode {
                        Some(m) => format!("mode_text_input@{}", m),
                        None => "mode_text_input".to_string(),
                    };
                    self.pending_plugin_actions.push((label, receiver));
                }
                Some(Err(e)) => {
                    self.set_status_message(
                        t!("view.plugin_error", error = e.to_string()).to_string(),
                    );
                    tracing::error!("mode text-input dispatch error: {}", e);
                }
                None => {
                    self.set_status_message(t!("status.plugin_manager_unavailable").to_string());
                }
            }
        }
        #[cfg(not(feature = "plugins"))]
        {
            let _ = (mode, ch);
        }
    }

    /// If a plugin is awaiting the next keypress (via
    /// `editor.getNextKey()`), resolve the front-most pending
    /// callback with this key and return `true` so the caller can
    /// short-circuit further dispatch. The key is consumed by the
    /// resolution; mode bindings and editor actions do not see it.
    ///
    /// If no callback is pending but the plugin has declared key
    /// capture active (`editor.beginKeyCapture()`), buffer the key
    /// instead of dispatching it. The next `AwaitNextKey` will pop
    /// from the buffer immediately. This closes the race between
    /// fast typing/paste and the plugin re-arming `getNextKey`
    /// between iterations.
    pub(super) fn try_resolve_next_key_callback(
        &mut self,
        key_event: &crossterm::event::KeyEvent,
    ) -> bool {
        let payload = router::key_event_to_payload(key_event);
        let chord = router::next_key_chord(&payload);
        let claimed = self.deliver_next_key(payload);
        if claimed {
            // The key goes to the plugin, not through `handle_action`, so a
            // macro being recorded would otherwise lose it, and replaying the
            // handler would leave it waiting for a key that never comes.
            self.record_macro_action(&Action::PluginNextKey(chord));
        }
        claimed
    }

    /// Hand `payload` to a plugin waiting on `editor.getNextKey()`, or buffer
    /// it while the plugin holds key capture. Returns whether it was claimed.
    pub(crate) fn deliver_next_key(&mut self, payload: fresh_core::api::KeyEventPayload) -> bool {
        use super::window::NextKeyClaim;
        // The queue/buffer state lives on the Window; the editor only
        // supplies the payload and performs the plugin resolution.
        match self.active_window_mut().claim_next_key(payload) {
            NextKeyClaim::Resolve(callback_id, payload) => {
                let json = serde_json::to_string(&payload).unwrap_or_else(|_| "null".to_string());
                self.plugin_manager
                    .read()
                    .unwrap()
                    .resolve_callback(callback_id, json);
                true
            }
            NextKeyClaim::Buffered => true,
            NextKeyClaim::NotClaimed => false,
        }
    }

    /// Handle a key press that a terminal reported, resolving which of its two
    /// readings the keymap should see.
    ///
    /// A chord is both a physical key plus modifiers (`Ctrl+Shift+7`) and the
    /// character that key types (`&` on a US layout, `/` on a German one). The
    /// parser reports both when they disagree — see
    /// [`fresh_input_parser::KeyPress`] — because neither is right on its own:
    /// binding the physical chord leaves a German user's `Ctrl+/` firing
    /// `set_bookmark` (sinelaw/fresh#2933), and binding the typed character
    /// breaks every US `Ctrl+Shift+<digit>`.
    ///
    /// **The keymap decides.** The layout reading is tried first and used only
    /// if something is actually bound to it; otherwise the physical chord is
    /// handled exactly as before. So a US layout is unaffected — nothing binds
    /// `ctrl+&`, so `Ctrl+Shift+7` still reaches `set_bookmark` — while a German
    /// layout resolves the same keystroke to `ctrl+/`.
    ///
    /// One chord can only mean one thing, so this is a precedence, not a
    /// merge: where a keymap binds both readings, the layout one wins and the
    /// physical chord is unreachable from that key. A user who wants the other
    /// way round rebinds it.
    pub fn handle_key_press(&mut self, press: fresh_input_parser::KeyPress) -> AnyhowResult<()> {
        // A key behind a plugin's still-running modal handler waits for it,
        // whole: which reading wins depends on the mode the handler sets.
        #[cfg(feature = "plugins")]
        if !self.macro_replay_parked()
            && self.hold_key_for_plugin(crate::app::plugin_key_hold::HeldKey::Press(press))
        {
            return Ok(());
        }
        // The decision is the router's ([`router::layout_reading`]); this
        // shell only supplies the keymap and the current context.
        let context = self.get_key_context();
        let layout = self
            .keybindings
            .read()
            .ok()
            .and_then(|kb| router::layout_reading(&press, &kb, context.clone()));
        let (code, modifiers) = layout.unwrap_or((press.code, press.modifiers));
        // An unbound Ctrl+J is Enter outside the terminal — see
        // [`router::ctrl_j_reading`]. The modes it asks about are those the
        // focused surface resolves keys against.
        let modes = self.focused_modes();
        let modes: Vec<&str> = modes.iter().map(String::as_str).collect();
        let chord_pending = !self.active_window().chord_state.is_empty();
        let (code, modifiers) = self
            .keybindings
            .read()
            .ok()
            .and_then(|kb| {
                router::ctrl_j_reading(code, modifiers, &kb, &context, chord_pending, &modes)
            })
            .unwrap_or((code, modifiers));
        self.handle_key(code, modifiers)
    }

    /// Handle a key event and return whether it was handled
    /// This is the central key handling logic used by both main.rs and tests
    pub fn handle_key(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> AnyhowResult<()> {
        // A key that arrives while a macro replay waits on a plugin step is
        // held until the replay ends: run now, it would land between the
        // macro's steps (and inside its undo group).
        #[cfg(feature = "plugins")]
        if self.macro_replay_parked() {
            self.deferred_replay_input
                .push_back(crate::app::macro_actions::DeferredInput::Key(
                    code, modifiers,
                ));
            return Ok(());
        }

        // A key that arrives while a plugin's modal handler is still running
        // waits for it, so it is read in the mode the handler switches to
        // (sinelaw/fresh#3796; see `plugin_key_hold`).
        #[cfg(feature = "plugins")]
        if self.hold_key_for_plugin(crate::app::plugin_key_hold::HeldKey::Key(code, modifiers)) {
            return Ok(());
        }

        // **Input is never routed over a tree older than the facts it routes
        // over.** Every read below that asks the tree where the keyboard is
        // — the PTY gate, the key context, the unfocused-popup guard — reads
        // a tree laid out from the facts as they stand; and a key may change
        // any of them, so the description is stale once it has been handled,
        // and the next reader lays it out again.
        self.mark_plugin_snapshot_dirty();
        self.lay_out_shell_if_stale();
        #[cfg(feature = "plugins")]
        let outer_dispatch = std::mem::replace(&mut self.dispatching_key, true);
        let r = self.handle_key_routed(code, modifiers);
        #[cfg(feature = "plugins")]
        {
            self.dispatching_key = outer_dispatch;
        }
        self.shell_description_stale = true;
        r
    }

    fn handle_key_routed(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> AnyhowResult<()> {
        let _t_total = std::time::Instant::now();

        // Any keystroke may change routing-relevant UI state (open/close a
        // popup, move focus, toggle a mode), so advance the coarse UI
        // generation up front. Bumping on ENTRY (not exit) still lets the
        // chrome-tree reads *within* this keystroke share one rebuild — the

        tracing::trace!(
            "Editor.handle_key: code={:?}, modifiers={:?}",
            code,
            modifiers
        );

        // The keyboard is driving now, so pointer feedback stops: a hover
        // band left under an idle pointer competes with the selection the
        // keys are moving, and reads as a second one. The next pointer move
        // re-establishes it (`fresh_ui::Ui::clear_hover`).
        if let Some(mut ui) = self.shell_ui.take() {
            let cleared = ui.clear_hover();
            self.shell_ui = Some(ui);
            if cleared {
                self.apply_settled_shell_messages();
            }
        }

        // Create key event for dispatch methods
        let key_event = crossterm::event::KeyEvent::new(code, modifiers);

        // Diagnostic for the "dock visible, buffer won't accept keys" wedge
        // (#2234, item 4): while the dock is mounted, record its host-side focus
        // plus the active window's key context for *every* key, before any
        // routing. If a repro shows `dock_focused=true` for keys the user aimed
        // at the buffer, the dock is swallowing them (its
        // `view::shell::panel::keys_layer`, whose applier runs
        // `dispatch_floating_widget_key`) — a
        // host-focus / plugin-`dockBlurred` desync; if `dock_focused=false`,
        // the keys reached the window and the issue is in key-context routing.
        if let Some(focused) = self.dock.as_ref().map(|d| d.focused) {
            tracing::debug!(
                target: "fresh::dock",
                ?code,
                dock_focused = focused,
                key_context = ?self.active_window().key_context,
                active_window = ?self.active_window_id(),
                "handle_key: dock mounted (routing diagnostic)"
            );
        }

        self.end_dock_passed_key();

        // Event debug dialog intercepts ALL key events before any other processing.
        // This must be checked here (not just in main.rs/gui) so it works in
        // client/server mode where handle_key is called directly.
        if self.active_window().is_event_debug_active() {
            self.active_window_mut()
                .handle_event_debug_input(&key_event);
            return Ok(());
        }

        // The terminal's raw input is no pre-band stage: a live terminal's
        // pane leaf holds the keyboard and claims its keys like any pane's,
        // and the base dispatcher forwards them to the PTY in the
        // `Terminal` context the leaf names (`chrome::base`). A key that a
        // panel, a prompt or a popup holds never reaches it.

        // If a plugin is awaiting the next keypress (`editor.getNextKey()`),
        // hand this key to the front-most pending callback and consume it.
        // This must run before any other dispatch so the awaiting plugin —
        // typically running a short input loop (flash labels, vi
        // find-char/replace-char) — can drive its own state machine
        // without binding every printable key in `defineMode`.
        if self.try_resolve_next_key_callback(&key_event) {
            return Ok(());
        }

        // Release a scroll's hold so the cursor becomes visible after the key
        // press (scroll actions will set it again if needed); a row hold the
        // pointer left stays until the cursor moves (see
        // `Viewport::release_hold_for_key`). Use the *effective*
        // active split so this clears the flag on a focused buffer-group
        // panel's own view state, not the group host's — without this, a
        // scroll action in the panel (mouse scrollbar click, plugin
        // scrollBufferToLine, etc.) sets `skip_ensure_visible` on the panel
        // and subsequent key presses never clear it, so cursor motion stops
        // scrolling the viewport.
        //
        // A bare modifier press (kitty "report all keys" sends Shift, Ctrl,
        // Alt and Super on their own) is not a keystroke the editor acts on:
        // it only precedes the chord that is. Clearing the flag for it
        // snapped a wheel-scrolled view back to the cursor the moment the
        // user reached for Ctrl (issue #3324).
        let is_bare_modifier = matches!(code, crossterm::event::KeyCode::Modifier(_));
        if !is_bare_modifier {
            let active_split = self.effective_active_split();
            if let Some(view_state) = self
                .active_window_mut()
                .split_view_states_mut()
                .get_mut(&active_split)
            {
                view_state
                    .buffer_tab_state_mut()
                    .viewport
                    .release_hold_for_key();
            }
        }

        // The pre-band's chrome keyboard grabs are gone. The stage existed
        // for two shapes a `layer_rank` cannot express, and it outranked
        // every rank by pipeline position — which is why membership was
        // restricted by ruling rather than left open. Both members have since
        // been said as something else: the context menus' navigation grab
        // became a `Layer` answered by the walk below, and the theme
        // inspector's dismiss-and-continue observer became
        // `Dismiss { any_key }.passing_through()` on its own layer, which is
        // what "a keyboard `PassAfter`" was a description of.
        //
        // A grab band with no members is a rank inversion waiting for the next
        // surface that finds it convenient, so it goes with them.

        // Transient popups (Hover, Signature Help) are dismissed on any
        // key press — for both focused and unfocused popups: an unfocused
        // hover popup that floats over the buffer must still vanish when
        // the user starts typing. The exceptions (Ctrl+C with a
        // selection, the focus-popup key) are the router's decision
        // ([`router::should_dismiss_transient_popup`]); this shell
        // supplies the topmost popup's state. Editor-level popups always
        // take precedence over buffer popups when both are visible.
        // Deliberately PRE-WALK: an observer that must see the key even
        // when a higher modal will consume it (typing under Settings
        // still dismisses a hover popup) — no first-consumer walk can
        // express that, so it stays a pre-band stage like event-debug.
        let popup_visible_on_screen =
            self.global_popups.is_visible() || self.active_state().popups.is_visible();
        if popup_visible_on_screen {
            let context = self.get_key_context();
            let view = {
                let popup = self
                    .global_popups
                    .top()
                    .or_else(|| self.active_state().popups.top());
                router::TransientPopupView {
                    is_transient: popup.is_some_and(|p| p.transient),
                    has_selection: popup.is_some_and(|p| p.has_selection()),
                }
            };
            let dismiss = self.keybindings.read().is_ok_and(|kb| {
                router::should_dismiss_transient_popup(&view, &kb, context, &key_event)
            });
            if dismiss {
                self.hide_popup();
                tracing::debug!("Dismissed transient popup on key press");
                // No context recalc needed here: every stage below
                // derives its context fresh from the layer stack.
            }
        }

        // The migration shell is offered the key, and answers only for
        // surfaces that have migrated their keyboard half — the context menus
        // so far, whose open layer is modal and swallows everything it does
        // not act on. Every other key falls through to the walk below.
        // `dispatch` reports whether the tree claimed it rather than the
        // caller inferring it from the messages: a modal swallow produces no
        // message at all, and inferring claim from "said something" would let
        // those keys straight through.
        self.shell_key_event = Some(key_event);
        // **The tree is the whole keyboard.** Every surface that can hold the
        // keyboard is in it — the modals, the prompt, the menu, the popups, a
        // panel, the explorer's header, and the active pane's content as the
        // base's own focus holder — and the one that holds focus answers the
        // key or hands it to the editor as a fact (`PaneKey`, `SidebarKey`,
        // `PanelKey`, `PromptKey`), which is the only way into
        // `chrome::base::dispatch_base_key`. There is no pipeline tail: a key
        // the tree declines everywhere is nobody's. A key the tree has no
        // vocabulary for (a media key, a bare modifier) is declined here for
        // the same reason — nothing could have been bound to it.
        match crate::view::shell::input::key(&fresh_input_parser::KeyPress::new(key_event)) {
            Some(input) => {
                let d = self.shell_dispatch(input);
                // Once per keystroke: `trace` (#3899).
                tracing::trace!(
                    target: "fresh::keys",
                    ?code,
                    ?modifiers,
                    claimed = d.claimed,
                    focus = ?self.shell_focus_key(),
                    "key routed by the tree"
                );
            }
            None => tracing::debug!(
                target: "fresh::keys",
                ?code,
                ?modifiers,
                "key the tree has no vocabulary for"
            ),
        }
        Ok(())
    }

    /// The key of the element holding the tree's focus, for the trace.
    fn shell_focus_key(&self) -> Option<fresh_ui::Key> {
        let ui = self.shell_ui.as_ref()?;
        ui.key_of(ui.focused()?)
    }

    /// Mode-binding stage of the pipeline: while the editor buffer has
    /// focus and a mode is active, a key may be claimed by the mode's
    /// chords and bindings, captured as text input, forwarded to a
    /// focused widget Text input, or blocked. The decision is
    /// [`router::mode_key_disposition`]; this shell builds the
    /// [`router::ModeKeyView`] from live state and applies the
    /// disposition. Returns `None` when no mode claims the key and the
    /// pipeline should continue.
    pub(super) fn dispatch_mode_bindings(
        &mut self,
        key_event: &crossterm::event::KeyEvent,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> Option<AnyhowResult<()>> {
        use crate::input::router::ModeKeyDisposition;

        // effective_mode() returns the buffer-local mode if present, else
        // the window's editor mode, else the editor-wide input mode, so
        // virtual buffer modes aren't hijacked by either.
        let effective_mode = self.effective_mode().map(|s| s.to_owned());
        let allows_text_input = effective_mode
            .as_deref()
            .is_some_and(|m| self.mode_registry.allows_text_input(m));
        let view = router::ModeKeyView {
            allows_text_input,
            global_mode_read_only: self
                .window_or_input_mode()
                .map(|m| self.mode_registry.is_read_only(m)),
            effective_mode,
        };
        let disposition = {
            let kb = self.keybindings.read().unwrap();
            router::mode_key_disposition(&view, &self.active_window().chord_state, &kb, key_event)
        };
        tracing::trace!(?disposition, mode = ?view.effective_mode, "mode-binding stage");
        // An abandoned chord prefix must not poison the next key. Only a
        // mode's own resolution clears it — with no mode active the
        // pending prefix belongs to the context-level chord stage below.
        if view.effective_mode.is_some() && !matches!(disposition, ModeKeyDisposition::ChordPending)
        {
            self.active_window_mut().chord_state.clear();
        }
        match disposition {
            ModeKeyDisposition::Run(action) => Some(self.handle_action(action)),
            ModeKeyDisposition::ChordPending => {
                self.active_window_mut().chord_state.push((code, modifiers));
                Some(Ok(()))
            }
            ModeKeyDisposition::TextInput(ch) => {
                // Typed fast lane: the mode and character travel as
                // structured fields, not spliced into an action-name
                // string. The dispatch stays mode-qualified so it
                // reaches the plugin that *defined* the mode —
                // `mode_text_input` alone is one global name, and
                // several text-input modes would otherwise fight over
                // it. Deliberately still asynchronous through the same
                // ordered plugin queue: a mode's other bindings (Space,
                // Backspace, …) edit the same field through that queue,
                // and taking a host-side shortcut here would let plain
                // characters overtake them and scramble the typed text.
                let mode = view.effective_mode.clone();
                self.dispatch_mode_text_input(mode.as_deref(), ch);
                Some(Ok(()))
            }
            ModeKeyDisposition::Forward(action) => Some(self.handle_action(action)),
            ModeKeyDisposition::Block => Some(Ok(())),
            ModeKeyDisposition::FallThrough => None,
        }
    }

    /// When an *unfocused* popup is on screen, resolve the key event
    /// against `KeyContext::Popup`/`Global` so the user's bound
    /// `popup_cancel` (default Esc) and `popup_focus` (default Alt+T)
    /// keys still take effect even though the popup isn't claiming the
    /// keyboard. Without this, dismissing an LSP auto-prompt with Esc
    /// would silently fall through to the buffer.
    ///
    /// The state guards live here; the keybinding precedence decision is
    /// [`router::unfocused_popup_action`].
    pub(crate) fn resolve_unfocused_popup_action(
        &self,
        event: &crossterm::event::KeyEvent,
    ) -> Option<crate::input::keybindings::Action> {
        let popup_visible =
            self.global_popups.is_visible() || self.active_state().popups.is_visible();
        if !popup_visible || self.topmost_popup_focused() {
            return None;
        }

        // Higher-priority modal contexts (Settings, Menu, Prompt) own the
        // keyboard regardless of whether a buffer popup happens to be
        // visible underneath. Skip the unfocused-popup interception so
        // pressing Esc in a settings dialog still closes the dialog rather
        // than reaching past it to dismiss a stale popup.
        //
        // **Not `Ui::focus_confined`, though it looks like the same question.**
        // A layer dismissed by this very keystroke goes on confining focus
        // until the app stops declaring it, and this guard runs inside
        // `dispatch_base_key` — reached precisely when a surface declined,
        // including one that dismissed itself passing through. It needs
        // post-mutation truth, which is what the re-derived stack gives it.
        if self.shell_ui.as_ref().is_some_and(|ui| ui.keyboard_owned()) {
            return None;
        }

        let kb = self.keybindings.read().ok()?;
        router::unfocused_popup_action(self.active_window().key_context.clone(), &kb, event)
    }

    // **The completion resolver is the popup's own now.** It asked the keymap
    // for the key as it arrived, from inside a walk the shell tree is offered
    // the key *before* — the same shape that let a `menu`-section binding be
    // swallowed before the keymap was ever consulted. The bindings are
    // enumerated instead (`Editor::popup_keys`) and declared on the open
    // popup's layer, where nothing is in front of them.

    /// Route a keystroke to the floating widget panel when one is
    /// mounted. Returns `true` if the key was consumed.
    ///
    /// The decision — what the key *means* given the panel's placement,
    /// focused widget and the active editor mode — is
    /// [`router::widget_panel_key`], which is pure and Editor-free. This
    /// shell builds the [`router::WidgetPanelView`] from live state and
    /// executes the outcome it names.
    pub(super) fn dispatch_floating_widget_key(
        &mut self,
        slot: super::PanelSlot,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        let panel_key = match self.panel(slot) {
            Some(fwp) => fwp.panel_key.clone(),
            None => {
                tracing::debug!(
                    target: "fresh::dock",
                    ?slot,
                    ?code,
                    "dispatch_floating_widget_key: no panel mounted in slot — returning false"
                );
                return false;
            }
        };
        let non_modal = matches!(
            self.panel(slot).map(|f| f.placement),
            Some(super::PanelPlacement::LeftDock)
        ) || matches!(slot, super::PanelSlot::Sidebar(_));
        self.dispatch_widget_panel_key(&panel_key, Some(slot), non_modal, code, modifiers)
    }

    /// Route a keystroke to the panel mounted into a pane's buffer. The
    /// same router and the same widget handling as a slot's panel; what
    /// its widgets decline is `FallThrough`, and the caller hands that on
    /// to the buffer's own route.
    /// A key on a focused control of the overlay prompt's toolbar. The
    /// toolbar owns no channel — like a pane's panel, what its widgets
    /// decline is the surface's own route (the prompt's).
    pub(super) fn dispatch_prompt_toolbar_key(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        let Some(pk) = self.prompt_toolbar_key() else {
            return false;
        };
        // Esc on a dropdown whose list is up closes the list (restoring the
        // selection it opened on); only a second Esc reaches the prompt and
        // closes the overlay.
        if code == crossterm::event::KeyCode::Esc && self.prompt_toolbar_list_open(&pk) {
            self.handle_widget_command(
                &pk,
                fresh_core::api::WidgetAction::Key {
                    key: crate::input::keybindings::KeySeq::one(
                        crate::input::keybindings::Key::new(
                            code,
                            crossterm::event::KeyModifiers::NONE,
                        ),
                    )
                    .to_string(),
                },
            );
            return true;
        }
        self.dispatch_widget_panel_key(&pk, None, true, code, modifiers)
    }

    /// Whether the toolbar's focused control is a dropdown with its option
    /// list open.
    fn prompt_toolbar_list_open(&self, pk: &crate::widgets::PanelKey) -> bool {
        let Some(focus) = self.widget_registry.focus_key(pk).filter(|f| !f.is_empty()) else {
            return false;
        };
        matches!(
            self.widget_registry
                .instance_states(pk)
                .and_then(|s| s.get(focus)),
            Some(crate::widgets::WidgetInstanceState::Dropdown { open: true, .. })
        )
    }

    pub(super) fn dispatch_pane_panel_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        self.dispatch_widget_panel_key(panel_key, None, true, code, modifiers)
    }

    /// The one key path every described panel's widgets share. `slot` is
    /// the panel's slot when it has one — the blur and cancel outcomes act
    /// on it — and `None` for a pane's panel, which the router never asks
    /// to blur or cancel.
    fn dispatch_widget_panel_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        slot: Option<super::PanelSlot>,
        non_modal: bool,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        use crate::input::router::WidgetKeyOutcome;
        let panel_key = panel_key.clone();
        let view = router::WidgetPanelView {
            non_modal,
            pane: slot.is_none(),
            focus_key: self
                .widget_registry
                .focus_key(&panel_key)
                .map(str::to_string),
            focused_widget_is_text: self.panel_focused_widget_is_text(&panel_key),
            page: self.widget_registry.get(&panel_key).is_some_and(|p| p.page),
        };
        let outcome = {
            let kb = self.keybindings.read().unwrap();
            router::widget_panel_key(&view, &kb, code, modifiers)
        };
        tracing::debug!(
            target: "fresh::dock",
            panel = %panel_key,
            ?slot,
            ?code,
            modifiers = ?modifiers,
            focus_key = ?view.focus_key,
            ?outcome,
            "dispatch_widget_panel_key: decision"
        );
        // **1. The focused control.** It is offered every key exactly as
        // typed — never one the router masked a modifier off (Ctrl+Enter is
        // not Enter to a text area) — a printable character as text, and
        // anything else as the key itself: Esc, which closes a control's own
        // pop-up before it closes the panel, and a chord like Ctrl+C, which a
        // read-only document copies with. `Consumed` ends the key here;
        // `Pass` and `PassAfter` go on.
        use crate::widgets::kinds::KeyDisposition;
        let exact = crate::input::keybindings::KeySeq::one(crate::input::keybindings::Key::new(
            code, modifiers,
        ));
        let offered = match &outcome {
            WidgetKeyOutcome::TextChar(ch) => {
                Some(self.handle_widget_text_char(&panel_key, &ch.to_string()))
            }
            WidgetKeyOutcome::SmartKey(k) if router::widget_key_is_exact(k, code, modifiers) => {
                Some(self.widget_control_key(&panel_key, k))
            }
            _ => Some(self.widget_control_key(&panel_key, &exact)),
        };
        if offered == Some(KeyDisposition::Consumed) {
            return true;
        }
        // **2. The panel's mode** — the plugin's commands, for a key the
        // control left. (Its declared shortcuts never get here: the
        // interior's capture leg took them ahead of the control.)
        if let Some(keymap) = self.panel_keymap(&panel_key) {
            use crate::view::shell::panel::Bound;
            let ev = crossterm::event::KeyEvent::new(code, modifiers);
            // A binding scoped to named controls (`"on:a,b"`) is the mode's
            // only while one of them has focus; otherwise the key is unbound.
            let focus_now = self
                .widget_registry
                .focus_key(&panel_key)
                .map(str::to_string)
                .unwrap_or_default();
            let out_of_scope = self.keybindings.read().ok().is_some_and(|kb| {
                kb.mode_binding_scope(&keymap.mode, &ev)
                    .is_some_and(|w| !w.contains(&focus_now))
            });
            let bound = match out_of_scope {
                true => Bound::None,
                false => keymap.resolve(&ev),
            };
            match bound {
                Bound::Run(action) => {
                    self.active_window_mut().chord_state.clear();
                    if let Err(e) = self.handle_action(action) {
                        tracing::warn!("panel mode action failed: {e}");
                    }
                    return true;
                }
                Bound::Pending => {
                    self.active_window_mut().chord_state.push((code, modifiers));
                    return true;
                }
                Bound::None => self.active_window_mut().chord_state.clear(),
            }
        }
        // **3. The panel's own defaults.** What the control already had its
        // turn at is not offered to it again.
        match outcome {
            WidgetKeyOutcome::SmartKey(key)
                if router::widget_key_is_exact(&key, code, modifiers) =>
            {
                self.widget_panel_default_key(&panel_key, &key);
                true
            }
            // The field declined the character and no binding wanted it.
            WidgetKeyOutcome::TextChar(_) => true,
            WidgetKeyOutcome::FallThrough => false,
            WidgetKeyOutcome::Blur => {
                if let Some(slot) = slot {
                    self.blur_floating_panel(slot);
                }
                true
            }
            WidgetKeyOutcome::BlurUnconsumed => {
                if let Some(slot) = slot {
                    self.blur_floating_panel_passing_key(slot);
                }
                false
            }
            WidgetKeyOutcome::CancelAndUnmount => {
                // Fire a `widget_event` `cancel` so the plugin can clean up
                // its own state (clear mode, drop form state, etc.).
                let widget_key = self
                    .widget_registry
                    .get(&panel_key)
                    .map(|p| p.focus_key.clone())
                    .unwrap_or_default();
                self.fire_widget_event(
                    &panel_key,
                    widget_key,
                    "cancel".to_string(),
                    serde_json::json!({}),
                );
                if let Some(o) = slot.and_then(|s| self.panel_opt_mut(s)) {
                    *o = None;
                }
                let _ = self.widget_registry.unmount(&panel_key);
                true
            }
            WidgetKeyOutcome::SmartKey(key) => {
                // The wire stays a string: `widgetKey(...)` is public API.
                self.handle_widget_command(
                    &panel_key,
                    fresh_core::api::WidgetAction::Key {
                        key: key.to_string(),
                    },
                );
                true
            }
            WidgetKeyOutcome::Paste => {
                if let Some(text) = self.clipboard.paste() {
                    // Normalise line endings to LF, matching the
                    // Action::Paste widget branch; single-line TextEdit
                    // strips embedded newlines itself.
                    let normalized = text.replace("\r\n", "\n").replace('\r', "\n");
                    self.handle_widget_insert_str(&panel_key, &normalized);
                    self.set_status_message(t!("clipboard.pasted").to_string());
                }
                true
            }
            WidgetKeyOutcome::Copy => {
                self.handle_widget_copy(&panel_key);
                true
            }
            WidgetKeyOutcome::Cut => {
                self.handle_widget_cut(&panel_key);
                true
            }
            WidgetKeyOutcome::SelectAll => {
                self.handle_widget_select_all(&panel_key);
                true
            }
            WidgetKeyOutcome::Swallow => true,
        }
    }
}
