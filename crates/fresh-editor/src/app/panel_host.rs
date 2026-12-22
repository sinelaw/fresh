//! The plugin widget panels' behaviour, written once for every host.
//!
//! A panel is a `WidgetSpec` the plugin mounted, the instance state the
//! registry keeps for it, and the laid-out tree (`fresh_ui::Ui<UiMsg>`) the
//! host drew it into. What a key, a press, a wheel notch, a focus move or a
//! plugin's mutation does to that panel — which kind answers, what state
//! changes, which `widget_event`s the plugin hears — is the same whoever the
//! host is, so it is written here, as the provided methods of [`PanelHost`],
//! and nowhere else.
//!
//! What differs between hosts is the glue the required methods name: where
//! the registry and the tree live, which element of the tree a panel's
//! widgets are under, how a `widget_event` reaches the plugin, where a copy
//! goes, and the editor's page reader, which follows a page's focus. The
//! editor implements them over its one shell tree (`app::widget_runtime`);
//! a host that lays each panel out in a tree of its own implements them over
//! that tree.

use crate::view::shell::msg::UiMsg;
use crate::widgets::{PanelKey, WidgetRegistry};

/// First widget in `spec` (declaration order) whose KIND declares the
/// `picker_scroll_target` capability (`BoxMeta`) — List, Tree, and
/// markdown document views. Used by picker forwarding and the
/// positionless wheel to pick which widget inside a panel absorbs
/// the scroll. No kind matching here: the capability is the kind's
/// declaration.
fn find_scrollable_widget_key(spec: &fresh_core::api::WidgetSpec) -> Option<String> {
    let meta = crate::widgets::kinds::behavior(spec).box_meta(spec);
    if meta.picker_scroll_target {
        if let Some(k) = meta.key {
            return Some(k);
        }
    }
    spec.children().find_map(find_scrollable_widget_key)
}
/// The key of the innermost `Scroll` window in `spec` that holds the widget
/// keyed `key` (`inside`: the window around `spec`, if any).
fn scroll_holding<'s>(
    spec: &'s fresh_core::api::WidgetSpec,
    key: &str,
    inside: Option<&'s str>,
) -> Option<&'s str> {
    if spec.key() == Some(key) {
        return inside;
    }
    let here = match spec {
        fresh_core::api::WidgetSpec::Scroll { key: Some(k), .. } => Some(k.as_str()),
        _ => inside,
    };
    spec.children().find_map(|c| scroll_holding(c, key, here))
}

/// The widget focused in `ui`'s focus tree, by its widget key; `None` when
/// nothing a widget owns has focus.
pub(crate) fn focused_widget_key(ui: &fresh_ui::Ui<UiMsg>) -> Option<String> {
    let id = ui.focused()?;
    ui.key_of(id)
        .as_ref()
        .and_then(crate::view::shell::widgets::widget_key_of)
        .map(str::to_string)
}

/// The host's half of a pane-mounted panel's interior: its handles, and the
/// page facts only a host with a reader has.
pub(crate) struct PaneInteriorHost {
    pub projections: std::rc::Rc<crate::view::shell::widgets::Projections>,
    pub reveal: std::rc::Rc<fresh_ui::behavior::anchor::Anchor>,
    pub markdown: crate::view::shell::panel::MarkdownInk,
    pub page: Option<std::rc::Rc<fresh_ui::behavior::Anchor>>,
    pub reading: Option<(u32, u16)>,
    pub selection: Vec<(u32, u16, u16)>,
    pub compose: Option<u16>,
    pub keymap: Option<crate::view::shell::panel::Keymap>,
}

/// The `Interior` a panel mounted into a pane is described from
/// (`splits::panel_content`): the registry's facts about panel `key`, and the
/// host's.
///
/// The differences from a slot's panel are the facts a mounted panel does
/// not have. It reserves no focus-marker gutter. Its bars are ordinary bars,
/// not the dock's overlay pair. And its row budget is layout's, not state's
/// — see [`crate::view::shell::panel::Interior::avail_height`].
pub(crate) fn pane_panel_interior(
    registry: &WidgetRegistry,
    key: &PanelKey,
    host: PaneInteriorHost,
) -> Option<crate::view::shell::panel::Interior> {
    use std::rc::Rc;
    let panel = registry.get(key)?;
    let (hovered_widget, hovered_item) = registry.hover_keys(key);
    Some(crate::view::shell::panel::Interior {
        // A handle on the registry's storage, not a copy of it.
        spec: panel.spec.clone(),
        states: Rc::new(panel.instance_states.clone()),
        h_pan: Rc::new(panel.h_pan.clone()),
        projections: host.projections,
        focus_key: panel.focus_key.clone(),
        // A pane-mounted panel holds the keyboard when its pane is the
        // active one, which the pane knows and this builder does not:
        // `splits::panel_content` sets it. See `Ctx::keyboard`.
        keyboard: false,
        page: host.page,
        reading: host.reading,
        selection: host.selection,
        compose: host.compose,
        // **A mounted panel's rows light under the pointer too.** The memo
        // is the registry's rather than a `Panel` record's, because a pane
        // has no slot to hold one — see the `WidgetHover` arm in
        // `shell_host`.
        hovered_key: Some(hovered_widget).filter(|k| !k.is_empty()),
        hovered_item_key: hovered_item,
        hovered_popup_row: String::new(),
        reveal: host.reveal,
        marker_gutter: false,
        label_align: Default::default(),
        avail_height: None,
        scrollbar_reveal: None,
        keymap: host.keymap,
        markdown: Some(host.markdown),
    })
}

/// What a panel's key route ([`PanelHost::route_panel_key`]) leaves to its
/// host: whether the panel took the key, and the outcomes that act on the
/// surface the panel is on rather than on its widgets.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PanelKeyRest {
    /// The panel answered the key.
    Taken,
    /// Not the panel's: the surface's own route has it.
    Declined,
    /// Leave the panel and let the host have the key (a non-modal panel's
    /// Esc).
    Blur,
    /// Leave the panel and pass the key on (a non-modal panel's unbound
    /// shortcut).
    BlurUnconsumed,
    /// Tell the plugin `cancel` and unmount the panel (a modal's Esc).
    CancelAndUnmount,
}

/// A host of plugin widget panels. See the module doc.
pub(crate) trait PanelHost {
    // ------------------------------------------------------------------
    // Required: the host's glue.
    // ------------------------------------------------------------------

    /// The mounted panels: specs, instance state, focus facts.
    fn widget_registry(&self) -> &WidgetRegistry;
    fn widget_registry_mut(&mut self) -> &mut WidgetRegistry;

    /// The laid-out tree `panel_key`'s widgets are in, if it has been laid
    /// out.
    fn panel_ui(&self, panel_key: &PanelKey) -> Option<&fresh_ui::Ui<UiMsg>>;
    /// The same tree, taken out for a call that needs it mutably while the
    /// host is borrowed; given back with [`Self::restore_panel_ui`].
    fn take_panel_ui(&mut self, panel_key: &PanelKey) -> Option<fresh_ui::Ui<UiMsg>>;
    fn restore_panel_ui(&mut self, panel_key: &PanelKey, ui: fresh_ui::Ui<UiMsg>);
    /// The element `panel_key`'s widgets are laid out under in `ui` — the
    /// root every by-key lookup into the panel is scoped to.
    fn panel_root(
        &self,
        ui: &fresh_ui::Ui<UiMsg>,
        panel_key: &PanelKey,
    ) -> Option<fresh_ui::ElementId>;
    /// The panel's interior as a focus ring: where a focus move the tree
    /// does not hold walks (`Ui::next_in`).
    fn panel_interior(
        &self,
        ui: &fresh_ui::Ui<UiMsg>,
        panel_key: &PanelKey,
    ) -> Option<fresh_ui::ElementId>;
    /// The panel's interior as the focus scope a keyboard layer names, when
    /// it has one: the tree's own `move_focus` moves inside it while focus
    /// is within. `None` for a panel whose keys arrive by another route.
    fn keyboard_interior(
        &self,
        ui: &fresh_ui::Ui<UiMsg>,
        panel_key: &PanelKey,
    ) -> Option<fresh_ui::ElementId>;
    /// Lay the tree out again if a change since the last frame is not in it.
    fn lay_out_if_stale(&mut self);
    /// What the description reads changed: the tree is stale.
    fn mark_description_stale(&mut self);
    /// Apply messages the tree raised outside an input (a host-asked focus
    /// move).
    fn apply_ui_messages(&mut self, msgs: Vec<UiMsg>);
    /// The theme and grammars a markdown `Text` renders through.
    fn panel_markdown_ink(&self) -> crate::view::shell::panel::MarkdownInk;
    /// The anchor a panel's markdown document is revealed through.
    fn prose_reveal(&self, panel_key: &PanelKey)
        -> std::rc::Rc<fresh_ui::behavior::anchor::Anchor>;

    /// A board raised `move` from a key (`Shift`+arrow), before the plugin
    /// hears it: a host that animates boards slides the card to where it is
    /// going. Nothing by default.
    fn board_moved_by_key(
        &mut self,
        _panel_key: &PanelKey,
        _widget_key: &str,
        _payload: &serde_json::Value,
    ) {
    }

    /// Tell the plugin owning `panel_key` — and only it — of a widget event.
    fn emit_widget_event(
        &mut self,
        panel_key: &PanelKey,
        widget_key: String,
        event_type: String,
        payload: serde_json::Value,
    );
    /// Put `text` on the clipboard.
    fn copy_to_clipboard(&mut self, text: String);
    /// A keyboard move asked the panel's overlay scrollbar to show.
    fn flash_scrollbar(&mut self, panel_key: &PanelKey);
    /// The handle on the window of the panel's `Scroll` keyed `window`.
    fn scroll_window_anchor(
        &self,
        panel_key: &PanelKey,
        window: &str,
    ) -> std::rc::Rc<fresh_ui::behavior::anchor::Anchor>;

    /// A host-driven focus move landed on `new_key`, after the plugin was
    /// told: whatever of the host's follows focus follows it now.
    fn focus_decided(&mut self, panel_key: &PanelKey, new_key: &str);
    /// The plugin set the panel's focus itself (`SetFocusKey`): whatever of
    /// the host's follows focus follows it.
    fn focus_set_by_plugin(&mut self, panel_key: &PanelKey, widget_key: &str);
    /// Where a focus walk starts when no widget is focused, if the host has
    /// a better place than the ring's end (`forward`: which way it walks).
    fn focus_ring_seed(&self, panel_key: &PanelKey, forward: bool) -> Option<String>;
    /// The plugin replaced the panel's spec.
    fn spec_replaced(&mut self, panel_key: &PanelKey, spec: &fresh_core::api::WidgetSpec);
    /// A tree's move preview (`WidgetMutation::PreviewTreeMove`).
    fn start_move_preview(
        &mut self,
        panel_key: &PanelKey,
        widget_key: String,
        source_key: String,
        after_key: Option<String>,
        label: String,
    );
    /// Its end (`WidgetMutation::EndTreeMovePreview`).
    fn end_move_preview(&mut self, panel_key: &PanelKey, widget_key: &str, commit: bool);
    /// What a key means to a panel in the editor's widget vocabulary
    /// ([`crate::input::router::widget_panel_key`]), read against the
    /// host's keymap: a clipboard chord on a focused field is the keymap's
    /// `Copy`/`Paste`/`Cut`/`SelectAll`.
    fn panel_key_meaning(
        &self,
        view: &crate::input::router::WidgetPanelView,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> crate::input::router::WidgetKeyOutcome;
    /// The panel's plugin mode, offered a key the focused control left:
    /// whether the mode took it.
    fn panel_mode_key(
        &mut self,
        panel_key: &PanelKey,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool;
    /// The clipboard's text into the panel's focused field.
    fn paste_into_panel(&mut self, panel_key: &PanelKey);
    /// The markdown document a press on its prose is selecting in, while
    /// the press is held: the panel and the widget.
    fn prose_drag_mut(&mut self) -> &mut Option<(PanelKey, String)>;

    // ------------------------------------------------------------------
    // Provided: the widgets' behaviour.
    // ------------------------------------------------------------------

    /// Process a resolved widget press (from a TUI cell click, a floating
    /// panel click, or a plugin's own `WidgetAction`): move focus to the event's
    /// OWNING widget, run the owner kind's own pointer handler
    /// ([`crate::widgets::kinds::WidgetImpl::on_pointer`] — tree
    /// expansion, list/tree selection, dropdown open/commit, dual-list
    /// cursors all live with their kinds), apply the effects it
    /// requested, and — unless the kind consumed the press — fire the
    /// event tagged `via: "click"`. This is the single dispatch
    /// path shared by every frontend, so a click delivers identical
    /// behaviour in all of them. No per-kind decision happens here.
    ///
    /// **`clicked_byte` is measured from the start of the widget's own
    /// rendered row**, which is the space the `focus` event's
    /// `valueInnerStart` breadcrumb is in. A described widget is its own node,
    /// so the byte the library reports for a press on it is already that.
    /// (The caller that resolved through the text projection's composed rows
    /// and rebased by the matched area's `byte_start` is deleted with the
    /// panel class it served; the space is the field's own on every path.)
    ///
    /// `None` when the press carries no byte at all — the web's by-index
    /// route, and a keyboard activation.
    /// **A double-click on a list or tree row activates it**, the way Enter
    /// does: the first press selected the row (its `select`), the second
    /// fires the widget's `activate` for the selection — opening a folder in
    /// a file browser, choosing an entry in a picker, opening a workspace on
    /// a board. Other widgets take a second press as another single one.
    fn activate_on_double_click(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        hit: &crate::widgets::WidgetEvent,
    ) {
        // A row's body, not its disclosure glyph or checkbox: those report
        // `expand` / `toggle`, and a double click on them is two of those.
        if hit.event_type != "select" {
            return;
        }
        let owner = hit.owner().to_string();
        let ev = self.widget_registry().get(panel_key).and_then(|p| {
            let spec = crate::widgets::find_widget_by_key(&p.spec, &owner)?;
            // A tree row opens on a double click as a list row does: the same
            // `activate` Enter fires, on the row the first click selected.
            match hit.widget_kind {
                "list" => crate::widgets::kinds::list::activate_event(spec, &owner, p),
                "tree" => crate::widgets::kinds::tree::activate_event(spec, &owner, p),
                "board" => crate::widgets::kinds::board::activate_event(spec, &owner, p),
                _ => None,
            }
        });
        if let Some((event_type, payload)) = ev {
            self.emit_widget_event(panel_key, owner, event_type, payload);
        }
    }

    fn deliver_widget_hit(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        hit: &crate::widgets::WidgetEvent,
        clicked_byte: Option<usize>,
    ) {
        use crate::widgets::kinds::{PointerDisposition, PointerFx};
        let owner = hit.owner().to_string();
        // Click-to-focus: if the owning widget can hold focus, move focus
        // there before anything else so the next render reflects it. (A List
        // row's owner is the List itself — a row click focuses the list, and
        // arrows right after it keep moving the list's selection.)
        //
        // **Asked of the spec, not of a recorded ring.** The registry no longer
        // records a ring; the spec in hand is the only current answer. The
        // question is a property of the widget under the pointer, so it is put
        // to that widget — `kinds::focusable_key` is the same predicate the
        // tree's ring admits by, so a click can never focus something Tab
        // cannot reach, or fail to focus something it can.
        if !owner.is_empty() {
            let focusable = self
                .widget_registry()
                .get(panel_key)
                .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, &owner))
                .and_then(crate::widgets::kinds::focusable_key)
                .is_some();
            if focusable {
                self.set_panel_focus_and_notify(panel_key, owner.clone());
            }
            self.rerender_widget_panel(panel_key);
        }
        // The owner kind's own pointer handling, through the single
        // kind dispatch. A hit whose owner isn't resolvable in the
        // spec (keyless widget, stale hit) has no kind behaviour — the
        // recorded event fires as-is below.
        let widget = self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, &owner))
            .cloned();
        let mut fx = PointerFx::default();
        let mut disposition = PointerDisposition::Default;
        if let Some(spec) = &widget {
            if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                disposition = crate::widgets::kinds::behavior(spec).on_pointer(
                    spec,
                    &owner,
                    panel,
                    hit.event_type,
                    &hit.payload,
                    &mut fx,
                );
            }
        }
        // Caret placement the kind requested (#2573): mapping the
        // clicked byte to a caret position is host knowledge — a
        // markdown document row places within the rendered line (and
        // arms drag-to-select); a plain field maps through the value
        // window. Only click paths that know the byte can honour it
        // (native by-index delivery passes `None`).
        if fx.place_caret {
            if let Some(byte) = clicked_byte {
                // A markdown document's press does not come this way any
                // more: the run answers a press with a byte of the document
                // (`UiFact::WidgetProsePress`), and the arena row this
                // branch resolved `mdLine` against is gone.
                self.reposition_widget_text_cursor_from_click(
                    panel_key,
                    &hit.widget_key,
                    byte,
                    &hit.payload,
                );
            }
        }
        // Apply the handler's effects — the same interpretation the key
        // path's shell gives a `KeyFx`: host actions, repaint, deferred
        // events against the owner, then any focus advance.
        let key_fx = fx.key;
        if key_fx.flash_scrollbar {
            self.flash_scrollbar(panel_key);
        }
        if let Some(text) = key_fx.clipboard_copy {
            self.copy_to_clipboard(text);
        }
        self.rerender_widget_panel(panel_key);
        for (event_type, payload) in key_fx.events {
            self.emit_widget_event(panel_key, owner.clone(), event_type, payload);
        }
        if let Some(delta) = key_fx.focus_advance {
            self.handle_widget_focus_advance(panel_key, delta);
        }
        if disposition == PointerDisposition::Default {
            // Tag the event as mouse-originated so a plugin can tell a
            // click apart from a keyboard move that emits the same
            // event/payload (arrows fire `select` without this marker).
            // e.g. Search & Replace opens a result on click but not on
            // arrow-move.
            let mut payload = hit.payload.clone();
            if let Some(obj) = payload.as_object_mut() {
                obj.insert("via".to_string(), serde_json::json!("click"));
            }
            self.emit_widget_event(panel_key, owner, hit.event_type.to_string(), payload);
        }
    }

    // **The three native-frontend entry points are deleted with the web's
    // plugin panels.** `deliver_widget_hit_by_index`, `deliver_widget_hit_
    // semantic` (with `synthesize_list_hit` / `synthesize_tree_hit` /
    // `synthesize_control_hit` behind it) and `set_widget_text_cursor` all
    // resolved an interaction the *browser* had laid out: an index or an
    // identity into `WidgetPanelState::hits`, or a byte the browser measured.
    // The scene stopped shipping a plugin panel to the browser, so nothing
    // can send one back, and `hits` stopped having a described-panel reader
    // with them. See `docs/internal/retained-mode-ui.md` "The web".
    //
    // The synthesizers are the loss worth naming: they were the derivation of
    // `HitArea`'s identity half from `(spec, instance state)` — the shape §4.1
    // of the end-state doc wants everything to use — and they are the only
    // written instance of it. Bringing the web back should re-derive from the
    // display list rather than restore them.

    /// The focused widget's kind settles (`WidgetImpl::settle`) ahead of a
    /// shortcut the panel's surface runs: a number's draft is committed,
    /// and its `change` reaches the plugin before the shortcut's action.
    fn settle_focused_widget(&mut self, panel_key: &crate::widgets::PanelKey) {
        let Some(focus_key) = self
            .widget_registry()
            .focus_key(panel_key)
            .map(str::to_string)
        else {
            return;
        };
        let Some(widget) = self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, &focus_key).cloned())
        else {
            return;
        };
        let mut fx = crate::widgets::kinds::KeyFx::default();
        match self.widget_registry_mut().get_mut(panel_key) {
            Some(panel) => {
                crate::widgets::kinds::behavior(&widget).settle(&widget, &focus_key, panel, &mut fx)
            }
            None => return,
        }
        if fx.events.is_empty() {
            return;
        }
        self.rerender_widget_panel(panel_key);
        for (event_type, payload) in fx.events {
            self.emit_widget_event(panel_key, focus_key.clone(), event_type, payload);
        }
    }

    /// Close the focused field's suggestion list, if it has one up — a press
    /// landed outside it. The kind decides what closing means (and queues
    /// `completion_dismiss`); this applies it.
    fn dismiss_focused_completions(&mut self, panel_key: &crate::widgets::PanelKey) {
        let Some(focus_key) = self
            .widget_registry()
            .focus_key(panel_key)
            .map(str::to_string)
        else {
            return;
        };
        let mut fx = crate::widgets::kinds::KeyFx::default();
        let closed = match self.widget_registry_mut().get_mut(panel_key) {
            Some(panel) => {
                crate::widgets::kinds::text::dismiss_completion_list(&focus_key, panel, &mut fx)
            }
            None => return,
        };
        if !closed {
            return;
        }
        self.rerender_widget_panel(panel_key);
        for (event_type, payload) in fx.events {
            self.emit_widget_event(panel_key, focus_key.clone(), event_type, payload);
        }
    }

    /// Re-resolve an existing widget panel after an in-host state change
    /// (focus advance, selection move, etc.) without the plugin re-emitting
    /// the spec. Reads the panel's current spec from the registry, resolves
    /// it against the (possibly updated) state / focus key, and writes the
    /// result back — the three walks of [`Self::resolve_described_panel`],
    /// and nothing else: the tree lays every mounted panel out, so there is
    /// no text projection to refresh here.
    fn rerender_widget_panel(&mut self, panel_key: &crate::widgets::PanelKey) {
        // Whatever this re-resolves is read by the description; the tree
        // catches up on the next frame, and a key before it lays one out.
        self.mark_description_stale();
        self.resolve_described_panel(panel_key);
    }
    /// Re-resolve a **described** panel, and report that the collector did
    /// not need to run.
    ///
    /// **The text projection has no reader for such a panel, so it is not
    /// produced.** Its rows are the tree's nodes, its hit areas are those
    /// nodes' own presses, its wheel is its viewports' (the box arena that
    /// answered one is deleted), and its painted windows are superseded by the viewport's
    /// (`PanelHost::widget_viewport` asks the tree first). What is left is
    /// [`crate::widgets::resolve_panel`]'s three: the state carry, the focus
    /// clamp, and the ring — none of which needs a row, a width or a height.
    ///
    /// An anchored floating panel used to be an exception here: its width was
    /// the mirror's widest row, because a rule inside its interior was text of
    /// a computed length and set the width it had been asked about under
    /// `Auto`. A rule is a ground the backend tiles now (`fresh_ui::Node::rule`),
    /// so the box measures its content like every other described box and
    /// the anchored panel needs nothing from the collector.
    ///
    /// Returns `false` for a panel that is not mounted.
    fn resolve_described_panel(&mut self, panel_key: &crate::widgets::PanelKey) -> bool {
        if !self.panel_is_the_trees(panel_key) {
            return false;
        }
        let Some(state) = self.widget_registry().get(panel_key) else {
            return false;
        };
        let ink = self.panel_markdown_ink();
        let out = crate::widgets::resolve_panel(
            &state.spec,
            &state.instance_states,
            &state.focus_key,
            // The panel's own policy, not a literal: this is the fourth
            // path that can re-resolve focus, and it is the one the
            // migration routes described panels through. Seeding here
            // discarded `autoFocusFirst: false` on every repaint of
            // exactly the panels the tree has already taken over.
            state.auto_focus_first,
            Some(ink.ctx()),
        );
        if self
            .widget_registry_mut()
            .update_side_effects(panel_key, out.instance_states, out.focus_key)
            .is_none()
        {
            tracing::warn!("resolve_described_panel({}) lost panel mid-call", panel_key);
        }
        true
    }

    fn handle_widget_command(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        action: fresh_core::api::WidgetAction,
    ) {
        use fresh_core::api::WidgetAction;
        match action {
            WidgetAction::FocusAdvance { delta } => {
                self.handle_widget_focus_advance(panel_key, delta);
            }
            WidgetAction::Activate => {
                self.handle_widget_activate(panel_key);
            }
            WidgetAction::SelectMove { delta } => {
                self.handle_widget_select_move(panel_key, delta);
            }
            WidgetAction::TextInputKey { key } => {
                self.handle_widget_text_key(panel_key, &key);
            }
            WidgetAction::TextInputChar { text } => {
                let _ = self.handle_widget_text_char(panel_key, &text);
            }
            WidgetAction::Key { key } => match crate::input::keybindings::parse_key_seq(&key) {
                Some(seq) => self.handle_widget_key(panel_key, &seq),
                None => tracing::debug!(
                    target: "fresh::widgets",
                    %key,
                    "widget key did not parse; dropped"
                ),
            },
        }
    }

    /// **The window a widget's key and wheel handlers act inside.**
    ///
    /// One resolver, host-side, because "how big is this widget's window"
    /// is not something a kind can answer: it is a fact about a *layout*.
    ///
    /// **The tree first**, through [`Self::described_widget_viewport`] — the
    /// widget is a node the reconciler placed, and the viewport under it
    /// published its window during that layout.
    ///
    /// **Then the spec**, for the frame between a mount and the first layout,
    /// where nothing has laid this widget out at all.
    ///
    /// **The division to items happens here, once.** Every branch reports
    /// both numbers, so no seam downstream has to divide a row count by an
    /// item height — which is exactly the arithmetic that paged a card
    /// list past its own end (§6h) because one of two copies had it and
    /// the other did not.
    fn widget_viewport(
        &self,
        panel_key: &crate::widgets::PanelKey,
        widget: &fresh_core::api::WidgetSpec,
        widget_key: &str,
    ) -> crate::widgets::kinds::Viewport {
        self.described_widget_viewport(panel_key, widget_key)
            .unwrap_or_else(|| crate::widgets::kinds::Viewport::from_spec(widget))
    }

    /// The window the *tree* gave this widget, for a panel the tree describes.
    ///
    /// **The question is put to the tree, and it either has the element or it
    /// does not.** Same shape as `advance_panel_focus_in_tree`'s
    /// `has_focus_within`: nothing here asks the runtime "is this panel
    /// described" or "does this spec have a described interior" and then
    /// trusts the answer — a second authority for a fact the tree holds is
    /// §6g's defect class, and it has shipped three times. The lookup *is* the
    /// test: a widget the tree laid out has a keyed element with a viewport
    /// under it, and a widget it did not has neither.
    ///
    /// **Scoped to this panel's own subtree**, because a key is unique only
    /// where its owner says it is ([`fresh_ui::Ui::find_by_key_in`] says so in
    /// as many words). The dock, the floating panel and every pane can each
    /// hold a described panel in the same frame, and two plugins may both key
    /// a list `"items"`; a frame-wide lookup would hand one panel's window to
    /// another's handler.
    ///
    /// `None` for a cell-scrolling viewport, by
    /// [`fresh_ui::Ui::item_window`]'s design — a `Tree` drawn as bordered
    /// cards scrolls line by line, so its window is not in items and
    /// answering with its height in rows would be the units conflated (§6i).
    /// Such a widget falls through to the spec.
    fn described_widget_viewport(
        &self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
    ) -> Option<crate::widgets::kinds::Viewport> {
        if widget_key.is_empty() {
            return None;
        }
        let ui = self.panel_ui(panel_key)?;
        let root = self.panel_root(ui, panel_key)?;
        // **Only the vertical.** For an item-scrolling viewport the window
        // rectangle is mixed-unit — `y`/`h` count items, `w` counts cells —
        // so `h` is the item count and there is nothing across to read.
        // `cells` is the same window's height in the unit a `Tree`'s offset
        // moves in, which is why it comes back beside it rather than being
        // multiplied out of a band the host cannot see.
        let (window, cells) = ui.item_window_in(root, &fresh_ui::Key::Str(widget_key.into()))?;
        Some(crate::widgets::kinds::Viewport {
            items: (window.h as u32).max(1),
            rows: cells as u32,
            // `w` counts cells on both kinds of window — it is the one part
            // of an item-scrolling rectangle that is not in items — so it is
            // the width a sideways pan is measured against.
            cols: window.w as u32,
        })
    }

    /// `Up`, `Down`, `Home` and `End` — with or without `S-` — over a markdown
    /// document, resolved to a byte of the document from the rows the tree
    /// wrapped it into (`Ui::text_rows_in`, then `cell_of` and `byte_of`),
    /// and applied as a caret move the kind never sees. Returns whether the
    /// key was one of those over such a widget.
    ///
    /// This is what the shadow editor over the reflowed rows existed to do:
    /// give a key handler with no width something to count rows in. The
    /// rows are layout's now, so the handler that has the tree does the
    /// counting, and the document's state holds the document.
    /// **A focused picture's keys move the window it is in.** A picture
    /// taller than its `Scroll` window (a page in a preview) is read by
    /// scrolling: the arrows move a row, Page Up/Down a window's height, and
    /// Home/End to either end. The window is the host's (`Projections`), so
    /// the kind can't; Tab and every other key go on as for any control.
    fn picture_scroll_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget: &fresh_core::api::WidgetSpec,
        widget_key: &str,
        key: &crate::input::keybindings::KeySeq,
    ) -> bool {
        use crossterm::event::KeyCode;
        if !matches!(
            widget,
            fresh_core::api::WidgetSpec::Image {
                focusable: true,
                ..
            }
        ) {
            return false;
        }
        let Some(press) = key.single().filter(|k| k.mods().is_empty()) else {
            return false;
        };
        let Some(window) = self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| scroll_holding(&p.spec, widget_key, None).map(str::to_string))
        else {
            return false;
        };
        let anchor = self.scroll_window_anchor(panel_key, &window);
        // Far past either end: the window clamps to its content.
        const ALL: i32 = i32::MAX / 4;
        match press.code() {
            KeyCode::Up => anchor.scroll_by(-1),
            KeyCode::Down => anchor.scroll_by(1),
            KeyCode::PageUp => anchor.scroll_by_pages(-1),
            KeyCode::PageDown => anchor.scroll_by_pages(1),
            KeyCode::Home => anchor.scroll_by(-ALL),
            KeyCode::End => anchor.scroll_by(ALL),
            _ => return false,
        }
        self.rerender_widget_panel(panel_key);
        true
    }

    fn prose_vertical_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget: &fresh_core::api::WidgetSpec,
        widget_key: &str,
        key: &crate::input::keybindings::KeySeq,
    ) -> bool {
        use crossterm::event::{KeyCode, KeyModifiers};
        use fresh_ui::render::prim::{byte_of, cell_of};
        if !matches!(widget, fresh_core::api::WidgetSpec::Text { markdown: true, rows, .. } if *rows > 1)
        {
            return false;
        }
        // One press, and `Shift` is the only modifier a row move reads: it
        // extends the selection. A chord is somebody else's.
        let Some(press) = key.single() else {
            return false;
        };
        let extend = if press.mods().is_empty() {
            false
        } else if press.mods() == KeyModifiers::SHIFT {
            true
        } else {
            return false;
        };
        let base = press.code();
        if !matches!(
            base,
            KeyCode::Up | KeyCode::Down | KeyCode::Home | KeyCode::End
        ) {
            return false;
        }
        let byte = match self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| p.instance_states.get(widget_key))
        {
            Some(crate::widgets::WidgetInstanceState::Text { editor, .. }) => {
                editor.flat_cursor_byte()
            }
            _ => return false,
        };
        let Some(mut ui) = self.take_panel_ui(panel_key) else {
            return false;
        };
        let rows = self.panel_root(&ui, panel_key).and_then(|root| {
            ui.text_rows_in(
                root,
                &crate::view::shell::widgets::prose_run_key(widget_key),
            )
        });
        self.restore_panel_ui(panel_key, ui);
        let Some((whole, rows)) = rows else {
            return false;
        };
        if rows.is_empty() {
            return true;
        }
        let (row, col) = cell_of(&rows, &whole, byte);
        let last = rows.len() - 1;
        let target = match base {
            KeyCode::Home => rows[row].src.start,
            KeyCode::End => rows[row].src.end,
            KeyCode::Up if row == 0 => 0,
            KeyCode::Up => {
                byte_of(&rows, &whole, row - 1, col as i32).unwrap_or(rows[row - 1].src.end)
            }
            KeyCode::Down if row == last => whole.len(),
            _ => byte_of(&rows, &whole, row + 1, col as i32).unwrap_or(rows[row + 1].src.end),
        };
        self.move_prose_caret(panel_key, widget_key, target, extend);
        true
    }

    fn handle_widget_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        key: &crate::input::keybindings::KeySeq,
    ) {
        // Smart key dispatch: the focused control first, then the panel's
        // own defaults for what it passes.
        if self.widget_control_key(panel_key, key)
            != crate::widgets::kinds::KeyDisposition::Consumed
        {
            self.widget_panel_default_key(panel_key, key);
        }
    }

    /// **The focused control's turn at a key** — the kind's own
    /// `WidgetImpl::on_key`, with its effects applied, and nothing of the
    /// panel's. Its answer decides whether the panel's mode and the panel's
    /// defaults get the key after it (`Pass` / `PassAfter`) or not
    /// (`Consumed`); see `Editor::dispatch_widget_panel_key`.
    fn widget_control_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        key: &crate::input::keybindings::KeySeq,
    ) -> crate::widgets::kinds::KeyDisposition {
        use crate::widgets::kinds::KeyDisposition;
        let panel = match self.widget_registry().get(panel_key) {
            Some(p) => p,
            None => return KeyDisposition::Consumed,
        };
        let focus_key = panel.focus_key.clone();
        // Kind-owned key handling (`docs/internal/retained-mode-ui.md` "Where each surface lives"):
        // the focused widget's impl claims keys its own open popup
        // needs — Text's completion list, Dropdown's option list —
        // and passes everything else through. The popup short-circuit
        // ladders that used to live here are gone; no code at this
        // level knows those popups exist. `PassAfter` covers the
        // dismiss-then-act keys (Enter submitting the form, Tab
        // advancing focus, after closing a non-navigated popup).
        if !focus_key.is_empty() {
            let widget = crate::widgets::find_widget_by_key(&panel.spec, &focus_key).cloned();
            if let Some(widget) = widget {
                // **A rendered-row move over a markdown document is the
                // host's.** `Up`/`Down`/`Home`/`End` there mean the rows the
                // wrap produced, and the kind has neither the width nor the
                // tree; the host reads the rows layout shaped and hands the
                // kind a byte. Everything else on that surface stays the
                // kind's and stays logical.
                if self.prose_vertical_key(panel_key, &widget, &focus_key, key) {
                    return KeyDisposition::Consumed;
                }
                if self.picture_scroll_key(panel_key, &widget, &focus_key, key) {
                    return KeyDisposition::Consumed;
                }
                let mut fx = crate::widgets::kinds::KeyFx::default();
                let viewport = self.widget_viewport(panel_key, &widget, &focus_key);
                let disposition = match self.widget_registry_mut().get_mut(panel_key) {
                    Some(panel_mut) => crate::widgets::kinds::behavior(&widget)
                        .on_key(&widget, &focus_key, panel_mut, viewport, key, &mut fx),
                    None => return KeyDisposition::Consumed,
                };
                if fx.flash_scrollbar {
                    // Keyboard nav in the dock: flash its overlay
                    // scrollbar so the user sees where the selection
                    // sits in the overflowing list even though the
                    // pointer (whose hover normally reveals the bar)
                    // never moved.
                    self.flash_scrollbar(panel_key);
                }
                if let Some(text) = fx.clipboard_copy.take() {
                    self.copy_to_clipboard(text);
                }
                if disposition != crate::widgets::kinds::KeyDisposition::Pass {
                    self.rerender_widget_panel(panel_key);
                }
                let board = matches!(widget, fresh_core::api::WidgetSpec::Board { .. });
                for (event_type, payload) in fx.events {
                    if board && event_type == "move" {
                        self.board_moved_by_key(panel_key, &focus_key, &payload);
                    }
                    self.emit_widget_event(panel_key, focus_key.clone(), event_type, payload);
                }
                if let Some(delta) = fx.focus_advance {
                    self.handle_widget_focus_advance(panel_key, delta);
                }
                return disposition;
            }
        }
        KeyDisposition::Pass
    }

    /// **The panel's own defaults for a key its focused control passed** —
    /// Tab walking the ring, picker-style arrows, Enter on a single-line
    /// field. Runs after the control and after the panel's mode.
    fn widget_panel_default_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        key: &crate::input::keybindings::KeySeq,
    ) {
        let panel = match self.widget_registry().get(panel_key) {
            Some(p) => p,
            None => return,
        };
        let focus_key = panel.focus_key.clone();
        let widget = if focus_key.is_empty() {
            None
        } else {
            crate::widgets::find_widget_by_key(&panel.spec, &focus_key)
        }
        .cloned();
        let widget = widget.as_ref();
        use crossterm::event::KeyCode;
        let Some(key) = key.single().filter(|k| k.mods().is_empty()) else {
            return;
        };
        match key.code() {
            KeyCode::Tab => self.handle_widget_focus_advance(panel_key, 1),
            KeyCode::BackTab => self.handle_widget_focus_advance(panel_key, -1),
            KeyCode::Up | KeyCode::Down | KeyCode::Left | KeyCode::Right => {
                // **An arrow nothing used moves focus by where things are**
                // (`docs/internal/widget-controls-own-interaction.md` R4): the
                // focused control and the panel's mode have both passed it, so
                // it goes to the nearest control on screen in its direction —
                // the traversal policy the panel's interior declares
                // (`fresh_ui::Directional`), not the next stop in Tab order,
                // which in a two-column menu or a form's footer is the wrong
                // one. Tab stays reading order under the same policy.
                //
                // The one exception is the typed-filter panel: ↑/↓ from its
                // single-line filter field reach the panel's picker (a List
                // moves its selection while the field keeps typing; a Tree
                // takes focus), capability-declared by the picker's kind.
                let vertical = matches!(key.code(), KeyCode::Up | KeyCode::Down);
                let from_field = matches!(widget, Some(fresh_core::api::WidgetSpec::Text { .. }));
                let scrollable = self
                    .widget_registry()
                    .get(panel_key)
                    .and_then(|p| find_scrollable_widget_key(&p.spec));
                if let Some(target_key) = scrollable.filter(|_| vertical && from_field) {
                    let delta = if key.code() == KeyCode::Up { -1 } else { 1 };
                    let nav = self
                        .widget_registry()
                        .get(panel_key)
                        .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, &target_key))
                        .map(|w| crate::widgets::kinds::behavior(w).picker_nav())
                        .unwrap_or(crate::widgets::kinds::PickerNav::Skip);
                    match nav {
                        crate::widgets::kinds::PickerNav::Peek => {
                            self.handle_widget_select_move_for_key(panel_key, &target_key, delta);
                            return;
                        }
                        crate::widgets::kinds::PickerNav::TakeFocus => {
                            // set_panel_focus_and_notify seeds the
                            // target's selection to the first visible
                            // row (the kind's on_focus_change).
                            self.set_panel_focus_and_notify(panel_key, target_key.clone());
                            self.rerender_widget_panel(panel_key);
                            return;
                        }
                        crate::widgets::kinds::PickerNav::Skip => {}
                    }
                }
                let dir = match key.code() {
                    KeyCode::Up => fresh_ui::FocusDir::Up,
                    KeyCode::Down => fresh_ui::FocusDir::Down,
                    KeyCode::Left => fresh_ui::FocusDir::Left,
                    _ => fresh_ui::FocusDir::Right,
                };
                self.move_panel_focus(panel_key, dir, 1);
            }
            KeyCode::Enter => {
                if let Some(fresh_core::api::WidgetSpec::Text { .. }) = widget {
                    // Multi-line Enter (newline, or markdown
                    // activate) is kind-owned in on_key; what
                    // reaches here is a single-line field.
                    if let Some(target_key) = self
                        .widget_registry()
                        .get(panel_key)
                        .and_then(|p| find_scrollable_widget_key(&p.spec))
                    {
                        // Picker-style activate, capability-declared
                        // (`activates_on_picker_enter` +
                        // `picker_activate_event`): a single-line
                        // filter input paired with a picker fires that
                        // target's activation on Enter, so the user
                        // can type-then-Enter without tabbing focus.
                        self.fire_picker_activate(panel_key, &target_key);
                    } else {
                        // Form-like UX: Enter commits the field and
                        // moves to the next tabbable widget.
                        self.handle_widget_focus_advance(panel_key, 1);
                    }
                }
            }
            _ => {} // unrecognised key — quietly ignore
        }
    }

    /// Move this panel's focus by `delta` tab stops.
    ///
    /// **Two rings, and which one is authoritative is the tree's answer, not
    /// a count taken from the runtime.** Every host-driven focus move arrives
    /// here — the plugin's `WidgetAction::FocusAdvance`, a kind's
    /// `KeyFx::focus_advance` (Enter committing a field), the smart-key
    /// `Tab` / `Shift+Tab` a plugin's `defineMode` binding produces, and the
    /// arrows on a button-only popup — so this is the one place the choice
    /// can be made once.
    ///
    /// Since S2 a described panel's Tab is the *tree's*: the keyboard layer
    /// names the interior as its focus scope, the fallback declines Tab, and
    /// `default_for_intent` runs `Ui::move_focus`. The box arena's ring below
    /// still exists because a panel with no described interior — an empty
    /// dock, or one the adapter's scope has nothing focusable in — keeps the
    /// key sink and has no tree ring at all. Advancing on the arena while the
    /// tree holds focus writes the registry's key without moving the tree's
    /// focus, and the next Tab then starts from the widget the user has
    /// already left: two rings, disagreeing.
    ///
    /// So the tree is asked whether it is holding this panel's focus —
    /// `has_focus_within(interior_key(slot))`, which is a fact only the tree
    /// has — and if it is, the move is *its* `move_focus` and the registry's
    /// key follows through the `WidgetFocus` mirror. Deliberately not a
    /// "does this panel have focus targets" question put to the runtime: that
    /// is the two-sources-for-one-fact shape that shipped once already
    /// (`c89d25f`), and the runtime cannot know whether the tree's focus is
    /// where its ring would start.
    fn handle_widget_focus_advance(&mut self, panel_key: &crate::widgets::PanelKey, delta: i32) {
        let dir = match delta < 0 {
            true => fresh_ui::FocusDir::Prev,
            false => fresh_ui::FocusDir::Next,
        };
        self.move_panel_focus(panel_key, dir, delta.unsigned_abs());
    }

    /// Move this panel's focus `steps` stops in `dir` — Tab's ring for
    /// Next/Prev, the arrows' directions for the rest. Which stop a direction
    /// reaches is the traversal policy the panel's interior declares
    /// (`fresh_ui::Directional`: by where things are laid out), answered by
    /// the tree on either path below — its own `move_focus` when it holds the
    /// panel's focus, `next_in` over the same registrations when it does not.
    fn move_panel_focus(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        dir: fresh_ui::FocusDir,
        steps: u32,
    ) {
        // The ring is read off the tree, so the tree has to carry the panel
        // as it is now — a mount or a spec update since the last frame is
        // laid out first. See `Editor::shell_description_stale`.
        self.lay_out_if_stale();
        if self.advance_panel_focus_in_tree(panel_key, dir, steps) {
            return;
        }
        // **The tree does not hold this panel's focus** — a mounted but
        // unfocused panel, or a pane-mounted one whose keyboard is the
        // buffer's — so the panel's focus *fact* advances instead, along the
        // ring the tree would walk if it did (`Ui::next_in`). One order and
        // one source: the same registrations, in the same policy's order, as
        // the Tab above. Confined to the nearest focus scope around the
        // focused widget, which is what a `Component`'s trap declares.
        let focus_key = self
            .widget_registry()
            .focus_key(panel_key)
            .map(str::to_string)
            .unwrap_or_default();
        let Some(ui) = self.panel_ui(panel_key) else {
            return;
        };
        let Some(interior) = self.panel_interior(ui, panel_key) else {
            return;
        };
        let from = (!focus_key.is_empty())
            .then(|| ui.find_by_key(&crate::view::shell::widgets::widget_focus_key(&focus_key)))
            .flatten()
            .filter(|f| ui.contains(interior, *f));
        let root = from
            .and_then(|f| ui.enclosing_focus_scope(f))
            .filter(|s| ui.contains(interior, *s))
            .unwrap_or(interior);
        // "Nothing focused" sits *outside* the ring: the first Tab lands on
        // the first widget and the first Shift+Tab on the last, which is what
        // `next_in` answers for a `from` it does not find.
        //
        // **Except on a page whose focus follows its reader**, where nothing
        // focused is not the panel at rest — it is the reader on prose, which
        // on a page that is mostly prose is most rows. Starting at the ring's
        // end there would send every Tab from below the fold to the top of the
        // document: read down to the third level, press Tab, and you are back
        // on the startup switch. So the ring is seeded from where the reader
        // is, and Tab goes on from there. Where the host's seed is, is the
        // host's (`PanelHost::focus_ring_seed`).
        let seed = match from.is_none() {
            true => self.focus_ring_seed(
                panel_key,
                matches!(
                    dir,
                    fresh_ui::FocusDir::Next | fresh_ui::FocusDir::Down | fresh_ui::FocusDir::Right
                ),
            ),
            false => None,
        };
        let from = seed
            .as_deref()
            .and_then(|k| ui.find_by_key(&crate::view::shell::widgets::widget_focus_key(k)))
            .filter(|f| ui.contains(interior, *f))
            .or(from);
        let mut cur = from;
        for _ in 0..steps {
            match ui.next_in(root, cur, dir) {
                Some(n) => cur = Some(n),
                None => break,
            }
        }
        let Some(new) = cur.filter(|c| Some(*c) != from) else {
            return;
        };
        let Some(new_key) = ui
            .key_of(new)
            .as_ref()
            .and_then(crate::view::shell::widgets::widget_key_of)
            .map(str::to_string)
        else {
            return;
        };
        self.set_panel_focus_and_notify(panel_key, new_key);
        self.rerender_widget_panel(panel_key);
    }

    /// Ask the tree to move this panel's focus along its own ring, and report
    /// whether it was the one to answer.
    ///
    /// **The question is `has_focus_within`, and it is put to the tree.**
    /// A panel is on the tree's ring when its keyboard layer named an
    /// interior as its focus scope *and* focus is currently inside it — which
    /// is one lookup and one containment test, both answered from the focus
    /// tree that would do the moving. Anything the host could compute instead
    /// (does this spec have tabbable widgets, is this panel `focused`) is a
    /// second source for a fact the tree already holds, and would be wrong in
    /// exactly the cases that matter: a scope with nothing focusable in it
    /// keeps the sink, and a panel that is not the focused surface has the
    /// tree's focus somewhere else entirely.
    ///
    /// `true` includes **the tree declining to move**: a scope holding one
    /// focusable answers every direction with the element focus is already
    /// on, and `Ui::move_focus` reports that as no move (its own doc says
    /// why — returning `true` there would claim the key). Falling through to
    /// the arena there is precisely the disagreement this exists to prevent:
    /// it would write a focus key the tree's focus is not on, and the user's
    /// next Tab would start from the widget they had already left.
    ///
    /// `false` means there is no tree ring for this panel — no described
    /// interior, nothing in it to focus, a pane-mounted panel, or the panel
    /// is not where focus is — and the box arena is the only ring there is.
    ///
    /// `panel::Interior::has_focus_targets` is *not* this question: it is a
    /// build input, deciding whether the description declares a scope at all,
    /// which has to be answered before the tree exists. It used to be a count
    /// the runtime recorded, which made it a second authority that could go
    /// stale against the spec; it is now the same predicate the tree applies
    /// to the same spec (`widgets::any_on_the_ring`), so it cannot disagree
    /// with the ring it is predicting. Where it is still *incomplete* — a
    /// focusable reachable only inside a card or a shut pop-over — the failure
    /// stays graceful in both directions: the scope is either not declared
    /// (the panel keeps its sink, as before) or declared with nothing in it,
    /// and the test below then answers `false` and this falls through to the
    /// arena rather than to a focus move nobody can see.
    ///
    /// **What this does not fix, stated rather than implied.** A panel that
    /// is mounted but not focused still advances on the arena, so its
    /// registry key (which is what the description paints the focus marker
    /// from) can name a widget the tree's focus is not on. It is settled the
    /// next time focus *enters* the panel, and correctly: the description
    /// marks the registry's focused widget `autofocus`
    /// (`view::shell::widgets::on_the_ring`), so `apply_autofocus` lands the
    /// tree where the marker already is rather than on the scope's first
    /// control — which is the seeding this paragraph used to say was missing,
    /// said as a description rather than as a second writer of the tree's
    /// focus.
    ///
    /// The other moment — a focus move made while the panel is *already*
    /// focused — is the description's too: the mark moves with the registry's
    /// key, and `fresh_ui` re-settles focus onto a mark that moved. No host
    /// call places focus in the tree.
    fn advance_panel_focus_in_tree(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        dir: fresh_ui::FocusDir,
        steps: u32,
    ) -> bool {
        use crate::view::shell::msg::UiFact;
        let Some(mut ui) = self.take_panel_ui(panel_key) else {
            return false;
        };
        // A panel with no keyboard layer (a pane-mounted one) names no
        // scope; its keys arrive by the buffer's route and the arena is its
        // ring.
        let holds = self
            .keyboard_interior(&ui, panel_key)
            .is_some_and(|el| ui.has_focus_within(el));
        if !holds {
            self.restore_panel_ui(panel_key, ui);
            return false;
        }
        // **Take whatever is pending first, and drop it, so what follows is
        // unambiguously this move's.** `Ui::pending_messages` is where
        // framework-initiated activity leaves its facts — what
        // `apply_autofocus` settled on a frame since the last input, and any
        // `request_focus` this dispatch has already made. The editor's own
        // drain is `Editor::apply_settled_shell_messages`, at the head of
        // every `shell_dispatch`; this path can run between two of those, so
        // there can be something here.
        //
        // Dropping it rather than applying it is safe *because of what these
        // facts are*: every one of them names where this tree's focus is, and
        // the move below is about to name that again and write the registry
        // from it. A superseded answer is not worth the re-entrancy of
        // applying messages in the middle of one. Anything else that ever
        // lands in this queue would have to be reconsidered here.
        let _superseded = ui.take_messages();
        // **←/→ out of a tree's row land level with it** (R4, below the
        // control): where the arrow came from is the row the cursor was on,
        // not the whole tree, so it is read before the move.
        let lateral = matches!(dir, fresh_ui::FocusDir::Left | fresh_ui::FocusDir::Right);
        let from_key = self
            .widget_registry()
            .focus_key(panel_key)
            .map(str::to_string)
            .unwrap_or_default();
        // **The move starts where the panel's focus is now**, which the
        // registry says. A plugin's `setFocusKey` writes the registry at
        // once and the tree's focus follows on the next frame; a Tab sent
        // before it would walk from where focus *was*, and in the scope
        // that was (a `Component` it has just left), which held it there.
        // The focus that follows is this move's, so its facts are dropped
        // with the rest above.
        if !from_key.is_empty() {
            let at = self.panel_root(&ui, panel_key).and_then(|root| {
                ui.find_by_key_in(
                    root,
                    &crate::view::shell::widgets::widget_focus_key(&from_key),
                )
            });
            if let Some(el) = at.filter(|el| ui.focused() != Some(*el)) {
                ui.request_focus(el, fresh_ui::SelectionOnFocus::None);
                let _followed = ui.take_messages();
            }
        }
        let origin = lateral
            .then(|| self.tree_cursor_row(&ui, panel_key, &from_key))
            .flatten();
        // `steps` is a count of stops — a zero stays put — so the tree is
        // stepped exactly that many times. `WidgetAction::FocusAdvance`'s own
        // doc only defines ±1, and nothing bundled sends more.
        for _ in 0..steps {
            if !ui.move_focus(dir) {
                break;
            }
        }
        let msgs = ui.take_messages();
        self.restore_panel_ui(panel_key, ui);
        // **One landing, one `focus` event.** Each step raises a
        // `UiFact::WidgetFocus`, and applying them all would tell the plugin
        // about tab stops it was never told about when the arena did this —
        // and would run each intermediate kind's `on_focus_change`. Only the
        // last names where focus ended up; the rest are the walk.
        let last_focus = msgs
            .iter()
            .rposition(|m| matches!(m, UiMsg::Ui(UiFact::WidgetFocus { .. })));
        let msgs: Vec<UiMsg> = msgs
            .into_iter()
            .enumerate()
            .filter(|(i, m)| {
                !matches!(m, UiMsg::Ui(UiFact::WidgetFocus { .. })) || Some(*i) == last_focus
            })
            .map(|(_, m)| m)
            .collect();
        // Default `EventFacts`: they describe the pointer event a message was
        // produced *by*, and there isn't one — the host asked for this move.
        // Nothing on this path reads them (`WidgetFocus`'s applier does not),
        // and inventing a cell would be worse than saying there was none.
        self.apply_ui_messages(msgs);
        if let Some(origin) = origin {
            self.land_tree_level(panel_key, &from_key, origin);
        }
        true
    }

    /// The rows the selected row of tree `key` covers on screen, as
    /// `(top, bottom)`: `None` when `key` is not a tree, nothing is selected,
    /// or the row is not laid out.
    fn tree_cursor_row(
        &self,
        ui: &fresh_ui::Ui<crate::view::shell::msg::UiMsg>,
        panel_key: &crate::widgets::PanelKey,
        key: &str,
    ) -> Option<(i32, i32)> {
        let panel = self.widget_registry().get(panel_key)?;
        let spec = crate::widgets::find_widget_by_key(&panel.spec, key)?;
        let fresh_core::api::WidgetSpec::Tree { item_keys, .. } = spec else {
            return None;
        };
        let sel = crate::widgets::kinds::tree::resolve(spec, key, &panel.instance_states).selected;
        let item = item_keys.get(usize::try_from(sel).ok()?)?;
        let tree = ui.find_by_key_in(
            self.panel_root(ui, panel_key)?,
            &crate::view::shell::widgets::widget_focus_key(key),
        )?;
        let row = ui.find_by_key_in(tree, &fresh_ui::Key::Str(item.clone().into()))?;
        let r = ui.rect(row);
        (r.h > 0).then_some((r.y, r.y + r.h as i32))
    }

    /// After ←/→ moved focus from tree `from_key` into another tree, put the
    /// new tree's cursor on its row nearest `origin` — the rows the cursor
    /// left — rather than wherever that tree's cursor last was, or its first
    /// row: across a board's columns the arrow goes to the card beside the
    /// one you were on. The plugin hears it as a `select`, as from a key.
    fn land_tree_level(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        from_key: &str,
        origin: (i32, i32),
    ) {
        let Some(to_key) = self
            .widget_registry()
            .focus_key(panel_key)
            .map(str::to_string)
            .filter(|k| k != from_key)
        else {
            return;
        };
        let Some(item_keys) = self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, &to_key))
            .and_then(|w| match w {
                fresh_core::api::WidgetSpec::Tree { item_keys, .. } => Some(item_keys.to_vec()),
                _ => None,
            })
        else {
            return;
        };
        let best = {
            let Some(ui) = self.panel_ui(panel_key) else {
                return;
            };
            let Some(tree) = self.panel_root(ui, panel_key).and_then(|root| {
                ui.find_by_key_in(
                    root,
                    &crate::view::shell::widgets::widget_focus_key(&to_key),
                )
            }) else {
                return;
            };
            let view = ui.rect(tree);
            let (view_top, view_bottom) = (view.y, view.y + view.h as i32);
            // Twice each coordinate, so the midpoint stays an integer.
            let mid = origin.0 + origin.1;
            item_keys
                .iter()
                .enumerate()
                .filter_map(|(i, k)| {
                    let row = ui.find_by_key_in(tree, &fresh_ui::Key::Str(k.clone().into()))?;
                    let r = ui.rect(row);
                    let (top, bottom) = (r.y, r.y + r.h as i32);
                    // Only the rows on screen: a windowed list may lay out a
                    // row or two past its edges.
                    if r.h == 0 || bottom <= view_top || top >= view_bottom {
                        return None;
                    }
                    let gap = if mid < 2 * top {
                        2 * top - mid
                    } else if mid >= 2 * bottom {
                        mid - 2 * bottom + 1
                    } else {
                        0
                    };
                    Some((gap, i))
                })
                .min()
                .map(|(_, i)| i)
        };
        let Some(index) = best else {
            return;
        };
        if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
            panel.set_selected_index(&to_key, index as i32);
        }
        self.emit_widget_event(
            panel_key,
            to_key,
            "select".to_string(),
            serde_json::json!({ "index": index, "key": item_keys[index] }),
        );
        self.rerender_widget_panel(panel_key);
    }

    /// Update the panel's focused widget AND fire a
    /// `widget_event { event_type: "focus" }` so plugins can
    /// react. Used by every host-driven focus move — key-driven
    /// Tab / Shift-Tab / Enter focus-advance, click-driven
    /// focus moves, etc. — so plugins never have to predict the
    /// host's focus rules to keep a local mirror in sync.
    ///
    /// No-op when the key isn't actually changing (avoids
    /// spurious events on every render that touches focus).
    fn set_panel_focus_and_notify(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        new_key: String,
    ) {
        let old_key = self
            .widget_registry()
            .focus_key(panel_key)
            .map(|s| s.to_string())
            .unwrap_or_default();
        if old_key == new_key {
            tracing::debug!(
                target: "fresh::dock",
                panel = %panel_key,
                key = %new_key,
                "set_panel_focus_and_notify: no-op (old == new)"
            );
            return;
        }
        tracing::debug!(
            target: "fresh::dock",
            panel = %panel_key,
            old = %old_key,
            new = %new_key,
            "set_panel_focus_and_notify: firing `focus` widget_event"
        );
        self.widget_registry_mut()
            .decide_focus(panel_key, new_key.clone());
        // **The fact is written; the tree follows it on the next frame.** The
        // description marks the registry's focused widget `autofocus`
        // (`view::shell::widgets::on_the_ring`), and `fresh_ui` re-settles
        // focus whenever that mark moves — on the frame that carries it,
        // including a frame that builds the widget for the first time. No
        // host-side call places focus in the tree, so there is nothing to
        // hold back or replay when the element is not there yet.
        self.mark_description_stale();
        // Offer the transition to the kinds: the widget losing focus
        // and the one gaining it each get their `on_focus_change`
        // hook (Tree keeps its selected-row highlight coherent with
        // focus — exactly one focused element). Kind-blind: no Tree
        // match here.
        self.notify_widget_focus_change(panel_key, &old_key, &new_key);
        self.emit_widget_event(
            panel_key,
            new_key.clone(),
            "focus".to_string(),
            serde_json::json!({ "previous": old_key }),
        );
        // **Last, and this is re-entrant on purpose.** On a
        // `focusFollowsCursor` panel the caret is half of what focus is,
        // so it comes along — and moving it re-resolves focus from where
        // it landed, which can disagree with the widget we just focused
        // (`anchor_of_widget` answers a widget's top-left cell;
        // `focus_target_at` answers the nearest control to a column, and
        // on a row with several controls those are not inverses). So:
        //
        //     set_panel_focus_and_notify
        //       └ seat_cursor_on_focused_widget
        //           └ seat_buffer_cursor
        //               └ sync_widget_focus_to_cursor
        //                   └ set_panel_focus_and_notify   (at most once)
        //
        // It terminates because the inner call's guard compares against
        // the reading row the outer one just wrote, and the second-level
        // entry then finds focus and the reader already agreeing.
        // The editor's `seat_focus_depth` makes that an assertion rather
        // than a hope.
        //
        // Placing it *after* the event is the whole reason this is the
        // last statement: with the seat in the middle, a disagreeing
        // resolve fired the inner (final) `focus` event before the outer
        // (already superseded) one, and every plugin mirroring focus from
        // these events — `welcome_screen.ts` does — was left holding the
        // stale key.
        self.focus_decided(panel_key, &new_key);
    }

    /// Offer a panel-focus transition to the kinds: the widget losing
    /// focus and the one gaining it each run their
    /// `WidgetImpl::on_focus_change` hook against the panel state.
    /// The per-kind policy (Tree's selection seeding/clearing) lives
    /// with the kind, not here.
    fn notify_widget_focus_change(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        old_key: &str,
        new_key: &str,
    ) {
        if old_key == new_key {
            return;
        }
        for (key, gained) in [(old_key, false), (new_key, true)] {
            if key.is_empty() {
                continue;
            }
            let Some(spec) = self
                .widget_registry()
                .get(panel_key)
                .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, key))
                .cloned()
            else {
                continue;
            };
            if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                crate::widgets::kinds::behavior(&spec).on_focus_change(panel, key, gained);
            }
        }
    }

    fn handle_widget_activate(&mut self, panel_key: &crate::widgets::PanelKey) {
        // Fire the focused widget's own semantic activation event —
        // the kind decides through `WidgetImpl::activate_event`
        // (Button → "activate" unless disabled, Toggle → "toggle"
        // with the flipped value, everything else: no-op).
        let panel = match self.widget_registry().get(panel_key) {
            Some(p) => p,
            None => return,
        };
        let focus_key = panel.focus_key.clone();
        if focus_key.is_empty() {
            return;
        }
        let ev = crate::widgets::find_widget_by_key(&panel.spec, &focus_key)
            .and_then(|spec| crate::widgets::kinds::behavior(spec).activate_event(spec));
        if let Some((event_type, payload)) = ev {
            self.emit_widget_event(panel_key, focus_key, event_type.to_string(), payload);
        }
    }

    /// Activate the control under `widget_key` by name, focused or not, and
    /// emit what it queues — the plugin's own shortcut for a toolbar control
    /// (`toggleOverlayToolbarWidget`). Dispatch is generic: the kind answers
    /// its activation key through the same `on_key` every panel uses (a
    /// `Toggle` queues `toggle` with the flipped value, a `Button`
    /// `activate`). Nothing happens for an empty key or a key the spec does
    /// not name.
    fn toggle_widget(&mut self, panel_key: &PanelKey, widget_key: &str) {
        if widget_key.is_empty() {
            return;
        }
        let Some(widget) = self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, widget_key))
            .cloned()
        else {
            return;
        };
        let mut fx = crate::widgets::kinds::KeyFx::default();
        let Some(panel) = self.widget_registry_mut().get_mut(panel_key) else {
            return;
        };
        // Every trigger converges on the kind's activation key; Toggle and
        // Button treat Space and Enter identically. A Toggle has no window;
        // the kinds reached here never read it.
        let _ = crate::widgets::kinds::behavior(&widget).on_key(
            &widget,
            widget_key,
            panel,
            crate::widgets::kinds::Viewport::default(),
            &crate::input::keybindings::KeySeq::one(crate::input::keybindings::Key::new(
                crossterm::event::KeyCode::Char(' '),
                crossterm::event::KeyModifiers::NONE,
            )),
            &mut fx,
        );
        self.rerender_widget_panel(panel_key);
        for (event_type, payload) in fx.events {
            self.emit_widget_event(panel_key, widget_key.to_string(), event_type, payload);
        }
    }

    /// Fire the picker target's activation event for its current
    /// selection, capability-driven: the kind declares participation
    /// (`activates_on_picker_enter`) and supplies the event
    /// (`picker_activate_event`) — replaces the per-kind
    /// fire_list_activate / fire_tree_activate pair.
    fn fire_picker_activate(&mut self, panel_key: &crate::widgets::PanelKey, focus_key: &str) {
        let ev = self.widget_registry().get(panel_key).and_then(|panel| {
            let spec = crate::widgets::find_widget_by_key(&panel.spec, focus_key)?;
            let b = crate::widgets::kinds::behavior(spec);
            if !b.activates_on_picker_enter() {
                return None;
            }
            b.picker_activate_event(spec, focus_key, panel)
        });
        if let Some((event_type, payload)) = ev {
            self.emit_widget_event(panel_key, focus_key.to_string(), event_type, payload);
        }
    }

    fn handle_widget_select_move(&mut self, panel_key: &crate::widgets::PanelKey, delta: i32) {
        let focus_key = match self.widget_registry().get(panel_key) {
            Some(p) => p.focus_key.clone(),
            None => return,
        };
        if focus_key.is_empty() {
            return;
        }
        self.handle_widget_select_move_for_key(panel_key, &focus_key, delta);
    }

    /// Shared shell for host paths that run a kind-owned mutation
    /// outside the focused-key dispatch (the picker-style Up/Down
    /// forwarding to a sibling scrollable): resolve the widget's spec
    /// node, run the mutation, repaint, and apply the queued `KeyFx`.
    fn with_kind_mutation(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
        f: impl FnOnce(
            &fresh_core::api::WidgetSpec,
            &str,
            &mut crate::widgets::WidgetPanelState,
            &mut crate::widgets::kinds::KeyFx,
        ),
    ) {
        if widget_key.is_empty() {
            return;
        }
        let widget = match self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, widget_key))
        {
            Some(w) => w.clone(),
            None => return,
        };
        let mut fx = crate::widgets::kinds::KeyFx::default();
        match self.widget_registry_mut().get_mut(panel_key) {
            Some(panel) => f(&widget, widget_key, panel, &mut fx),
            None => return,
        }
        if fx.flash_scrollbar {
            self.flash_scrollbar(panel_key);
        }
        if let Some(text) = fx.clipboard_copy.take() {
            self.copy_to_clipboard(text);
        }
        self.rerender_widget_panel(panel_key);
        for (event_type, payload) in fx.events {
            self.emit_widget_event(panel_key, widget_key.to_string(), event_type, payload);
        }
        if let Some(delta) = fx.focus_advance {
            self.handle_widget_focus_advance(panel_key, delta);
        }
    }

    /// Same as [`handle_widget_select_move`] but targets an explicit
    /// `List` widget key instead of the panel's focused widget. Used
    /// by the picker-style smart-key dispatch — `Up`/`Down` on a
    /// focused filter input route to the first scrollable widget in
    /// the panel without changing focus. Thin shell over the same
    /// kind-owned mutation `List::on_key` uses.
    fn handle_widget_select_move_for_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
        delta: i32,
    ) {
        self.with_kind_mutation(panel_key, widget_key, |spec, key, panel, fx| {
            crate::widgets::kinds::list::select_move(spec, key, panel, delta, fx);
        });
    }

    /// Scroll one *named* widget's own window by a wheel notch.
    ///
    /// **The same `on_wheel`, reached by name instead of by rectangle.**
    /// The runtime used to find the widget by hit-testing the text
    /// projection's box arena, which a described panel has no layout for; the
    /// tree hit-tests its own nodes and says which widget the notch landed on,
    /// and this is the other end of that. Nothing else differs: the kind
    /// decides what a notch means and whether it took it, and a widget that
    /// moved gets the panel re-rendered.
    ///
    /// Returns `true` when the widget consumed the notch. Today the only
    /// caller is a `Text`'s open completion list — see
    /// [`UiFact::WidgetWheel`](crate::view::shell::msg::UiFact::WidgetWheel)
    /// for why that is the one window in a described panel the tree cannot
    /// own.
    fn wheel_widget_by_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
        delta: i32,
    ) -> bool {
        if widget_key.is_empty() {
            return false;
        }
        let Some(spec) = self
            .widget_registry()
            .get(panel_key)
            .map(|p| p.spec.clone())
        else {
            return false;
        };
        let Some(widget) = crate::widgets::find_widget_by_key(&spec, widget_key) else {
            return false;
        };
        let viewport = self.widget_viewport(panel_key, widget, widget_key);
        let Some(panel) = self.widget_registry_mut().get_mut(panel_key) else {
            return false;
        };
        if !crate::widgets::kinds::behavior(widget)
            .on_wheel(widget, widget_key, panel, viewport, delta)
        {
            return false;
        }
        self.rerender_widget_panel(panel_key);
        true
    }

    /// Pan the keyed widget sideways by `delta` display columns.
    ///
    /// The runtime's counterpart to [`Self::wheel_widget_by_key`], and it does
    /// not go through a kind: a pan moves the panel's own fold rather than a
    /// window a kind resolves, so there is nothing for a `Tree` or a `List` to
    /// decide. What each kind decides is whether it *honours* the fold, which
    /// it does at paint time by threading it into `render_tree_row` — and
    /// [`pan_bounds`] answers that same question from the spec, so a notch over
    /// a kind that cannot show a pan falls through instead of being swallowed.
    ///
    /// [`pan_bounds`]: crate::widgets::render::pan_bounds
    fn pan_widget_by_key(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
        delta: i32,
    ) -> bool {
        if widget_key.is_empty() {
            return false;
        }
        let Some(spec) = self
            .widget_registry()
            .get(panel_key)
            .map(|p| p.spec.clone())
        else {
            return false;
        };
        let Some(widget) = crate::widgets::find_widget_by_key(&spec, widget_key) else {
            return false;
        };
        let viewport = self.widget_viewport(panel_key, widget, widget_key);
        let bounds = crate::widgets::render::pan_bounds(widget, viewport.cols, None);
        let Some(panel) = self.widget_registry_mut().get_mut(panel_key) else {
            return false;
        };
        if !panel.pan_h(widget_key, Some(delta), bounds) {
            return false;
        }
        self.rerender_widget_panel(panel_key);
        true
    }

    /// **Does the tree describe this panel's interior** — and it does for
    /// every mounted panel. The dock, the floating modal, a sidebar section
    /// and a pane all describe what is mounted in them; the pane-mounted class
    /// that rode the buffer's scroll and kept the text projection is gone
    /// (design §3.5). What is left to ask is whether the panel is mounted.
    fn panel_is_the_trees(&self, panel_key: &crate::widgets::PanelKey) -> bool {
        self.widget_registry().get(panel_key).is_some()
    }

    /// Fire `widget_event { event_type: "activate" }` for the focused
    /// Tree's currently-selected node. Mirrors `fire_list_activate`
    /// — the plugin's handler decides what "activate" means
    /// (open the file, run an action, etc.).
    /// Walk every panel rendering into `buffer_id` and return the
    /// first one whose currently-focused widget is a `Text`.
    /// Returns `None` when no such panel exists (e.g. when the
    /// buffer is a regular text buffer, or the panel has focus on
    /// a `Button` / `List` / etc.).
    ///
    /// This is the universal hook the clipboard ops use to route
    /// Paste / Copy / Cut / Select-All to a focused widget text
    /// field instead of the underlying buffer. Same idea as the
    /// existing Prompt and FileExplorer branches in the clipboard
    /// path, generalised: any plugin-mounted Text widget that has
    /// focus wins over the underlying buffer.
    fn focused_text_widget_panel_for_buffer(
        &self,
        buffer_id: crate::model::event::BufferId,
    ) -> Option<crate::widgets::PanelKey> {
        self.widget_registry()
            .panels_for_buffer(buffer_id)
            .into_iter()
            .find(|panel_key| self.panel_focused_widget_is_text(panel_key))
    }

    /// True when `panel_key`'s currently-focused widget is a `Text`
    /// field (so it can accept clipboard insertion). `false` when the
    /// panel is gone, has no focus, or focus rests on a non-text
    /// widget (`Button` / `List` / `Toggle` / …). This is the shared
    /// predicate behind both the buffer-mounted paste routing
    /// (`focused_text_widget_panel_for_buffer`) and the floating-panel
    /// bracketed-paste routing (`paste_bracketed_into_focused_panel`).
    fn panel_focused_widget_is_text(&self, panel_key: &crate::widgets::PanelKey) -> bool {
        let Some(panel) = self.widget_registry().get(panel_key) else {
            return false;
        };
        if panel.focus_key.is_empty() {
            return false;
        }
        // A read-only or markdown `Text` is somewhere you *read*, not
        // somewhere you type — and this predicate now decides whether a
        // printable key reaches the mode's bindings at all, so calling a
        // rendered document "focused text input" would divert every
        // character into a field that discards it.
        matches!(
            crate::widgets::find_widget_by_key(&panel.spec, &panel.focus_key),
            Some(fresh_core::api::WidgetSpec::Text {
                read_only: false,
                markdown: false,
                ..
            })
        )
    }

    /// Read the currently-selected text from the focused `Text`
    /// widget on the given panel, or `None` when nothing is
    /// selected (no anchor, or anchor == cursor). Used by the
    /// host-side Copy / Cut routing path.
    /// Select-all in the focused widget. ONE owner for the behavior:
    /// the kind's own `C-a` arm (`Text::on_key`) — this shell only
    /// translates the host action into the kind vocabulary. Returns
    /// true when a panel existed to receive it (the action is
    /// consumed either way so it doesn't fall through to the buffer).
    fn handle_widget_select_all(&mut self, panel_key: &crate::widgets::PanelKey) -> bool {
        if self.widget_registry().get(panel_key).is_none() {
            return false;
        }
        self.handle_widget_key(
            panel_key,
            &crate::input::keybindings::KeySeq::one(crate::input::keybindings::Key::new(
                crossterm::event::KeyCode::Char('a'),
                crossterm::event::KeyModifiers::CONTROL,
            )),
        );
        true
    }

    /// Copy in the focused widget — routed through the kind's `C-c`
    /// arm (one owner; the kind decides what "copy" means, including
    /// consuming with an empty selection so the action never falls
    /// through to the buffer's copy path).
    fn handle_widget_copy(&mut self, panel_key: &crate::widgets::PanelKey) -> bool {
        if self.widget_registry().get(panel_key).is_none() {
            return false;
        }
        self.handle_widget_key(
            panel_key,
            &crate::input::keybindings::KeySeq::one(crate::input::keybindings::Key::new(
                crossterm::event::KeyCode::Char('c'),
                crossterm::event::KeyModifiers::CONTROL,
            )),
        );
        true
    }

    /// Cut in the focused widget — routed through the kind's `C-x`
    /// arm (one owner; the read-only/markdown cut-degrades-to-copy
    /// policy lives there, once).
    fn handle_widget_cut(&mut self, panel_key: &crate::widgets::PanelKey) -> bool {
        if self.widget_registry().get(panel_key).is_none() {
            return false;
        }
        self.handle_widget_key(
            panel_key,
            &crate::input::keybindings::KeySeq::one(crate::input::keybindings::Key::new(
                crossterm::event::KeyCode::Char('x'),
                crossterm::event::KeyModifiers::CONTROL,
            )),
        );
        true
    }

    /// Insert `text` at the focused widget Text's cursor (replacing
    /// any active selection). Used by the host-side Paste routing
    /// path; `text` is already line-ending-normalised by the
    /// caller (CRLF / CR → LF). `TextEdit::insert_str` strips
    /// embedded newlines when the editor is single-line.
    fn handle_widget_insert_str(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        text: &str,
    ) -> bool {
        if self.widget_registry().get(panel_key).is_none() {
            return false;
        }
        // Read-only / markdown documents accept no insertion — but the
        // paste is still consumed (it must not leak into the buffer
        // behind the panel).
        if self.focused_text_mode(panel_key).1 {
            return true;
        }
        let owned = text.to_string();
        self.with_focused_text_editor(panel_key, move |editor| {
            editor.insert_str(&owned);
        });
        true
    }

    /// Apply a mutating operation to the focused `Text` widget's
    /// `TextEdit` — the host shell over the kind-owned
    /// `kinds::text::apply_edit` (seeding, no-op detection, and the
    /// `change` event live there, once). Repaints and fires the
    /// queued events; returns true when the op produced a visible
    /// change.
    fn with_focused_text_editor<F>(&mut self, panel_key: &crate::widgets::PanelKey, op: F) -> bool
    where
        F: FnOnce(&mut crate::primitives::text_edit::TextEdit),
    {
        let focus_key = match self.widget_registry().get(panel_key) {
            Some(p) if !p.focus_key.is_empty() => p.focus_key.clone(),
            _ => return false,
        };
        let widget = match self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| crate::widgets::find_widget_by_key(&p.spec, &focus_key))
        {
            Some(w) => w.clone(),
            None => return false,
        };
        let mut fx = crate::widgets::kinds::KeyFx::default();
        let changed = match self.widget_registry_mut().get_mut(panel_key) {
            Some(panel) => {
                crate::widgets::kinds::text::apply_edit(&widget, &focus_key, panel, &mut fx, op)
            }
            None => return false,
        };
        if changed {
            self.rerender_widget_panel(panel_key);
        }
        for (event_type, payload) in fx.events {
            self.emit_widget_event(panel_key, focus_key.clone(), event_type, payload);
        }
        changed
    }

    /// Reposition a just-focused Text widget's cursor to the byte under
    /// a mouse click (#2573). `byte_in_field` is the click's byte offset
    /// within *the field's own* rendered row; `payload` is the `focus`
    /// event's payload, which carries the value-layout breadcrumbs the
    /// renderer stamped on it (`valueInnerStart` and the truncation
    /// fields). Maps that byte back to a value byte, moves the cursor, and
    /// fires `change` so a plugin mirroring the cursor position (e.g. Search
    /// & Replace) stays in sync.
    ///
    /// **One coordinate space, and the caller puts the click in it.**
    /// `valueInnerStart` is relative to the field's own rendered text
    /// (gutter + label + `[`), and the pass that composes two fields onto one
    /// line (Search + Replace) shifts the `HitArea`'s byte range without
    /// shifting the payload — so a caller resolving through the text
    /// projection's rows subtracts the matched hit's `byte_start` before
    /// calling. This used to take that offset as a parameter and subtract it
    /// here, which meant the described path, whose byte is field-relative
    /// already, had to add it on first.
    ///
    /// A no-op for events without the layout payload (older render paths,
    /// non-text widgets) or when the clicked widget isn't the focused
    /// one — the caller is expected to focus it first.
    fn reposition_widget_text_cursor_from_click(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget_key: &str,
        byte_in_field: usize,
        payload: &serde_json::Value,
    ) {
        let inner_start = match payload.get("valueInnerStart").and_then(|v| v.as_u64()) {
            Some(v) => v as usize,
            None => return,
        };
        // The cursor op below targets the panel's *focused* widget; guard
        // that focus already landed on the clicked field so a stray call
        // can't move an unrelated field's cursor.
        let is_focused = self
            .widget_registry()
            .get(panel_key)
            .map(|p| p.focus_key == widget_key)
            .unwrap_or(false);
        if !is_focused {
            return;
        }
        let value_len = payload
            .get("valueLen")
            .and_then(|v| v.as_u64())
            .unwrap_or(0) as usize;
        let dropped = payload
            .get("valueDropped")
            .and_then(|v| v.as_u64())
            .unwrap_or(0) as usize;
        let ellipsis = payload
            .get("ellipsisBytes")
            .and_then(|v| v.as_u64())
            .unwrap_or(0) as usize;

        // Translate the click's field byte → value byte (shared with the
        // Settings UI via `crate::widgets`). The click is already field-
        // relative, so there is no row offset left to take off: `byte_start`
        // is 0.
        let value_byte = crate::widgets::row_byte_to_value_byte(
            byte_in_field,
            0,
            inner_start,
            dropped,
            ellipsis,
            value_len,
        );

        self.with_focused_text_editor(panel_key, |editor| editor.set_cursor_from_flat(value_byte));
    }

    /// Apply a non-printable editing key to the focused text widget —
    /// the host shell over the kind-owned `kinds::text::text_key`
    /// (the shared text-key table, read-only gating, and markdown
    /// Enter-as-activate live there). Kept as an Editor entry point
    /// for the plugin-facing `WidgetAction::TextInputKey`.
    fn handle_widget_text_key(&mut self, panel_key: &crate::widgets::PanelKey, key: &str) {
        let focus_key = match self.widget_registry().get(panel_key) {
            Some(p) if !p.focus_key.is_empty() => p.focus_key.clone(),
            _ => return,
        };
        let Some(press) = crate::input::keybindings::parse_key_press(key) else {
            tracing::debug!(target: "fresh::widgets", %key, "text input key did not parse; dropped");
            return;
        };
        self.with_kind_mutation(panel_key, &focus_key, |spec, wkey, panel, fx| {
            crate::widgets::kinds::text::text_key(spec, wkey, panel, press, fx);
        });
    }

    /// `(markdown, read_only)` for the panel's focused widget —
    /// `kinds::text::mode` on its spec; `(false, false)` for a
    /// non-Text focus.
    fn focused_text_mode(&self, panel_key: &crate::widgets::PanelKey) -> (bool, bool) {
        let Some(panel) = self.widget_registry().get(panel_key) else {
            return (false, false);
        };
        if panel.focus_key.is_empty() {
            return (false, false);
        }
        match crate::widgets::find_widget_by_key(&panel.spec, &panel.focus_key) {
            Some(spec) => crate::widgets::kinds::text::mode(spec),
            None => (false, false),
        }
    }

    /// Insert printable / IME-committed text at the focused text
    /// widget's cursor. Same path for single-line and multi-line —
    /// `TextEdit::insert_str` strips `\n` automatically when the
    /// editor was constructed single-line. `text` may be a single
    /// codepoint, a grapheme cluster, or a multi-codepoint IME
    /// commit; `insert_str` handles each identically.
    /// Typed text goes to the focused widget's kind (`WidgetImpl::on_text`):
    /// a field inserts it, a number cell reads its digits, and a kind with
    /// nothing to type into passes — the same dispatch a named key gets.
    fn handle_widget_text_char(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        text: &str,
    ) -> crate::widgets::kinds::KeyDisposition {
        use crate::widgets::kinds::KeyDisposition;
        if text.is_empty() {
            return KeyDisposition::Pass;
        }
        let Some(panel) = self.widget_registry().get(panel_key) else {
            return KeyDisposition::Pass;
        };
        let focus_key = panel.focus_key.clone();
        let Some(widget) = crate::widgets::find_widget_by_key(&panel.spec, &focus_key).cloned()
        else {
            return KeyDisposition::Pass;
        };
        let mut fx = crate::widgets::kinds::KeyFx::default();
        let disposition = match self.widget_registry_mut().get_mut(panel_key) {
            Some(panel_mut) => crate::widgets::kinds::behavior(&widget)
                .on_text(&widget, &focus_key, panel_mut, text, &mut fx),
            None => return KeyDisposition::Pass,
        };
        if disposition != KeyDisposition::Pass {
            self.rerender_widget_panel(panel_key);
        }
        for (event_type, payload) in fx.events {
            self.emit_widget_event(panel_key, focus_key.clone(), event_type, payload);
        }
        disposition
    }

    /// Put a markdown document's caret on `byte`, extending the selection
    /// from its anchor when `extend`, and ask the run's viewport to bring the
    /// row holding that byte into its window. The row is layout's answer —
    /// the tree wrapped the text — which is why the reveal goes through the
    /// anchor rather than through a scroll the host computes.
    fn move_prose_caret(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        widget: &str,
        byte: usize,
        extend: bool,
    ) {
        let moved = match self
            .widget_registry_mut()
            .get_mut(panel_key)
            .and_then(|p| p.instance_states.get_mut(widget))
        {
            Some(crate::widgets::WidgetInstanceState::Text { editor, .. }) => {
                match extend {
                    true => editor.set_cursor_from_flat_selecting(byte),
                    false => editor.set_cursor_from_flat(byte),
                }
                true
            }
            _ => false,
        };
        if !moved {
            return;
        }
        self.prose_reveal(panel_key)
            .reveal_byte(crate::view::shell::widgets::prose_run_key(widget), byte);
        self.mark_description_stale();
    }

    /// The length of a markdown document's text, for a drag past its end.
    fn prose_len(&self, panel_key: &crate::widgets::PanelKey, widget: &str) -> usize {
        match self
            .widget_registry()
            .get(panel_key)
            .and_then(|p| p.instance_states.get(widget))
        {
            Some(crate::widgets::WidgetInstanceState::Text { editor, .. }) => editor.value().len(),
            _ => 0,
        }
    }

    /// Apply a `WidgetMutation` in place, then re-render the panel.
    /// This is the IPC fast path: the plugin doesn't re-transmit
    /// the full spec; it sends one targeted change. The host
    /// mutates the registry's spec / instance state and re-renders
    /// against the just-mutated state.
    fn handle_widget_mutate(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        mutation: fresh_core::api::WidgetMutation,
    ) {
        use fresh_core::api::WidgetMutation;

        // Look up the panel; bail if unknown.
        if self.widget_registry().get(panel_key).is_none() {
            tracing::debug!(
                "WidgetMutate for unknown panel {} ignored (not mounted)",
                panel_key
            );
            return;
        }

        match mutation {
            WidgetMutation::SetValue {
                widget_key,
                value,
                cursor_byte,
            } => {
                // Value+cursor live in instance state for the unified
                // Text widget. Preserve `scroll` and `multiline` from
                // the previous editor across the mutation so
                // multi-line viewport offsets don't snap on a
                // plugin-driven update; the renderer re-clamps next
                // render anyway.
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    // Preserve `scroll` + `multiline` so plugin-
                    // driven SetValue doesn't snap the viewport,
                    // and preserve `completions` /
                    // `completion_selected_index` so the popup
                    // (if open) doesn't disappear on a value
                    // mutation that happens to land while the
                    // user is mid-keystroke.
                    let (scroll, multiline, completions, sel_idx, scroll_off, navigated) =
                        match panel.instance_states.get(&widget_key) {
                            Some(crate::widgets::WidgetInstanceState::Text {
                                editor,
                                scroll,
                                completions,
                                completion_selected_index,
                                completion_scroll_offset,
                                completion_navigated,
                                ..
                            }) => (
                                *scroll,
                                editor.multiline,
                                completions.clone(),
                                *completion_selected_index,
                                *completion_scroll_offset,
                                *completion_navigated,
                            ),
                            _ => (0u32, true, Vec::new(), 0usize, 0u32, false),
                        };
                    let mut editor = if multiline {
                        crate::primitives::text_edit::TextEdit::with_text(&value)
                    } else {
                        crate::primitives::text_edit::TextEdit::single_line_with_text(&value)
                    };
                    let target = match cursor_byte {
                        Some(c) if c >= 0 => (c as usize).min(value.len()),
                        _ => value.len(),
                    };
                    editor.set_cursor_from_flat(target);
                    panel.instance_states.insert(
                        widget_key,
                        crate::widgets::WidgetInstanceState::Text {
                            editor,
                            scroll,
                            completions,
                            completion_selected_index: sel_idx,
                            completion_scroll_offset: scroll_off,
                            completion_navigated: navigated,
                        },
                    );
                }
            }
            WidgetMutation::SetChecked {
                widget_key,
                checked,
            } => {
                // Toggle checked lives in the spec (not instance
                // state). Walk the spec, find the Toggle by key,
                // mutate.
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    crate::widgets::set_toggle_checked_in_spec(
                        std::rc::Rc::make_mut(&mut panel.spec),
                        &widget_key,
                        checked,
                    );
                }
            }
            WidgetMutation::SetSelectedIndex { widget_key, index } => {
                // Selected index lives in instance state for both List
                // and Tree widgets — dispatch on the existing variant so
                // a plugin-driven selection move on a Tree (e.g. Search &
                // Replace "next match") actually updates the Tree instead
                // of clobbering it with a List state (which drops the
                // expanded-keys set and never moves the highlight).
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    panel.set_selected_index(&widget_key, index);
                }
            }
            WidgetMutation::SetSelectedKey { widget_key, key } => {
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    panel.set_selected_key(&widget_key, &key);
                }
            }
            WidgetMutation::SetNumber { widget_key, value } => {
                // Number value is host-owned instance state; clamp to
                // the widget's bounds and write it. The trailing
                // rerender repaints. No `change` event — a plugin-driven
                // set is not a user edit (matches SetValue).
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    if let Some(spec) = crate::widgets::find_widget_by_key(&panel.spec, &widget_key)
                    {
                        let state = crate::widgets::kinds::number::set_value_state(spec, value);
                        panel.instance_states.insert(widget_key.clone(), state);
                    }
                }
            }
            WidgetMutation::SetDropdown { widget_key, index } => {
                // Dropdown selected index is host-owned instance state;
                // clamp to the option set and write it. The trailing
                // rerender repaints. No `change` event (matches SetValue).
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    if let Some(spec) = crate::widgets::find_widget_by_key(&panel.spec, &widget_key)
                    {
                        let state = crate::widgets::kinds::dropdown::set_index_state(
                            spec,
                            panel.instance_states.get(&widget_key),
                            index,
                        );
                        panel.instance_states.insert(widget_key.clone(), state);
                    }
                }
            }
            WidgetMutation::SetDualIncluded {
                widget_key,
                included,
            } => {
                // DualList included order is host-owned instance state;
                // drop unknown values and preserve/reset cursors. The
                // trailing rerender repaints. No `change` event.
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    if let Some(spec) = crate::widgets::find_widget_by_key(&panel.spec, &widget_key)
                    {
                        let state = crate::widgets::kinds::dual_list::set_included_state(
                            spec,
                            panel.instance_states.get(&widget_key),
                            &included,
                        );
                        panel.instance_states.insert(widget_key.clone(), state);
                    }
                }
            }
            WidgetMutation::SetCompletions { widget_key, items } => {
                // Update completion popup state on a Text widget.
                // Non-empty `items` opens the popup and resets the
                // host-managed selection to the top candidate;
                // empty closes it. The candidates are host state a
                // field nobody has typed in does not have yet, so this
                // is one of the handlers that seeds it
                // (`text::ensure_text_state`).
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    if let Some(widget) =
                        crate::widgets::find_widget_by_key(&panel.spec, &widget_key).cloned()
                    {
                        crate::widgets::kinds::text::ensure_text_state(&widget, &widget_key, panel);
                    }
                    if let Some(crate::widgets::WidgetInstanceState::Text {
                        completions,
                        completion_selected_index,
                        completion_scroll_offset,
                        completion_navigated,
                        ..
                    }) = panel.instance_states.get_mut(&widget_key)
                    {
                        // A combo box's ↓ asked for this list and marked the
                        // empty one entered, so its first candidate is
                        // highlighted as it arrives (`kinds::text` — an empty
                        // list is otherwise never entered).
                        let stepped_in = completions.is_empty() && *completion_navigated;
                        *completions = items;
                        *completion_selected_index = 0;
                        *completion_scroll_offset = 0;
                        // Otherwise a (re)opened popup is not yet "entered":
                        // Tab / Enter act on the form until the user steps in
                        // with ↑/↓. (Closing — empty `items` — also resets
                        // it, harmlessly.)
                        *completion_navigated = stepped_in && !completions.is_empty();
                    }
                }
            }
            WidgetMutation::SetItems {
                widget_key,
                items,
                item_keys,
            } => {
                // List items live in the spec.
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    crate::widgets::set_list_items_in_spec(
                        std::rc::Rc::make_mut(&mut panel.spec),
                        &widget_key,
                        items,
                        item_keys,
                    );
                }
            }
            WidgetMutation::SetExpandedKeys { widget_key, keys } => {
                // Tree expanded_keys lives in instance state.
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    // Selection carries through the one resolver, so a
                    // mutation on a tree nobody has touched keeps the spec's
                    // seeded selection instead of blanking it. The scroll
                    // offset is not here at all any more — it is the
                    // viewport's.
                    let prev_sel =
                        match crate::widgets::find_widget_by_key(&panel.spec, &widget_key) {
                            Some(spec) => {
                                let r = crate::widgets::kinds::tree::resolve(
                                    spec,
                                    &widget_key,
                                    &panel.instance_states,
                                );
                                r.selected
                            }
                            None => -1,
                        };
                    let expanded: std::collections::HashSet<String> = keys.into_iter().collect();
                    panel.instance_states.insert(
                        widget_key,
                        crate::widgets::WidgetInstanceState::Tree {
                            selected_index: prev_sel,
                            expanded_keys: expanded,
                        },
                    );
                }
            }
            WidgetMutation::SetCheckedKeys {
                widget_key,
                checked,
                keys,
            } => {
                // Tree node `checked` lives in the spec (not instance
                // state) — the plugin is the source of truth and can
                // re-derive the boolean from its model on every spec
                // emit. The mutator just stamps the new value into the
                // matching nodes so the next render reflects it
                // immediately, without round-tripping through the
                // plugin.
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    crate::widgets::set_tree_checked_keys_in_spec(
                        std::rc::Rc::make_mut(&mut panel.spec),
                        &widget_key,
                        checked,
                        &keys,
                    );
                }
            }
            WidgetMutation::AppendTreeNodes {
                widget_key,
                new_nodes,
                new_item_keys,
            } => {
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    crate::widgets::append_tree_nodes_in_spec(
                        std::rc::Rc::make_mut(&mut panel.spec),
                        &widget_key,
                        new_nodes,
                        new_item_keys,
                    );
                }
            }
            WidgetMutation::SetRawEntries {
                widget_key,
                entries,
            } => {
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    crate::widgets::set_raw_entries_in_spec(
                        std::rc::Rc::make_mut(&mut panel.spec),
                        &widget_key,
                        entries,
                    );
                }
            }
            WidgetMutation::SetTitle { widget_key, title } => {
                if let Some(panel) = self.widget_registry_mut().get_mut(panel_key) {
                    crate::widgets::set_title_in_spec(
                        std::rc::Rc::make_mut(&mut panel.spec),
                        &widget_key,
                        title,
                    );
                }
            }
            WidgetMutation::SetFocusKey { widget_key } => {
                // Panel-level focus is a fact of the registry, not of the
                // spec. The description marks the widget it names `autofocus`
                // and the tree follows the mark on the next frame — the one
                // that builds the widget, when the same plugin turn introduced
                // it — so nothing here places focus in the tree. A key naming
                // no tabbable is clamped by `rerender_widget_panel` below, the
                // same as an empty key. No `focus` event: the plugin asked for
                // this one, and `set_panel_focus_and_notify` exists for the
                // moves it did not ask for.
                self.widget_registry_mut()
                    .decide_focus(panel_key, widget_key.clone());
                // On a `focusFollowsCursor` page the reading row is half of
                // what focus *is*, so it comes along here too — a plugin that
                // focuses its search field from a hotkey means the reader to
                // be at that field. Still no `focus` event: the plugin asked
                // for this one.
                self.focus_set_by_plugin(panel_key, &widget_key);
                self.mark_description_stale();
            }
            WidgetMutation::PreviewTreeMove {
                widget_key,
                source_key,
                after_key,
                label,
            } => {
                self.start_move_preview(panel_key, widget_key, source_key, after_key, label);
            }
            WidgetMutation::EndTreeMovePreview { widget_key, commit } => {
                self.end_move_preview(panel_key, &widget_key, commit);
            }
        }

        // Re-render with the mutated state. `rerender_widget_panel`
        // reads the registry's current spec + instance state and
        // pushes the result through the buffer.
        self.rerender_widget_panel(panel_key);
    }

    /// Mount `spec` as panel `panel_key` in buffer `buffer_id`: its instance
    /// state resolved from nothing, its focus from the spec.
    fn mount_widget_panel(
        &mut self,
        panel_key: crate::widgets::PanelKey,
        buffer_id: crate::model::event::BufferId,
        spec: fresh_core::api::WidgetSpec,
        options: &fresh_core::api::WidgetPanelOptions,
    ) {
        // The description reads what this writes; see
        // `Editor::shell_description_stale`.
        self.mark_description_stale();
        // Mount = clean slate. Instance state and focus key reset
        // so a plugin that re-mounts (e.g. reopening a panel with
        // a fresh prefill) sees its spec values take effect. To
        // *preserve* state across renders, the plugin uses Update.
        let ink = self.panel_markdown_ink();
        let out = crate::widgets::resolve_panel(
            &spec,
            &std::collections::HashMap::new(),
            "",
            options.auto_focus_first(),
            Some(ink.ctx()),
        );
        self.widget_registry_mut().mount(
            panel_key.clone(),
            buffer_id,
            spec,
            out.instance_states,
            out.focus_key,
            options.auto_focus_first(),
            options.page(),
            options.focus_follows_cursor(),
        );
    }

    /// Replace panel `panel_key`'s spec, its instance state carried over by
    /// key.
    fn update_widget_panel(
        &mut self,
        panel_key: &crate::widgets::PanelKey,
        spec: fresh_core::api::WidgetSpec,
    ) {
        // The description reads what this writes; see
        // `Editor::shell_description_stale`.
        self.mark_description_stale();
        self.spec_replaced(panel_key, &spec);
        let prev = match self.widget_registry().instance_states(panel_key) {
            Some(s) => s.clone(),
            None => {
                tracing::debug!(
                    "UpdateWidgetPanel for unknown panel {} ignored (not mounted)",
                    panel_key
                );
                return;
            }
        };
        let prev_focus = self
            .widget_registry()
            .focus_key(panel_key)
            .map(|s| s.to_string())
            .unwrap_or_default();
        // The policy the mount set, not a fresh default: a repaint that
        // resolved focus differently from the mount is exactly the drift
        // `auto_focus_first` exists to prevent.
        let auto_focus_first = self
            .widget_registry()
            .get(panel_key)
            .map(|p| p.auto_focus_first)
            .unwrap_or(true);
        let ink = self.panel_markdown_ink();
        let out = crate::widgets::resolve_panel(
            &spec,
            &prev,
            &prev_focus,
            auto_focus_first,
            Some(ink.ctx()),
        );
        match self
            .widget_registry_mut()
            .update(panel_key, spec, out.instance_states, out.focus_key)
        {
            // The buffer's rows are the tree's, written once the frame lays
            // the new spec out — see `app::pane_mirror`.
            Ok(_) => {}
            Err(()) => {
                tracing::debug!(
                    "UpdateWidgetPanel for unknown panel {} ignored (not mounted)",
                    panel_key
                );
            }
        }
    }

    /// The tree's ring reporting a landing on `widget`: one of the deciders
    /// of the panel's focus fact, through the same door as every other. A
    /// landing the fact already names is the echo of the tree following it,
    /// and is a no-op; a landing it does not name is the ring having moved,
    /// and the fact follows. The plugin is told, exactly as a click-to-focus
    /// tells it.
    fn focus_landed(&mut self, panel_key: &PanelKey, widget: String) {
        if self.widget_registry().focus_key(panel_key) == Some(widget.as_str()) {
            return;
        }
        // **Only while it is still true.**
        //
        // This fact is a *gain* the tree fired at some past settle, and
        // gains are queued (`Ui::pending_messages`) until the next
        // input drains them — so a batch can carry two, and the first
        // is a landing the second already superseded. The tree itself
        // is the authority on where focus is *now*: a gain it no longer
        // agrees with describes a frame that has been laid out over,
        // and applying it walks the panel's focus backwards.
        //
        // The dock's `⋯` was that walk. Its press focused the button
        // (click-to-focus), the menu opened and took the keyboard, and
        // the two frames in between queued `dock-menu` and then
        // `menu-pick`. Both landed on the release: `dock-menu` first,
        // which the plugin reads as focus leaving its menu — so the
        // menu closed on the release of the very click that opened it,
        // and only a click fast enough to beat the frames left it up.
        if self
            .panel_ui(panel_key)
            .and_then(focused_widget_key)
            .is_some_and(|k| k != widget)
        {
            return;
        }
        // **Through the same door every other focus move uses.** This
        // wrote `set_focus_key` directly while the comment above
        // claimed the plugin was told, and it was not: the plugin's
        // `focus` event and the kinds' own `on_focus_change` hook —
        // which is how a `Tree` keeps its selected row coherent with
        // focus — both hang off `set_panel_focus_and_notify`, and
        // neither ran for a focus the tree decided. Tab ran them and
        // a click did not.
        self.set_panel_focus_and_notify(panel_key, widget);
        self.rerender_widget_panel(panel_key);
    }

    /// A press on a widget: delivered, and a second press of a double click
    /// on a list, tree or board row activates it.
    fn widget_pressed(
        &mut self,
        panel_key: &PanelKey,
        hit: &crate::widgets::WidgetEvent,
        clicked_byte: Option<usize>,
        clicks: u8,
    ) {
        self.deliver_widget_hit(panel_key, hit, clicked_byte);
        if clicks >= 2 {
            self.activate_on_double_click(panel_key, hit);
        }
    }

    /// A plugin-drawn overlay (the dock's `⋯` menu) had a press land outside
    /// it: the plugin hears `dismiss` on the overlay's key and closes what it
    /// drew. Same delivery as every widget event.
    fn dismiss_overlay(&mut self, panel_key: &PanelKey, key: String) {
        let ev = crate::widgets::WidgetEvent {
            row_target: false,
            context_click: false,
            drag_source: false,
            widget_key: key,
            widget_kind: "overlay",
            payload: serde_json::json!({}),
            event_type: "dismiss",
            owner_key: None,
        };
        self.deliver_widget_hit(panel_key, &ev, None);
    }

    /// A press landed outside the panel's pop-over: the open dropdown closes
    /// — closing it *is* toggling it, the runtime owns the open flag — or,
    /// with none up, the focused field's suggestion list does.
    fn dismiss_popup(&mut self, panel_key: &PanelKey) {
        // **Asked of the spec and the state, not of a field the last render
        // left.** The dismissal needs one string — which dropdown is up — and
        // `dropdown::open_key` answers it through the same `resolve` the
        // description painted the list from, so the two cannot name different
        // widgets.
        let open = self.widget_registry().get(panel_key).and_then(|st| {
            let key = crate::widgets::kinds::dropdown::open_key(
                &st.spec,
                &st.instance_states,
                &st.focus_key,
            )?;
            (!key.is_empty()).then_some(key)
        });
        match open {
            Some(widget_key) => {
                let ev = crate::widgets::WidgetEvent {
                    row_target: false,
                    context_click: false,
                    drag_source: false,
                    widget_key,
                    widget_kind: "dropdown",
                    payload: serde_json::json!({}),
                    event_type: "dropdown_toggle",
                    owner_key: None,
                };
                self.deliver_widget_hit(panel_key, &ev, None);
            }
            // No dropdown is up, so it is the focused field's suggestion list
            // the press landed outside of.
            None => self.dismiss_focused_completions(panel_key),
        }
    }

    /// The pointer entered (`entered`) or left the widget `widget` (row
    /// `item`) of a panel whose hover memo is the registry's. A leave clears
    /// only the hover it is the leave of: enter and leave are per node and
    /// leaves fire first.
    fn hover_memo(&mut self, panel_key: &PanelKey, widget: String, item: String, entered: bool) {
        let (w, i) = self.widget_registry().hover_keys(panel_key);
        let next = match entered {
            true => Some((widget, item)),
            false if w == widget && i == item => Some((String::new(), String::new())),
            false => None,
        };
        if let Some((w, i)) = next {
            if self.widget_registry_mut().set_hover_keys(panel_key, w, i) {
                self.mark_description_stale();
            }
        }
    }

    /// **The one key path every described panel's widgets share**, for a
    /// key the tree handed the panel (`UiFact::PanelKey`). `non_modal`: the
    /// panel leaves on Esc rather than cancelling; `pane`: it is mounted
    /// into a pane, whose own route has what its widgets decline.
    ///
    /// The meaning is [`crate::input::router::widget_panel_key`]'s; the
    /// order is this: the focused control first, then the panel's mode, then
    /// the panel's own defaults.
    fn route_panel_key(
        &mut self,
        panel_key: &PanelKey,
        non_modal: bool,
        pane: bool,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> PanelKeyRest {
        use crate::input::router::{self, WidgetKeyOutcome};
        let view = router::WidgetPanelView {
            non_modal,
            pane,
            focus_key: self
                .widget_registry()
                .focus_key(panel_key)
                .map(str::to_string),
            focused_widget_is_text: self.panel_focused_widget_is_text(panel_key),
            page: self
                .widget_registry()
                .get(panel_key)
                .is_some_and(|p| p.page),
        };
        let outcome = self.panel_key_meaning(&view, code, modifiers);
        tracing::debug!(
            target: "fresh::dock",
            panel = %panel_key,
            pane,
            ?code,
            modifiers = ?modifiers,
            focus_key = ?view.focus_key,
            ?outcome,
            "route_panel_key: decision"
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
                self.handle_widget_text_char(panel_key, &ch.to_string())
            }
            WidgetKeyOutcome::SmartKey(k) if router::widget_key_is_exact(k, code, modifiers) => {
                self.widget_control_key(panel_key, k)
            }
            _ => self.widget_control_key(panel_key, &exact),
        };
        if offered == KeyDisposition::Consumed {
            return PanelKeyRest::Taken;
        }
        // **2. The panel's mode** — the plugin's commands, for a key the
        // control left.
        if self.panel_mode_key(panel_key, code, modifiers) {
            return PanelKeyRest::Taken;
        }
        // **3. The panel's own defaults.** What the control already had its
        // turn at is not offered to it again.
        match outcome {
            WidgetKeyOutcome::SmartKey(key)
                if router::widget_key_is_exact(&key, code, modifiers) =>
            {
                self.widget_panel_default_key(panel_key, &key);
                PanelKeyRest::Taken
            }
            // The field declined the character and no binding wanted it.
            WidgetKeyOutcome::TextChar(_) => PanelKeyRest::Taken,
            WidgetKeyOutcome::FallThrough => PanelKeyRest::Declined,
            WidgetKeyOutcome::Blur => PanelKeyRest::Blur,
            WidgetKeyOutcome::BlurUnconsumed => PanelKeyRest::BlurUnconsumed,
            WidgetKeyOutcome::CancelAndUnmount => PanelKeyRest::CancelAndUnmount,
            WidgetKeyOutcome::SmartKey(key) => {
                // The wire stays a string: `widgetKey(...)` is public API.
                self.handle_widget_command(
                    panel_key,
                    fresh_core::api::WidgetAction::Key {
                        key: key.to_string(),
                    },
                );
                PanelKeyRest::Taken
            }
            WidgetKeyOutcome::Paste => {
                self.paste_into_panel(panel_key);
                PanelKeyRest::Taken
            }
            WidgetKeyOutcome::Copy => {
                self.handle_widget_copy(panel_key);
                PanelKeyRest::Taken
            }
            WidgetKeyOutcome::Cut => {
                self.handle_widget_cut(panel_key);
                PanelKeyRest::Taken
            }
            WidgetKeyOutcome::SelectAll => {
                self.handle_widget_select_all(panel_key);
                PanelKeyRest::Taken
            }
            WidgetKeyOutcome::Swallow => PanelKeyRest::Taken,
        }
    }

    /// **A press on a markdown document's prose, as a byte of the
    /// document** (`UiFact::WidgetProsePress`). The run answered
    /// `Event::text_byte` from the rows layout shaped, so there is no line
    /// and no arena to resolve against: focus the widget if the press did
    /// not land on the focused one, put the caret on the byte (extending
    /// from the anchor when Shift was held), and remember that the press is
    /// live so the run's captured moves extend from here.
    fn prose_pressed(&mut self, panel_key: &PanelKey, widget: String, byte: usize, shift: bool) {
        if self.widget_registry().focus_key(panel_key) != Some(widget.as_str()) {
            self.focus_landed(panel_key, widget.clone());
        }
        self.move_prose_caret(panel_key, &widget, byte, shift);
        *self.prose_drag_mut() = Some((panel_key.clone(), widget));
    }

    /// The pointer moved with the prose's press still held
    /// (`UiFact::WidgetProseDrag`): the selection extends to `byte`, or off
    /// the run to one of its two ends — `above` says which. A drag that
    /// leaves the last row selects to the document's end, one that leaves
    /// the first selects back to its start, as both did in the buffer.
    /// Reading `None` as "the end" alone made a drag upward past the top
    /// select forward to it.
    fn prose_dragged(&mut self, widget: &str, byte: Option<usize>, above: bool) {
        let Some((pk, w)) = self.prose_drag_mut().clone() else {
            return;
        };
        if w != widget {
            return;
        }
        let target = match byte {
            Some(b) => b,
            None if above => 0,
            None => self.prose_len(&pk, &w),
        };
        self.move_prose_caret(&pk, &w, target, true);
    }

    /// The prose's press was released (`UiFact::WidgetProseRelease`).
    fn prose_released(&mut self) {
        *self.prose_drag_mut() = None;
    }
}
