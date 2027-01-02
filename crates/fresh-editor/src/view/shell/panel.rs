//! The floating plugin panel's *frame*: where it goes, its ring, its title and
//! its `[×]`.
//!
//! The panel's interior is the widget runtime's — nineteen `WidgetSpec`
//! variants painted by `render_floating_widget_panel` — and stays that way
//! until C.1. What was never the runtime's is the box around it, and the
//! painter owned that too: it derived the rectangle from a width percentage
//! and a content row count, drew a `Block`, wrote `[×]` into the top border,
//! and then **filed that button's rectangle in `close_button_rect` so a mouse
//! handler could compare against it**. That last step is the migration's
//! signature defect — geometry computed by a painter, recorded, and hit-tested
//! later — and it is what this module removes.
//!
//! The dimming is the layer's scrim (`layer_for`): with the dock and every
//! other surface the tree's, nothing paints after the fold that a scrim could
//! be overpainted by, so a centred panel dims what is behind it the way a
//! settings dialog does.

use std::rc::Rc;

use fresh_ui::{
    col, gesture, layer, row, text, Align, Anchor, Event, Fit, GestureKind, Key, MouseButton, Node,
    Place, PointerMode, Sizing,
};

use crate::app::shell_host::shell_theme::{attrs, pair};

use super::msg::{UiFact, UiMsg};

/// Where the panel sits, with the content measurements the placement needs.
///
/// The percentage and the counts are **content**, not geometry: a plugin
/// mounts at `{widthPct, heightPct}` because it does not know how tall its
/// content will be, and only the editor can count the rows the spec produced.
/// What the tree does with them is the arithmetic that used to be the
/// painter's.
///
/// `heightPct` is absent on purpose. The painter passed it to
/// `centered_overlay_rect` and then threw the resulting height away — the box
/// is as tall as its content, clamped to the frame, and has been since the
/// fit-to-content fix. Carrying it here would carry a value nothing reads.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Spot {
    /// Centred in its bounds: as wide as the request, as tall as the content.
    Centered { width_pct: u8 },
    /// An unobtrusive context-menu popup at an absolute screen cell. It hugs
    /// its items rather than taking a percentage, and it is clamped so the
    /// whole box stays on screen.
    Anchored { x: u16, y: u16 },
}

/// The rows a floating panel's content is given to lay out in, in a frame
/// `frame_h` rows tall: `height_pct` of it for a centred or anchored panel,
/// all of it for the dock (`None`), less the two rows a box's border takes.
/// See `Editor::floating_panel_inner_height` for why the dock loses them too.
pub fn floating_inner_height(frame_h: u16, height_pct: Option<u8>) -> u32 {
    let term_h = frame_h.max(1) as u32;
    let h = match height_pct {
        None => term_h,
        Some(pct) => (term_h * pct.clamp(1, 100) as u32) / 100,
    };
    h.saturating_sub(2).max(3)
}

/// The panel's frame, with everything resolved from live state.
#[derive(Clone, Debug)]
pub struct Panel {
    pub spot: Spot,
    /// Rendered into the top border when centred. An anchored popup wears no
    /// title, which is the painter's rule kept.
    pub title: Option<String>,
    /// Whether the `[×]` is offered — centred panels only. An anchored popup
    /// is dismissed by clicking away from it.
    pub closable: bool,
    /// A focused panel lights its ring with the accent, so exactly one chrome
    /// region wears it at a time.
    pub focused: bool,
    /// Whether the panel lays into the whole frame or into the chrome column
    /// beside the dock. The orchestrator's global modals opt into the former
    /// so they are not cramped into the region right of their own dock.
    pub fullscreen: bool,
    /// A centred box this percentage of its bounds tall, rather than as tall
    /// as its rows (`FloatingPanelControl` `"fill"`). This is what gives an
    /// auto-sized list or tree in it a height to fill: it is `Flex(1)`, and
    /// a box that hugs its contents has no leftover height to share out.
    /// `None` — every dialog that sizes to its form — keeps the hug.
    pub fill_height_pct: Option<u8>,
    /// Drawn without the ring: no border, no title strip, no `[×]`
    /// (`FloatingPanelControl` `"frameless"`). `Some((cols, rows))` is the
    /// empty margin of the panel's ground kept around the content in place
    /// of the ring — air, so a full-screen surface does not run into the
    /// terminal's edges; `(0, 0)` on a terminal too small to spare it.
    pub frameless: Option<(u16, u16)>,
    /// **The interior: the spec, and the host state it reads.** Every
    /// mounted panel is described — `view::shell::widgets` has a node for
    /// every variant, a `WindowEmbed` included — so the box is as tall and
    /// as wide as its rows, and nothing sizes it from outside.
    pub interior: Interior,
}

/// **A plugin panel's keymap.** The mode a panel's plugin defined
/// (`defineMode`) and the resolver its bindings live in.
///
/// **The focused control handles a key first; the mode gets what it leaves.**
/// A plugin binds commands — submit, close, filter — and the controls own
/// their keys: a field types and moves its caret, an open list takes the
/// arrows, Esc closes a pop-up before it closes the dialog. So the host offers
/// every key to the focused widget's kind (`WidgetImpl::on_key` /
/// `on_text`), and only a key it passes (or passes after acting,
/// `KeyDisposition::PassAfter`) is resolved against this keymap
/// ([`Keymap::resolve`], from `Editor::dispatch_widget_panel_key`).
///
/// **The exception is declared, not guessed**: a binding `defineMode` marks
/// `"shortcut"` — Ctrl+Enter "submit from anywhere" — is dialog-wide and runs
/// ahead of any control. Those, and the rest of a chord already in progress,
/// are the only keys this keymap takes on the interior's capture leg; they
/// arrive as the bound action (`UiMsg::Action`).
///
/// This used to capture *every* key the mode bound, ahead of the focused
/// widget, and the plugins that bound Enter, Esc, Tab or the arrows had to
/// guess what the focused control would have done and forward the key back
/// by hand (`docs/internal/widget-controls-own-interaction.md`).
#[derive(Clone)]
pub struct Keymap {
    pub mode: String,
    pub resolver: std::sync::Arc<std::sync::RwLock<crate::input::keybindings::KeybindingResolver>>,
    /// The window's pending chord prefix. Shared rather than per-panel: a
    /// panel's mode is its buffer's mode.
    pub chord: Vec<(crossterm::event::KeyCode, crossterm::event::KeyModifiers)>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Bound {
    Run(crate::input::keybindings::Action),
    /// Extends a chord the mode binds.
    Pending,
    None,
}

impl std::fmt::Debug for Keymap {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Keymap")
            .field("mode", &self.mode)
            .finish_non_exhaustive()
    }
}

impl Keymap {
    /// What the capture leg takes: a declared dialog-wide shortcut, or the
    /// next key of a chord the mode has already started. Everything else is
    /// the focused control's first (see the type's doc).
    fn action(&self, k: fresh_ui::KeyPress) -> Bound {
        let Some(ev) = super::input::crossterm_key_event(k) else {
            return Bound::None;
        };
        let first = self.chord.is_empty()
            && !self
                .resolver
                .read()
                .is_ok_and(|r| r.is_mode_shortcut(&self.mode, &ev));
        match first {
            true => Bound::None,
            false => self.resolve(&ev),
        }
    }

    /// What the mode does with a key the focused control passed, the panel's
    /// focus being on `focus_key`: a binding scoped to named controls
    /// (`"on:a,b"`) is the mode's only while one of them has the focus;
    /// otherwise the key is unbound. Every host of a panel asks this.
    pub fn resolve_passed(&self, ev: &crossterm::event::KeyEvent, focus_key: &str) -> Bound {
        let out_of_scope = self.resolver.read().ok().is_some_and(|kb| {
            kb.mode_binding_scope(&self.mode, ev)
                .is_some_and(|w| !w.iter().any(|k| k == focus_key))
        });
        match out_of_scope {
            true => Bound::None,
            false => self.resolve(ev),
        }
    }

    /// The action the mode binds `ev` to (completing or extending the pending
    /// chord where there is one), with no regard to what has focus. The host
    /// asks this for a key the focused control passed.
    pub fn resolve(&self, ev: &crossterm::event::KeyEvent) -> Bound {
        let ctx = crate::input::keybindings::KeyContext::Mode(self.mode.clone());
        let Ok(resolver) = self.resolver.read() else {
            return Bound::None;
        };
        // `explicit_binding` rather than `resolve`: a panel takes only what
        // its mode names.
        use crate::input::keybindings::ChordResolution;
        match resolver.resolve_chord(&self.chord, ev, ctx.clone()) {
            ChordResolution::Complete(action) => return Bound::Run(action),
            ChordResolution::Partial => return Bound::Pending,
            ChordResolution::NoMatch => {}
        }
        match resolver.explicit_binding(ev, &ctx) {
            Some(action) => Bound::Run(action),
            None => Bound::None,
        }
    }
}

#[derive(Debug, Clone)]
pub enum Captured {
    Claim(UiMsg),
    Report(UiMsg),
    Decline,
}

/// Separate from the tree plumbing so it can be tested without a `Ui`.
fn captured(km: &Keymap, slot: super::widgets::Slot, key: fresh_ui::KeyPress) -> Captured {
    match km.action(key) {
        Bound::Run(action) => Captured::Claim(UiMsg::Ui(super::msg::UiFact::PanelShortcut {
            slot,
            action,
        })),
        Bound::Pending => match super::input::crossterm_key_event(key) {
            Some(ev) => Captured::Claim(UiMsg::Ui(super::msg::UiFact::ChordPending {
                code: ev.code,
                modifiers: ev.modifiers,
            })),
            None => Captured::Decline,
        },
        // A declined key never reaches the buffer route that would clear it.
        Bound::None if !km.chord.is_empty() => {
            Captured::Report(UiMsg::Ui(super::msg::UiFact::ChordAbandoned))
        }
        Bound::None => Captured::Decline,
    }
}

/// A described interior: the spec, and the host state it reads.
#[derive(Clone, Debug)]
pub struct Interior {
    pub spec: std::rc::Rc<fresh_core::api::WidgetSpec>,
    pub states: std::rc::Rc<std::collections::HashMap<String, crate::widgets::WidgetInstanceState>>,
    /// How far each keyed rows widget is panned sideways, in display columns.
    /// See [`super::widgets::Ctx::h_pan`].
    pub h_pan: std::rc::Rc<std::collections::HashMap<String, i32>>,
    /// The panel's memoised tree projections, kept by the host across frames
    /// so a tree whose collections and expansion did not change is not walked
    /// again. See [`super::widgets::Projections`].
    pub projections: std::rc::Rc<super::widgets::Projections>,
    /// The handle a markdown document's viewport is anchored to, so the host
    /// can ask it to reveal the row holding a byte (`Anchor::reveal_byte`)
    /// after a key moved the caret — the tree shaped the rows, so the tree
    /// says which row that is. One per panel, kept by the host across
    /// frames: an anchor binds to its element on mount and a fresh one each
    /// frame would bind to nothing.
    pub reveal: std::rc::Rc<fresh_ui::behavior::anchor::Anchor>,
    pub focus_key: String,
    /// See [`super::widgets::Ctx::keyboard`].
    pub keyboard: bool,
    /// The panel is a *page* (`WidgetPanelOptions::page`): its content is
    /// described inside one host-owned viewport that scrolls as a whole,
    /// and this is the host's handle on that window — `scrollToWidget` and
    /// the page's arrow keys are commands on it, applied by the layout that
    /// measured the page. `None` for every panel whose lists window
    /// themselves.
    pub page: Option<std::rc::Rc<fresh_ui::behavior::Anchor>>,
    /// Where the reader is on a page that asked for `focusFollowsCursor`:
    /// `(row, column)` in the page's own content.
    ///
    /// **The description draws the caret for it**, because a page's reader has
    /// no other way to be seen: the pane shows this tree rather than the
    /// mirror buffer, so the mirror's cursor is a *report* (the status bar's
    /// `Ln`/`Col`) and not a thing on screen. A zero-width marker at these
    /// coordinates inside the scrolled content is the caret, and it travels
    /// with the page the way every other row does.
    pub reading: Option<(u32, u16)>,
    /// The reader's selection on that page, one band per content row:
    /// `(row, first column, last column + 1)`, in display columns.
    ///
    /// **Described for the same reason the caret is.** The pane shows this
    /// tree rather than the mirror buffer, so the buffer painter — the thing
    /// that washes a selection everywhere else in the editor — never runs
    /// over this text: shift-arrow and drag-to-select made a selection the
    /// reader could not see, on a page whose whole purpose is to be read and
    /// quoted. Each band is a wash laid over the content and scrolled with
    /// it (`splits::page_layers`), so what is copied and what is lit are one
    /// thing.
    ///
    /// Empty for every panel that is not a page, and for a page whose reader
    /// has selected nothing.
    pub selection: Vec<(u32, u16, u16)>,
    /// The column a composed panel is laid out and centred in
    /// (`setLayoutHints({ composeWidth })`), when it is narrower than the
    /// pane. `None` for every surface that fills the box it was given.
    ///
    /// **The page's margins are the pane's, not the page's.** A composed
    /// buffer used to get its paper-on-desk flanks from the buffer painter,
    /// which a described panel never reaches; without them the panel filled
    /// the pane, and everything that sizes itself to the content width — a
    /// `flexSpacer`, a rule, a right-aligned control — measured the terminal
    /// instead of the column. The plugin's own centring hid it: a row centred
    /// in the pane and a row centred in a column centred in the pane land in
    /// the same place, so only the right-aligned switch showed the page was
    /// fifteen columns too wide.
    pub compose: Option<u16>,
    pub hovered_key: Option<String>,
    pub hovered_item_key: String,
    /// The open dropdown pop-over's hovered option, as a decimal index, or
    /// empty. See [`super::widgets::Ctx::hovered_popup_row`].
    pub hovered_popup_row: String,
    pub marker_gutter: bool,
    /// Form-label alignment for the panel's controls; see `Ctx::label_align`.
    pub label_align: fresh_core::api::LabelAlign,
    /// The row budget auto-sized lists and trees are windowed to.
    ///
    /// `None` for a pane-mounted panel, and that is not "unknown": the dock
    /// and the floating panel know their inner height as *state* — it is the
    /// box they were placed in — while a pane's is whatever rectangle layout
    /// hands the subtree, so `Slot::Pane` reads it off its own constraints
    /// instead. Recording it here would be a paint-time rectangle travelling
    /// back into the description that produced it.
    pub avail_height: Option<u32>,
    /// See [`super::widgets::Ctx::scrollbar_reveal`].
    pub scrollbar_reveal: Option<bool>,
    /// The plugin mode whose bindings this panel's keys resolve against
    /// first, if any. See [`Keymap`] and [`interior`].
    pub keymap: Option<Keymap>,
    /// The host resources a `markdown: true` `Text` widget renders through.
    ///
    /// See [`super::widgets::Ctx::markdown`]. Owned handles rather than the
    /// borrow the collector takes, because the description outlives the
    /// `Editor` borrow that produced it; [`MarkdownInk::ctx`] takes the
    /// borrow back where the node is built.
    pub markdown: Option<MarkdownInk>,
}

/// The live theme and grammar set, held by handle so a description can carry
/// them.
///
/// **A description is built away from the `Editor`, and markdown needs both.**
/// `crate::widgets::MarkdownCtx` borrows them, which is right for the
/// collector — it runs inside one call — and impossible for an `Interior`,
/// which is built in `Editor::panel_interior` and read in a layout closure
/// several frames' worth of borrows later. Cloning the handles is what makes
/// the crossing possible; neither is deep (`Theme` is already cloned once per
/// frame for the palette, and the registry is shared).
#[derive(Clone, Debug)]
pub struct MarkdownInk {
    pub theme: std::sync::Arc<crate::view::theme::Theme>,
    pub grammars: std::sync::Arc<crate::primitives::grammar::GrammarRegistry>,
}

impl MarkdownInk {
    /// The borrow the collector takes.
    pub fn ctx(&self) -> crate::widgets::MarkdownCtx<'_> {
        crate::widgets::MarkdownCtx {
            theme: &self.theme,
            grammars: Some(&self.grammars),
        }
    }
}

/// The box itself. Its rectangle is what the painter used to call
/// `overlay_rect`.
pub fn key() -> Key {
    Key::Str("panel_frame".into())
}

/// The content area, for the interior painter to read its rectangle from.
/// What `last_inner_rect` recorded, derived instead.
pub fn body_key() -> Key {
    Key::Str("panel_body".into())
}

pub fn close_key() -> Key {
    Key::Str("panel_close".into())
}

/// The panel's frame as a layer.
///
/// **It does not claim the pointer**, and that is not an oversight: the
/// panel's whole channel is already claimed by `modal::layer`, which routes it
/// to the interior's own hit-testing. This layer is declared after that one,
/// so it is offered the pointer first, and every node of it but the `[×]` is
/// transparent — so the button takes its own press and everything else falls
/// through to the routing that was already there. One button migrates without
/// the interior having to.
///
/// `within` is how "beside the dock" is said. The painter expressed it by
/// being handed `chrome_area` instead of the frame; a layer that names the
/// region it may be placed inside says the same thing, in the place that does
/// the placing.
/// **A focused panel's keyboard — confinement without a swallow.**
///
/// `chrome::Dock::on_layer_key` and `chrome::FloatingModal::on_layer_key`
/// were offered every key by the ranked overlay walk while their layer said
/// `owns_keyboard`, and both end in `dispatch_floating_widget_key`, which
/// **declines**: a shortcut the panel does not bind blurs the dock and falls
/// through to the editor's own resolution. That is the same shape the prompt
/// has, and the same [`fresh_ui::Modality::Focus`] says it — see
/// `super::prompt::keys_layer` for the two halves and why the claim is
/// completed host-side.
///
/// What the ranks said, the frame's declaration order says: these are
/// declared under the overlay prompt's card and the popups
/// (`POPUP > FLOATING_MODAL > DOCK` — the R1 rank-inversion fix, kept), the
/// dock's under the floating panel's, and both under the menus and the modal
/// band. Nothing consults an integer.
///
/// Paints nothing and takes no pointer: the panel's frame, its `[×]` and its
/// described interior are all elsewhere, and every one of them answers its
/// own press.
///
/// **Where the focusables are, when the interior is described.** The layer has
/// to be declared here — its rank among the other keyboard layers is this
/// position in the frame — while the panel's controls are declared in the dock
/// column or the floating box, elsewhere entirely. Confinement is containment,
/// so without `scope` traversal was confined to *this layer*, whose only child
/// was the sink: every widget in the panel was focusable and none was
/// reachable, and `apply_autofocus` pulled a click-focused one back out on the
/// next frame.
///
/// `scope` names the interior instead. The sink then has no reason to exist —
/// it is outside the scope, so it can neither be focused nor see a key — and
/// the fallback that claims what the widgets decline moves inside, where the
/// focus chain runs through it. See [`interior`].
pub fn keys_layer(slot: super::widgets::Slot, scope: Option<Key>) -> Node<UiMsg> {
    use fresh_ui::Modality;
    let l = layer()
        .anchor(Anchor::Screen(Align::Start))
        .place(Place::Fill)
        .pointer_mode(PointerMode::Ignore)
        .modality(Modality::Focus);
    // A pane's layer is the base's, not an overlay's: the gates that ask
    // "is something layered over the content" (`Editor::focus_in_a_layer`)
    // tell it apart by this key. See [`is_base_layer`].
    let l = match slot {
        super::widgets::Slot::Pane(leaf) => l.key(pane_keys_key(leaf)),
        _ => l,
    };
    match scope {
        Some(k) => l.scope_at(k),
        // No described interior — an empty dock, or a panel the adapter could
        // not describe. There is nothing in the tree to confine to, so the
        // sink stays: it holds focus so the layer keeps answering the
        // containment questions, and claims every key for the runtime.
        None => l.child(
            fresh_ui::focusable(row())
                .key(sink_key(slot))
                .pointer_mode(PointerMode::Ignore)
                .autofocus()
                .on_key(move |e: &fresh_ui::Event| {
                    e.stop();
                    Some(UiMsg::Ui(UiFact::PanelKey(slot)))
                }),
        ),
    }
}

/// The key of a pane-mounted panel's keyboard layer.
///
/// The only keyboard layer that carries one, because it is the only one
/// that is not an overlay: it confines the ring to the panel in the pane
/// while the pane is active, exactly as the dock's does for the dock, but
/// nothing is layered *over* the content by it — so a paste still belongs
/// to the panel and a terminal in another pane is not gated by it.
pub fn pane_keys_key(leaf: crate::model::event::LeafId) -> Key {
    Key::Pair("keys_layer:pane".into(), leaf.0 .0 as u64)
}

/// Whether `k` names a keyboard layer that is the base's rather than an
/// overlay's. See [`pane_keys_key`].
pub fn is_base_layer(k: &Key) -> bool {
    matches!(k, Key::Pair(name, _) if &**name == "keys_layer:pane")
}

/// The key [`keys_layer`] names as its focus scope, per slot.
///
/// Every described interior carries one, whether or not a keyboard layer
/// names it as a scope: the ring a panel's focus advances along is read off
/// the interior by this key (`Ui::next_in`), and a pane-mounted panel has a
/// ring to advance along even though its keyboard is the buffer's.
/// The key of a panel's keyboard sink — the focusable that holds focus
/// when the panel's layer names no scope. With the interior's key
/// ([`interior_key`]) it is how `frame::key_context_of` reads that a
/// panel in this slot has the keyboard.
pub fn sink_key(slot: super::widgets::Slot) -> Key {
    match slot {
        super::widgets::Slot::Dock => Key::Str("keys:dock".into()),
        super::widgets::Slot::Floating => Key::Str("keys:floating_panel".into()),
        super::widgets::Slot::Sidebar(i) => Key::Pair("keys:sidebar".into(), i as u64),
        super::widgets::Slot::Pane(leaf) => Key::Pair("keys:pane".into(), leaf.0 .0 as u64),
        super::widgets::Slot::Settings | super::widgets::Slot::SettingsEntry => {
            Key::Str("keys:settings".into())
        }
        // The toolbar never raises a layer of its own: it sits in the
        // prompt's, whose sink is the card's input row.
        super::widgets::Slot::PromptToolbar => Key::Str("keys:prompt".into()),
    }
}

pub fn interior_key(slot: super::widgets::Slot) -> Key {
    let n = match slot {
        super::widgets::Slot::Dock => 0,
        super::widgets::Slot::Floating => 1,
        super::widgets::Slot::Settings => 2,
        super::widgets::Slot::SettingsEntry => 3,
        // One per pane: several panes may each mount a panel, and a ring is
        // read off one panel's interior at a time. The pane's content slot
        // *is* the panel's interior when a panel is mounted there
        // (`splits::panel_content`), and the slot carries the pane's own
        // content key, so that key names the interior.
        super::widgets::Slot::Pane(leaf) => return super::splits::content_key(leaf),
        super::widgets::Slot::PromptToolbar => 4,
        // Past the fixed slots, one per section.
        super::widgets::Slot::Sidebar(i) => 16 + i as u64,
    };
    Key::Pair("panel_interior".into(), n)
}

/// The slot whose panel `k` names — its interior ([`interior_key`]) or its
/// keyboard sink ([`sink_key`]) — so the focus chain can say which panel
/// holds the keyboard. A pane's content key answers the pane whether or not
/// a panel is mounted there (it is that panel's interior when one is). The
/// prompt's and settings' sinks name no panel.
pub fn slot_of_key(k: &Key) -> Option<super::widgets::Slot> {
    use super::widgets::Slot;
    if let Some(leaf) = super::splits::pane_of_content_key(k) {
        return Some(Slot::Pane(leaf));
    }
    match k {
        Key::Str(s) => match &**s {
            "keys:dock" => Some(Slot::Dock),
            "keys:floating_panel" => Some(Slot::Floating),
            _ => None,
        },
        Key::Pair(name, n) => match (&**name, *n) {
            ("panel_interior", 0) => Some(Slot::Dock),
            ("panel_interior", 1) => Some(Slot::Floating),
            ("panel_interior", 2) => Some(Slot::Settings),
            ("panel_interior", 3) => Some(Slot::SettingsEntry),
            ("panel_interior", 4) => Some(Slot::PromptToolbar),
            ("panel_interior", n) if n >= 16 => Some(Slot::Sidebar((n - 16) as usize)),
            ("keys:sidebar", i) => Some(Slot::Sidebar(i as usize)),
            ("keys:pane", leaf) => Some(Slot::Pane(crate::model::event::LeafId(
                fresh_core::SplitId(leaf as usize),
            ))),
            _ => None,
        },
        Key::Int(_) => None,
    }
}

/// The panel's described interior: the scope its keyboard layer names, and the
/// fallback for every key its widgets decline.
///
/// **One node, two jobs, and they belong together.** The scope has to be an
/// ancestor of the controls — that is what confinement means — and the
/// fallback has to be on the focus chain for the bubble leg to reach it, which
/// is the same requirement. Splitting them would be two nodes with one
/// invariant between them.
///
/// **The panel's keymap rides on it** (`keymap`), for the few keys that
/// run ahead of the focused control: a binding the plugin declared a
/// dialog-wide shortcut, and the rest of a chord its mode has started. Those
/// are taken on the capture leg and arrive as the bound action. Every other
/// key — Tab included — reaches the runtime through `PanelKey`, where the
/// focused widget's kind answers it first, then the panel's mode, then the
/// panel's own defaults (`Editor::dispatch_widget_panel_key`). A described
/// widget attaches no key handler of its own, so nothing in the tree competes
/// for them.
pub fn interior(
    slot: super::widgets::Slot,
    keymap: Option<Keymap>,
    rests_empty: bool,
    body: Node<UiMsg>,
) -> Node<UiMsg> {
    let capture: Option<Capture> = keymap.map(|km| {
        Rc::new(
            move |e: &fresh_ui::Event| match captured(&km, slot, e.key?) {
                Captured::Claim(msg) => {
                    e.stop();
                    Some(msg)
                }
                Captured::Report(msg) => Some(msg),
                Captured::Decline => None,
            },
        ) as Capture
    });
    interior_capturing(slot, capture, rests_empty, body)
}

/// A key handler on an interior's capture leg: what the *surface* says a key
/// means before the focused widget sees it. See [`interior_capturing`].
pub type Capture = Rc<dyn Fn(&fresh_ui::Event) -> Option<UiMsg>>;

/// [`interior`], with the surface's own capture-leg rule instead of a
/// plugin mode's keymap.
///
/// A panel's keymap is one such rule — a key the mode binds is the mode's
/// action ahead of any widget — and the overlay prompt's toolbar has another:
/// a key that navigates or types is the *query input's*, and pressing it on a
/// focused toggle hands the keyboard back to the input with the key
/// (`overlay_prompt::toolbar`). Both are properties of the interior node,
/// stated on the tree rather than in a host stage after the tree declined.
pub fn interior_capturing(
    slot: super::widgets::Slot,
    capture: Option<Capture>,
    rests_empty: bool,
    body: Node<UiMsg>,
) -> Node<UiMsg> {
    let (w, h) = (body.w, body.h);
    // **Arrows move by where things are, Tab by reading order** — the
    // interior declares it (`fresh_ui::Directional`), so the tree's own
    // traversal answers both inside every panel, and nothing outside the
    // panel is affected.
    let n = fresh_ui::focusable(body)
        .w(w)
        .h(h)
        .key(interior_key(slot))
        .skip_traversal()
        .traversal(fresh_ui::Directional);
    let n = match capture {
        Some(c) => n.on_key_capture(move |e: &fresh_ui::Event| c(e)),
        None => n,
    };
    // **"Nothing focused" is a state the description says.** A panel whose
    // focus key is empty — one that declared `autoFocusFirst: false` and has
    // not been given a focus — marks its own scope, so the tree rests focus
    // on the interior rather than landing on the first control and telling
    // the registry, through the `WidgetFocus` echo, about a focus the panel
    // never chose. Tab from here starts from outside the ring.
    let n = match rests_empty {
        true => n.autofocus(),
        false => n,
    };
    // **Whether the panel's keyboard is where the keys go, as the tree has
    // it.** A panel keeps its keyboard layer while another layer is open over
    // it (a dialog over the dock), and the tree's focus leaves the interior
    // and comes back without the panel's own focus fact changing. The runtime
    // hears both moves from here (`Editor::panel_keyboard_changed`).
    let n = n.on_focus_within_change(move |e: &fresh_ui::Event| {
        Some(UiMsg::Ui(UiFact::PanelKeyboard {
            slot,
            held: e.kind == fresh_ui::GestureKind::FocusGained,
        }))
    });
    n.on_key(move |e: &fresh_ui::Event| {
        // **Tab too.** It used to be declined here so the tree's ring moved
        // focus before anything else saw it — which meant the focused
        // control never did: a field whose suggestion list the user had
        // stepped into could not accept on Tab. It goes to the runtime like
        // every other key, where the control answers first and the panel's
        // Tab (`PanelHost::handle_widget_focus_advance`, the same `move_focus`
        // on the same ring) is what is left.
        e.stop();
        Some(UiMsg::Ui(UiFact::PanelKey(slot)))
    })
}

/// The panel's layer, and its claim on the pointer.
///
/// **The pointer is the panel's while it is up, and the keyboard is its own
/// layer's.** `Modality::Pointer` says the first: nothing behind the box is
/// interactive to a press, a move or a wheel, which is what the full-frame
/// modal slot under this layer used to say by claiming every event and
/// handing it to a handler that swallowed it. The keys go to the widget
/// runtime through the panel's own `Modality::Focus` layer
/// (`keys_layer`), which is why this is not `Exclusive` — an exclusive
/// layer owns the keyboard, containment made it the focus scope, and with
/// nothing focusable inside it focus was dropped.
///
/// An anchored popup (a plugin's right-click menu) is dismissed by a press
/// outside it, the way a menu is — `Dismiss::OUTSIDE_POINTER`, and the press
/// is spent on the dismissal; a centred modal swallows the outside press
/// instead, because it has explicit Cancel and Esc. That was the one arm of
/// `handle_floating_modal_mouse` that did anything, against a rectangle the
/// painter recorded (`last_inner_rect`); the layer knows its own box.
pub fn layer_for(p: &Panel) -> Node<UiMsg> {
    let l = layer().modality(fresh_ui::Modality::Pointer);
    match &p.spot {
        Spot::Centered { width_pct, .. } => {
            let l = match p.fullscreen {
                true => l,
                false => l.within(super::frame::chrome_key()),
            };
            l.anchor(Anchor::Screen(Align::Center))
                .place(Place::Over)
                // A centred panel is modal: what is behind it recedes. The
                // painter's two `apply_dimming` calls — the chrome beside the
                // dock, then the dock — were this scrim, drawn by hand.
                .scrim(Some(fresh_ui::Scrim::Dim))
                .child(
                    frame_box(p)
                        .w(Sizing::Pct(*width_pct))
                        .min_w(20)
                        // As tall as its rows — the interior measures
                        // itself — unless the panel asked to fill a share
                        // of its bounds, which is what gives a list or tree
                        // left to size itself the height it grows into.
                        .h(match p.fill_height_pct {
                            Some(pct) => Sizing::Pct(pct.clamp(1, 100)),
                            None => Sizing::Auto,
                        })
                        // The floor the arithmetic carried: a box is its two
                        // border rows and at least one row of content, even
                        // when the spec produced none.
                        .min_h(3)
                        .key(key()),
                )
        }
        // Full-frame whatever the dock is doing: the anchor is an absolute
        // screen cell that may sit over the dock column.
        Spot::Anchored { x, y } => l
            .anchor(Anchor::Point(*x, *y))
            .place(Place::Over)
            .fit(Fit::CLAMP)
            .dismiss(fresh_ui::Dismiss::OUTSIDE_POINTER)
            .on_dismiss(|_| UiMsg::Ui(UiFact::PanelClosed))
            .child(
                frame_box(p)
                    // As wide as its widest row and as tall as its rows: the
                    // interior measures itself, and the column's `Stretch`
                    // widens everything else in it to that edge.
                    .w(Sizing::Auto)
                    .min_w(6)
                    .h(Sizing::Auto)
                    .min_h(3)
                    .key(key()),
            ),
    }
}

/// The ring, its ground, and the strip that sits on its top edge.
///
/// **The box claims its own presses**, and it has to. Layers are hit-tested
/// top down and the *first one with any path at the point wins* — a
/// transparent node still produces a path — so a press on the box's slack
/// that fell through would reach the buffer behind. A described interior's
/// widgets answer their own presses before this is reached; a painted one's
/// never answered any (the modal slot's handler it was routed to had no
/// arm for a press inside the box), so the press stops here either way.
///
/// **Never the wheel.** Scrolling is framework-owned: the library runs its
/// scroll chain for a notch *nothing claimed*, so a catch-all that stops the
/// wheel stops every viewport inside this box from scrolling. The chain
/// stops at the first out-of-flow node, and this box is inside a layer, so a
/// notch that scrolls nothing here is still absorbed rather than reaching
/// the buffer behind. `keybinding::swallow` had the same bug and the same
/// fix.
fn frame_box(p: &Panel) -> Node<UiMsg> {
    let ring = ring_theme(p);
    // A frameless box keeps the ring's ground and drops the ring.
    let framed = match p.frameless {
        None => col().theme(ring).border().child(body(p)),
        Some((x, y)) => col().theme(ring).pad(x, y).child(body(p)),
    };
    // A box with a height of its own (`fill_height_pct`) hands it down: the
    // ring and the content area fill it, so the interior's flexible children
    // — an auto-sized list or tree, a `flexSpacer` — share out what the rows
    // leave. Hugging, a flexible child has no leftover to take.
    let framed = match p.fill_height_pct {
        Some(_) => framed.h(Sizing::Flex(1)),
        None => framed,
    };
    let claim = move |e: &Event| {
        e.stop();
        None
    };
    let mut g = match p.frameless {
        None => gesture(fresh_ui::stack().children([framed, border_strip(p)])),
        Some(_) => gesture(framed),
    };
    for kind in [GestureKind::Press, GestureKind::Release, GestureKind::Move] {
        g = g.on(kind, Rc::new(claim));
    }
    g
}

fn ring_theme(p: &Panel) -> String {
    // The same accent the file explorer's focused border wears.
    match p.focused {
        true => pair("editor.cursor", "ui.suggestion_bg"),
        false => pair("ui.popup_border_fg", "ui.suggestion_bg"),
    }
}

/// The top border's overlay: the title where `Block::title` put it, and `[×]`
/// where the painter's `overlay_rect.width - 4` put it.
///
/// Transparent all the way down, container included, except the button — the
/// hit walk stops at the first child that blocks, so one opaque cell here
/// hides the interior behind the whole strip.
///
/// **And it is one row tall, which is the only row it has anything on.** It
/// used to be a column with a flexible filler under it, so the strip covered
/// the whole box; a transparent node still *produces a path*, and that path
/// runs up through the frame's catch-all gesture, which swallows what the
/// interior does not answer. Paths are tried topmost-first and the first one
/// to claim ends the dispatch — so the filler's path was offered before the
/// interior's, the catch-all took it, and **every press on a described
/// widget died one node short of the widget it landed on**. A strip that
/// ends where its content ends has no path below its row to offer.
fn border_strip(p: &Panel) -> Node<UiMsg> {
    let centred = matches!(p.spot, Spot::Centered { .. });
    let clear = |n: Node<UiMsg>| n.pointer_mode(PointerMode::Transparent);
    let mut cells: Vec<Node<UiMsg>> = vec![
        // `Block::title` starts one cell in from the corner.
        clear(row().w(Sizing::Cells(1))),
        clear(match (centred, p.title.as_deref()) {
            // The title in the panel's own text ink: in the border's, it
            // read as part of the rule — and on a focused panel, whose ring
            // is the bright accent, it was the one dim run on a bright line.
            (true, Some(t)) => text(format!(" {t} ")).theme(attrs(
                "ui.popup_text_fg",
                "ui.suggestion_bg",
                &["bold"],
            )),
            _ => row().w(Sizing::Cells(0)),
        }),
        clear(row().flex(1)),
    ];
    if centred && p.closable {
        cells.push(close_button(p));
        // The painter left the last column clear.
        cells.push(clear(row().w(Sizing::Cells(1))));
    }
    row()
        .h(Sizing::Cells(1))
        .pointer_mode(PointerMode::Transparent)
        .children(cells)
}

/// The `[×]`, answering its own press.
///
/// It dismisses exactly as Esc and Cancel do — the same
/// `dismiss_floating_panel_with_cancel` path, which fires the panel's `cancel`
/// widget event. The old arm checked this rectangle *before* the general panel
/// hit-test so the click could not also focus a widget underneath; the node
/// stops the event, which is the same statement without the ordering.
fn close_button(p: &Panel) -> Node<UiMsg> {
    gesture(text("[×]").theme(ring_theme(p)))
        .key(close_key())
        .on(
            GestureKind::Press,
            Rc::new(|ev: &Event| {
                if ev.button != MouseButton::Left {
                    return None;
                }
                ev.stop();
                Some(UiMsg::Ui(UiFact::PanelClosed))
            }),
        )
}

/// The content area.
///
/// **Opaque**: the widgets answer their own presses, and a press that
/// reaches the area but no widget is the panel's to swallow, not the
/// buffer's.
fn body(p: &Panel) -> Node<UiMsg> {
    let i = p.interior.clone();
    // **The body is as wide and as tall as its rows, and the box follows
    // it.** `Auto` on both axes. It used to be `Flex(1)` wide —
    // "fill the cross axis of the enclosing column" — and on a column's
    // cross axis a flexible child is measured at the whole extent whether
    // or not that extent is definite (`prim::range`), so under an `Auto`
    // box the body came out frame-wide and the box followed *it*. That was
    // the second half of why an anchored panel could not hug its content
    // (the first was the rule inside it). `Auto` hugs, and the column's
    // `Stretch` then widens the body to whatever the box settled on — which
    // for a centred panel's percentage width is exactly the fill this had.
    let area = row().w(Sizing::Auto).key(body_key());
    // A panel that fills has a definite box on both axes, so its content
    // area takes the whole of it — width too. Hugging, the area was as wide
    // as its widest row, and a table (whose columns fit the width they are
    // given) settled at whatever its siblings happened to need.
    let area = match p.fill_height_pct {
        Some(_) => area.h(Sizing::Flex(1)).w(Sizing::Flex(1)),
        None => area,
    };
    let keymap = i.keymap.clone();
    // **The width the widgets are laid out at is layout's answer, not the
    // caller's.** A centred panel is a percentage of its bounds, so nobody
    // knows the content width until the box has been measured — and the
    // collectors need it as a number before they can render a row. That is
    // what `layout_reader` is for: build the subtree from the constraints the
    // node was given. The alternative is the caller computing the percentage
    // itself, which is the second layout this migration exists to remove.
    let rests_empty = i.keyboard && i.focus_key.is_empty();
    let fill = p.fill_height_pct.is_some();
    // An anchored popup is as wide as its content: no width is handed down.
    let hugs = matches!(p.spot, Spot::Anchored { .. });
    // **A dialog's right margin mirrors its left.** A panel that reserves the
    // `▸ ` gutter starts every control two columns in from the ring; without
    // the same two on the right, full-width fields and section rules ran
    // flush into the border. Only a centred dialog: an anchored panel hugs
    // its content, and there is no ring-side margin to keep.
    let right_gutter = match (&p.spot, i.marker_gutter) {
        (Spot::Centered { .. }, true) => 2,
        _ => 0,
    };
    let inner = fresh_ui::layout_reader(move |info: fresh_ui::LayoutInfo| {
        let node = super::widgets::node(
            &i.spec,
            info.constraints.max_w.max(1),
            &super::widgets::Ctx {
                slot: super::widgets::Slot::Floating,
                states: &i.states,
                h_pan: &i.h_pan,
                projections: &i.projections,
                reveal: i.reveal.clone(),
                focus_key: i.focus_key.clone(),
                keyboard: i.keyboard,

                hovered_key: i.hovered_key.clone(),
                marker_gutter: i.marker_gutter,
                label_align: i.label_align,
                hovered_item_key: i.hovered_item_key.clone(),
                hovered_popup_row: i.hovered_popup_row.clone(),
                avail_height: i.avail_height,
                fill,
                hugs,
                scrollbar_reveal: i.scrollbar_reveal,
                surface: super::widgets::panel_surface(),
                markdown: i.markdown.as_ref().map(|m| m.ctx()),
            },
        );
        // Given a width — filling, or a centred panel's percentage — the
        // spec's root spans the area it was laid into, so its rows (and a
        // table's columns) spread across the panel rather than stopping at
        // the widest sibling's natural width, and a wrapped sentence wraps at
        // the panel's edge rather than at the width of the buttons under it.
        // Only a panel that hugs is as wide as its content.
        match hugs {
            false => node.w(Sizing::Flex(1)),
            true => node,
        }
    });
    let inner = match hugs {
        false => inner.w(Sizing::Flex(1)),
        true => inner,
    };
    // The scope its keyboard layer names, and the fallback for what its
    // widgets decline — see `interior`. Every described interior is one,
    // whether or not anything in it is a Tab stop: an interior with no
    // stops holds focus itself (the tree rests focus on a scope's own
    // element, and `rests_empty` marks it), so its keymap and its fallback
    // answer for it exactly as they do for one full of controls.
    let inner = interior(super::widgets::Slot::Floating, keymap, rests_empty, inner);
    if right_gutter == 0 {
        return area.child(inner);
    }
    // Clipped, so a rule drawn as a long label stops at the margin too.
    area.child(row().w(Sizing::Flex(1)).clip(true).child(inner))
        .child(row().w(Sizing::Cells(right_gutter)))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::view::shell::frame::{frame_tree, Frame};
    use fresh_ui::{Input, Mods, MouseButton, Point, Size, Ui};
    use ratatui::layout::Rect;

    /// `slot_of_key` inverts both keys a panel's slot names.
    #[test]
    fn slot_of_key_inverts_interior_and_sink_keys() {
        use crate::view::shell::widgets::Slot;
        let leaf = crate::model::event::LeafId(fresh_core::SplitId(7));
        for slot in [
            Slot::Dock,
            Slot::Floating,
            Slot::Settings,
            Slot::SettingsEntry,
            Slot::PromptToolbar,
            Slot::Pane(leaf),
            Slot::Sidebar(0),
            Slot::Sidebar(3),
        ] {
            assert_eq!(slot_of_key(&interior_key(slot)), Some(slot), "{slot:?}");
        }
        for slot in [
            Slot::Dock,
            Slot::Floating,
            Slot::Pane(leaf),
            Slot::Sidebar(2),
        ] {
            assert_eq!(slot_of_key(&sink_key(slot)), Some(slot), "{slot:?}");
        }
        assert_eq!(slot_of_key(&sink_key(Slot::Settings)), None);
        assert_eq!(slot_of_key(&sink_key(Slot::PromptToolbar)), None);
    }

    const FRAME: Rect = Rect {
        x: 0,
        y: 0,
        width: 100,
        height: 30,
    };

    /// The arithmetic this module replaced, kept verbatim as the oracle.
    ///
    /// Copied out of `render_floating_widget_panel` rather than paraphrased:
    /// a parity test whose oracle is a re-derivation of what the code now does
    /// proves the code agrees with itself.
    mod painter {
        use ratatui::layout::Rect;

        pub fn centered_overlay_rect(area: Rect, width_pct: u8, height_pct: u8) -> Rect {
            let w_pct = width_pct.clamp(1, 100) as u32;
            let h_pct = height_pct.clamp(1, 100) as u32;
            let w = ((area.width as u32 * w_pct) / 100) as u16;
            let h = ((area.height as u32 * h_pct) / 100) as u16;
            let w = w.max(20).min(area.width);
            let h = h.max(8).min(area.height);
            Rect {
                x: area.x + (area.width.saturating_sub(w)) / 2,
                y: area.y + (area.height.saturating_sub(h)) / 2,
                width: w,
                height: h,
            }
        }

        pub fn centered(area: Rect, width_pct: u8, rows: u16) -> Rect {
            let requested = centered_overlay_rect(area, width_pct, 50);
            let needed_h = rows.saturating_add(2);
            let effective_h = needed_h.clamp(3, area.height.max(3));
            Rect {
                x: requested.x,
                y: area.y + (area.height.saturating_sub(effective_h)) / 2,
                width: requested.width,
                height: effective_h,
            }
        }

        pub fn anchored(area: Rect, x: u16, y: u16, cols: u16, rows: u16) -> Rect {
            let w = cols.saturating_add(2).clamp(6, area.width);
            let h = rows.saturating_add(2).clamp(3, area.height);
            let max_x = area.x + area.width.saturating_sub(w);
            let max_y = area.y + area.height.saturating_sub(h);
            Rect {
                x: x.clamp(area.x, max_x),
                y: y.clamp(area.y, max_y),
                width: w,
                height: h,
            }
        }
    }

    /// A described interior over `spec`, with nothing focused, hovered or
    /// panned — the shape every layout test here wants.
    fn interior_of(spec: fresh_core::api::WidgetSpec) -> Interior {
        Interior {
            spec: std::rc::Rc::new(spec),
            states: Default::default(),
            h_pan: Default::default(),
            projections: Default::default(),
            focus_key: String::new(),
            keyboard: true,
            label_align: Default::default(),
            page: None,
            reading: None,
            selection: Vec::new(),
            compose: None,
            hovered_key: None,
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
            reveal: fresh_ui::behavior::anchor::Anchor::new(),
            marker_gutter: false,
            avail_height: None,
            scrollbar_reveal: None,
            keymap: None,
            markdown: None,
        }
    }

    /// An interior of `rows` plain rows, each `cols` cells wide — the
    /// content the painter's arithmetic used to be handed as two counts.
    fn rows_of(rows: u16, cols: u16) -> Interior {
        interior_of(fresh_core::api::WidgetSpec::Raw {
            entries: (0..rows)
                .map(|_| {
                    fresh_core::text_property::TextPropertyEntry::text("x".repeat(cols as usize))
                })
                .collect(),
            key: None,
        })
    }

    fn panel(spot: Spot, interior: Interior) -> Panel {
        Panel {
            spot,
            title: Some("A Dialog".into()),
            closable: true,
            focused: true,
            fullscreen: true,
            fill_height_pct: None,
            frameless: None,
            interior,
        }
    }

    fn laid_out(p: Option<Panel>) -> Ui<UiMsg> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            frame_tree(Frame {
                panel: p,
                ..Frame::default()
            }),
            Size::new(FRAME.width, FRAME.height),
        );
        ui
    }

    fn rect(ui: &Ui<UiMsg>, k: &Key) -> Option<Rect> {
        super::super::rect_of(ui, k, FRAME)
    }

    /// **The box lands where the painter put it.** Every shape the painter had
    /// a branch for: content shorter than the request, content taller than the
    /// frame, and the narrow-width floor — with the content described, so the
    /// rows are the interior's own.
    #[test]
    fn a_centred_panel_is_placed_where_the_arithmetic_put_it() {
        for (pct, rows) in [(50u8, 6u16), (90, 3), (30, 40), (10, 5), (100, 1)] {
            let ui = laid_out(Some(panel(
                Spot::Centered { width_pct: pct },
                rows_of(rows, 10),
            )));
            assert_eq!(
                rect(&ui, &key()),
                Some(painter::centered(FRAME, pct, rows)),
                "centred at {pct}% with {rows} rows"
            );
        }
    }

    /// **A panel asked to fill is that tall, and an auto-sized tree in it gets
    /// the rows its siblings leave** (`FloatingPanelControl` `"fill"`).
    /// Hugging its rows, the box had no height for a `visibleRows`-less tree
    /// to fill and the tree drew nothing; filling, the tree takes the middle
    /// and the key hints stay on the box's last row.
    #[test]
    fn a_filling_panel_gives_an_auto_sized_tree_the_rows_left_over() {
        let spec: fresh_core::api::WidgetSpec = serde_json::from_value(serde_json::json!({
            "kind": "col",
            "children": [
                { "kind": "label", "text": "header", "key": "top" },
                {
                    "kind": "tree",
                    "key": "rows",
                    "nodes": [
                        { "text": { "text": "a" }, "depth": 0, "hasChildren": false },
                        { "text": { "text": "b" }, "depth": 0, "hasChildren": false }
                    ],
                    "itemKeys": ["a", "b"],
                    "selectedIndex": 0,
                    "expandedKeys": [],
                    "checkable": false,
                    "itemHeight": 1,
                    "cardBorders": false,
                    "indentCols": 2,
                    "toggleOnClick": false
                },
                { "kind": "hintBar", "entries": [{ "keys": "Esc", "label": "close" }], "key": "hints" }
            ]
        }))
        .expect("a valid spec");
        let mut p = panel(Spot::Centered { width_pct: 80 }, interior_of(spec.clone()));
        p.fill_height_pct = Some(100);
        let ui = laid_out(Some(p));
        let box_rect = rect(&ui, &key()).expect("a box");
        assert_eq!(
            box_rect.height, FRAME.height,
            "the box is the share it asked for"
        );
        // Which row each piece of text was painted on.
        let row_of = |ui: &Ui<UiMsg>, needle: &str| {
            ui.spec()
                .items
                .iter()
                .find(|i| format!("{:?}", i.draw).contains(needle))
                .map(|i| i.rect.y)
        };
        let last_inner = (box_rect.y + box_rect.height - 2) as i32;
        assert_eq!(
            row_of(&ui, "header"),
            Some(box_rect.y as i32 + 1),
            "the header is the first row"
        );
        assert_eq!(
            row_of(&ui, "close"),
            Some(last_inner),
            "the hints are the last row inside the ring"
        );
        assert_eq!(
            row_of(&ui, "\"  b\""),
            Some(box_rect.y as i32 + 3),
            "the tree's rows follow the header"
        );

        // Without "fill" nothing propagates: the same spec — an auto-sized
        // tree inside a column — leaves the box hugging its rows rather than
        // growing to its bounds.
        let ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 80 },
            interior_of(spec.clone()),
        )));
        assert!(
            rect(&ui, &key()).expect("a box").height < FRAME.height,
            "a box that did not ask to fill does not grow because a tree could"
        );
        // And a dialog of fixed rows hugs them, as every other dialog does.
        let ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 80 },
            rows_of(5, 10),
        )));
        assert!(
            rect(&ui, &key()).expect("a box").height < FRAME.height,
            "a box that did not ask to fill hugs its rows"
        );
    }

    /// **The fill reaches trees inside framed columns** — a board: a row of
    /// labelled sections, each holding a tree left to size itself. A frame
    /// or a row that hugged its content handed such a tree no rows; one
    /// around a filler fills, so every column reaches down to the hints.
    #[test]
    fn a_filling_panel_reaches_trees_in_a_row_of_sections() {
        let column = |label: &str, item: &str| {
            serde_json::json!({
                "kind": "labeledSection",
                "label": label,
                "child": {
                    "kind": "tree",
                    "key": format!("col-{label}"),
                    "nodes": [{ "text": { "text": item }, "depth": 0, "hasChildren": false }],
                    "itemKeys": [item],
                    "selectedIndex": 0,
                    "expandedKeys": [],
                    "checkable": false,
                    "itemHeight": 1,
                    "cardBorders": false,
                    "indentCols": 2,
                    "toggleOnClick": false
                }
            })
        };
        let spec: fresh_core::api::WidgetSpec = serde_json::from_value(serde_json::json!({
            "kind": "col",
            "children": [
                { "kind": "row", "children": [column("Todo", "first-card"), column("Done", "other-card")], "wrap": false, "justifyEnd": false },
                { "kind": "hintBar", "entries": [{ "keys": "Esc", "label": "close" }] }
            ]
        }))
        .expect("a valid spec");
        let mut p = panel(Spot::Centered { width_pct: 80 }, interior_of(spec));
        p.fill_height_pct = Some(100);
        let ui = laid_out(Some(p));
        let box_rect = rect(&ui, &key()).expect("a box");
        let row_of = |needle: &str| {
            ui.spec()
                .items
                .iter()
                .find(|i| format!("{:?}", i.draw).contains(needle))
                .map(|i| i.rect.y)
        };
        assert!(
            row_of("first-card").is_some() && row_of("other-card").is_some(),
            "both columns' cards are drawn"
        );
        assert_eq!(
            row_of("close"),
            Some((box_rect.y + box_rect.height - 2) as i32),
            "the hints stay on the last row inside the ring"
        );
    }

    /// **A table is as wide as the panel that fills, whatever its cells.** A
    /// filling panel holding a table tree with more rows than fit: the rows'
    /// band and the scrollbar reach the panel's right edge. The table used
    /// to hug its siblings' natural width, so the bar sat mid-panel and moved
    /// as scrolling changed what was measured.
    #[test]
    fn a_scrolling_table_keeps_the_panel_width() {
        const ROWS: usize = 60;
        let rows: Vec<serde_json::Value> = (0..ROWS)
            .map(|i| {
                serde_json::json!({
                    "text": { "text": "" }, "depth": 1, "hasChildren": false,
                    "cells": [{ "text": format!("ws-{i}") }, { "text": "status" }, { "text": "1m" }]
                })
            })
            .collect();
        let keys: Vec<String> = (0..ROWS).map(|i| format!("k{i}")).collect();
        let spec: fresh_core::api::WidgetSpec = serde_json::from_value(serde_json::json!({
            "kind": "col",
            "children": [
                {
                    "kind": "tree", "key": "rows", "nodes": rows, "itemKeys": keys,
                    "selectedIndex": 0, "expandedKeys": [], "checkable": false, "itemHeight": 1,
                    "cardBorders": false, "indentCols": 2, "toggleOnClick": false,
                    "columns": [
                        { "title": "Workspace", "elide": "tail", "maxWidth": 0 },
                        { "title": "Status", "elide": "tail", "maxWidth": 0 },
                        { "title": "For", "elide": "tail", "maxWidth": 4 }
                    ]
                },
                { "kind": "hintBar", "entries": [{ "keys": "Esc", "label": "close" }] }
            ]
        }))
        .expect("a valid spec");
        let mut p = panel(Spot::Centered { width_pct: 100 }, interior_of(spec));
        p.fill_height_pct = Some(100);
        let ui = laid_out(Some(p));
        let box_rect = rect(&ui, &key()).expect("a box");
        // The inner right edge: the box less its ring.
        let inner_right = (box_rect.x + box_rect.width - 1) as i32;
        let bar = ui
            .spec()
            .items
            .iter()
            .find(|i| matches!(i.draw, fresh_ui::Draw::Scrollbar { .. }))
            .expect("sixty rows scroll, so the table has a scrollbar");
        assert_eq!(
            bar.rect.x + bar.rect.w as i32,
            inner_right,
            "the scrollbar is flush with the panel's right edge, not where the cells end"
        );
        let band = ui
            .spec()
            .items
            .iter()
            .filter(|i| {
                matches!(i.draw, fresh_ui::Draw::Fill)
                    && i.rect.h == 1
                    && i.rect.y == box_rect.y as i32 + 2
            })
            .map(|i| i.rect.w)
            .max()
            .expect("a row band");
        assert!(
            band >= box_rect.width - 3,
            "a row's band spans the panel ({band} of {}), however narrow its cells",
            box_rect.width
        );
    }

    /// And an anchored popup, including both clamps — a cell near the right
    /// edge and one near the bottom, where the box would otherwise hang off.
    #[test]
    fn an_anchored_panel_is_clamped_the_way_the_painter_clamped_it() {
        for (x, y, cols, rows) in [
            (10u16, 5u16, 12u16, 4u16),
            (95, 5, 12, 4),
            (10, 28, 12, 4),
            (99, 29, 30, 10),
            (0, 0, 2, 1),
        ] {
            let ui = laid_out(Some(panel(Spot::Anchored { x, y }, rows_of(rows, cols))));
            assert_eq!(
                rect(&ui, &key()),
                Some(painter::anchored(FRAME, x, y, cols, rows)),
                "anchored at ({x},{y}) sized {cols}x{rows}"
            );
        }
    }

    /// The content area is the box less its ring — what `Block::inner` gave the
    /// painter, derived from the same layout that placed the box rather than
    /// asked of a second widget.
    #[test]
    fn the_content_area_is_the_box_less_its_border() {
        let ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 60 },
            rows_of(8, 10),
        )));
        let box_rect = rect(&ui, &key()).expect("a box");
        let body = rect(&ui, &body_key()).expect("a content area");
        assert_eq!(
            body,
            Rect {
                x: box_rect.x + 1,
                y: box_rect.y + 1,
                width: box_rect.width - 2,
                height: box_rect.height - 2,
            }
        );
    }

    /// **`[×]` where `overlay_rect.width - 4` put it**, which is the rectangle
    /// the painter filed and a mouse arm compared against.
    #[test]
    fn the_close_button_sits_where_the_painter_recorded_it() {
        let ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 60 },
            rows_of(8, 10),
        )));
        let box_rect = rect(&ui, &key()).expect("a box");
        assert_eq!(
            rect(&ui, &close_key()),
            Some(Rect {
                x: box_rect.x + box_rect.width - 4,
                y: box_rect.y,
                width: 3,
                height: 1,
            })
        );
    }

    fn facts(d: fresh_ui::Dispatch<UiMsg>) -> Vec<UiFact> {
        d.msgs
            .into_iter()
            .filter_map(|m| match m {
                UiMsg::Ui(f) => Some(f),
                _ => None,
            })
            .collect()
    }

    /// **A declared shortcut is taken before the widget that holds focus
    /// sees it, and arrives as the action; any other binding is not.** An
    /// undeclared binding reaches the fallback, which names the panel, so
    /// the focused control answers the key first and the mode gets it only
    /// if the control passes (`Editor::dispatch_widget_panel_key`).
    #[test]
    fn only_a_declared_shortcut_is_taken_ahead_of_the_focused_control() {
        use crate::input::keybindings::{Action, KeybindingResolver};
        use fresh_core::api::WidgetSpec;
        let mut config = crate::config::Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: "enter".to_string(),
            modifiers: Vec::new(),
            keys: Vec::new(),
            chord: String::new(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("mode:form".to_string()),
        });
        let resolver =
            std::sync::Arc::new(std::sync::RwLock::new(KeybindingResolver::new(&config)));
        let interior = |keymap: Option<Keymap>| Interior {
            spec: std::rc::Rc::new(WidgetSpec::Col {
                children: vec![WidgetSpec::Button {
                    label: "ok".into(),
                    focused: false,
                    intent: Default::default(),
                    key: Some("ok".into()),
                    disabled: false,
                    focusable: true,
                    bare: false,
                    full_width: false,
                    hover_style: None,
                    style: None,
                    hint: None,
                }],
                key: None,
            }),
            states: Default::default(),
            h_pan: Default::default(),
            projections: Default::default(),
            focus_key: "ok".into(),
            keyboard: true,

            page: None,
            reading: None,
            selection: Vec::new(),
            compose: None,
            hovered_key: None,
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
            reveal: fresh_ui::behavior::anchor::Anchor::new(),
            marker_gutter: false,
            label_align: Default::default(),
            avail_height: None,
            scrollbar_reveal: None,
            keymap,
            markdown: None,
        };
        let framed = |keymap: Option<Keymap>| {
            let p = panel(Spot::Centered { width_pct: 60 }, interior(keymap));
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(
                frame_tree(Frame {
                    panel_keys: true,
                    panel: Some(p),
                    ..Frame::default()
                }),
                Size::new(FRAME.width, FRAME.height),
            );
            let _ = ui.take_messages();
            ui
        };
        let enter = Input::Key(fresh_ui::KeyPress::with(
            fresh_ui::KeyCode::Enter,
            Mods::NONE,
        ));

        let mut ui = framed(Some(Keymap {
            mode: "form".into(),
            resolver: resolver.clone(),
            chord: Vec::new(),
        }));
        let got = ui.dispatch(enter);
        assert_eq!(
            facts(got),
            vec![UiFact::PanelKey(super::super::widgets::Slot::Floating)],
            "a plain binding is the focused control's first"
        );

        resolver.write().unwrap().set_mode_shortcut(
            "form",
            crossterm::event::KeyCode::Enter,
            crossterm::event::KeyModifiers::NONE,
        );
        let mut ui = framed(Some(Keymap {
            mode: "form".into(),
            resolver: resolver.clone(),
            chord: Vec::new(),
        }));
        let got = ui.dispatch(enter);
        assert!(got.claimed, "the keymap claims a declared shortcut");
        assert!(
            got.msgs.iter().any(|m| matches!(
                m,
                UiMsg::Ui(UiFact::PanelShortcut {
                    action: Action::Save,
                    ..
                })
            )),
            "and the key arrives as the bound action, for the panel to settle first: {:?}",
            got.msgs
        );

        let mut ui = framed(None);
        let got = ui.dispatch(enter);
        assert_eq!(
            facts(got),
            vec![UiFact::PanelKey(super::super::widgets::Slot::Floating)],
            "without a keymap the fallback names the panel"
        );
    }

    #[test]
    fn a_modes_chord_resolves_on_its_panel() {
        use crate::input::keybindings::{Action, KeybindingResolver};
        let mut config = crate::config::Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: String::new(),
            modifiers: Vec::new(),
            keys: vec![
                crate::config::KeyPress {
                    key: "z".into(),
                    modifiers: Vec::new(),
                },
                crate::config::KeyPress {
                    key: "a".into(),
                    modifiers: Vec::new(),
                },
            ],
            chord: String::new(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("mode:review".to_string()),
        });
        let resolver =
            std::sync::Arc::new(std::sync::RwLock::new(KeybindingResolver::new(&config)));
        let km = |chord: Vec<(crossterm::event::KeyCode, crossterm::event::KeyModifiers)>| Keymap {
            mode: "review".into(),
            resolver: resolver.clone(),
            chord,
        };
        let press = |c| fresh_ui::KeyPress::with(fresh_ui::KeyCode::Char(c), Mods::NONE);

        assert_eq!(
            km(Vec::new()).action(press('z')),
            Bound::None,
            "`z` is the focused control's first, so the capture leg leaves it"
        );
        let z = crossterm::event::KeyEvent::new(
            crossterm::event::KeyCode::Char('z'),
            crossterm::event::KeyModifiers::NONE,
        );
        assert_eq!(
            km(Vec::new()).resolve(&z),
            Bound::Pending,
            "and once the control passes it, `z` starts the chord the mode binds"
        );
        let prefix = vec![(
            crossterm::event::KeyCode::Char('z'),
            crossterm::event::KeyModifiers::NONE,
        )];
        assert_eq!(
            km(prefix.clone()).action(press('a')),
            Bound::Run(Action::Save),
            "`z a` is the mode's binding"
        );
        assert_eq!(
            km(prefix).action(press('q')),
            Bound::None,
            "`z q` is not a binding, so `q` is the panel's to pass on"
        );
    }

    /// `z`, a key continuing nothing, then `a` must not complete `z a`.
    #[test]
    fn a_prefix_the_mode_does_not_continue_is_abandoned() {
        use crate::input::keybindings::KeybindingResolver;
        let mut config = crate::config::Config::default();
        config.keybindings.push(crate::config::Keybinding {
            key: String::new(),
            modifiers: Vec::new(),
            keys: vec![
                crate::config::KeyPress {
                    key: "z".into(),
                    modifiers: Vec::new(),
                },
                crate::config::KeyPress {
                    key: "a".into(),
                    modifiers: Vec::new(),
                },
            ],
            chord: String::new(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("mode:review".to_string()),
        });
        let resolver =
            std::sync::Arc::new(std::sync::RwLock::new(KeybindingResolver::new(&config)));
        let prefix = vec![(
            crossterm::event::KeyCode::Char('z'),
            crossterm::event::KeyModifiers::NONE,
        )];
        let km = Keymap {
            mode: "review".into(),
            resolver,
            chord: prefix,
        };
        assert_eq!(
            km.action(fresh_ui::KeyPress::with(
                fresh_ui::KeyCode::Char('x'),
                Mods::NONE
            )),
            Bound::None
        );
        assert!(
            matches!(
                captured(
                    &km,
                    crate::view::shell::widgets::Slot::Floating,
                    fresh_ui::KeyPress::with(fresh_ui::KeyCode::Char('x'), Mods::NONE)
                ),
                Captured::Report(UiMsg::Ui(UiFact::ChordAbandoned))
            ),
            "a declined key should report the prefix abandoned"
        );
        let idle = Keymap {
            chord: Vec::new(),
            ..km
        };
        assert!(matches!(
            captured(
                &idle,
                crate::view::shell::widgets::Slot::Floating,
                fresh_ui::KeyPress::with(fresh_ui::KeyCode::Char('x'), Mods::NONE)
            ),
            Captured::Decline
        ));
    }

    /// **The button answers its own press, and it wins.** The panel's whole
    /// channel is claimed by the modal layer underneath; this is the one cell
    /// that is not the interior's, and the ordering that used to be a comment
    /// ("checked BEFORE the general panel hit-test") is now the tree's.
    #[test]
    fn a_press_on_the_close_button_is_the_buttons_and_not_the_interiors() {
        let mut ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 60 },
            rows_of(8, 10),
        )));
        let cb = rect(&ui, &close_key()).expect("a button");
        let got = facts(ui.dispatch(Input::press(
            Point::new(cb.x as i32 + 1, cb.y as i32),
            MouseButton::Left,
            Mods::NONE,
        )));
        assert_eq!(got, vec![UiFact::PanelClosed]);
    }

    /// And a press one cell to the left of it is the interior's, as every
    /// other cell of the panel is. This is the assertion that would fail if
    /// the strip were opaque — the failure the popup wave already paid for
    /// once, where one solid title cell hid the whole frame behind it.
    #[test]
    fn a_press_beside_the_close_button_falls_through_to_the_interior() {
        let mut ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 60 },
            rows_of(8, 10),
        )));
        let cb = rect(&ui, &close_key()).expect("a button");
        let got = facts(ui.dispatch(Input::press(
            Point::new(cb.x as i32 - 2, cb.y as i32),
            MouseButton::Left,
            Mods::NONE,
        )));
        assert!(
            got.is_empty(),
            "the frame is decoration; only the button is not: {got:?}"
        );
    }

    /// A press in the middle of the content area, likewise — the interior
    /// hit-tests itself and must still be reached.
    #[test]
    fn a_press_in_the_content_area_reaches_the_interior() {
        let mut ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 60 },
            rows_of(8, 10),
        )));
        let body = rect(&ui, &body_key()).expect("a content area");
        let got = ui.dispatch(Input::press(
            Point::new(
                body.x as i32 + body.width as i32 / 2,
                body.y as i32 + body.height as i32 / 2,
            ),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert!(got.claimed, "the box takes it");
        assert!(facts(got).is_empty(), "and nothing behind it is asked");
    }

    /// **An anchored popup is dismissed by a press outside it**, and a
    /// centred modal is not — the one arm of `handle_floating_modal_mouse`
    /// that did anything, which compared the press against a rectangle the
    /// painter had recorded. The layer knows its own box.
    #[test]
    fn a_press_outside_an_anchored_popup_dismisses_it_and_a_modal_swallows_it() {
        let mut ui = laid_out(Some(panel(Spot::Anchored { x: 10, y: 5 }, rows_of(4, 12))));
        let got = ui.dispatch(Input::press(
            Point::new(60, 20),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert_eq!(facts(got), vec![UiFact::PanelClosed]);
        let mut ui = laid_out(Some(panel(
            Spot::Centered { width_pct: 60 },
            rows_of(8, 10),
        )));
        let got = ui.dispatch(Input::press(
            Point::new(1, 1),
            MouseButton::Left,
            Mods::NONE,
        ));
        assert!(got.claimed, "the modal owns the pointer");
        assert!(facts(got).is_empty(), "and swallows a press beside it");
    }

    /// **An anchored popup hugs its content, and nothing inside it decides
    /// how wide that is.** The shape is the orchestrator dock's right-click
    /// menu (`contextMenuSpec`): a title row, menu rows, a divider, a hint
    /// row — plus one row with a full-width tint, which is what a selected
    /// item is. Five things used to set the width to the frame here, each by
    /// being measured at the whole extent it was handed: the divider
    /// (`"─".repeat(width)`), the body row (`Flex(1)` on the box's cross
    /// axis), a tinted entry's fill row (the same), a list or tree with no
    /// row count (`flex(1)` sets both axes) — and a `fullWidth` button, whose
    /// fill was a label padded out to the enclosing *panel's* columns, which
    /// is why the plugin padded its own menu labels to the widest instead and
    /// left the band hugging the word. Each is `Auto` now and the column's
    /// `Stretch` widens it to what the box settled on — so the box settles on
    /// its widest row, and everything else follows it out to that edge.
    #[test]
    fn an_anchored_popup_is_as_wide_as_its_widest_row_not_its_rule() {
        use fresh_core::api::{OverlayColorSpec, OverlayOptions, WidgetSpec};
        use fresh_core::text_property::TextPropertyEntry;
        let mut selected = TextPropertyEntry::text(" Move to Folder");
        selected
            .inline_overlays
            .push(fresh_core::text_property::InlineOverlay {
                start: 0,
                end: selected.text.len(),
                style: OverlayOptions {
                    bg: Some(OverlayColorSpec::theme_key("ui.menu_selected_bg")),
                    extend_to_line_end: true,
                    ..Default::default()
                },
                properties: Default::default(),
                unit: fresh_core::text_property::OffsetUnit::Byte,
            });
        let raw = |t: &str| WidgetSpec::Raw {
            entries: vec![TextPropertyEntry::text(t)],
            key: None,
        };
        // A menu row as the plugin now writes one: `fullWidth`, and its label
        // is its label — no padding to the widest, which is what asks the box
        // a question it is in the middle of answering.
        let menu_row = |label: &str| WidgetSpec::Button {
            label: label.into(),
            focused: false,
            intent: Default::default(),
            key: Some(label.into()),
            disabled: false,
            focusable: true,
            bare: true,
            full_width: true,
            hover_style: None,
            style: None,
            hint: None,
        };
        let spec = WidgetSpec::Col {
            children: vec![
                raw(" Session"),
                menu_row(" Visit "),
                WidgetSpec::Raw {
                    entries: vec![selected],
                    key: None,
                },
                WidgetSpec::Divider {
                    ch: String::new(),
                    style: None,
                    title: None,
                    key: None,
                },
                raw(" Esc closes"),
            ],
            key: None,
        };
        let mut p = panel(Spot::Anchored { x: 10, y: 5 }, interior_of(spec));
        p.title = None;
        p.closable = false;
        let ui = laid_out(Some(p));
        let bx = rect(&ui, &key()).expect("the anchored box");
        assert_eq!(
            bx.width,
            " Move to Folder".len() as u16 + 2,
            "the widest row inside two border columns — not the frame, not the count"
        );
        assert_eq!(bx.height, 5 + 2, "five rows inside two border rows");
        // And the things that fill, fill *that*: the rule and the tint reach
        // the box's inner edge, no further. The panel is a layer, so its
        // items are past `layers_from`, not in the in-flow band.
        let inner = bx.width - 2;
        let widths: Vec<u16> = ui
            .spec()
            .items
            .iter()
            .filter(|i| matches!(i.draw, fresh_ui::Draw::Rule(_) | fresh_ui::Draw::Fill))
            .filter(|i| i.rect.h == 1 && i.rect.x == bx.x as i32 + 1)
            .map(|i| i.rect.w)
            .collect();
        assert!(
            widths.len() >= 3,
            "a rule, a tint and a menu row were painted: {widths:?}"
        );
        assert!(
            widths.iter().all(|w| *w == inner),
            "each spans the inner width {inner}: {widths:?}"
        );
    }

    /// An anchored popup wears neither title nor button — the painter's rule,
    /// and the reason is that it is dismissed by clicking away from it.
    #[test]
    fn an_anchored_popup_has_no_close_button() {
        let ui = laid_out(Some(panel(Spot::Anchored { x: 10, y: 5 }, rows_of(4, 12))));
        assert!(rect(&ui, &close_key()).is_none());
    }

    /// **A box is as tall as its rows.** Two rows of content between two
    /// border rows: nothing outside the interior says how tall the box is —
    /// the runtime's text mirror used to, and deleting that count moved
    /// nothing.
    #[test]
    fn a_box_is_measured_by_its_interior() {
        use fresh_core::api::WidgetSpec;
        let spec = WidgetSpec::Raw {
            entries: vec![
                fresh_core::text_property::TextPropertyEntry::text("alpha"),
                fresh_core::text_property::TextPropertyEntry::text("beta"),
            ],
            key: None,
        };
        let p = panel(Spot::Centered { width_pct: 60 }, interior_of(spec));
        let described = rect(&laid_out(Some(p)), &key()).expect("a described box");
        assert_eq!(described.height, 4, "two rows inside two borders");
    }

    /// **The interior is in the tree.** A described panel's widget rows are
    /// laid out inside the content area — not painted over it afterwards by a
    /// second pass — so they have rectangles the pointer can be tested
    /// against, which is the whole point of describing them.
    #[test]
    fn a_described_interior_lands_inside_the_content_area() {
        use fresh_core::api::WidgetSpec;
        let spec = WidgetSpec::Col {
            children: vec![WidgetSpec::Raw {
                entries: vec![
                    fresh_core::text_property::TextPropertyEntry::text("alpha"),
                    fresh_core::text_property::TextPropertyEntry::text("beta"),
                ],
                key: None,
            }],
            key: None,
        };
        let p = panel(
            Spot::Centered { width_pct: 60 },
            Interior {
                spec: std::rc::Rc::new(spec),
                states: Default::default(),
                h_pan: Default::default(),
                projections: Default::default(),
                focus_key: String::new(),
                keyboard: true,

                page: None,
                reading: None,
                selection: Vec::new(),
                compose: None,
                hovered_key: None,
                hovered_item_key: String::new(),
                hovered_popup_row: String::new(),
                reveal: fresh_ui::behavior::anchor::Anchor::new(),
                marker_gutter: false,
                label_align: Default::default(),
                avail_height: None,
                scrollbar_reveal: None,
                keymap: None,
                markdown: None,
            },
        );
        let ui = laid_out(Some(p));
        let body = rect(&ui, &body_key()).expect("a content area");
        for text in ["alpha", "beta"] {
            // The panel is a layer, so its content is in the layer band —
            // which is the whole point: it is placed, not painted afterwards.
            let at = ui
                .spec()
                .in_flow()
                .iter()
                .chain(ui.spec().layers().iter())
                .find_map(|i| match &i.draw {
                    fresh_ui::Draw::Lines(l) if l.iter().any(|s| &**s == text) => Some(i.rect),
                    _ => None,
                })
                .unwrap_or_else(|| panic!("no row for {text}"));
            assert!(
                at.x >= body.x as i32
                    && at.y >= body.y as i32
                    && at.y < (body.y + body.height) as i32,
                "{text} at {at:?} is outside the content area {body:?}"
            );
        }
    }

    /// **A press on a described widget delivers that widget's hit.** The area
    /// keeping the press (below) and a widget answering it are two different
    /// facts, and only the first was asserted: the panel's frame wraps its
    /// whole box in one gesture that swallows what the interior does not
    /// answer, and if that gesture is reached before the widget's the press
    /// dies one node short of the thing it landed on.
    #[test]
    fn a_press_on_a_described_widget_delivers_its_hit() {
        use fresh_core::api::WidgetSpec;
        let spec = WidgetSpec::Button {
            label: "Go".into(),
            focused: false,
            intent: Default::default(),
            key: Some("go".into()),
            disabled: false,
            focusable: true,
            bare: false,
            full_width: false,
            hover_style: None,
            style: None,
            hint: None,
        };
        let p = panel(
            Spot::Centered { width_pct: 60 },
            Interior {
                spec: std::rc::Rc::new(spec),
                states: Default::default(),
                h_pan: Default::default(),
                projections: Default::default(),
                focus_key: String::new(),
                keyboard: true,

                page: None,
                reading: None,
                selection: Vec::new(),
                compose: None,
                hovered_key: None,
                hovered_item_key: String::new(),
                hovered_popup_row: String::new(),
                reveal: fresh_ui::behavior::anchor::Anchor::new(),
                marker_gutter: false,
                label_align: Default::default(),
                avail_height: None,
                scrollbar_reveal: None,
                keymap: None,
                markdown: None,
            },
        );
        let mut ui = laid_out(Some(p));
        let at = ui
            .spec()
            .in_flow()
            .iter()
            .chain(ui.spec().layers().iter())
            .find_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) if l.iter().any(|s| s.contains("Go")) => Some(i.rect),
                _ => None,
            })
            .expect("the button paints");
        let got = facts(ui.dispatch(Input::press(
            Point::new(at.x + 1, at.y),
            MouseButton::Left,
            Mods::NONE,
        )));
        assert!(
            got.iter().any(|f| matches!(
                f,
                UiFact::WidgetHit { event: hit, .. } if hit.widget_key == "go"
            )),
            "a press on the button at {at:?} should be its hit, got {got:?}"
        );
    }

    /// A described panel's content area is **opaque**: the widgets answer
    /// their own presses, and one that reaches the area but no widget is the
    /// panel's to swallow.
    #[test]
    fn a_described_content_area_does_not_let_presses_through() {
        use fresh_core::api::WidgetSpec;
        let p = panel(
            Spot::Centered { width_pct: 60 },
            Interior {
                spec: std::rc::Rc::new(WidgetSpec::Raw {
                    entries: vec![fresh_core::text_property::TextPropertyEntry::text("x")],
                    key: None,
                }),
                states: Default::default(),
                h_pan: Default::default(),
                projections: Default::default(),
                focus_key: String::new(),
                keyboard: true,

                page: None,
                reading: None,
                selection: Vec::new(),
                compose: None,
                hovered_key: None,
                hovered_item_key: String::new(),
                hovered_popup_row: String::new(),
                reveal: fresh_ui::behavior::anchor::Anchor::new(),
                marker_gutter: false,
                label_align: Default::default(),
                avail_height: None,
                scrollbar_reveal: None,
                keymap: None,
                markdown: None,
            },
        );
        let mut ui = laid_out(Some(p));
        let body = rect(&ui, &body_key()).expect("a content area");
        let got = facts(ui.dispatch(Input::press(
            Point::new(body.x as i32 + 1, body.y as i32 + 1),
            MouseButton::Left,
            Mods::NONE,
        )));
        assert!(
            got.is_empty(),
            "the described area keeps the press, got {got:?}"
        );
    }

    /// No panel, no box.
    #[test]
    fn no_panel_means_no_frame_in_the_tree() {
        let ui = laid_out(None);
        assert!(rect(&ui, &key()).is_none());
        assert!(rect(&ui, &body_key()).is_none());
    }
}
