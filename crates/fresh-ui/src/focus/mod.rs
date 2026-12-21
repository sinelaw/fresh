//! Focus: a tree that mirrors the render tree but is not identical to it.
//!
//! Keyboard events travel the **focus chain**, not the hit chain. A key pressed
//! in a text field is offered to the field, then to its focus ancestors, up to
//! the root — which is why there is no central context enum deciding who gets a
//! key.
//!
//! Focus survives reconciliation for free: it names an element, and
//! reconciliation preserves matched elements.

pub mod intent;
pub mod policy;
pub mod tree;

pub use intent::{default_shortcuts, Intent, Shortcut};
pub use policy::{
    Directional, FocusDir, FocusEntry, FocusScope, FocusTarget, ReadingOrder, TraversalPolicy,
};
pub use tree::FocusId;

/// What a scope's `autofocus` mark names, for telling one settle's mark from
/// the next's.
///
/// By key when the marked element has one — an element rebuilt under the
/// same key is the same intent, and a keyed wrapper is how a host says which
/// control a panel's focus fact names — and by element otherwise.
#[derive(Clone, PartialEq, Eq, Debug)]
pub enum MarkId {
    Key(crate::key::Key),
    Elem(ElementId),
}

/// Focus registration as a behavior.
///
/// A component that becomes focusable this way needs no `Focusable`
/// description around it — build order step 3's rule that every later
/// primitive is a behavior. Everything the description form offers is offered
/// here: traversal position, key listeners, shortcuts, actions, focus
/// transitions and focus-within invalidation. The routing code never learns
/// which of the two forms is in play.
pub struct Focusable<M: 'static> {
    pub(crate) on_change: Option<crate::desc::Handler<M>>,
    pub(crate) on_key: Vec<crate::desc::Handler<M>>,
    pub(crate) on_key_capture: Vec<crate::desc::Handler<M>>,
    pub(crate) shortcuts: Vec<Shortcut>,
    pub(crate) actions: Vec<(Intent, crate::desc::Handler<M>)>,
    pub(crate) ordinal: Option<i32>,
    pub(crate) skip: bool,
    pub(crate) scope: bool,
    pub(crate) focus_within: bool,
    pub(crate) autofocus: bool,
    pub(crate) entry: Option<crate::key::Key>,
}

impl<M: 'static> Focusable<M> {
    pub fn new(on_change: crate::desc::Handler<M>) -> Self {
        Focusable {
            on_change: Some(on_change),
            ..Focusable::bare()
        }
    }

    /// Focusable, with no transition handler.
    pub fn bare() -> Self {
        Focusable {
            on_change: None,
            on_key: Vec::new(),
            on_key_capture: Vec::new(),
            shortcuts: Vec::new(),
            actions: Vec::new(),
            ordinal: None,
            skip: false,
            scope: false,
            focus_within: false,
            autofocus: false,
            entry: None,
        }
    }

    /// A scope that groups the focusables below it without being one itself.
    pub fn scope() -> Self {
        Focusable {
            skip: true,
            scope: true,
            ..Focusable::bare()
        }
    }

    pub fn ordinal(mut self, n: i32) -> Self {
        self.ordinal = Some(n);
        self
    }

    pub fn skip(mut self) -> Self {
        self.skip = true;
        self
    }

    /// Take focus when the enclosing scope opens.
    pub fn autofocus(mut self) -> Self {
        self.autofocus = true;
        self
    }

    /// Rebuild the owning element when focus enters or leaves its subtree.
    pub fn focus_within(mut self) -> Self {
        self.focus_within = true;
        self
    }

    /// A raw key listener, offered before intents are resolved.
    /// See [`crate::Node::on_key_capture`].
    pub fn on_key_capture(mut self, h: crate::desc::Handler<M>) -> Self {
        self.on_key_capture.push(h);
        self
    }

    pub fn on_key(mut self, h: crate::desc::Handler<M>) -> Self {
        self.on_key.push(h);
        self
    }

    /// A chord this subtree reads differently from the global map.
    pub fn shortcut(mut self, s: Shortcut) -> Self {
        self.shortcuts.push(s);
        self
    }

    /// How this part of the interface carries out an intent.
    pub fn action(mut self, i: Intent, h: crate::desc::Handler<M>) -> Self {
        self.actions.push((i, h));
        self
    }
}

impl<M: 'static> crate::behavior::Behavior for Focusable<M> {
    fn behavior_name(&self) -> &'static str {
        "Focusable"
    }

    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
}

use std::rc::Rc;

use crate::desc::{resolve, Desc, Modality};
use crate::element::ElementId;
use crate::event::{
    Axis, Ctl, Event, Flow, GestureKind, KeyPress, Mods, MouseButton, Phase, SelectionOnFocus,
};
use crate::hit::DismissWhich;
use crate::render::geom::Point;
use crate::schedule::{DirtyCause, Ui};

/// An element's focus behaviour, wherever it was declared: on a `Focusable`
/// description, or on a `Focusable` behavior a component registered during
/// `init`. Key routing reads this and never the description, so the two forms
/// are the same thing to everything downstream.
pub(crate) struct FocusConfig<M: 'static> {
    pub on_key: Vec<crate::desc::Handler<M>>,
    pub on_key_capture: Vec<crate::desc::Handler<M>>,
    pub shortcuts: Vec<Shortcut>,
    pub actions: Vec<(Intent, crate::desc::Handler<M>)>,
    pub on_change: Option<crate::desc::Handler<M>>,
    /// Focus entering or leaving the subtree. See
    /// [`crate::Node::on_focus_within_change`].
    pub on_within: Option<crate::desc::Handler<M>>,
}

impl<M: 'static> Ui<M> {
    pub(crate) fn focus_config(&self, id: ElementId) -> Option<FocusConfig<M>> {
        let el = self.arena.get(id)?;
        if let Desc::Focusable(f) = &resolve(&el.desc).desc {
            return Some(FocusConfig {
                on_key: f.on_key.clone(),
                on_key_capture: f.on_key_capture.clone(),
                shortcuts: f.shortcuts.clone(),
                actions: f.actions.clone(),
                on_change: f.on_focus_change.clone(),
                on_within: f.on_focus_within_change.clone(),
            });
        }
        el.behaviors.iter().find_map(|b| {
            b.as_any()
                .downcast_ref::<Focusable<M>>()
                .map(|f| FocusConfig {
                    on_key: f.on_key.clone(),
                    on_key_capture: f.on_key_capture.clone(),
                    shortcuts: f.shortcuts.clone(),
                    actions: f.actions.clone(),
                    on_change: f.on_change.clone(),
                    on_within: None,
                })
        })
    }
}

impl<M: 'static> Ui<M> {
    /// The element that currently has focus.
    pub fn focused(&self) -> Option<ElementId> {
        self.focus
    }

    /// What the last focus acquisition asked the target to do with its
    /// selection. Clicking a field, tabbing to it and restoring it are
    /// different operations, and the difference is carried by the request.
    pub fn focus_selection(&self) -> SelectionOnFocus {
        self.focus_selection
    }

    /// Whether this element has focus, or contains the element that does. A
    /// node that renders differently because a *descendant* is focused — an
    /// active split's border — reads this.
    pub fn has_focus_within(&self, id: ElementId) -> bool {
        let Some(f) = self.focus else { return false };
        let mut cur = Some(f);
        while let Some(c) = cur {
            if c == id {
                return true;
            }
            cur = self.arena.get(c).and_then(|e| e.parent);
        }
        false
    }

    #[track_caller]
    pub fn request_focus(&mut self, id: ElementId, sel: SelectionOnFocus) {
        debug_assert!(
            self.sched.borrow().building.is_none(),
            "request_focus during build: focus is not a function of the description"
        );
        let mut out = Vec::new();
        self.focus_element(id, sel, &mut out);
        self.pending_messages.extend(out);
    }

    /// Move focus. The order is fixed: the old element is told it lost focus
    /// before the new one is told it gained it.
    pub(crate) fn focus_element(&mut self, id: ElementId, sel: SelectionOnFocus, out: &mut Vec<M>) {
        let old = self.focus;
        if old == Some(id) {
            self.focus_selection = sel;
            return;
        }
        self.focus = Some(id);
        self.focus_selection = sel;
        if let Some(o) = old {
            self.fire_focus_change(o, false, out);
        }
        self.fire_focus_change(id, true, out);
        self.invalidate_focus_within(old, Some(id), out);
    }

    pub fn blur(&mut self) {
        let mut out = Vec::new();
        if let Some(o) = self.focus.take() {
            self.fire_focus_change(o, false, &mut out);
            self.invalidate_focus_within(Some(o), None, &mut out);
        }
        self.pending_messages.extend(out);
    }

    pub(crate) fn fire_focus_change(&mut self, id: ElementId, gained: bool, out: &mut Vec<M>) {
        let Some(h) = self.focus_config(id).and_then(|c| c.on_change) else {
            return;
        };
        let mut ev = self.synth_event(
            id,
            if gained {
                GestureKind::FocusGained
            } else {
                GestureKind::FocusLost
            },
            None,
            Rc::new(Ctl::default()),
        );
        ev.selection = self.focus_selection;
        if let Some(m) = h(&ev) {
            out.push(m);
        }
    }

    fn synth_event(
        &self,
        id: ElementId,
        kind: GestureKind,
        key: Option<KeyPress>,
        ctl: Rc<Ctl>,
    ) -> Event {
        Event {
            kind,
            pos: Point::ZERO,
            local: Point::ZERO,
            // A focus change is not a pointer event; there is no cell.
            text_byte: None,
            captured: false,
            button: MouseButton::Left,
            mods: key.map(|k| k.mods).unwrap_or(Mods::NONE),
            clicks: 1,
            delta: 0,
            axis: Axis::Vertical,
            key,
            selection: SelectionOnFocus::None,
            target: id,
            current: id,
            phase: Phase::Target,
            ctl,
        }
    }

    /// Only registrants below the common ancestor of the old and new positions
    /// are invalidated: for the common ancestor and everything above it, the
    /// answer to "is focus inside me" did not change. The same registrants are
    /// the ones focus entered or left, and each that asked is told
    /// ([`crate::Node::on_focus_within_change`]) — the side focus left before
    /// the side it entered, as [`Self::focus_element`] orders its own.
    fn invalidate_focus_within(
        &mut self,
        old: Option<ElementId>,
        new: Option<ElementId>,
        out: &mut Vec<M>,
    ) {
        let ca = match (old, new) {
            (Some(a), Some(b)) => self.common_ancestor(a, b),
            _ => None,
        };
        for (end, gained) in [(old, false), (new, true)] {
            let mut cur = end;
            while let Some(c) = cur {
                if Some(c) == ca {
                    break;
                }
                if self.registers_focus_within(c) {
                    self.mark_dirty(c, DirtyCause::Focus);
                    self.fire_focus_within_change(c, gained, out);
                }
                cur = self.arena.get(c).and_then(|e| e.parent);
            }
        }
    }

    fn fire_focus_within_change(&mut self, id: ElementId, gained: bool, out: &mut Vec<M>) {
        let Some(h) = self.focus_config(id).and_then(|c| c.on_within) else {
            return;
        };
        let kind = match gained {
            true => GestureKind::FocusGained,
            false => GestureKind::FocusLost,
        };
        let ev = self.synth_event(id, kind, None, Rc::new(Ctl::default()));
        if let Some(m) = h(&ev) {
            out.push(m);
        }
    }

    fn registers_focus_within(&self, id: ElementId) -> bool {
        self.arena
            .get(id)
            .and_then(|e| e.focus)
            .and_then(|f| self.focus_tree.get(f))
            .is_some_and(|n| n.reg.focus_within)
    }

    fn common_ancestor(&self, a: ElementId, b: ElementId) -> Option<ElementId> {
        let pa = self.path_to(a);
        let pb = self.path_to(b);
        let mut best = None;
        for (x, y) in pa.iter().zip(pb.iter()) {
            if x == y {
                best = Some(*x);
            } else {
                break;
            }
        }
        best
    }

    // -- the focusable set ---------------------------------------------------

    /// The focusables traversal can reach right now.
    ///
    /// Read from the focus tree, so the cost is the size of the focusable set
    /// rather than the size of the element tree. The nearest scope above
    /// where focus is confines traversal, a modal layer at the widest (a
    /// scope inside the modal narrower still: [`Self::traversal_scope`]);
    /// with neither, the whole tree.
    pub fn focus_scope(&self) -> FocusScope {
        let mut nodes = Vec::new();
        match self.traversal_scope() {
            Some(f) => {
                let kids = self
                    .focus_tree
                    .get(f)
                    .map(|n| n.children.clone())
                    .unwrap_or_default();
                for c in kids {
                    self.collect_focus(c, &mut nodes);
                }
                // A scope that is itself focusable is reachable inside itself.
                if self.focus_tree.get(f).is_some_and(|n| !n.reg.skip) {
                    self.push_focus(f, &mut nodes);
                }
            }
            None => {
                for r in self.focus_roots.clone() {
                    self.collect_focus(r, &mut nodes);
                }
            }
        }
        // **The layer confines the set, not a registration inside it.**
        //
        // `active_scope` asks the topmost keyboard-owning layer for a focus
        // registration — and a `layer()` has none, ever, because a layer is
        // not focusable. So the confinement this function's own doc promises
        // silently did not happen unless something in the layer *also*
        // declared `focus_scope()`, and traversal walked straight out of a
        // modal into the frame behind it.
        //
        // That is worse than a stray highlight. `move_focus` returning true
        // *claims the key*, so Tab and the arrows a modal declines were spent
        // moving focus out of it: a completion popup's pass-through dismissal
        // never ran (Left, Right and Shift+Tab were swallowed), and Tab in a
        // dialog left the dialog instead of reaching its next button.
        //
        // Filtering here rather than in `active_scope` because both answers
        // are wanted: a scope *inside* a modal is narrower still, and this
        // leaves it alone.
        if let Some(m) = self.topmost_modal() {
            nodes.retain(|n| self.is_within(n.id, m));
        }
        FocusScope { nodes }
    }

    /// The focusables under `root`, in the order traversal walks them —
    /// whether or not focus is inside `root`.
    ///
    /// A host that keeps a subtree's focused control as a fact of its own
    /// model (a panel's focus key) advances that fact along the same ring the
    /// user's Tab walks, so there is one order and one source for it. The
    /// order is the installed policy's over the subtree's registrations;
    /// modal confinement is not applied, because the question is about the
    /// subtree and not about where the keyboard is.
    pub fn traversal_order(&self, root: ElementId) -> Vec<ElementId> {
        self.scope_under(root).ordered()
    }

    /// The element traversal reaches from `from` moving `dir` within `root`'s
    /// subtree. `from` outside the subtree, or `None`, starts from the edge —
    /// the first focusable going forward, the last going back.
    pub fn next_in(
        &self,
        root: ElementId,
        from: Option<ElementId>,
        dir: FocusDir,
    ) -> Option<ElementId> {
        let scope = self.scope_under(root);
        self.traverse(&scope, from.or(Some(root)), from, dir)
    }

    /// One step of traversal over `scope`, by the policy that governs
    /// `site`: the nearest element at or above it that declares one
    /// ([`crate::Node::traversal`]), else the installed policy.
    fn traverse(
        &self,
        scope: &FocusScope,
        site: Option<ElementId>,
        from: Option<ElementId>,
        dir: FocusDir,
    ) -> Option<ElementId> {
        match self.declared_traversal(site) {
            Some(policy) => policy.next(scope, from, dir),
            None => self.traversal.next(scope, from, dir),
        }
    }

    /// The traversal policy the nearest element at or above `site` declares.
    fn declared_traversal(&self, site: Option<ElementId>) -> Option<Rc<dyn TraversalPolicy>> {
        let mut cur = site;
        while let Some(e) = cur {
            let el = self.arena.get(e)?;
            if let Desc::Focusable(f) = &resolve(&el.desc).desc {
                if let Some(p) = &f.traversal {
                    return Some(p.clone());
                }
            }
            cur = el.parent;
        }
        None
    }

    fn scope_under(&self, root: ElementId) -> FocusScope {
        let mut nodes = Vec::new();
        match self.arena.get(root).and_then(|e| e.focus) {
            Some(f) => {
                let kids = self
                    .focus_tree
                    .get(f)
                    .map(|n| n.children.clone())
                    .unwrap_or_default();
                for c in kids {
                    self.collect_focus(c, &mut nodes);
                }
                if self.focus_tree.get(f).is_some_and(|n| !n.reg.skip) {
                    self.push_focus(f, &mut nodes);
                }
            }
            // A root with no registration of its own: everything registered
            // beneath it, found from the roots.
            None => {
                for r in self.focus_roots.clone() {
                    self.collect_focus(r, &mut nodes);
                }
                nodes.retain(|n| self.is_within(n.id, root));
            }
        }
        FocusScope { nodes }
    }

    /// The nearest element at or above `id` whose registration opens a focus
    /// scope — the subtree a Tab from `id` is confined to short of a layer.
    pub fn enclosing_focus_scope(&self, id: ElementId) -> Option<ElementId> {
        let mut cur = Some(id);
        while let Some(e) = cur {
            let scoped = self
                .arena
                .get(e)
                .and_then(|el| el.focus)
                .and_then(|f| self.focus_tree.get(f))
                .is_some_and(|n| n.reg.scope);
            if scoped {
                return Some(e);
            }
            cur = self.arena.get(e).and_then(|el| el.parent);
        }
        None
    }

    /// Whether `id` is `root` or lies beneath it.
    pub fn contains(&self, root: ElementId, id: ElementId) -> bool {
        self.is_within(id, root)
    }

    /// The element that confines focus traversal right now.
    ///
    /// The topmost layer that owns the keyboard — **or the element that layer
    /// named as its scope**, when it named one. A layer whose keyboard rank
    /// and whose content have to sit at different points in the declaration
    /// order cannot be both; `LayerProps::scope` is how it says which element
    /// holds the focusables while the layer itself holds the rank.
    ///
    /// A scope naming a key no element carries confines nothing and falls back
    /// to the layer, which is the same answer as not naming one.
    pub(crate) fn topmost_modal(&self) -> Option<ElementId> {
        let i = self.topmost_modal_index(Modality::owns_keyboard)?;
        let r = self.pending_layers[i].0;
        if let Some(k) = self.layer_geom(r).and_then(|g| g.scope) {
            if let Some(e) = self.find_by_key(&k) {
                return Some(e);
            }
        }
        self.element_of(r)
    }

    /// Where the topmost layer answering `channel` sits in resolution order.
    /// Everything resolved after it is above it and stays live; everything
    /// before it is inert *on that channel*.
    ///
    /// **The channel is a parameter because the answer differs by channel.**
    /// A menu owns every key while the bar it hangs from stays clickable, so
    /// asking one question for both put the pointer floor under a layer that
    /// had only claimed the keyboard.
    pub(crate) fn topmost_modal_index(&self, channel: fn(Modality) -> bool) -> Option<usize> {
        (0..self.pending_layers.len()).rev().find(|&i| {
            self.layer_geom(self.pending_layers[i].0)
                .is_some_and(|g| channel(g.modality))
        })
    }

    /// The topmost layer that takes the pointer away from what is behind it.
    pub(crate) fn topmost_pointer_modal(&self) -> Option<ElementId> {
        let i = self.topmost_modal_index(Modality::blocks_pointer)?;
        self.element_of(self.pending_layers[i].0)
    }

    /// The registration that groups what traversal may currently reach.
    pub(crate) fn active_scope(&self) -> Option<crate::focus::FocusId> {
        if let Some(e) = self.topmost_modal() {
            if let Some(f) = self.arena.get(e).and_then(|el| el.focus) {
                return Some(f);
            }
        }
        // Otherwise the nearest scope above where focus is.
        let mut cur = self
            .focus
            .and_then(|e| self.arena.get(e))
            .and_then(|el| el.focus);
        while let Some(f) = cur {
            let n = self.focus_tree.get(f)?;
            if n.reg.scope {
                return Some(f);
            }
            cur = n.parent;
        }
        None
    }

    /// The scope Tab goes round: [`Self::active_scope`], except that **a
    /// scope inside the topmost modal, above where focus is, is narrower
    /// still** (a `Component` in a dialog traps Tab among its own controls).
    /// The walk is the focus tree's, so a modal that names its scope
    /// elsewhere (`scope_at`) is met where its content hangs.
    ///
    /// Only traversal reads it. What confines focus *itself* (autofocus, the
    /// marks a scope remembers, the fallback when nothing is wanted) stays
    /// the modal's: a host moving focus out of the inner scope on its own
    /// (a plugin's `setFocusKey`) must not be held inside it.
    fn traversal_scope(&self) -> Option<crate::focus::FocusId> {
        let modal = self
            .topmost_modal()
            .and_then(|e| self.arena.get(e))
            .and_then(|el| el.focus);
        let Some(modal) = modal else {
            return self.active_scope();
        };
        let mut cur = self
            .focus
            .and_then(|e| self.arena.get(e))
            .and_then(|el| el.focus);
        let mut inner = None;
        while let Some(f) = cur {
            if f == modal {
                return Some(inner.unwrap_or(modal));
            }
            let Some(n) = self.focus_tree.get(f) else {
                break;
            };
            if n.reg.scope && inner.is_none() {
                inner = Some(f);
            }
            cur = n.parent;
        }
        Some(modal)
    }

    fn collect_focus(&self, f: crate::focus::FocusId, out: &mut Vec<FocusEntry>) {
        self.collect_focus_in(f, None, out);
    }

    /// A scope's own registration, when it is reachable inside itself. It is
    /// in no group: a group is entered from outside it, and the scope is
    /// where traversal already is.
    fn push_focus(&self, f: crate::focus::FocusId, out: &mut Vec<FocusEntry>) {
        let Some(n) = self.focus_tree.get(f) else {
            return;
        };
        out.push(FocusEntry {
            id: n.element,
            ordinal: n.reg.ordinal,
            rect: self.rect_of(n.element),
            group: None,
        });
    }

    /// `group` is the innermost enclosing registration that names an entry
    /// (`FocusReg::entry`), with the element that key resolves to — what
    /// traversal lands on when it enters that subtree from outside.
    fn collect_focus_in(
        &self,
        f: crate::focus::FocusId,
        group: Option<(ElementId, Option<ElementId>)>,
        out: &mut Vec<FocusEntry>,
    ) {
        let Some(n) = self.focus_tree.get(f) else {
            return;
        };
        let group = match &n.reg.entry {
            Some(k) => Some((n.element, self.find_by_key(k))),
            None => group,
        };
        if !n.reg.skip {
            out.push(FocusEntry {
                id: n.element,
                ordinal: n.reg.ordinal,
                rect: self.rect_of(n.element),
                group,
            });
        }
        for c in n.children.clone() {
            self.collect_focus_in(c, group, out);
        }
    }

    /// Whether an element is inside the scope traversal is currently confined
    /// to.
    fn in_active_scope(&self, e: ElementId) -> bool {
        // The same two confinements `focus_scope` applies, in the same order.
        if let Some(m) = self.topmost_modal() {
            if !self.is_within(e, m) {
                return false;
            }
        }
        match self.active_scope() {
            None => true,
            Some(scope) => {
                let root = match self.focus_tree.get(scope) {
                    Some(n) => n.element,
                    None => return true,
                };
                self.is_within(e, root)
            }
        }
    }

    /// Move focus in a direction, using the installed traversal policy.
    pub fn move_focus(&mut self, dir: FocusDir) -> bool {
        let scope = self.focus_scope();
        // The policy is the one governing where focus is — or, with nothing
        // focused, the scope traversal is confined to.
        let site = self.focus.or_else(|| {
            self.traversal_scope()
                .and_then(|f| self.focus_tree.get(f))
                .map(|n| n.element)
        });
        match self.traverse(&scope, site, self.focus, dir) {
            // **Landing where you started is not a move.**
            //
            // Reading order wraps, so a scope holding one focusable answers
            // every direction with that same element. Returning true for it
            // *claims the key* — `dispatch_key` stops at
            // `default_for_intent` — so a modal with a single focusable in it
            // swallowed every arrow and every Tab, and none of them reached
            // the layer's `Dismiss` behind. The editor's completion popup is
            // exactly one focusable inside one layer, which is why Left,
            // Right and Shift+Tab there did nothing at all rather than
            // closing it.
            Some(n) if Some(n) != self.focus => {
                let mut out = Vec::new();
                self.focus_element(n, SelectionOnFocus::SelectAll, &mut out);
                self.pending_messages.extend(out);
                true
            }
            _ => false,
        }
    }

    /// Settle focus after a frame.
    ///
    /// Four cases, in order: focus is already inside the active scope, and
    /// the scope's `autofocus` mark is where it was when this scope last
    /// settled — nothing happens; focus is inside the scope and **the mark
    /// moved** — focus follows it ([`Self::follow_moved_mark`]); a scope has
    /// just opened and focus moves into it, remembering where it was **and
    /// what was confining it there**; the scope has closed and focus goes
    /// back — unless that confinement is gone, in which case the memory
    /// names a surface that has given the keyboard up and focus lands on the
    /// mark like any other entry.
    ///
    /// The second case is what lets a description *say* where focus is while
    /// the tree's own ring is free to move it. A host that keeps the focused
    /// control as a fact of its model marks that control `autofocus`; when
    /// the fact changes the mark moves and the tree follows on the frame that
    /// carries it — including a frame that builds the marked element for the
    /// first time. When the tree's ring moves (a Tab), the mark has not, and
    /// the description catching up a frame later changes nothing.
    pub(crate) fn apply_autofocus(&mut self) {
        self.forget_dead_marks();
        let alive = self.focus.is_some_and(|f| self.arena.get(f).is_some());
        if alive && self.focus.is_some_and(|f| self.in_active_scope(f)) {
            self.follow_moved_mark();
            return;
        }
        let modal = self.topmost_modal();

        if modal.is_some() {
            // Entering a scope: remember where focus was so it can come back,
            // and what was confining it there — the restore is only good for
            // as long as that confinement is (see below).
            if let Some(f) = self.focus.filter(|f| self.arena.get(*f).is_some()) {
                self.focus_restore = Some(f);
                self.focus_restore_scope = self.settled_scope;
            }
        } else if let Some(prev) = self.focus_restore.take() {
            // **A restore into a surface that has since given the keyboard
            // up is void.** Focus was inside that surface because a layer
            // confined it there, not because the description left it there,
            // so once the layer is gone the memory names a place focus may
            // no longer rest — the same fact `follow_moved_mark`'s
            // `released` states for a confinement that ends while focus is
            // still inside it, which that path cannot see here because the
            // scope being restored *from* overwrote it.
            //
            // The editor's case: a centred modal blurs the dock as it
            // mounts, so the dock's keyboard layer is already gone by the
            // time the modal closes. Restoring into it left every key
            // resolving in the dock's context and dying — the Orchestrator's
            // New-Workspace form did exactly that, and the workspace it
            // created could not be typed into.
            //
            // A restore taken from the unconfined base (nothing was
            // confining focus when the scope opened) is unconditional, as it
            // always was: that is the ring's own position, which no mark
            // overrides.
            let released = self
                .focus_restore_scope
                .take()
                .is_some_and(|s| self.confinement() != Some(s));
            if !released && self.arena.get(prev).is_some() {
                let mut out = Vec::new();
                self.focus_element(prev, SelectionOnFocus::Preserve, &mut out);
                self.pending_messages.extend(out);
                return;
            }
        }

        let scope = self.focus_scope();
        // The scope's mark, on the one rule: its own element when it marks
        // itself, else the innermost marked registration inside it — skipped
        // or not, because a mark on a `skip_traversal` element is exactly
        // "focus rests here, Tab does not stop here". See
        // [`Self::autofocus_mark`].
        let mark = self.autofocus_mark();
        // A scope with nothing marked still needs somewhere for traversal
        // to start, or Tab inside a modal would do nothing.
        let wanted = mark.or_else(|| modal.and(scope.nodes.first().map(|e| e.id)));
        // **A scope with nothing focusable in it still has to hold focus.**
        //
        // `skip_traversal` says Tab does not *stop* here; it does not say focus
        // may never *rest* here, and `focus_scope` reads it as the former when
        // it builds the set. So a scope whose descendants are all unfocusable
        // leaves `wanted` empty, focus is dropped below, and with focus nowhere
        // the containment questions answer that no keyboard layer is up at all
        // — a modal's keys then leak to whatever is behind it, which is worse
        // than a stray highlight and is not what any caller asked for by
        // marking a subtree skippable.
        //
        // Falling back to the scope's own element keeps the keyboard where the
        // scope says it belongs. The editor reaches this whenever a plugin
        // panel's interior is described but nothing in it takes focus, and the
        // symptom was a dialog that would not close: Escape never reached the
        // panel, so its scrim outlived it.
        let wanted_id = wanted.or_else(|| {
            self.active_scope()
                .filter(|_| modal.is_some())
                .and_then(|f| self.focus_tree.get(f))
                .map(|n| n.element)
        });
        let mut out = Vec::new();
        match wanted_id {
            Some(id) => {
                self.focus_element(id, SelectionOnFocus::SelectAll, &mut out);
            }
            // Focus was somewhere the active scope cannot reach and there is
            // nowhere to move it to. Losing focus is still a transition, and
            // the element that had it is told so.
            None => {
                if let Some(o) = self.focus.take() {
                    self.fire_focus_change(o, false, &mut out);
                    self.invalidate_focus_within(Some(o), None, &mut out);
                }
            }
        }
        self.pending_messages.extend(out);
        self.record_settled_mark();
    }

    /// The fourth case of [`Self::apply_autofocus`]: focus is inside the
    /// active scope, and the scope's mark is not where it was when the scope
    /// last settled.
    ///
    /// **Change-detected against the previous mark, never against focus.**
    /// A scope the tree has never settled takes its mark as the entry
    /// landing it never got — a confinement that appears around a focus
    /// already inside it puts that focus where the description says — and
    /// one that marks nothing leaves focus where it found it. After that a
    /// mark that moved onto an element lands there, and a mark that went
    /// away rests focus on the scope's own element — what an empty scope
    /// already does below — so "nothing marked" is a state the tree can hold
    /// rather than a disagreement it carries.
    ///
    /// The scope is the active confinement, or the whole tree when nothing
    /// confines focus — the root is a scope like any other, and a mark that
    /// moves between its subtrees is followed the same way. A confinement
    /// that has *gone* while focus is still inside what it named releases
    /// that focus to the enclosing scope's mark (see below).
    fn follow_moved_mark(&mut self) {
        let scope = self.confinement();
        // **A layer that stops confining releases what it held.** The scope
        // that confined focus at the last settle is still an element — a
        // panel's interior outlives the keyboard layer that named it — and
        // focus is still inside it, but nothing confines it any more. Focus
        // was put there by the layer, not by the description that is left,
        // so it goes to the mark of the scope it is in now; comparing that
        // scope's mark to what it last settled at would say "unchanged" and
        // leave the keyboard on a surface that has given it up.
        let released = self
            .settled_scope
            .is_some_and(|p| Some(p) != scope && self.focus.is_some_and(|f| self.is_within(f, p)));
        self.settled_scope = scope;
        // Outside every confinement the whole tree is the scope, keyed by
        // its root: a mark moving from one subtree to another out there —
        // the keyboard handed from a panel back to the pane behind it — is
        // as much a decision as one moving inside a dialog.
        let Some(scope) = scope.or(self.root) else {
            return;
        };
        let mark = self.autofocus_mark();
        let id = mark.map(|e| self.mark_id(e));
        let prev = self.settled_marks.insert(scope, id.clone());
        match prev {
            Some(p) if p == id && !released => return,
            Some(_) => {}
            // A confinement seen for the first time — the panel just took
            // the keyboard around a focus that was already inside it. Its
            // mark is where the description says focus is, and that is the
            // entry landing this scope never got; a confinement that marks
            // nothing leaves focus where it found it.
            None if mark.is_none() && !released => return,
            None => {}
        }
        let mut out = Vec::new();
        match mark {
            Some(e) => {
                if self.focus != Some(e) {
                    self.focus_element(e, SelectionOnFocus::SelectAll, &mut out);
                }
            }
            // The scope's own element, when the scope is a registration that
            // can hold focus; a bare modal layer cannot, and keeps what it has.
            None => {
                let root = self
                    .active_scope()
                    .and_then(|f| self.focus_tree.get(f))
                    .map(|n| n.element);
                if let Some(r) = root.filter(|r| self.focus != Some(*r)) {
                    self.focus_element(r, SelectionOnFocus::Preserve, &mut out);
                }
            }
        }
        self.pending_messages.extend(out);
    }

    /// Remember what the confinement's mark names right now, so the next
    /// settle can tell whether it moved.
    fn record_settled_mark(&mut self) {
        let scope = self.confinement();
        self.settled_scope = scope;
        if let Some(scope) = scope.or(self.root) {
            let id = self.autofocus_mark().map(|e| self.mark_id(e));
            self.settled_marks.insert(scope, id);
        }
    }

    /// The element focus is confined to right now: the active scope's own
    /// element when a registration names one, else the topmost
    /// keyboard-owning layer. `None` when nothing confines it — and then
    /// there is nothing for a mark to have moved *within*.
    fn confinement(&self) -> Option<ElementId> {
        if let Some(f) = self.active_scope() {
            return self.focus_tree.get(f).map(|n| n.element);
        }
        self.topmost_modal()
    }

    /// Confinements that no longer exist take their recorded marks with them.
    fn forget_dead_marks(&mut self) {
        let dead: Vec<ElementId> = self
            .settled_marks
            .keys()
            .filter(|e| self.arena.get(**e).is_none())
            .copied()
            .collect();
        for e in dead {
            self.settled_marks.remove(&e);
        }
    }

    /// The element `autofocus`-marked among what traversal can reach —
    /// exactly the set `apply_autofocus`'s landing reads.
    ///
    /// **The innermost mark wins.** A confinement can hold marks at more than
    /// one depth — a dialog marks its own fallback, and a dialog it opens
    /// inside itself marks *its* fallback — and the deeper one is the more
    /// specific statement: the surface that opened last says where focus is.
    /// Picking by depth rather than by tree order is what makes "the mark
    /// moved" a decision rather than an accident of declaration order.
    fn autofocus_mark(&self) -> Option<ElementId> {
        // A scope that marks *itself* says "nothing inside is focused, and
        // that is a resting state": focus sits on the scope, and Tab starts
        // from outside the ring. Its registration is `skip`, so the scan
        // below would not see it.
        if let Some(root) = self.marked_scope_root() {
            return Some(root);
        }
        // Every marked registration the scope holds, `skip_traversal` ones
        // included: `skip` says Tab does not *stop* on an element, not that
        // focus may never *rest* there, and a surface that takes the
        // keyboard without being a Tab stop — a pane behind a panel — marks
        // itself exactly so focus rests on it.
        let mut marks = Vec::new();
        match self.active_scope() {
            Some(f) => {
                let kids = self
                    .focus_tree
                    .get(f)
                    .map(|n| n.children.clone())
                    .unwrap_or_default();
                for c in kids {
                    self.collect_marks(c, &mut marks);
                }
            }
            None => {
                for r in self.focus_roots.clone() {
                    self.collect_marks(r, &mut marks);
                }
            }
        }
        if let Some(m) = self.topmost_modal() {
            marks.retain(|e| self.is_within(*e, m));
        }
        marks
            .into_iter()
            // `max_by_key` keeps the *last* of equal keys, so among marks at
            // one depth the later in tree order wins — two marks at one
            // depth is a description saying two things, and either is a
            // choice.
            .max_by_key(|id| self.arena.get(*id).map(|e| e.depth).unwrap_or(0))
    }

    /// The `autofocus`-marked registrations at and below `f`, in tree order.
    fn collect_marks(&self, f: crate::focus::FocusId, out: &mut Vec<ElementId>) {
        let Some(n) = self.focus_tree.get(f) else {
            return;
        };
        if n.reg.autofocus {
            out.push(n.element);
        }
        for c in n.children.clone() {
            self.collect_marks(c, out);
        }
    }

    /// The active scope's own element, when its registration carries the
    /// `autofocus` mark.
    fn marked_scope_root(&self) -> Option<ElementId> {
        self.active_scope()
            .and_then(|f| self.focus_tree.get(f))
            .filter(|n| n.reg.autofocus)
            .map(|n| n.element)
    }

    fn mark_id(&self, e: ElementId) -> MarkId {
        match self.arena.get(e).and_then(|el| el.key.clone()) {
            Some(k) => MarkId::Key(k),
            None => MarkId::Elem(e),
        }
    }

    pub(crate) fn is_within(&self, mut id: ElementId, root: ElementId) -> bool {
        loop {
            if id == root {
                return true;
            }
            match self.arena.get(id).and_then(|e| e.parent) {
                Some(p) => id = p,
                None => return false,
            }
        }
    }

    // -- key routing ---------------------------------------------------------

    /// Keys travel the focus chain: the focused element, then each of its
    /// ancestors. Raw listeners run first; whatever they decline is resolved to
    /// an intent and offered to the same chain as an action.
    /// Reports whether anything claimed the key, so a host with its own
    /// pipeline behind this tree knows not to act on it as well.
    pub(crate) fn dispatch_key(&mut self, k: KeyPress, out: &mut Vec<M>) -> bool {
        let chain: Vec<ElementId> = match self.focus {
            Some(f) => self.path_to(f),
            None => self.root.map(|r| vec![r]).unwrap_or_default(),
        };
        // **A layer the key is not aimed at, and that is in the way of
        // nothing, goes first.** The keyboard's "outside" is the focus chain:
        // a layer focus is not inside was not where the key was going, as a
        // press beside a layer was not aimed at it — and the pointer
        // dismisses such a layer *before* routing the press. Asked only after
        // the chain declined, a focused element that answers every key (the
        // editor's buffer) would leave a passing-through layer up for good.
        // Only a passing-through layer: one that spends the key is still
        // asked after the chain, as it always was.
        self.dismiss_for_key(k, DismissWhich::PassingOutside(&chain), out);
        match self.propagate_key(&chain, k, out) {
            Flow::Stop => return true,
            Flow::Continue => {}
        }
        if let Some(intent) = self.resolve_intent(&chain, k) {
            if self.run_action(&chain, intent, k, out) {
                return true;
            }
            if self.default_for_intent(intent) {
                return true;
            }
        }
        // A key that dismisses a layer is answered by that layer: Escape
        // closing a menu is the menu's reply, not a key that also belongs to
        // whatever is behind it.
        let (dismissed, spent) = self.dismiss_for_key(k, DismissWhich::Rest(&chain), out);
        if spent {
            return true;
        }
        // **A layer that dismissed itself passing through is out of the way.**
        // It said so: `Dismiss::passing_through` is "close, and let the input
        // reach what it was aimed at". A completion list is the shape — Enter
        // there means "close this and insert a newline", and the newline is
        // the user's, not the popup's — so the modal claim below must not put
        // the layer back in front of a key it has just stepped out of.
        if dismissed {
            return false;
        }
        // **A modal layer owns the keyboard, including the keys it declines.**
        // Nothing above acted on this one, and focus is inside a layer that
        // took the keyboard away from what is behind it — so the key stops
        // here. That is what modal means to a keyboard, and it is the last
        // thing a host with its own pipeline behind this tree needs told.
        self.key_stops_at_modal()
    }

    /// Whether focus sits inside a layer that *swallows* the keys it does not
    /// act on.
    ///
    /// A host with its own input pipeline behind this tree asks this about the
    /// keys the tree has no vocabulary for: it cannot route them, and letting
    /// them past a modal surface would reach what the modal is covering. A
    /// `Modality::Focus` layer answers `false` — confining focus is not the
    /// same as taking the key away from the host, and that layer's whole
    /// point is that what it declines is still the host's to resolve.
    pub fn keyboard_owned(&self) -> bool {
        self.key_stops_at_modal()
    }

    /// Whether focus sits inside a layer that owns the keyboard.
    ///
    /// The chain is the focused element's ancestors, and a layer's element is
    /// one of them, so this asks the same containment question traversal does
    /// — no separate stack of "who owns the keyboard" and no ranking of
    /// surfaces. With nothing focused there is no chain and nothing owns it.
    ///
    /// **Confining and swallowing are different questions**, and this is the
    /// swallowing one: a `Modality::Focus` layer is on the chain and got the
    /// key first, and still lets what it declined carry on to the host.
    fn key_stops_at_modal(&self) -> bool {
        self.focus_in_layer(crate::desc::Modality::swallows_keys)
    }

    /// Whether focus sits inside a layer that *confines* it — the other half
    /// of [`Modality`](crate::desc::Modality), and a different question from
    /// [`keyboard_owned`](Self::keyboard_owned).
    ///
    /// **A surface can own the keyboard and still hand back what it declines.**
    /// That is exactly a `Modality::Focus` layer: an open prompt is
    /// unambiguously where the keyboard is, and the keys it does not bind are
    /// still the host's. `keyboard_owned` answers the second half and says
    /// *no* for it; this answers the first and says *yes*.
    ///
    /// A host with surfaces of its own behind the tree needs both, because
    /// "may I intercept this key" and "may I resolve this key" are not the
    /// same permission. An unfocused popup asks the first: while anything
    /// above it owns the keyboard it must not intercept, whether or not that
    /// thing swallows. Answering it by containment is what replaces asking a
    /// ranked list of surfaces where the popup sits in it.
    pub fn focus_confined(&self) -> bool {
        self.focus_in_layer(crate::desc::Modality::owns_keyboard)
    }

    /// The layers holding focus: every layer whose subtree contains the
    /// focused element, and every layer whose named scope (`scope_at`)
    /// contains it — innermost first, by the depth of the element that holds
    /// the containment (the layer itself, or its scope's root).
    ///
    /// A host that keeps a keyboard vocabulary per surface reads which
    /// surface has the keyboard off this, instead of ranking its surfaces in
    /// a table of its own. Empty when nothing is focused, or focus sits
    /// outside every layer.
    pub fn layers_holding_focus(&self) -> Vec<ElementId> {
        let Some(f) = self.focus else {
            return Vec::new();
        };
        let mut held: Vec<(u32, ElementId)> = Vec::new();
        for n in self.path_to(f) {
            let Some(r) = self.render_for(n) else {
                continue;
            };
            if self.layer_geom(r).is_none() {
                continue;
            }
            let depth = self.arena.get(n).map_or(0, |e| e.depth);
            held.push((depth, n));
        }
        for (r, _) in &self.pending_layers {
            let Some(root) = self
                .layer_geom(*r)
                .and_then(|g| g.scope)
                .and_then(|k| self.find_by_key(&k))
            else {
                continue;
            };
            if !self.is_within(f, root) {
                continue;
            }
            let Some(l) = self.element_of(*r) else {
                continue;
            };
            if held.iter().any(|(_, e)| *e == l) {
                continue;
            }
            let depth = self.arena.get(root).map_or(0, |e| e.depth);
            held.push((depth, l));
        }
        held.sort_by_key(|&(depth, _)| std::cmp::Reverse(depth));
        held.into_iter().map(|(_, e)| e).collect()
    }

    /// Whether a layer is up that takes a channel away from what is behind
    /// it — one that swallows keys or blocks the pointer — whatever holds
    /// focus. The host's "a modal surface covers the content" question: a
    /// pointer over the content then maps to something the user cannot see.
    pub fn modal_up(&self) -> bool {
        self.pending_layers.iter().any(|(l, _)| {
            self.layer_geom(*l)
                .is_some_and(|g| g.modality.swallows_keys() || g.modality.blocks_pointer())
        })
    }

    /// The containment question both halves are asking, with the half as an
    /// argument: is any layer on the focused element's ancestor chain one this
    /// predicate accepts.
    ///
    /// **A named scope is containment too.** A layer that names one holds the
    /// modality while some other element holds the focusables, so focus sits
    /// outside the layer's own subtree by construction — and answering this by
    /// the ancestor walk alone would say a panel's keyboard layer is not up
    /// while it plainly is. Both halves would then be wrong at once: the host
    /// would resolve keys the panel had claimed, and an unfocused popup would
    /// intercept beneath it.
    fn focus_in_layer(&self, half: fn(crate::desc::Modality) -> bool) -> bool {
        let Some(f) = self.focus else { return false };
        let by_containment = self.path_to(f).iter().any(|&n| {
            self.render_for(n)
                .and_then(|r| self.layer_geom(r))
                .is_some_and(|g| half(g.modality))
        });
        by_containment
            || self.pending_layers.iter().any(|(r, _)| {
                self.layer_geom(*r)
                    .filter(|g| half(g.modality))
                    .and_then(|g| g.scope)
                    .and_then(|k| self.find_by_key(&k))
                    .is_some_and(|e| self.is_within(f, e))
            })
    }

    /// How the key left the chain: claimed (`Stop`), observed, or declined
    /// by everything on it (`Continue`).
    fn propagate_key(&mut self, chain: &[ElementId], k: KeyPress, out: &mut Vec<M>) -> Flow {
        let Some(&target) = chain.last() else {
            return Flow::Continue;
        };
        let ctl = Rc::new(Ctl::default());
        // **Down first, then up** — the same two legs the pointer has had since
        // the hit path was written. A surface that must pre-empt a focused
        // control on one key (a plugin's mode binding, a dialog's own chord)
        // gets it on the way down without having to claim every key on the way
        // up; a surface that only wants what the control declined keeps the
        // bubble leg it always had.
        for capture in [true, false] {
            let order: Vec<ElementId> = match capture {
                true => chain.to_vec(),
                false => chain.iter().rev().copied().collect(),
            };
            for n in order {
                let handlers = self
                    .focus_config(n)
                    .map(|c| match capture {
                        true => c.on_key_capture,
                        false => c.on_key,
                    })
                    .unwrap_or_default();
                if handlers.is_empty() {
                    continue;
                }
                let mut ev = self.synth_event(n, GestureKind::Key, Some(k), ctl.clone());
                ev.target = target;
                ev.phase = if n == target {
                    Phase::Target
                } else if capture {
                    Phase::Capture
                } else {
                    Phase::Bubble
                };
                for h in handlers {
                    if let Some(m) = h(&ev) {
                        out.push(m);
                    }
                    if ctl.flow.get() != Flow::Continue {
                        break;
                    }
                }
                let flow = ctl.flow.get();
                if flow != Flow::Continue {
                    self.apply_focus_controls(&ctl, out);
                    return flow;
                }
            }
        }
        self.apply_focus_controls(&ctl, out);
        Flow::Continue
    }

    fn apply_focus_controls(&mut self, ctl: &Ctl, out: &mut Vec<M>) {
        if let Some((id, sel)) = ctl.focus_request.take() {
            self.focus_element(id, sel, out);
        }
    }

    fn resolve_intent(&self, chain: &[ElementId], k: KeyPress) -> Option<Intent> {
        for &n in chain.iter().rev() {
            if let Some(c) = self.focus_config(n) {
                if let Some(s) = c.shortcuts.iter().find(|s| s.key == k) {
                    return Some(s.intent);
                }
            }
        }
        self.shortcuts.iter().find(|s| s.key == k).map(|s| s.intent)
    }

    /// The same intent resolves to a different action depending on where focus
    /// is. Nearest wins.
    fn run_action(
        &mut self,
        chain: &[ElementId],
        intent: Intent,
        k: KeyPress,
        out: &mut Vec<M>,
    ) -> bool {
        for &n in chain.iter().rev() {
            let handler = self.focus_config(n).and_then(|c| {
                c.actions
                    .iter()
                    .find(|(i, _)| *i == intent)
                    .map(|(_, h)| h.clone())
            });
            let Some(h) = handler else { continue };
            let ctl = Rc::new(Ctl::default());
            let ev = self.synth_event(n, GestureKind::Key, Some(k), ctl.clone());
            if let Some(m) = h(&ev) {
                out.push(m);
            }
            self.apply_focus_controls(&ctl, out);
            return true;
        }
        false
    }

    fn default_for_intent(&mut self, intent: Intent) -> bool {
        // **A direction needs somewhere to move from.**
        //
        // Tab enters the interface from nowhere — that is what Tab is for, and
        // `move_focus` picking a first node is the right answer for it. An
        // arrow key is not that gesture. With nothing focused it belongs to
        // whoever else is listening, and in a host that offers its keys to this
        // tree before its own handlers, "whoever else" is the application.
        //
        // The editor found this the expensive way: adding one focusable to the
        // frame — a suggestion list that is driven by the app and has no
        // keyboard of its own — gave directional traversal somewhere to go, so
        // `Right` in a command palette started moving focus instead of the
        // text cursor. `Home` was unaffected, which is the tell: it has no
        // default here.
        let directional = matches!(
            intent,
            Intent::Up | Intent::Down | Intent::Left | Intent::Right
        );
        if directional && self.focus.is_none() {
            return false;
        }
        match intent {
            Intent::Next => self.move_focus(FocusDir::Next),
            Intent::Prev => self.move_focus(FocusDir::Prev),
            Intent::Up => self.move_focus(FocusDir::Up),
            Intent::Down => self.move_focus(FocusDir::Down),
            Intent::Left => self.move_focus(FocusDir::Left),
            Intent::Right => self.move_focus(FocusDir::Right),
            _ => false,
        }
    }

    /// Replace the global shortcut map. Per-`Focusable` shortcuts still win.
    pub fn set_shortcuts(&mut self, s: Vec<Shortcut>) {
        self.shortcuts = s;
    }

    pub fn set_traversal_policy(&mut self, p: Box<dyn TraversalPolicy>) {
        self.traversal = p;
    }
}
