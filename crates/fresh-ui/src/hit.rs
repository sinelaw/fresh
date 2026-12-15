//! Hit-testing and propagation.
//!
//! The path is derived from the **retained geometry**, not from the
//! descriptions, so it accounts for overlapping content, clipping and
//! out-of-flow layers — none of which a walk over descriptions can see.
//!
//! ```text
//! path   = hit_test(point)          // root -> target
//! capture: root   -> target         // each node may claim
//! target
//! bubble : target -> root           // each node may claim
//! ```

use std::collections::HashSet;
use std::rc::Rc;

use crate::desc::{resolve, Desc, ElemType};
use crate::element::ElementId;
use crate::event::{
    Axis, Ctl, Event, Flow, GestureKind, Input, KeyPress, Mods, MouseButton, Phase,
    SelectionOnFocus,
};
use crate::render::geom::{Point, Rect};
use crate::render::object::{Hit, RenderId};
use crate::schedule::Ui;

/// What one dispatch did.
///
/// Messages and *claim* are different answers. A handler claims an event with
/// [`Event::stop`] and may return no message at all; another produces a message
/// without claiming anything. A host routing between this tree and its own
/// older pipeline needs to know which happened, and cannot infer it from the
/// messages — so it is reported.
pub struct Dispatch<M> {
    /// What the handlers returned, in the order they ran.
    pub msgs: Vec<M>,
    /// Whether a node claimed the event, so nothing behind this tree should
    /// also act on it.
    pub claimed: bool,
    /// A wheel moved a window that takes a notch whole
    /// ([`Node::wheel_notch`](crate::Node::wheel_notch)): the notch is spent,
    /// and a host walking it line by line has nothing left to deliver.
    pub wheel_whole: bool,
}

impl<M> std::ops::Deref for Dispatch<M> {
    type Target = [M];
    fn deref(&self) -> &[M] {
        &self.msgs
    }
}

impl<M> IntoIterator for Dispatch<M> {
    type Item = M;
    type IntoIter = std::vec::IntoIter<M>;
    fn into_iter(self) -> Self::IntoIter {
        self.msgs.into_iter()
    }
}

impl<M: PartialEq> PartialEq<Vec<M>> for Dispatch<M> {
    fn eq(&self, other: &Vec<M>) -> bool {
        self.msgs == *other
    }
}

impl<M: std::fmt::Debug> std::fmt::Debug for Dispatch<M> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Dispatch")
            .field("msgs", &self.msgs)
            .field("claimed", &self.claimed)
            .finish()
    }
}

/// The most a drag past a window's edge scrolls it per step, in the window's
/// own unit. A pointer this far out or farther moves it at the fastest rate.
pub const AUTOSCROLL_MAX_STEP: i32 = 4;

/// A drag in progress: a capture taken with [`Event::start_drag`].
///
/// What is being dragged belongs to whoever started it; the tree keeps only
/// where the drag is.
///
/// **A drag outlives its captor.** The thing dragged can scroll out of a
/// virtual list's window — which is what dragging past the edge does — and
/// its element goes with it. The capture must go too (an id is recycled, and
/// the next element in the slot would inherit it), but the drag is still in
/// the user's hand: the moves still find targets and the release still drops.
/// So the drag does not read the captor. It keeps the path it was lifted
/// from, for [`Ui::drag_autoscroll`], and an element that goes away is taken
/// out of it.
#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub(crate) struct Drag {
    /// What the drag is over: every element under the pointer, as hover
    /// would have it if the capture did not hold the pointer's own hover on
    /// the thing dragged.
    pub under: Vec<ElementId>,
    /// The captor's ancestors when the drag began, outermost first.
    pub lifted_from: Vec<ElementId>,
    /// A move scrolled a window under the pointer after `under` was taken,
    /// so `under` names rows from before the scroll until the next move.
    pub unsettled: bool,
}

/// What one stacked path did with a wheel notch.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Chain {
    /// A window moved — `whole` when it takes a notch whole
    /// ([`crate::Dispatch::wheel_whole`]).
    Scrolled { whole: bool },
    /// A floating surface stopped the search before anything moved.
    Contained,
    /// Nothing along this path could take it.
    Nothing,
}

impl<M: 'static> Ui<M> {
    /// Route one host input into the tree, reporting the messages handlers
    /// produced and whether the event was claimed. Handlers run during this
    /// call; the tree is not rebuilt by it.
    pub fn dispatch(&mut self, input: Input) -> Dispatch<M> {
        let mut out = Vec::new();
        let (claimed, wheel_whole) = match input {
            Input::Wheel {
                pos,
                delta,
                axis,
                mods,
            } => self.route_wheel(pos, Wheel { delta, axis }, mods, &mut out),
            input => (self.route_input(input, &mut out), false),
        };
        Dispatch {
            msgs: out,
            claimed,
            wheel_whole,
        }
    }

    /// **A pointer event a pointer-blocking modal let nothing answer is the
    /// modal's.** `hit_paths` routes nothing below such a layer, so a press
    /// beside it, a wheel over the slack of its own box and a move across
    /// the dim it casts all reach no handler — and reporting them unclaimed
    /// would tell a host with a pipeline of its own behind this tree that
    /// the event is still free, which is the one thing a modal says it is
    /// not. The claim is the tree's word, so the tree says it: while a layer
    /// blocks the pointer, a pointer event is claimed by whatever inside it
    /// answered or by the layer itself.
    ///
    /// The one exception is a press that *dismissed* the layer: the layer
    /// gave the press up, whether it was spent on the dismissal (a left
    /// click closing a menu) or handed on (a right click that opens the next
    /// one from the same press) — `dismiss_for_pointer` decides which, and
    /// the layer has nothing further to say.
    fn pointer_owned(&self) -> bool {
        self.topmost_modal_index(crate::desc::Modality::blocks_pointer)
            .is_some()
    }

    /// The routing itself, reporting whether anything claimed the event.
    fn route_input(&mut self, input: Input, out: &mut Vec<M>) -> bool {
        match input {
            Input::Key(k) => self.dispatch_key(k, out),
            Input::Move { pos, mods } => {
                if let Some(r) = self.scrollbar_drag {
                    // A drag in progress owns the pointer.
                    self.scroll_to_pointer(r, pos.y, out);
                    return true;
                }
                let paths = self.route(pos);
                self.update_hover(&paths, pos, mods, out);
                let (claimed, _) = self.propagate_all(
                    &paths,
                    GestureKind::Move,
                    pos,
                    MouseButton::Left,
                    mods,
                    Wheel::NONE,
                    1,
                    out,
                );
                // **What the drag is over, then the scroll.** Hit-testing reads
                // the geometry the last layout left, and a scroll moves the
                // rows under the pointer without laying them out again — this
                // dispatch rebuilds nothing. So the drag's hover is taken
                // first, on rows a frame has settled, and a move that then
                // scrolls leaves the drag unsettled: `drag_autoscroll` asks for
                // one more move, after the next frame, to take the hover again
                // over the rows that scrolled in.
                self.update_drag_hover(pos, mods, out);
                self.autoscroll_drag(pos, out);
                claimed || self.pointer_owned()
            }
            Input::Press {
                pos,
                button,
                mods,
                clicks,
            } => {
                // **A press is a new gesture.** A capture still held from the
                // last one means its release never arrived — a host that
                // reports presses without releases, a release lost between
                // hosts — and the element that took it has no claim on this
                // press. Routing it to that element would send a click on
                // one pane to the pane pressed before it, forever.
                self.captured = None;
                // A drag whose release never came ends here too, and what it
                // was over is told it has gone, as a release would have told
                // it — or a row it lit stays lit.
                if let Some(d) = self.drag.take() {
                    for n in d.under.into_iter().rev() {
                        self.fire_at(n, GestureKind::DragLeave, pos, mods, out);
                    }
                }
                // Dismissal happens for any button; it *claims* only for the
                // primary one.
                //
                // A left click outside a menu is spent closing it — that is
                // the whole gesture. A right click outside is not: every
                // platform closes the open menu and opens the new one from
                // that same press, so consuming it would cost the user a
                // click. Same rule a viewport applies to the wheel: act, and
                // claim only when the act was the whole of it.
                // Whether anything was dismissed, and whether any of it was
                // spent on the dismissal.
                //
                // **Ahead of the window's own affordances, not behind them.**
                // A press is a press wherever it lands: a transient surface a
                // pointer press dismisses — an LSP hover tooltip, signature
                // help — must go whether the press was spent on a button, on a
                // scrollbar, on an overflow cap or on nothing at all. Both
                // branches below return early, so with the dismissal after
                // them a click on a cap or a bar left the tooltip up, which is
                // not what the arrows and bars those replaced did.
                let (dismissed, spent) = self.dismiss_for_pointer(pos, out);
                let dismiss_claims = spent && button == MouseButton::Left;
                // A press on a viewport's scrollbar gutter drives its scroll
                // directly — click to jump, then drag to follow. The only
                // message it produces is the window's own report of where it
                // went (`Node::on_scroll`), for an owner that holds the
                // offset.
                // A press on a horizontal window's overflow cap steps it
                // that way. The cap is the window's own affordance — it knows
                // whether there is more behind that edge, which is why it is
                // the thing drawn there — so the move is the window's too, and
                // produces no message beyond its own report.
                if button == MouseButton::Left {
                    if let Some((r, dir)) = self.overflow_cap_hit(pos) {
                        self.step_window(r, dir, out);
                        return true;
                    }
                }
                // Any button, not just the left one. Only Left drives the
                // bar, but a press on the gutter is still a press on the bar:
                // letting it through delivers it to whatever the bar covers.
                if let Some(r) = self.scrollbar_hit(pos) {
                    if button == MouseButton::Left {
                        self.scrollbar_drag = Some(r);
                        self.scrollbar_grab = self.grab_within_thumb(r, pos.y);
                        self.scroll_to_pointer(r, pos.y, out);
                    }
                    return true;
                }
                let paths = self.route(pos);
                // Every stacked path's target, so a click is derived per path:
                // a transparent overlay and what is behind it were both
                // pressed, and both are clicked.
                let targets: Vec<ElementId> =
                    paths.iter().filter_map(|p| p.last().copied()).collect();
                // The run count travels with the press so the `Click` this
                // completes can carry it too.
                self.press = Some((targets, button, clicks));
                let (claimed, _) = self.propagate_all(
                    &paths,
                    GestureKind::Press,
                    pos,
                    button,
                    mods,
                    Wheel::NONE,
                    clicks,
                    out,
                );
                claimed || dismiss_claims || (!dismissed && self.pointer_owned())
            }
            Input::Release { pos, button, mods } => {
                if self.scrollbar_drag.take().is_some() {
                    return true;
                }
                // **The drop comes first.** The captor's release ends the
                // drag it started, so by the time it runs, the target must
                // already have said where the drag landed.
                let dragged = self.drop_at(pos, mods, out);
                let paths = self.route(pos);
                let (mut claimed, _) = self.propagate_all(
                    &paths,
                    GestureKind::Release,
                    pos,
                    button,
                    mods,
                    Wheel::NONE,
                    1,
                    out,
                );
                // A click is a press and a release over the same element, one
                // per stacked path.
                if let Some((pressed, b, clicks)) = self.press.take() {
                    if b == button {
                        let kind = match button {
                            MouseButton::Right => GestureKind::SecondaryClick,
                            _ => GestureKind::Click,
                        };
                        let click_paths: Vec<Vec<ElementId>> = paths
                            .iter()
                            .filter(|p| p.last().is_some_and(|t| pressed.contains(t)))
                            .cloned()
                            .collect();
                        let (c, _) = self.propagate_all(
                            &click_paths,
                            kind,
                            pos,
                            button,
                            mods,
                            Wheel::NONE,
                            clicks,
                            out,
                        );
                        claimed |= c;
                    }
                }
                self.captured = None;
                self.drag = None;
                // **The pointer's hover comes back from the drag.** The capture
                // held it on the thing dragged while the drag's own hover
                // followed the pointer; with both gone, hover is what is under
                // the pointer now, not what was under it at the press.
                if dragged {
                    let paths = self.hit_paths(pos);
                    self.update_hover(&paths, pos, mods, out);
                }
                claimed || self.pointer_owned()
            }
            Input::Wheel {
                pos,
                delta,
                axis,
                mods,
            } => self.route_wheel(pos, Wheel { delta, axis }, mods, out).0,
        }
    }

    /// Route a wheel: to the handlers along the paths under it first, then,
    /// unclaimed, to the first window that can move. Whether it was claimed,
    /// and whether the window that moved takes a notch whole.
    fn route_wheel(
        &mut self,
        pos: Point,
        wheel: Wheel,
        mods: Mods,
        out: &mut Vec<M>,
    ) -> (bool, bool) {
        let paths = self.route(pos);
        let (claimed, prevented) = self.propagate_all(
            &paths,
            GestureKind::Wheel,
            pos,
            MouseButton::Left,
            mods,
            wheel,
            1,
            out,
        );
        if !claimed && !prevented {
            // Scroll chaining: the first viewport along the path whose
            // offset can actually move takes it. One at its bound does
            // not claim, so the wheel continues outward — and a wheel
            // that moved a window *is* claimed, or a host with its own
            // pipeline behind this tree scrolls something a second time
            // for the same notch. The editor found this the expensive
            // way: a wheel over a hover popup scrolled the popup here
            // and then scrolled the buffer underneath, which also
            // dismissed the popup it had just scrolled.
            // Every stacked path, in the order the routing produced
            // them — the same order `propagate_all` uses, and for the
            // same reason: a transparent region is *why* there is more
            // than one path, so a decorative strip lying over a
            // scrollable window must not be where the search stops.
            //
            // Containment is decided after all of them, never during:
            // a strip's own path reaches the layer immediately, and
            // absorbing there would leave the window behind it — the
            // one the wheel was aimed at — never asked.
            let mut contained = false;
            for p in paths.iter() {
                let p = p.clone();
                match self.scroll_chain(&p, wheel, out) {
                    Chain::Scrolled { whole } => return (true, whole),
                    Chain::Contained => contained = true,
                    Chain::Nothing => {}
                }
            }
            return (contained || self.pointer_owned(), false);
        }
        (claimed, false)
    }

    /// How far a wheel turned and along which axis, as one parameter — so the
    /// gestures that are not wheels pass [`Wheel::NONE`] rather than a bare zero.
    /// Run the stacked paths in order until one claims the event. A
    /// transparent region is why there is more than one.
    #[allow(clippy::too_many_arguments)]
    fn propagate_all(
        &mut self,
        paths: &[Vec<ElementId>],
        kind: GestureKind,
        pos: Point,
        button: MouseButton,
        mods: Mods,
        wheel: Wheel,
        clicks: u8,
        out: &mut Vec<M>,
    ) -> (bool, bool) {
        let mut prevented = false;
        // **One event, one call per listener.** Stacked paths share their
        // upper reaches: a transparent region and whatever is behind it hang
        // off the same ancestors, so walking each path in full would offer the
        // event to those ancestors once per path. A capture-phase observer
        // near the root — the kind an application uses to watch a channel
        // without claiming it — would then fire two or three times for one
        // click. What the extra paths are for is the elements *behind* the
        // transparent one, and those are exactly the elements the earlier
        // paths did not contain.
        let mut seen: HashSet<(ElementId, bool)> = HashSet::new();
        for path in paths {
            let (claimed, p) = self.propagate(
                path, kind, pos, button, mods, wheel, None, clicks, out, &mut seen,
            );
            prevented |= p;
            if claimed {
                return (true, prevented);
            }
        }
        (false, prevented)
    }

    // -- hit-testing ---------------------------------------------------------

    /// The element path under a point, outermost first. The topmost one when
    /// several are stacked.
    pub fn hit_test(&self, p: Point) -> Vec<ElementId> {
        self.hit_paths(p).into_iter().next().unwrap_or_default()
    }

    /// Every path under a point, topmost first.
    ///
    /// There is more than one when a region declares itself transparent: its
    /// own handlers run, and then the hit continues to whatever is behind. The
    /// walk is over the **render tree**, so it accounts for overlapping
    /// content, clipping and out-of-flow layers — none of which a walk over
    /// descriptions can see.
    pub fn hit_paths(&self, p: Point) -> Vec<Vec<ElementId>> {
        // A modal layer makes everything *below* it non-interactive. Not
        // everything outside its subtree: a layer resolved after it — a
        // dropdown opened by one of its own fields — is above it, and stays
        // hittable. Layers are resolved in the order they were found, so
        // "after" is an index.
        //
        // Modal *to the pointer*, which is the only channel this walk is
        // about: a layer that owns the keyboard alone leaves the surface it
        // hangs from clickable, which is how a menu bar switches menus in one
        // press.
        let floor = self
            .topmost_modal_index(crate::desc::Modality::blocks_pointer)
            .unwrap_or(0);
        for i in (floor..self.pending_layers.len()).rev() {
            let paths = self.paths_in(self.pending_layers[i].0, p);
            if !paths.is_empty() {
                return paths;
            }
        }
        // Nothing above took it. Inside a modal the search stops at its
        // subtree; outside one it reaches the whole tree.
        let root = match self
            .topmost_pointer_modal()
            .and_then(|e| self.render_for(e))
        {
            Some(r) => Some(r),
            None => self.render_root,
        };
        match root {
            Some(r) => self.paths_in(r, p),
            None => Vec::new(),
        }
    }

    /// Hit a subtree, returning full element paths from the tree root: a layer
    /// is an ordinary child of the description tree, so propagation continues
    /// through its ancestors and it keeps its owner's identity.
    fn paths_in(&self, r: RenderId, p: Point) -> Vec<Vec<ElementId>> {
        let mut deep: Vec<Vec<RenderId>> = Vec::new();
        self.collect_paths(r, p, &mut deep);
        let Some(root_el) = self.element_of(r) else {
            return Vec::new();
        };
        let above = self.ancestors_of(root_el);
        deep.into_iter()
            .map(|mut path| {
                path.reverse();
                let mut out = above.clone();
                out.extend(path.into_iter().filter_map(|n| self.element_of(n)));
                out
            })
            .collect()
    }

    /// Depth-first, topmost sibling first, pushing deepest-first paths.
    /// Returns whether an opaque hit occurred, which is what stops the search
    /// reaching anything behind.
    fn collect_paths(&self, r: RenderId, p: Point, out: &mut Vec<Vec<RenderId>>) -> bool {
        let Some(n) = self.render.get(r) else {
            return false;
        };
        let rect = n.data.rect;
        let local = Point::new(p.x - rect.x, p.y - rect.y);
        // What the description says, if it says anything; otherwise the render
        // object's own answer. A node that draws nothing still hits by default
        // — a plain container is a surface until it says it is not — so saying
        // so is what `pointer_mode` is for.
        let disposition = match n.pointer {
            Some(crate::desc::PointerMode::Opaque) => Hit::Opaque,
            Some(crate::desc::PointerMode::Transparent) => Hit::Transparent,
            Some(crate::desc::PointerMode::Ignore) => Hit::Ignore,
            None => n.obj.as_ref().map(|o| o.hit(local)).unwrap_or(Hit::Opaque),
        };
        if disposition == Hit::Ignore {
            return false;
        }

        let mut blocked = false;
        let mut below: Vec<Vec<RenderId>> = Vec::new();
        for &c in n.children.iter().rev() {
            // Layers are hit-tested as their own stacking contexts.
            if self.render.get(c).map(|x| x.out_of_flow).unwrap_or(false) {
                continue;
            }
            if self.collect_paths(c, p, &mut below) {
                blocked = true;
                break;
            }
        }
        for path in below.iter_mut() {
            path.push(r);
        }
        out.append(&mut below);

        if !blocked && rect.intersect(n.data.clip).contains(p) {
            match disposition {
                Hit::Opaque => {
                    out.push(vec![r]);
                    blocked = true;
                }
                // Its own handlers run, and then the hit continues behind it.
                Hit::Transparent => out.push(vec![r]),
                Hit::Ignore => {}
            }
        }
        blocked
    }

    fn ancestors_of(&self, id: ElementId) -> Vec<ElementId> {
        let mut up = Vec::new();
        let mut cur = self.arena.get(id).and_then(|e| e.parent);
        while let Some(p) = cur {
            up.push(p);
            cur = self.arena.get(p).and_then(|e| e.parent);
        }
        up.reverse();
        up
    }

    /// Where the event should go: the captured element if there is one,
    /// otherwise whatever is under the pointer.
    fn route(&self, p: Point) -> Vec<Vec<ElementId>> {
        match self.captured {
            Some(c) if self.arena.get(c).is_some() => vec![self.path_to(c)],
            _ => self.hit_paths(p),
        }
    }

    /// Root-to-element path.
    pub fn path_to(&self, id: ElementId) -> Vec<ElementId> {
        let mut path = self.ancestors_of(id);
        path.push(id);
        path
    }

    // -- propagation ---------------------------------------------------------

    /// The target as a listener on `at` should see it: rewritten to the root of
    /// the outermost component between the real target and the listener, so
    /// composition structure does not leak through events.
    fn retarget(&self, target: ElementId, at: ElementId) -> ElementId {
        let mut best = target;
        let mut cur = target;
        while let Some(p) = self.arena.get(cur).and_then(|e| e.parent) {
            if p == at {
                break;
            }
            if matches!(
                self.arena.get(p).map(|e| e.ty),
                Some(ElemType::Component(_))
            ) {
                best = p;
            }
            cur = p;
        }
        best
    }

    /// Returns `(claimed, default_prevented)`.
    #[allow(clippy::too_many_arguments)]
    fn propagate(
        &mut self,
        path: &[ElementId],
        kind: GestureKind,
        pos: Point,
        button: MouseButton,
        mods: Mods,
        wheel: Wheel,
        key: Option<KeyPress>,
        clicks: u8,
        out: &mut Vec<M>,
        // Elements this event has already been offered to, across the stacked
        // paths of one dispatch. See `propagate_all`.
        seen: &mut HashSet<(ElementId, bool)>,
    ) -> (bool, bool) {
        let Some(&target) = path.last() else {
            return (false, false);
        };
        let ctl = Rc::new(Ctl::default());
        // **Asked of the target, delivered to every listener.** The string
        // belongs to a leaf; the handler that cares about a caret is usually a
        // gesture wrapped around it. Computing it here means a listener reads
        // the byte without knowing which leaf under it holds the text, and
        // means it is computed once rather than per handler.
        // **A captured pointer still reports the byte under it.** While a
        // gesture holds the pointer the path ends at that gesture, which has
        // no text; the run inside it does. Ask the target first, then the
        // deepest descendant under the pointer that answers — so a drag
        // across a wrapped run extends a selection by byte exactly as its
        // press placed the caret by byte.
        let text_byte = self
            .text_byte_at(target, pos)
            .or_else(|| self.text_byte_under(target, pos));
        // Routed by capture: the path is the captor's, not the pointer's.
        let captured = self
            .captured
            .is_some_and(|c| self.arena.get(c).is_some() && path.contains(&c));

        for capture in [true, false] {
            let order: Vec<ElementId> = if capture {
                path.to_vec()
            } else {
                path.iter().rev().copied().collect()
            };
            for n in order {
                let handlers = self.listeners(n, kind, capture);
                if handlers.is_empty() {
                    continue;
                }
                if !seen.insert((n, capture)) {
                    continue;
                }
                let rect = self.rect_of(n);
                let ev = Event {
                    kind,
                    pos,
                    local: Point::new(pos.x - rect.x, pos.y - rect.y),
                    button,
                    mods,
                    delta: wheel.delta,
                    axis: wheel.axis,
                    text_byte,
                    captured,
                    key,
                    clicks,
                    selection: SelectionOnFocus::None,
                    target: self.retarget(target, n),
                    current: n,
                    phase: if n == target {
                        Phase::Target
                    } else if capture {
                        Phase::Capture
                    } else {
                        Phase::Bubble
                    },
                    ctl: ctl.clone(),
                };
                for h in handlers {
                    if let Some(m) = h(&ev) {
                        out.push(m);
                    }
                    if ctl.flow.get() == Flow::Stop {
                        break;
                    }
                }
                self.apply_controls(&ctl, out);
                if ctl.flow.get() == Flow::Stop {
                    return (true, ctl.default_prevented.get());
                }
            }
        }
        self.apply_controls(&ctl, out);
        (false, ctl.default_prevented.get())
    }

    fn apply_controls(&mut self, ctl: &Ctl, out: &mut Vec<M>) {
        if let Some(c) = ctl.capture_request.take() {
            self.captured = Some(c);
            self.drag = ctl.drag_request.take().then(|| Drag {
                under: Vec::new(),
                lifted_from: self.ancestors_of(c),
                unsettled: false,
            });
        }
        if let Some((id, sel)) = ctl.focus_request.take() {
            self.focus_element(id, sel, out);
        }
    }

    fn listeners(
        &self,
        id: ElementId,
        kind: GestureKind,
        capture: bool,
    ) -> Vec<crate::desc::Handler<M>> {
        let Some(el) = self.arena.get(id) else {
            return Vec::new();
        };
        if kind == GestureKind::Key {
            return if capture {
                Vec::new()
            } else {
                self.focus_config(id).map(|c| c.on_key).unwrap_or_default()
            };
        }
        match &resolve(&el.desc).desc {
            Desc::Gesture(g) => g
                .listeners
                .iter()
                .filter(|l| l.kind == kind && l.capture == capture)
                .map(|l| l.handler.clone())
                .collect(),
            _ => Vec::new(),
        }
    }

    /// Whether `id` answers a bubbling press — `listeners` clones every
    /// handler, which a press-path scan does not need.
    ///
    /// Press alone, because that is the only thing that asks: the
    /// anchored-trigger exemption wants to know which node under an anchor
    /// is the pressable piece. A `kind`/`capture` pair would have to answer
    /// for `Key` too, which resolves through `focus_config` rather than the
    /// gesture's listeners — a second rule with no caller to keep it honest.
    fn has_press_listener(&self, id: ElementId) -> bool {
        let Some(el) = self.arena.get(id) else {
            return false;
        };
        match &resolve(&el.desc).desc {
            Desc::Gesture(g) => g
                .listeners
                .iter()
                .any(|l| l.kind == GestureKind::Press && !l.capture),
            _ => false,
        }
    }

    // -- drag and drop -------------------------------------------------------

    /// The drop target under a point: the innermost node on the topmost path
    /// that listens for [`GestureKind::Drop`]. Found by what is under the
    /// pointer, not by the capture — the capture is the thing being dragged.
    fn drop_target_at(&self, p: Point) -> Option<ElementId> {
        self.hit_paths(p).into_iter().find_map(|path| {
            path.into_iter()
                .rev()
                .find(|&n| !self.listeners(n, GestureKind::Drop, false).is_empty())
        })
    }

    /// Every element under a point, across the stacked paths — the set hover
    /// is computed over.
    fn under(&self, p: Point) -> Vec<ElementId> {
        let mut now: Vec<ElementId> = Vec::new();
        for path in self.hit_paths(p) {
            for e in path {
                if !now.contains(&e) {
                    now.push(e);
                }
            }
        }
        now
    }

    /// **A drag's hover.** What a drag is over is told the way hover is:
    /// every element the pointer comes onto hears `DragEnter`, every one it
    /// goes off hears `DragLeave`, one node at a time and not propagated — so
    /// a list row can tint itself under a drag exactly as it does under the
    /// pointer, which the capture holds on the row being dragged. Nothing
    /// while no drag is held: a bare hover, or a capture that is not a drag.
    fn update_drag_hover(&mut self, pos: Point, mods: Mods, out: &mut Vec<M>) {
        let Some(was) = self.drag.as_ref().map(|d| d.under.clone()) else {
            return;
        };
        let now = self.under(pos);
        if let Some(d) = self.drag.as_mut() {
            d.unsettled = false;
        }
        if now == was {
            return;
        }
        if let Some(d) = self.drag.as_mut() {
            d.under = now.clone();
        }
        let left: Vec<ElementId> = was.iter().copied().filter(|e| !now.contains(e)).collect();
        for n in left.into_iter().rev() {
            self.fire_at(n, GestureKind::DragLeave, pos, mods, out);
        }
        for n in now.into_iter().filter(|e| !was.contains(e)) {
            self.fire_at(n, GestureKind::DragEnter, pos, mods, out);
        }
    }

    /// **A drag past the edge of the window it was lifted from scrolls that
    /// window toward the pointer**, so a target out of sight can be reached.
    ///
    /// The window is the nearest one around the dragged row that can move that
    /// way — the wheel's rule, walked from the thing being dragged rather than
    /// from the pointer, which is outside it — and the chain stops at a layer
    /// as the wheel's does. **Past the edge**, not on the edge row: a drop on
    /// the first or last row in sight must not have that row scrolled out
    /// from under it. Only a window flush with the frame's own edge, which
    /// has no cell past it to point at, takes its edge row as the band — and
    /// only while there is more that way, so at either end of the content
    /// it is an ordinary row to drop on. One step at the band's inner edge
    /// and one more per row farther out, up to [`AUTOSCROLL_MAX_STEP`], in
    /// the window's own unit (a row, or an item for a window that scrolls by
    /// items).
    ///
    /// One step per move. A drag held still past the edge produces no moves,
    /// and the tree has no clock to make its own: the host, which does, asks
    /// [`Ui::drag_autoscroll`] and repeats the pointer at its own cadence.
    fn autoscroll_target(&self, pos: Point) -> Option<(RenderId, i32)> {
        let drag = self.drag.as_ref()?;
        for &n in drag.lifted_from.iter().rev() {
            let Some(r) = self.render_for(n) else {
                continue;
            };
            let node = self.render.get(r)?;
            if node.out_of_flow {
                return None;
            }
            if !node.clips {
                continue;
            }
            let rect = node.data.rect;
            let (p, lo, hi, at, max) = match node.data.scroll_axis {
                Axis::Vertical => (
                    pos.y,
                    rect.y,
                    rect.bottom(),
                    node.data.scroll.y,
                    node.data.scroll_max.y,
                ),
                Axis::Horizontal => (
                    pos.x,
                    rect.x,
                    rect.right(),
                    node.data.scroll.x,
                    node.data.scroll_max.x,
                ),
            };
            // The band starts past the edge — a drop on the first or last
            // row in sight must not have that row scrolled out from under
            // it — except at the frame's own edge, where there is no cell
            // past the window to point at and the edge row is the band.
            let end = match node.data.scroll_axis {
                Axis::Vertical => self.frame_size.h as i32,
                Axis::Horizontal => self.frame_size.w as i32,
            };
            let top = if lo <= 0 { lo } else { lo - 1 };
            let bottom = if hi >= end { hi - 1 } else { hi };
            let step = if p <= top {
                -(top - p + 1).min(AUTOSCROLL_MAX_STEP)
            } else if p >= bottom {
                (p - bottom + 1).min(AUTOSCROLL_MAX_STEP)
            } else {
                0
            };
            if step != 0 && (at + step).clamp(0, max.max(0)) != at {
                return Some((r, step));
            }
        }
        None
    }

    fn autoscroll_drag(&mut self, pos: Point, out: &mut Vec<M>) {
        let Some((r, step)) = self.autoscroll_target(pos) else {
            return;
        };
        let Some(node) = self.render.get_mut(r) else {
            return;
        };
        let (max, axis) = (node.data.scroll_max, node.data.scroll_axis);
        let next = match axis {
            Axis::Vertical => {
                node.data.scroll.y = (node.data.scroll.y + step).clamp(0, max.y.max(0));
                node.data.scroll.y
            }
            Axis::Horizontal => {
                node.data.scroll.x = (node.data.scroll.x + step).clamp(0, max.x.max(0));
                node.data.scroll.x
            }
        };
        self.release_follow(r);
        self.mark_render_dirty(r);
        self.report_scroll(r, next, out);
        if let Some(d) = self.drag.as_mut() {
            d.unsettled = true;
        }
    }

    /// Where a drag is resting that a repeated move would still change — the
    /// pointer, for the host to repeat as a move, after a frame, until this is
    /// `None`. That is a drag at the edge of a window it can still scroll, and
    /// a drag whose last move scrolled: its hover was taken before the rows
    /// moved, and the repeat takes it again over the ones that scrolled in.
    /// See `autoscroll_target`: the tree takes one step per move and has no
    /// clock of its own, so a drag held still keeps scrolling only because
    /// the host keeps asking.
    pub fn drag_autoscroll(&self) -> Option<Point> {
        let p = self.pointer?;
        let unsettled = self.drag.as_ref().is_some_and(|d| d.unsettled);
        (unsettled || self.autoscroll_target(p).is_some()).then_some(p)
    }

    /// Whether a drag ([`Event::start_drag`]) is held. The tree is the one
    /// authority on it: a host that keeps state for a drag ends it when this
    /// goes false, whichever way the drag ended — dropped, released off every
    /// target, or its captor gone before the release.
    pub fn dragging(&self) -> bool {
        self.drag.is_some()
    }

    /// A drag's release: the target under the pointer hears `Drop`, and what
    /// the drag was over that is no longer under the pointer hears
    /// `DragLeave`. What is still under it is handed back to hover by the
    /// caller, once the capture is gone. Reports whether a drag was held.
    fn drop_at(&mut self, pos: Point, mods: Mods, out: &mut Vec<M>) -> bool {
        let Some(drag) = self.drag.take() else {
            return false;
        };
        let now = self.under(pos);
        let left: Vec<ElementId> = drag
            .under
            .iter()
            .copied()
            .filter(|e| !now.contains(e))
            .collect();
        for n in left.into_iter().rev() {
            self.fire_at(n, GestureKind::DragLeave, pos, mods, out);
        }
        if let Some(t) = self.drop_target_at(pos) {
            self.fire_at(t, GestureKind::Drop, pos, mods, out);
        }
        true
    }

    // -- hover ---------------------------------------------------------------

    fn update_hover(&mut self, paths: &[Vec<ElementId>], pos: Point, mods: Mods, out: &mut Vec<M>) {
        let mut now: Vec<ElementId> = Vec::new();
        for p in paths {
            for e in p {
                if !now.contains(e) {
                    now.push(*e);
                }
            }
        }
        // Where it is, for the affordances a node draws for itself.
        //
        // **A node that draws from the pointer is repainted when the pointer
        // moves onto or off it.** Enter and Leave are the tree's own answer to
        // "the pointer arrived", and they fire only when it crosses an
        // element's boundary — but an overflow cap is not an element, it is
        // cells its window reserved, and sliding sideways from the tabs onto
        // the `<` crosses nothing. So the cap is asked the same question its
        // press asks, before and after the move, and the window is marked
        // dirty when the answer changes: no frame for a pointer wandering
        // inside one element, a frame the moment a cap lights or goes out.
        let cap_was = self.pointer.and_then(|p| self.overflow_cap_hit(p));
        self.pointer = Some(pos);
        let cap_now = self.overflow_cap_hit(pos);
        if cap_was != cap_now {
            for (r, _) in cap_was.into_iter().chain(cap_now) {
                self.mark_render_dirty(r);
            }
        }
        let old = std::mem::take(&mut self.hover);
        let left: Vec<ElementId> = old.iter().copied().filter(|e| !now.contains(e)).collect();
        let entered: Vec<ElementId> = now.iter().copied().filter(|e| !old.contains(e)).collect();
        self.hover = now;
        // Enter and Leave do not propagate: they are statements about one node.
        for n in left.into_iter().rev() {
            self.fire_at(n, GestureKind::Leave, pos, mods, out);
        }
        for n in entered {
            self.fire_at(n, GestureKind::Enter, pos, mods, out);
        }
    }

    fn fire_at(
        &mut self,
        n: ElementId,
        kind: GestureKind,
        pos: Point,
        mods: Mods,
        out: &mut Vec<M>,
    ) {
        let handlers = self.listeners(n, kind, false);
        if handlers.is_empty() {
            return;
        }
        let rect = self.rect_of(n);
        let ctl = Rc::new(Ctl::default());
        let ev = Event {
            kind,
            pos,
            local: Point::new(pos.x - rect.x, pos.y - rect.y),
            button: MouseButton::Left,
            mods,
            delta: 0,
            axis: Axis::Vertical,
            // **A captured pointer still reports the byte under it.** The
            // capturer is the gesture that took the press, and a gesture has
            // no text; the run inside it does. Ask the capturer first, then
            // the deepest descendant under the pointer that answers — so a
            // drag across a wrapped run extends a selection by byte exactly
            // as its press placed the caret by byte.
            text_byte: self
                .text_byte_at(n, pos)
                .or_else(|| self.text_byte_under(n, pos)),
            captured: false,
            key: None,
            clicks: 1,
            selection: SelectionOnFocus::None,
            target: n,
            current: n,
            phase: Phase::Target,
            ctl: ctl.clone(),
        };
        for h in handlers {
            if let Some(m) = h(&ev) {
                out.push(m);
            }
        }
        self.apply_controls(&ctl, out);
    }

    /// What is under the pointer right now, outermost first.
    pub fn hovered(&self) -> &[ElementId] {
        &self.hover
    }

    /// Forget where the pointer is, firing each hovered node's `Leave`.
    ///
    /// Hover is feedback for a pointer in use. When the keyboard takes over
    /// the pointer stops meaning anything until it moves again, and a band
    /// left under it competes with the selection the keys are moving — in
    /// the review diff's file sidebar it read as a second, stale selection.
    /// The next `Move` re-establishes it.
    pub fn clear_hover(&mut self) -> bool {
        // A cap draws itself from the pointer rather than from an Enter, so
        // forgetting where the pointer is has to put it out the same way a
        // move off it would.
        let lit = self.pointer.and_then(|p| self.overflow_cap_hit(p));
        self.pointer = None;
        if let Some((r, _)) = lit {
            self.mark_render_dirty(r);
        }
        if self.hover.is_empty() {
            return lit.is_some();
        }
        let left = std::mem::take(&mut self.hover);
        let mut out = Vec::new();
        for n in left.into_iter().rev() {
            self.fire_at(
                n,
                GestureKind::Leave,
                Point { x: -1, y: -1 },
                Mods::NONE,
                &mut out,
            );
        }
        self.pending_messages.extend(out);
        true
    }

    pub fn captured(&self) -> Option<ElementId> {
        self.captured
    }

    // -- defaults ------------------------------------------------------------

    /// The viewport whose scrollbar gutter is under a point, if any. The gutter
    /// is the node's last column, which its content does not cover, so a hit
    /// there is unambiguous.
    /// The scrollable window whose gutter is under this point, if any.
    ///
    /// Every stacked path, not just the topmost: a transparent region lying
    /// over a window — a strip carrying a popup's title — is exactly the case
    /// that produces a second path, and the gutter is on the second one. The
    /// deepest match within a path wins, which is the innermost window.
    /// The horizontal window whose overflow cap is under this point, and the
    /// direction that cap points.
    ///
    /// **Only an end with content behind it answers.** The cells are reserved
    /// whenever the content overflows, but a cap is drawn in one only while
    /// there is more that way — so at the start of the strip the leading cell
    /// carries no glyph, and a press there belongs to whatever is under it
    /// rather than to a button that is not being offered.
    fn overflow_cap_hit(&self, pos: Point) -> Option<(RenderId, i32)> {
        for path in self.hit_paths(pos) {
            let mut found = None;
            for e in path {
                let Some(r) = self.arena.get(e).and_then(|el| el.render) else {
                    continue;
                };
                let Some(n) = self.render.get(r) else {
                    continue;
                };
                if !n.scrollbar
                    || !n.clips
                    || n.data.scroll_axis != crate::event::Axis::Horizontal
                    || n.data.scroll_max.x <= 0
                {
                    continue;
                }
                let caps = crate::render::object::overflow_caps(
                    n.data.rect,
                    n.data.scroll.x as i64,
                    n.data.scroll_max.x as i64,
                    n.data.scroll_cap,
                );
                for (end, more, rect) in caps {
                    if more && rect.contains(pos) {
                        found = Some((
                            r,
                            match end {
                                crate::End::Before => -1,
                                crate::End::After => 1,
                            },
                        ));
                    }
                }
            }
            if found.is_some() {
                return found;
            }
        }
        None
    }

    /// Move a window one windowful along the axis it scrolls.
    ///
    /// A windowful by default — the move clicking a scrollbar's track makes —
    /// or whatever the window asked for with `Node::scroll_step`, for a
    /// surface where a screenful is the wrong nudge.
    fn step_window(&mut self, r: RenderId, dir: i32, out: &mut Vec<M>) {
        let (was, max, page) = {
            let Some(n) = self.render.get(r) else { return };
            // The window's own step, or a windowful when it has no opinion.
            let page = match n.data.scroll_step {
                0 => match n.data.scroll_axis {
                    crate::event::Axis::Vertical => n.data.window.map_or(n.data.rect.h, |w| w.h),
                    crate::event::Axis::Horizontal => n.data.window.map_or(n.data.rect.w, |w| w.w),
                },
                s => s,
            };
            let (was, max) = match n.data.scroll_axis {
                crate::event::Axis::Vertical => (n.data.scroll.y, n.data.scroll_max.y),
                crate::event::Axis::Horizontal => (n.data.scroll.x, n.data.scroll_max.x),
            };
            (was, max, page.max(1) as i32)
        };
        let off = (was + dir * page).clamp(0, max.max(0));
        if off == was {
            return;
        }
        if let Some(n) = self.render.get_mut(r) {
            match n.data.scroll_axis {
                crate::event::Axis::Vertical => n.data.scroll.y = off,
                crate::event::Axis::Horizontal => n.data.scroll.x = off,
            }
        }
        self.release_follow(r);
        self.mark_render_dirty(r);
        self.report_scroll(r, off, out);
    }

    /// The reader moved the window by hand — a bar, a cap — so a standing
    /// follow (`Anchor::follow`) gives way until its owner asks again, as it
    /// does for the wheel. Left standing, the next layout's reveal would pull
    /// the window back to the followed row under the pointer.
    fn release_follow(&self, r: RenderId) {
        let Some(e) = self.render.get(r).map(|n| n.element) else {
            return;
        };
        if let Some(a) = self.arena.get(e).and_then(|el| el.desc.anchor.clone()) {
            a.unfollow();
        }
    }

    fn scrollbar_hit(&self, pos: Point) -> Option<RenderId> {
        for path in self.hit_paths(pos) {
            let mut found = None;
            for e in path {
                let Some(r) = self.arena.get(e).and_then(|el| el.render) else {
                    continue;
                };
                let Some(n) = self.render.get(r) else {
                    continue;
                };
                if n.scrollbar && n.clips && n.data.scroll_max.y > 0 {
                    let rect = n.data.rect;
                    if pos.x == rect.right() - 1 && rect.y <= pos.y && pos.y < rect.bottom() {
                        found = Some(r);
                    }
                }
            }
            if found.is_some() {
                return found;
            }
        }
        None
    }

    /// Map a pointer row on the scrollbar track to a scroll offset and apply it.
    ///
    /// **The thumb's top lands on the row pointed at.** Its travel is the part
    /// of the track it can reach — `track - len`, not the whole track — and
    /// dividing by the track instead leaves the thumb short of the row by
    /// `len` cells at the bottom and the last row of the track unable to reach
    /// the end of the content. So the same `len` [`Draw::scrollbar_thumb`]
    /// paints with is what this divides by; press and drag both come here, so
    /// they agree by construction.
    /// How far down the thumb a press landed, or zero when it landed on the
    /// bare track.
    ///
    /// A press inside the thumb picks it up where it was touched, so the row
    /// under the pointer stays under the pointer and a press with no movement
    /// moves nothing. A press on the track is a jump, and a jump has no grab.
    fn grab_within_thumb(&self, r: RenderId, y: i32) -> i32 {
        use crate::render::spec::Draw;
        let Some(n) = self.render.get(r) else {
            return 0;
        };
        let (rect, off) = (n.data.rect, n.data.scroll.y);
        let (content, window) = Self::bar_extents(n);
        let (top, len) = Draw::scrollbar_thumb(off.max(0) as u32, content, window, rect.h.max(1));
        let rel = y - rect.y;
        match rel >= top as i32 && rel < top as i32 + len as i32 {
            true => rel - top as i32,
            false => 0,
        }
    }

    /// The content and the window a scrolling node's bar is drawn from, in the
    /// unit that node's offset counts.
    ///
    /// **Not the track, and not cells.** `scroll_max` is the offset's own
    /// ceiling, so the content is the window plus it — and the window is the
    /// one the node published, which for an item-scrolling viewport is a count
    /// of items and bears no relation to the height of the bar beside it.
    /// Taking the rectangle's height for the window was right for every
    /// cell-scrolling viewport (there they are the same number) and silently
    /// wrong for every card list: a press anywhere in the top two-thirds of
    /// the track read as a press *inside* the thumb, which picks it up rather
    /// than jumping, so clicking the track moved nothing at all.
    fn bar_extents(n: &crate::render::object::RenderNode) -> (u32, u32) {
        let window = n.data.window.map_or(n.data.rect.h, |w| w.h).max(1) as u32;
        (n.data.scroll_max.y.max(0) as u32 + window, window)
    }

    fn scroll_to_pointer(&mut self, r: RenderId, y: i32, out: &mut Vec<M>) {
        let (rect, max, content, window, was) = {
            let Some(n) = self.render.get(r) else { return };
            let (content, window) = Self::bar_extents(n);
            (
                n.data.rect,
                n.data.scroll_max.y,
                content,
                window,
                n.data.scroll.y,
            )
        };
        use crate::render::spec::Draw;
        let track = rect.h.max(1);
        let top_of =
            |off: i32| Draw::scrollbar_thumb(off.max(0) as u32, content, window, track).0 as i32;
        let (_, len) = Draw::scrollbar_thumb(0, content, window, track);
        let travel = (track as i32 - len as i32).max(0);
        let off = if travel == 0 || max <= 0 {
            0
        } else {
            let rel = (y - rect.y - self.scrollbar_grab).clamp(0, travel);
            // `scrollbar_thumb` *floors* offset -> row, so dividing back the
            // same way lands the thumb a row above the one pointed at whenever
            // the quotient has a fraction. Take the smallest offset that
            // reaches the row instead, and keep the one below it as a
            // candidate: with fewer scroll positions than track rows not every
            // row is reachable, and there the nearer of the two wins.
            let hi = ((rel * max + travel - 1) / travel).min(max);
            let lo = (hi - 1).max(0);
            if (top_of(lo) - rel).abs() < (top_of(hi) - rel).abs() {
                lo
            } else {
                hi
            }
        };
        let off = off.clamp(0, max);
        if let Some(n) = self.render.get_mut(r) {
            n.data.scroll.y = off;
        }
        self.mark_render_dirty(r);
        if off != was {
            self.release_follow(r);
            self.report_scroll(r, off, out);
        }
    }

    /// Tell the window's owner where the framework put it, if it asked to be
    /// told — the reporting half of a controlled offset (`Node::on_scroll`).
    /// Called after the move, by everything in this module that moves a
    /// window; the anchor commands in `layout.rs` report the same way.
    pub(crate) fn report_scroll(&self, r: RenderId, offset: i32, out: &mut Vec<M>) {
        let Some(e) = self.render.get(r).map(|n| n.element) else {
            return;
        };
        let Some(el) = self.arena.get(e) else {
            return;
        };
        if let Some(f) = &resolve(&el.desc).on_scroll {
            out.push(f(offset.max(0) as u32));
        }
    }

    /// What one path did with the wheel.
    ///
    /// **The chain stops at a layer.** Walking outward past a floating surface
    /// would hand the wheel to whatever it is floating over — so a popup
    /// scrolled to its last line would start scrolling the document behind it,
    /// which is not what the wheel was aimed at and, in an editor, dismisses
    /// the popup that was being read. Every platform contains overscroll at an
    /// overlay's edge; the web spells it `overscroll-behavior: contain`. A
    /// layer that scrolled nothing still absorbs the notch — but only once
    /// every path has been asked, which is the caller's job.
    fn scroll_chain(&mut self, path: &[ElementId], wheel: Wheel, out: &mut Vec<M>) -> Chain {
        for &n in path.iter().rev() {
            let Some(r) = self.render_for(n) else {
                continue;
            };
            let (scroll, max, clips, floating, own_axis) = {
                let Some(node) = self.render.get(r) else {
                    continue;
                };
                (
                    node.data.scroll,
                    node.data.scroll_max,
                    node.clips,
                    node.out_of_flow,
                    node.data.scroll_axis,
                )
            };
            if floating {
                return Chain::Contained;
            }
            if !clips {
                continue;
            }
            // **A plain wheel moves a window the way that window scrolls.**
            // The bare wheel is "scroll this", not "scroll downwards": over a
            // tab strip it means along the strip, which is the only direction
            // there is. A wheel that names the other axis explicitly — a
            // trackpad's sideways gesture, shift and the wheel — still means
            // that axis, so a vertical list can be panned across.
            let axis = match wheel.axis {
                Axis::Vertical => own_axis,
                Axis::Horizontal => Axis::Horizontal,
            };
            let (at, limit) = match axis {
                Axis::Vertical => (scroll.y, max.y),
                Axis::Horizontal => (scroll.x, max.x),
            };
            // A window that takes a notch whole moves its own amount, in the
            // notch's direction, whatever the host said the notch was worth.
            let notch = match axis == own_axis {
                true => self.wheel_notch_of(r),
                false => 0,
            };
            let delta = match notch {
                0 => wheel.delta,
                n => wheel.delta.signum() * n as i32,
            };
            let next = (at + delta).clamp(0, limit.max(0));
            if next != at {
                // The reader is choosing where to look: a standing follow
                // (`Anchor::follow`) gives way until its owner asks again.
                if let Some(a) = self.arena.get(n).and_then(|e| e.desc.anchor.clone()) {
                    a.unfollow();
                }
                if let Some(node) = self.render.get_mut(r) {
                    match axis {
                        Axis::Vertical => node.data.scroll.y = next,
                        Axis::Horizontal => node.data.scroll.x = next,
                    }
                }
                self.mark_render_dirty(r);
                // The owner holds one offset, which is the one along the
                // window's own axis; a pan across a vertical list is the
                // framework's alone and is not reported.
                if axis == own_axis {
                    self.report_scroll(r, next, out);
                }
                return Chain::Scrolled { whole: notch > 0 };
            }
        }
        Chain::Nothing
    }

    /// How far one wheel notch moves the window `r` is, from its description:
    /// `0` when it takes the host's notch. See `Node::wheel_notch`.
    fn wheel_notch_of(&self, r: RenderId) -> u16 {
        let Some(el) = self.render.get(r).and_then(|n| self.arena.get(n.element)) else {
            return 0;
        };
        match &resolve(&el.desc).desc {
            Desc::Viewport(p) => p.notch,
            _ => 0,
        }
    }

    /// The one part of a layer that cannot live on the render object: a
    /// handler is typed by the message, and a render object never sees one.
    /// The byte of the logical string under `pos`, for the text this element
    /// is — `None` when it is not text.
    ///
    /// One hop: element to its render object, which answers for itself. The
    /// object is asked because it is the only thing that knows where its
    /// shaping put each character; see `Event::text_byte`.
    /// The byte under `pos` answered by the deepest descendant of `root`
    /// whose rectangle holds the point — what a captured event asks when the
    /// capturer itself has no text. Depth-first, first answer wins.
    fn text_byte_under(&self, root: ElementId, pos: Point) -> Option<usize> {
        let kids = self.arena.get(root)?.children.clone();
        for k in kids {
            if !self.rect_of(k).contains(pos) {
                continue;
            }
            if let Some(b) = self.text_byte_under(k, pos) {
                return Some(b);
            }
            if let Some(b) = self.text_byte_at(k, pos) {
                return Some(b);
            }
        }
        None
    }

    fn text_byte_at(&self, id: ElementId, pos: Point) -> Option<usize> {
        let r = self.arena.get(id)?.render?;
        let n = self.render.get(r)?;
        let obj = n.obj.as_ref()?;
        let rect = self.rect_of(id);
        crate::render::bidi::in_direction(n.direction, || {
            obj.text_byte_at(Point::new(pos.x - rect.x, pos.y - rect.y))
        })
    }

    fn dismiss_handler(&self, lid: ElementId) -> Option<crate::desc::Handler<M>> {
        match &resolve(&self.arena.get(lid)?.desc).desc {
            Desc::Layer(l) => l.on_dismiss.clone(),
            _ => None,
        }
    }

    /// Reports whether any layer was dismissed, and whether any of those spent
    /// the press on it — see [`crate::desc::Dismiss::pass_through`].
    fn dismiss_for_pointer(&mut self, pos: Point, out: &mut Vec<M>) -> (bool, bool) {
        let mut dismissed = false;
        let mut spent = false;
        let paths = self.hit_paths(pos);
        let layers: Vec<ElementId> = self
            .pending_layers
            .iter()
            .filter_map(|(l, _)| self.element_of(*l))
            .collect();
        for lid in layers {
            let Some(geom) = self.render_for(lid).and_then(|r| self.layer_geom(r)) else {
                continue;
            };
            if !geom.dismiss.outside_pointer {
                continue;
            }
            // An ancestor test over the existing tree: inside the layer's
            // subtree, or not. Every stacked path, because a layer whose own
            // chrome is transparent — a strip carrying its title — puts the
            // press on a path that reaches *behind* it as well, and only one
            // of the two says the press was inside.
            if paths.iter().any(|p| p.contains(&lid)) {
                continue;
            }
            // **And the thing it hangs off is not outside it either.**
            //
            // Pressing the button that opened a menu is one gesture — *close
            // it* — and every menu on every platform reads it that way. Count
            // the trigger as outside and the press does two things at once:
            // this dismissal closes the layer, and the trigger's own press,
            // which runs immediately after (see the `Press` arm above, where
            // dismissal precedes `propagate_all`), toggles it straight back
            // open. The list never closes, and the user has to click somewhere
            // barren to be rid of it.
            //
            // Only [`Anchor::Node`] — a layer naming the thing it belongs to.
            // `Anchor::Parent` is deliberately not honoured here: a parent is
            // wherever the caller happened to attach the layer, which is as
            // often a whole panel body as a single row, and suppressing the
            // dismissal over a body would leave no outside at all. A caller
            // that wants this says which node it means.
            //
            // Only the part of it that answers a press, though: an anchor is
            // often a whole row, and a press on its label or the blank run
            // after it toggles nothing, so exempting those would leave the
            // layer up with nowhere to click to be rid of it.
            let anchored_on = match &geom.anchor {
                crate::desc::Anchor::Node(k) => self.find_by_key(k),
                _ => None,
            };
            // Containment is geometric, not structural: a `gesture()` wrapper
            // can hold the handler for the keyed node *inside* it — the menu
            // bar's labels are built that way.
            let on_trigger = anchored_on.is_some_and(|a| {
                let ar = self.rect_of(a);
                // A node with no render entry reports `Rect::default()`, which
                // an anchor at the origin would otherwise contain — so an
                // unlaid-out node never counts.
                let within = |r: Rect| {
                    r.w > 0
                        && r.h > 0
                        && r.x >= ar.x
                        && r.y >= ar.y
                        && r.x + i32::from(r.w) <= ar.x + i32::from(ar.w)
                        && r.y + i32::from(r.h) <= ar.y + i32::from(ar.h)
                };
                paths.iter().any(|p| {
                    p.contains(&a)
                        && p.iter()
                            .any(|&n| within(self.rect_of(n)) && self.has_press_listener(n))
                })
            });
            if on_trigger {
                continue;
            }
            if let Some(h) = self.dismiss_handler(lid) {
                let ctl = Rc::new(Ctl::default());
                let ev = Event {
                    kind: GestureKind::Press,
                    pos,
                    local: pos,
                    button: MouseButton::Left,
                    mods: Mods::NONE,
                    delta: 0,
                    axis: Axis::Vertical,
                    // A dismissal is delivered to the layer, not to whatever
                    // the pointer happened to be over outside it.
                    text_byte: None,
                    captured: false,
                    key: None,
                    clicks: 1,
                    selection: SelectionOnFocus::None,
                    target: lid,
                    current: lid,
                    phase: Phase::Target,
                    ctl,
                };
                if let Some(m) = h(&ev) {
                    out.push(m);
                }
            }
            // A layer that declared the dismissal was dismissed, whether or
            // not it also had something to say about it.
            dismissed = true;
            // One layer that spends the press is enough to spend it: a menu
            // and a tooltip open at once, and the click closing the menu was
            // aimed at the menu.
            spent |= !geom.dismiss.pass_through;
        }
        (dismissed, spent)
    }

    /// Returns `(dismissed, spent)` — the same pair `dismiss_for_pointer`
    /// reports, and for the same reason. `spent` is
    /// [`crate::desc::Dismiss::pass_through`], which reads the same here as it
    /// does for the pointer: Escape closing a menu is the menu's reply and
    /// belongs to nothing else; a key that hides a tooltip should still be
    /// typed, or the tooltip has charged the user a keystroke to get rid of
    /// it. `dismissed` is the half the keyboard needs on its own — a layer
    /// that dismissed itself *passing through* is no longer in the way of the
    /// input, which is a different answer from never having been there, and
    /// only the pair can tell them apart.
    ///
    /// `which` splits the layers in two by whether the key is aimed at them —
    /// see [`DismissWhich`].
    pub(crate) fn dismiss_for_key(
        &mut self,
        k: KeyPress,
        which: DismissWhich<'_>,
        out: &mut Vec<M>,
    ) -> (bool, bool) {
        use crate::event::KeyCode;
        let layers: Vec<ElementId> = self
            .pending_layers
            .iter()
            .filter_map(|(l, _)| self.element_of(*l))
            .collect();
        let (mut dismissed, mut spent) = (false, false);
        for lid in layers {
            let Some(geom) = self.render_for(lid).and_then(|r| self.layer_geom(r)) else {
                continue;
            };
            let matched = (geom.dismiss.escape && k.code == KeyCode::Esc)
                || geom.dismiss.any_key
                || geom.dismiss.any_input;
            if !matched {
                continue;
            }
            let early = geom.dismiss.pass_through && !which.chain().contains(&lid);
            if early != matches!(which, DismissWhich::PassingOutside(_)) {
                continue;
            }
            if let Some(h) = self.dismiss_handler(lid) {
                let ctl = Rc::new(Ctl::default());
                let ev = Event {
                    kind: GestureKind::Key,
                    pos: Point::ZERO,
                    local: Point::ZERO,
                    button: MouseButton::Left,
                    mods: k.mods,
                    clicks: 1,
                    delta: 0,
                    axis: Axis::Vertical,
                    text_byte: None,
                    captured: false,
                    key: Some(k),
                    selection: SelectionOnFocus::None,
                    target: lid,
                    current: lid,
                    phase: Phase::Target,
                    ctl,
                };
                if let Some(m) = h(&ev) {
                    out.push(m);
                }
            }
            // Dismissed whether or not it also had something to say about it,
            // and one layer that spends the key is enough to spend it — both
            // the same rules `dismiss_for_pointer` states.
            dismissed = true;
            spent |= !geom.dismiss.pass_through;
        }
        (dismissed, spent)
    }
}

/// Which of the layers a key dismisses are being asked.
///
/// Both carry the focus chain the key travels. A layer that passes the key
/// through and is not on that chain is neither in the way of the key nor where
/// it was going, so it is asked before the chain is offered the key
/// (`PassingOutside`); every other layer is asked only once the chain has
/// declined it (`Rest`), so a layer holding focus keeps the keys it uses.
#[derive(Clone, Copy)]
pub(crate) enum DismissWhich<'a> {
    PassingOutside(&'a [ElementId]),
    Rest(&'a [ElementId]),
}

impl<'a> DismissWhich<'a> {
    fn chain(self) -> &'a [ElementId] {
        match self {
            DismissWhich::PassingOutside(c) | DismissWhich::Rest(c) => c,
        }
    }
}

/// How far a wheel turned, and along which axis.
///
/// One parameter rather than two, so the gestures that are not wheels pass
/// [`Wheel::NONE`] instead of a bare zero whose meaning has to be inferred.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct Wheel {
    pub delta: i32,
    pub axis: Axis,
}

impl Wheel {
    /// No wheel movement: what a press, release or click carries.
    pub const NONE: Wheel = Wheel {
        delta: 0,
        axis: Axis::Vertical,
    };
}
