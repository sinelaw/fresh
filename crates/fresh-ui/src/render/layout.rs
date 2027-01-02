//! The layout pass, over the render tree.
//!
//! Box constraints in integer cells: constraints propagate down, sizes
//! propagate up, parents position children. The algorithms live in the render
//! objects (`prim`); what is here is the framework around them — the tree, the
//! cache, the dirty bits, and the two stages.
//!
//! Two mechanisms bound the work. **Relayout boundaries** stop a change
//! propagating up: a node laid out under tight constraints cannot change size,
//! so a dirty node marks the path only as far as the nearest one, and the pass
//! re-enters there rather than at the root. The **constraint-keyed cache** stops
//! recomputation propagating down: a clean node handed constraints equal to its
//! last ones returns the stored size without visiting its subtree.

use std::rc::Rc;

use crate::desc::{node_sizing, resolve, Align, Anchor, Fit, Place, Sizing};
use crate::element::ElementId;
use crate::render::object::{LayoutCx, LayoutInfo, RenderId};
use crate::render::prim;
use crate::schedule::Ui;

use super::geom::{Constraints, Point, Rect, Size};

/// What relinking carries down from an element with no geometry of its own.
#[derive(Default, Clone, PartialEq)]
pub(crate) struct Carry {
    parent: Option<RenderId>,
    w: Sizing,
    h: Sizing,
    min_w: u16,
    min_h: u16,
    priority: u8,
    pointer: Option<crate::desc::PointerMode>,
    direction: Option<bool>,
    theme: Option<Rc<str>>,
    classes: Option<Rc<str>>,
    key: Option<crate::key::Key>,
    focus_parent: Option<crate::focus::FocusId>,
}

pub use prim::wrap_text;

// ---------------------------------------------------------------------------
// The layout context handed to a render object
// ---------------------------------------------------------------------------

pub(crate) struct UiLayoutCx<'a, M: 'static> {
    pub ui: &'a mut Ui<M>,
    pub node: RenderId,
}

impl<M: 'static> LayoutCx for UiLayoutCx<'_, M> {
    fn children(&self) -> Vec<RenderId> {
        self.ui.render[self.node]
            .children
            .iter()
            .copied()
            .filter(|c| !self.ui.render[*c].out_of_flow)
            .collect()
    }

    fn sizing(&self, child: RenderId) -> (Sizing, Sizing) {
        let n = &self.ui.render[child];
        (n.w, n.h)
    }

    fn floor(&self, child: RenderId) -> (u16, u16) {
        let n = &self.ui.render[child];
        (n.min_w, n.min_h)
    }

    fn priority(&self, child: RenderId) -> u8 {
        self.ui.render[child].priority
    }

    fn measure(&mut self, child: RenderId, c: Constraints) -> Size {
        self.ui.measure(child, c)
    }

    fn place(&mut self, child: RenderId, at: Point) {
        if let Some(n) = self.ui.render.get_mut(child) {
            n.data.offset = at;
        }
    }

    fn enclosing_window(&self, mut info: LayoutInfo) -> LayoutInfo {
        let mut cur = Some(self.node);
        while let Some(r) = cur {
            let n = &self.ui.render[r];
            if let Some(w) = n.data.window {
                info.scroll_window = Some(w);
                info.band = n.data.band;
                info.pinned = n.data.pinned;
                return info;
            }
            cur = n.parent;
        }
        info
    }

    fn scroll(&self) -> Point {
        self.ui.render[self.node].data.scroll
    }

    fn set_offset(&mut self, at: Point) {
        if let Some(n) = self.ui.render.get_mut(self.node) {
            n.data.scroll = at;
        }
    }

    fn set_scroll(&mut self, info: crate::render::object::ScrollInfo) {
        let moved = {
            let Some(n) = self.ui.render.get_mut(self.node) else {
                return;
            };
            // The band travels with the window because a builder reads them
            // together, and a change to either one changes what it would
            // build: asking an item-scrolled window for a band and then
            // telling it the answer is two publications at the same
            // constraints, and only this tells the reader below them apart.
            let moved = n.data.window != Some(info.window)
                || n.data.band != info.band
                || n.data.pinned != info.pinned;
            n.data.window = Some(info.window);
            n.data.band = info.band;
            n.data.pinned = info.pinned;
            n.data.content = info.content;
            n.data.scroll_max = info.max;
            n.data.scroll_axis = info.axis;
            n.data.scroll_step = info.step;
            n.data.scroll_cap = info.cap;
            n.data.translate = info.translate;
            moved
        };
        if moved {
            // The constraint cache is keyed by constraints, and a window is not
            // one: a builder that reads this window has to be told the window
            // moved, or it returns its last answer.
            self.ui.invalidate_window_readers(self.node);
        }
    }

    fn rebuild(&mut self, info: LayoutInfo) {
        self.ui.run_reader(self.node, info);
    }

    fn element(&self) -> ElementId {
        self.ui.render[self.node].element
    }
}

// ---------------------------------------------------------------------------
// The pass
// ---------------------------------------------------------------------------

/// The component of `p` along `axis` — the one a window's offset counts.
fn main(axis: crate::event::Axis, p: Point) -> i32 {
    match axis {
        crate::event::Axis::Vertical => p.y,
        crate::event::Axis::Horizontal => p.x,
    }
}

/// `p` with its `axis` component replaced, leaving the other where it was: a
/// command moves the window one way and must not disturb the other.
fn along(axis: crate::event::Axis, p: Point, v: i32) -> Point {
    match axis {
        crate::event::Axis::Vertical => Point::new(p.x, v),
        crate::event::Axis::Horizontal => Point::new(v, p.y),
    }
}

impl<M: 'static> Ui<M> {
    /// A node whose geometry is stale. The mark travels up only as far as the
    /// nearest relayout boundary, which is where the next pass re-enters.
    pub(crate) fn mark_needs_layout(&mut self, element: ElementId) {
        let Some(r) = self.nearest_render(element) else {
            return;
        };
        self.mark_render_dirty(r);
    }

    pub(crate) fn mark_render_dirty(&mut self, r: RenderId) {
        let Some(n) = self.render.get_mut(r) else {
            return;
        };
        n.data.needs_layout = true;
        n.data.cached = None;

        let mut cur = n.parent;
        let mut boundary = r;
        while let Some(p) = cur {
            let Some(pn) = self.render.get_mut(p) else {
                break;
            };
            boundary = p;
            pn.data.child_needs_layout = true;
            if pn.data.boundary {
                break;
            }
            cur = pn.parent;
        }
        if !self.layout_dirty.contains(&boundary) {
            self.layout_dirty.push(boundary);
        }
    }

    /// The render node this element owns, or the nearest one above it.
    pub(crate) fn nearest_render(&self, element: ElementId) -> Option<RenderId> {
        let mut cur = Some(element);
        while let Some(e) = cur {
            let el = self.arena.get(e)?;
            if let Some(r) = el.render {
                return Some(r);
            }
            cur = el.parent;
        }
        None
    }

    /// The render node this element owns, or the first one below it. This is
    /// what a geometry query on a `Component` element answers with.
    pub(crate) fn render_for(&self, element: ElementId) -> Option<RenderId> {
        let el = self.arena.get(element)?;
        if let Some(r) = el.render {
            return Some(r);
        }
        el.children.iter().find_map(|c| self.render_for(*c))
    }

    /// The element a render node belongs to.
    pub(crate) fn element_of(&self, r: RenderId) -> Option<ElementId> {
        self.render.get(r).map(|n| n.element)
    }

    /// How an out-of-flow node places itself and what it does to the input
    /// behind it, asked of the render object. The second layout stage, paint,
    /// hit-testing and focus all go through this rather than matching on a
    /// description.
    pub(crate) fn layer_geom(&self, r: RenderId) -> Option<crate::render::object::LayerGeom> {
        self.render.get(r).and_then(|n| n.obj.as_ref())?.layer()
    }

    /// Rebuild the render and focus trees' links from the element tree.
    ///
    /// Render objects and focus registrations are created and disposed with
    /// their elements; only the links, the inherited size request and
    /// provenance are recomputed. A child list that actually changed marks the
    /// node for layout.
    pub(crate) fn relink(&mut self) {
        let Some(root) = self.root else {
            self.render_root = None;
            self.focus_roots.clear();
            return;
        };
        let mut roots = Vec::new();
        let mut focus_roots = Vec::new();
        self.relink_from(root, Carry::default(), &mut roots, &mut focus_roots);
        self.render_root = roots.first().copied();
        self.focus_roots = focus_roots;
    }

    /// Relink one subtree a builder has just replaced, from a render parent
    /// rather than from the root.
    ///
    /// **The focus parent's child list is recomputed, not overwritten with
    /// what this subtree contributed.** A `layout_reader`'s nearest focus
    /// ancestor is rarely its own: it is whatever focusable encloses it, and
    /// that focusable's other descendants — the widgets *beside* this reader,
    /// and every other reader under the same ancestor — are its children too.
    /// Assigning this subtree's contribution took them all away, and the last
    /// reader to rebuild decided the whole list: a plugin panel whose
    /// interior held two readers ended every frame with a focus scope
    /// containing whichever of them ran last, which for the orchestrator's
    /// picker was one holding no focusables at all. The scope was then empty,
    /// `apply_autofocus` fell back to focusing the scope element itself, and
    /// Tab moved nothing — while the same panel's *nine* focusables sat in
    /// the tree with their focus parent correctly pointing at it.
    ///
    /// So the parent is asked for its children again, over the element tree
    /// that has just been made current. `relink_from` above is still what
    /// sets each registration's `parent` and the render links; this settles
    /// the one list it cannot see the whole of.
    pub(crate) fn relink_from_pub(
        &mut self,
        e: ElementId,
        parent: Option<RenderId>,
        theme: Option<Rc<str>>,
        out: &mut Vec<RenderId>,
    ) {
        let focus_parent = parent
            .and_then(|p| self.element_of(p))
            .and_then(|pe| self.nearest_focus(pe));
        let mut fout = Vec::new();
        // A subtree relinked on its own (a reader that rebuilt) inherits its
        // render parent's direction as a full relink would hand it down;
        // without it the subtree would be laid out in the UI's direction for
        // a frame, then flipped back by the next full relink.
        let direction = parent
            .and_then(|p| self.render.get(p))
            .and_then(|n| n.direction);
        self.relink_from(
            e,
            Carry {
                parent,
                theme,
                direction,
                focus_parent,
                ..Carry::default()
            },
            out,
            &mut fout,
        );
        match focus_parent {
            Some(fp) => {
                let Some(fe) = self.focus_tree.get(fp).map(|n| n.element) else {
                    return;
                };
                let mut kids = Vec::new();
                self.collect_focus_children(fe, &mut kids);
                if let Some(n) = self.focus_tree.get_mut(fp) {
                    n.children = kids;
                }
            }
            // **No focusable encloses this reader: its registrations are
            // focus roots.** The root scope's list is recomputed the same
            // way, over the whole element tree, or what the reader built
            // is invisible to the settle until the next full `relink` — a
            // split grid's panes are built by the grid's reader, so a
            // two-pane frame's first settle found no pane content in the
            // root scope, followed the active pane's mark a frame late, and
            // the first key into a restored session had no focus holder.
            None => {
                if let Some(root) = self.root {
                    let mut roots = Vec::new();
                    self.collect_focus_children(root, &mut roots);
                    self.focus_roots = roots;
                }
            }
        }
    }

    /// The focus registrations directly under `e`: the first one on each
    /// branch of its element subtree, in element order.
    ///
    /// The same set and the same order [`Self::relink_node`] accumulates on a
    /// full walk — it descends until it meets a registration and stops there,
    /// because anything below that one is *its* child.
    fn collect_focus_children(&self, e: ElementId, out: &mut Vec<crate::focus::FocusId>) {
        let Some(el) = self.arena.get(e) else { return };
        for c in el.children.clone() {
            match self.arena.get(c).and_then(|x| x.focus) {
                Some(f) => out.push(f),
                None => self.collect_focus_children(c, out),
            }
        }
    }

    /// The focus registration at or above this element.
    fn nearest_focus(&self, e: ElementId) -> Option<crate::focus::FocusId> {
        let mut cur = Some(e);
        while let Some(x) = cur {
            let el = self.arena.get(x)?;
            if let Some(f) = el.focus {
                return Some(f);
            }
            cur = el.parent;
        }
        None
    }

    fn relink_from(
        &mut self,
        e: ElementId,
        carry: Carry,
        out: &mut Vec<RenderId>,
        fout: &mut Vec<crate::focus::FocusId>,
    ) {
        let Some(el) = self.arena.get(e) else { return };
        // Nothing in this subtree changed and it is being handed exactly what
        // it was handed last time, so it would recompute the links it already
        // has. What it contributed is replayed instead.
        if !el.link_dirty && el.last_carry.as_ref() == Some(&carry) {
            out.extend(el.last_out.iter().copied());
            fout.extend(el.last_fout.iter().copied());
            return;
        }
        let (o0, f0) = (out.len(), fout.len());
        self.relink_node(e, carry.clone(), out, fout);
        let (delta_out, delta_fout) = (out[o0..].to_vec(), fout[f0..].to_vec());
        if let Some(el) = self.arena.get_mut(e) {
            el.link_dirty = false;
            el.last_carry = Some(carry);
            el.last_out = delta_out;
            el.last_fout = delta_fout;
        }
    }

    fn relink_node(
        &mut self,
        e: ElementId,
        carry: Carry,
        out: &mut Vec<RenderId>,
        fout: &mut Vec<crate::focus::FocusId>,
    ) {
        let Some(el) = self.arena.get(e) else { return };
        let (nw, nh) = node_sizing(&el.desc);
        let w = if carry.w != Sizing::Auto { carry.w } else { nw };
        let h = if carry.h != Sizing::Auto { carry.h } else { nh };
        // Floors and pointer mode travel the same way sizing does: down from a
        // description that has no geometry of its own, onto the first node that
        // has. The outer one wins, because it is the one the caller wrote on
        // the wrapper it handed over.
        let min_w = carry.min_w.max(el.desc.min_w);
        let min_h = carry.min_h.max(el.desc.min_h);
        let priority = carry.priority.max(el.desc.priority);
        let pointer = carry.pointer.or(el.desc.pointer);
        // Unlike the floors, a direction is inherited by everything below,
        // and the nearest node that names one decides.
        let direction = el
            .desc
            .direction
            .or_else(|| resolve(&el.desc).direction)
            .or(carry.direction);
        let theme = el
            .desc
            .theme
            .clone()
            .or_else(|| resolve(&el.desc).theme.clone())
            .or(carry.theme);
        // Inherited exactly as provenance is: a node that names no class wears
        // the nearest enclosing one, so a button's label run is still part of
        // the button.
        let classes = el
            .desc
            .classes
            .clone()
            .or_else(|| resolve(&el.desc).classes.clone())
            .or(carry.classes);
        let key = el.key.clone().or(carry.key);
        let render = el.render;
        let focus = el.focus;
        let kids = el.children.clone();

        // The focus tree mirrors the render tree but is not identical to it:
        // only registrations and scopes appear.
        let focus_parent = match focus {
            Some(f) => {
                if let Some(n) = self.focus_tree.get_mut(f) {
                    n.parent = carry.focus_parent;
                }
                fout.push(f);
                Some(f)
            }
            None => carry.focus_parent,
        };

        match render {
            Some(r) => {
                let resized = {
                    let n = self.render.get_mut(r).expect("live render node");
                    // What its parent sizes it by: a change to any of them is
                    // a change to the parent's layout, not only this node's.
                    // A row shares its width out by its children's sizing and
                    // priority, so a child that now yields first (a status
                    // bar's element giving a new message room) must lay the
                    // row out again, or the row keeps the old shares.
                    let resized =
                        (n.w, n.h, n.min_w, n.min_h, n.priority) != (w, h, min_w, min_h, priority);
                    n.parent = carry.parent;
                    n.w = w;
                    n.h = h;
                    n.min_w = min_w;
                    n.min_h = min_h;
                    n.priority = priority;
                    n.pointer = pointer;
                    n.theme = theme;
                    n.classes = classes;
                    n.key = key;
                    resized
                };
                if resized {
                    self.mark_render_dirty(r);
                    if let Some(p) = carry.parent {
                        self.mark_render_dirty(p);
                    }
                }
                if self.render[r].direction != direction {
                    self.render.get_mut(r).expect("live").direction = direction;
                    self.mark_render_dirty(r);
                }
                let carried = self.render[r].theme.clone();
                let carried_classes = self.render[r].classes.clone();
                let mut inner = Vec::new();
                let mut finner = Vec::new();
                for k in kids {
                    // Provenance is inherited; identity is not. A render child
                    // uses its own key, or that of a transparent element
                    // between it and this node.
                    self.relink_from(
                        k,
                        Carry {
                            parent: Some(r),
                            theme: carried.clone(),
                            classes: carried_classes.clone(),
                            direction,
                            focus_parent,
                            ..Carry::default()
                        },
                        &mut inner,
                        &mut finner,
                    );
                }
                if self.render[r].children != inner {
                    self.render.get_mut(r).expect("live").children = inner;
                    self.mark_render_dirty(r);
                }
                if let Some(f) = focus {
                    if let Some(n) = self.focus_tree.get_mut(f) {
                        n.children = finner;
                    }
                } else {
                    fout.extend(finner);
                }
                out.push(r);
            }
            None => {
                let mut finner = Vec::new();
                for k in kids {
                    self.relink_from(
                        k,
                        Carry {
                            parent: carry.parent,
                            w,
                            h,
                            min_w,
                            min_h,
                            priority,
                            pointer,
                            direction,
                            theme: theme.clone(),
                            classes: classes.clone(),
                            key: key.clone(),
                            focus_parent,
                        },
                        out,
                        &mut finner,
                    );
                }
                if let Some(f) = focus {
                    if let Some(n) = self.focus_tree.get_mut(f) {
                        n.children = finner;
                    }
                } else {
                    fout.extend(finner);
                }
            }
        }
    }

    /// Tell the builders below this node that its window moved. Stops at a
    /// nested scrolling node, which publishes a window of its own.
    pub(crate) fn invalidate_window_readers(&mut self, r: RenderId) {
        let kids = match self.render.get(r) {
            Some(n) => n.children.clone(),
            None => return,
        };
        for k in kids {
            let (reads, clips) = match self.render.get(k) {
                Some(n) => (n.reads_window, n.clips),
                None => continue,
            };
            if reads {
                self.mark_render_dirty(k);
            }
            if !clips {
                self.invalidate_window_readers(k);
            }
        }
    }

    /// Measure one render node, honouring the cache.
    pub(crate) fn measure(&mut self, r: RenderId, c: Constraints) -> Size {
        {
            let n = &self.render[r];
            if !n.data.needs_layout && !n.data.child_needs_layout {
                if let Some((cc, sz)) = n.data.cached {
                    if cc == c {
                        return sz;
                    }
                }
            }
        }
        // A second measurement of the same node within one frame is the
        // intrinsic-sizing cost, and is counted rather than hidden.
        let again = self.render[r].data.measured_in == self.frame_no;
        let mut obj = self
            .render
            .get_mut(r)
            .expect("live render node")
            .obj
            .take()
            .expect("render object measured re-entrantly");

        let was_measuring = std::mem::replace(&mut self.measuring, true);
        let size = {
            let mut cx = UiLayoutCx { ui: self, node: r };
            obj.layout(c, &mut cx)
        };
        self.measuring = was_measuring;

        let boundary = c.is_tight() || obj.relayout_boundary();
        let n = self.render.get_mut(r).expect("live render node");
        n.obj = Some(obj);
        n.data.size = size;
        if n.clips {
            // Framework-owned: keep the window inside what the node said its
            // content is.
            n.data.scroll.x = n.data.scroll.x.clamp(0, n.data.scroll_max.x.max(0));
            n.data.scroll.y = n.data.scroll.y.clamp(0, n.data.scroll_max.y.max(0));
        }
        n.data.cached = Some((c, size));
        n.data.needs_layout = false;
        n.data.child_needs_layout = false;
        n.data.boundary = boundary;
        n.data.layouts += 1;
        n.data.measured_in = self.frame_no;
        if again {
            n.data.remeasures += 1;
        }
        // A node that was laid out may have changed its own size and moved
        // every child it placed, so its rectangles are computed again. Nothing
        // else in the tree needs to be.
        self.mark_arrange(r);
        size
    }

    /// Path-mark for the positioning walk, the same shape as the layout mark
    /// but without a boundary to stop at: a rectangle is absolute, so a node
    /// that moved moves everything below it.
    fn mark_arrange(&mut self, r: RenderId) {
        if let Some(n) = self.render.get_mut(r) {
            n.data.arrange_dirty = true;
        }
        let mut cur = self.render.get(r).and_then(|n| n.parent);
        while let Some(p) = cur {
            let Some(pn) = self.render.get_mut(p) else {
                break;
            };
            if pn.data.child_arrange_dirty {
                break;
            }
            pn.data.child_arrange_dirty = true;
            cur = pn.parent;
        }
    }

    /// Run layout, position everything, and resolve out-of-flow layers.
    pub(crate) fn flush_layout(&mut self, frame: Size) {
        self.frame_no = self.frame_no.wrapping_add(1);
        self.relink();
        let Some(root) = self.render_root else { return };

        let root_c = self.root_constraints(root, frame);
        let full = self.frame_size != frame || self.render[root].data.cached.is_none();
        if full {
            // The dirty list is deliberately *not* cleared here. A root
            // measure is not a whole-tree measure: path-marking stops at the
            // nearest relayout boundary, so the root walk short-circuits above
            // every boundary that was marked from below and leaves it holding
            // last frame's measurement — which for text is the shaped rows
            // paint reads. Dropping the list here painted a stale status bar
            // for the whole frame in which a layer was open, because the layer
            // dirtied the root. Re-entering the root from the drain afterwards
            // is a cache hit.
            self.measure(root, root_c);
        }

        self.drain_layout(root, root_c);

        self.frame_size = frame;

        // A constraint-dependent builder may have replaced part of its subtree.
        self.process_disposals();

        self.replace_layers(frame);

        // Commands an owner queued through a handle, applied once geometry
        // exists and before anything reads it.
        //
        // A geometry pass leaves them queued. "Put this band in the window" is
        // a statement about a frame somebody will see, and a query is not one;
        // draining it here would move a viewport because the host asked where
        // something was. The queue already waits for the frame that can answer
        // it (see `apply_anchors`) — this is one more pass it waits through.
        if !self.geometry_pass && self.apply_anchors() {
            // The layers found by the first walk are stale the moment anything
            // moves: re-arranging without clearing them would resolve, paint
            // and dismiss every one of them twice.
            self.replace_layers(frame);
        }

        self.refresh_geometry();
    }

    /// Arrange the tree and place every layer against the anchors as they
    /// stand.
    ///
    /// Re-runnable by construction, and run more than once already: a scroll
    /// command applied after the first walk moves content, which moves anything
    /// anchored to it. The layer list is rebuilt rather than reused because
    /// `arrange` appends to it — resolving the accumulated list would place,
    /// paint and dismiss every layer twice.
    pub(crate) fn replace_layers(&mut self, frame: Size) {
        let Some(root) = self.render_root else { return };
        self.pending_layers.clear();
        let rtl = crate::render::bidi::ui_rtl();
        self.force_arrange = rtl != self.arranged_rtl;
        self.arranged_rtl = rtl;
        self.arrange(root, Point::ZERO, Rect::from_size(frame));
        self.force_arrange = false;
        self.resolve_layers(frame);
        self.process_disposals();
    }

    /// Update the geometry of every element somebody holds a handle to. The
    /// cost is the number of handles, not the size of the tree.
    fn refresh_geometry(&mut self) {
        let store = self.geom_store.clone();
        let ids: Vec<ElementId> = store.borrow().entries.keys().copied().collect();
        for id in ids {
            let g = self
                .render_for(id)
                .and_then(|r| self.render.get(r))
                .map(|n| crate::services::GeomSnapshot {
                    rect: n.data.rect,
                    clip: n.data.clip,
                    scroll: n.data.scroll,
                    content: n.data.content,
                    // The band travels with the window here for the same
                    // reason it travels with it into a builder: the window is
                    // in the unit the offset counts, and the band is the only
                    // thing that says which unit that is.
                    window: n.data.window,
                    band: n.data.band,
                })
                .unwrap_or_default();
            store.borrow_mut().entries.insert(id, g);
        }
    }

    /// The first element carrying `key` inside `root`'s subtree, in tree
    /// order — `find_by_key` starting somewhere other than the root.
    ///
    /// A key is only unique where its owner says it is: a list of cards keys
    /// each card by index, and so does the list beside it. Searching within
    /// the subtree that owns the keys is what makes the answer the right one,
    /// and it is also what keeps a per-item lookup from walking the whole
    /// frame each time.
    pub fn find_by_key_in(&self, root: ElementId, key: &crate::key::Key) -> Option<ElementId> {
        match self
            .arena
            .get(root)
            .is_some_and(|e| e.key.as_ref() == Some(key))
        {
            true => Some(root),
            false => self.keyed_descendant(root, key),
        }
    }

    /// The first descendant of `root` carrying `key`, not counting `root`
    /// itself — the element a `RevealKey` names.
    fn keyed_descendant(&self, root: ElementId, key: &crate::key::Key) -> Option<ElementId> {
        let el = self.arena.get(root)?;
        for c in &el.children {
            if self
                .arena
                .get(*c)
                .is_some_and(|e| e.key.as_ref() == Some(key))
            {
                return Some(*c);
            }
        }
        el.children
            .iter()
            .find_map(|c| self.keyed_descendant(*c, key))
    }

    /// Where a keyed descendant sits in its scrolling ancestor's *content*
    /// space, as `(top, rows)`.
    ///
    /// A child's laid-out rectangle is already scrolled — the window's offset
    /// has been taken off it — so putting it back is what turns "where it is
    /// on screen" into "where it is in the column", which is the space a
    /// scroll offset is in.
    /// Where the keyed descendant sits inside the window's content, along the
    /// axis the window scrolls: `(start, extent)`.
    ///
    /// **One reading, both axes.** The band is the child's rectangle relative
    /// to the window's, put back into content space; which of its two
    /// dimensions that is depends only on which way the window scrolls, and
    /// the window is what knows.
    fn keyed_band(
        &self,
        vp_el: ElementId,
        vp_r: RenderId,
        key: &crate::key::Key,
        arranged_at: Point,
        axis: crate::event::Axis,
    ) -> Option<(i32, i32)> {
        let el = self.keyed_descendant(vp_el, key)?;
        let child = self.render_for(el).and_then(|r| self.render.get(r))?;
        let vp = self.render.get(vp_r)?;
        // `arranged_at`, not the window's *current* offset: an earlier command
        // in the same batch may already have moved it, and nothing is
        // re-arranged between commands — so the children's rectangles are
        // still the ones the last arrange produced, and it is that offset they
        // have to be read against.
        // **Past the caps, not past the box.** A horizontal window reserves a
        // cap's width at each end and places its content past the leading one,
        // so the content's origin is inside the node's rectangle, not on it —
        // while `here` and `ceiling` in the command loop count from the
        // content's own zero. Measuring from `rect.x` put every band a cap
        // further along than it is, and every `reveal_key` that many columns
        // off (`a_horizontal_window_reveals_by_key_across`). The reservation is
        // whatever the window did not keep for its view, halved: it is
        // symmetric by construction, and reading it back this way asks the
        // layout that made it rather than re-deriving the condition it made it
        // under.
        let inset = match axis {
            crate::event::Axis::Vertical => 0,
            crate::event::Axis::Horizontal => {
                let view = vp.data.window.map_or(vp.data.rect.w, |w| w.w);
                (vp.data.rect.w.saturating_sub(view) / 2) as i32
            }
        };
        Some(match axis {
            crate::event::Axis::Vertical => (
                child.data.rect.y - vp.data.rect.y + arranged_at.y,
                child.data.rect.h as i32,
            ),
            crate::event::Axis::Horizontal => (
                child.data.rect.x - vp.data.rect.x - inset + arranged_at.x,
                child.data.rect.w as i32,
            ),
        })
    }

    /// Which row of the keyed descendant's wrapped text holds `byte`.
    ///
    /// `None` when the key names nothing under this element, or names
    /// something that is not a text run — the same "then nothing moves" a
    /// `keyed_band` miss produces.
    fn byte_row(&mut self, vp_el: ElementId, key: &crate::key::Key, byte: usize) -> Option<usize> {
        let el = self.keyed_descendant(vp_el, key)?;
        let r = self.render_for(el)?;
        // The object is taken out to be asked and put straight back: a render
        // object is owned by its node, and `layout` takes it the same way.
        let direction = self.render.get(r)?.direction;
        let mut obj = self.render.get_mut(r)?.obj.take()?;
        let row = crate::render::bidi::in_direction(direction, || {
            obj.as_any_mut()
                .downcast_ref::<crate::render::prim::TextRender>()
                .map(|t| t.row_of_byte(byte))
        });
        self.render.get_mut(r).expect("live render node").obj = Some(obj);
        row
    }

    /// The keyed children of a paged window's content and the bands the
    /// last arrange gave them, with the window's extent — what
    /// [`Anchor::page_key`](crate::behavior::Anchor::page_key) answers from.
    ///
    /// The content's children are the first level under the window at which
    /// children carry keys: a window over a `col` of keyed cards records the
    /// cards, however many unkeyed wrappers stand between.
    fn bands_of(
        &self,
        vp_el: ElementId,
        arranged_at: Point,
    ) -> Option<crate::behavior::anchor::Bands> {
        let r = self.render_for(vp_el)?;
        let vp = self.render.get(r)?;
        let axis = vp.data.scroll_axis;
        let window = match axis {
            crate::event::Axis::Vertical => vp.data.window.map_or(vp.data.size.h, |w| w.h),
            crate::event::Axis::Horizontal => vp.data.window.map_or(vp.data.size.w, |w| w.w),
        } as i32;
        // Where the window is now: the commands before this have moved it
        // already, and the bands are in content coordinates either way.
        let offset = main(axis, vp.data.scroll);
        let inset = match axis {
            crate::event::Axis::Vertical => 0,
            crate::event::Axis::Horizontal => {
                (vp.data.rect.w.saturating_sub(window as u16) / 2) as i32
            }
        };
        // Down through the unkeyed wrappers to the first keyed run.
        let mut at = vp_el;
        let children = loop {
            let el = self.arena.get(at)?;
            if el
                .children
                .iter()
                .any(|c| self.arena.get(*c).is_some_and(|e| e.key.is_some()))
            {
                break el.children.clone();
            }
            match el.children.as_slice() {
                [only] => at = *only,
                _ => return None,
            }
        };
        let run = children
            .iter()
            .filter_map(|c| {
                let key = self.arena.get(*c)?.key.clone()?;
                let n = self.render_for(*c).and_then(|cr| self.render.get(cr))?;
                Some(match axis {
                    crate::event::Axis::Vertical => (
                        key,
                        n.data.rect.y - vp.data.rect.y + arranged_at.y,
                        n.data.rect.h as i32,
                    ),
                    // Past the leading cap, as `keyed_band` reads it.
                    crate::event::Axis::Horizontal => (
                        key,
                        n.data.rect.x - vp.data.rect.x - inset + arranged_at.x,
                        n.data.rect.w as i32,
                    ),
                })
            })
            .collect::<Vec<_>>();
        (!run.is_empty()).then_some(crate::behavior::anchor::Bands {
            window,
            offset,
            run,
        })
    }

    /// The run an index-scrolled window would show at offset `y`. See
    /// [`ViewportRender::run_at`](crate::render::prim::ViewportRender::run_at).
    fn run_at(&mut self, r: RenderId, y: u32) -> Option<u32> {
        self.render
            .get_mut(r)?
            .obj
            .as_mut()?
            .as_any_mut()
            .downcast_mut::<crate::render::prim::ViewportRender>()?
            .run_at(y)
    }

    /// Returns whether anything moved.
    fn apply_anchors(&mut self) -> bool {
        use crate::behavior::anchor::Command;
        let ids = self.anchored.clone();
        let mut moved = false;
        for id in ids {
            let Some(a) = self.arena.get(id).and_then(|e| e.desc.anchor.clone()) else {
                continue;
            };
            // **A command waits for the frame that measures its target.** An
            // element created while a layer was being resolved has no
            // geometry until the next pass over the tree, and every command
            // here is a statement *about* geometry — "put this band in the
            // window" against an unmeasured window is not a smaller move, it
            // is a meaningless one. Draining the queue then would answer it
            // wrongly and lose it; leaving it queued answers it on the frame
            // that can.
            let measured = self
                .render_for(id)
                .and_then(|r| self.render.get(r))
                .is_some_and(|n| n.data.size.h > 0 || n.data.size.w > 0);
            if !measured {
                continue;
            }
            // Where the window was when the children were last placed. Every
            // command in this batch reads their rectangles, and none of them
            // triggers a re-arrange, so this is the offset those rectangles
            // are relative to however many times the window moves below.
            let arranged_at = self
                .render_for(id)
                .and_then(|r| self.render.get(r))
                .map(|n| n.data.scroll)
                .unwrap_or_default();
            // A standing follow is a reveal asked again on every layout, after
            // whatever this frame's commands did.
            let mut cmds = a.take();
            if let Some(i) = a.following() {
                cmds.push(Command::Reveal(i));
            }
            for cmd in cmds {
                let Some(r) = self.render_for(id) else {
                    continue;
                };
                // **The window in whatever unit the offset counts.** A
                // cell-scrolled window's offset is a row, and its window is
                // its own height; an index-scrolled one's offset is an item,
                // and its window is however many items fit — which is not its
                // height in cells unless the items are one cell tall. Reading
                // the height for both put a list of three-row cards eleven
                // items down inside a "fifteen-row" window and left it where
                // it was.
                let (scroll, max, rows, axis) = {
                    let n = &self.render[r];
                    let axis = n.data.scroll_axis;
                    // The window along the axis the offset counts. For a
                    // horizontal window that is its width in cells; a
                    // horizontal window is never index-scrolled, so there is
                    // no band to divide by.
                    let rows = match axis {
                        crate::event::Axis::Vertical => {
                            n.data.window.map_or(n.data.size.h, |w| w.h) as i32
                        }
                        crate::event::Axis::Horizontal => {
                            n.data.window.map_or(n.data.size.w, |w| w.w) as i32
                        }
                    };
                    (n.data.scroll, n.data.scroll_max, rows, axis)
                };
                // The offset, and the point that carries it back — every
                // command below reasons in one dimension, and these are what
                // say which. The other axis is left exactly where it was.
                let here = main(axis, scroll);
                let at = |v: i32| along(axis, scroll, v);
                let next = match cmd {
                    Command::ScrollTo(p) => p,
                    Command::ScrollBy(dy) => at(here + dy),
                    Command::ScrollByPages(n) => at(here + n * rows.max(1)),
                    Command::Reveal(i) => {
                        let i = i as i32;
                        // The shortest move that puts the index inside the
                        // window; nothing at all if it already is. Moving
                        // down, the run is the one under the pins of the
                        // offset the window lands on, which can be shorter
                        // than the run it has here: step on until the index
                        // is in it. Each step pins at most one more row, so
                        // this is as long as the deepest pin stack.
                        at(if i < here {
                            i
                        } else if i >= here + rows {
                            let mut y = i - rows + 1;
                            while y < i {
                                match self.run_at(r, y as u32) {
                                    Some(run) if i >= y + run as i32 => y += 1,
                                    _ => break,
                                }
                            }
                            y
                        } else {
                            here
                        })
                    }
                    // The same, for a band the framework measured rather than
                    // a row the caller counted. A key that names nothing under
                    // this element leaves the window where it is.
                    // "Take me there", rather than "keep it in sight".
                    Command::TopKey(k) => {
                        let Some((top, _)) = self.keyed_band(id, r, &k, arranged_at, axis) else {
                            continue;
                        };
                        at(top)
                    }
                    // A row inside the band, which is one cell tall wherever
                    // the band starts.
                    Command::RevealKeyAt(k, row) => {
                        let Some((top, h)) = self.keyed_band(id, r, &k, arranged_at, axis) else {
                            continue;
                        };
                        let want = top + (row as i32).min(h.saturating_sub(1).max(0));
                        at(if want < here {
                            want
                        } else if want >= here + rows {
                            want - rows + 1
                        } else {
                            here
                        })
                    }
                    // A byte of a keyed wrapped run, whose row only the
                    // shaping knows (L5). The band gives where the run starts
                    // in content space; the run gives how far into itself the
                    // byte fell, and the two add.
                    Command::RevealByte(k, byte) => {
                        let Some((top, h)) = self.keyed_band(id, r, &k, arranged_at, axis) else {
                            continue;
                        };
                        let Some(row) = self.byte_row(id, &k, byte) else {
                            continue;
                        };
                        let want = top + (row as i32).min(h.saturating_sub(1).max(0));
                        at(if want < here {
                            want
                        } else if want >= here + rows {
                            want - rows + 1
                        } else {
                            here
                        })
                    }
                    Command::RevealKey(k) => {
                        let Some((top, h)) = self.keyed_band(id, r, &k, arranged_at, axis) else {
                            continue;
                        };
                        at(if top < here {
                            top
                        } else if top + h > here + rows {
                            // A band longer than the window shows its start:
                            // flushing its far edge would scroll past the
                            // thing that was asked for.
                            (top + h - rows).min(top)
                        } else {
                            here
                        })
                    }
                };
                let next = Point::new(next.x.clamp(0, max.x.max(0)), next.y.clamp(0, max.y.max(0)));
                if next != scroll {
                    if let Some(n) = self.render.get_mut(r) {
                        n.data.scroll = next;
                    }
                    self.mark_render_dirty(r);
                    moved = true;
                    // A window whose offset the owner holds snaps back to
                    // the owner's value in the pass below; the report is
                    // how the command reaches the owner at all.
                    // Along the axis the window counts on. The generalisation
                    // stopped here: a horizontal window reported its `y`, which
                    // is always `0`, so an owner holding the offset was told
                    // the window had gone back to the start and put it there.
                    let mut told = Vec::new();
                    self.report_scroll(r, main(axis, next), &mut told);
                    self.pending_messages.extend(told);
                }
            }
            if a.wants_bands() {
                if let Some(b) = self.bands_of(id, arranged_at) {
                    a.record_bands(b);
                }
            }
        }
        if moved {
            // One more pass so the window the builders read is the one the
            // commands asked for.
            if let Some(root) = self.render_root {
                let root_c = self.root_constraints(root, self.frame_size);
                self.drain_layout(root, root_c);
            }
            self.process_disposals();
        }
        moved
    }

    /// Drain the dirty boundaries to a fixpoint.
    ///
    /// A constraint-dependent builder reconciles during the pass, and what it
    /// produces can dirty nodes the drain has already gone past; without the
    /// loop they would be measured one frame late.
    ///
    /// Every dirty boundary is re-entered, including one below another:
    /// path-marking stops at a boundary, so an ancestor's re-measure does not
    /// reach the boundaries beneath it. The constraint cache is what makes the
    /// overlapping case cheap.
    fn drain_layout(&mut self, root: RenderId, root_c: Constraints) {
        let mut rounds = 0;
        while !self.layout_dirty.is_empty() {
            let mut dirty = std::mem::take(&mut self.layout_dirty);
            dirty.sort_by_key(|&r| self.render_depth(r));
            for b in dirty {
                if self.render.get(b).is_none() {
                    continue;
                }
                let Some((c, _)) = self.render[b].data.cached else {
                    // No cache means no constraints to re-enter this boundary
                    // on, so the pass starts again from the root. That does
                    // *not* stand in for the rest of the list: path-marking
                    // stops at a boundary, so the root walk short-circuits
                    // above every other dirty boundary and leaves it stale.
                    // Each one is still visited — by then the root pass has
                    // usually refilled its cache, and if it has not, this
                    // measure is a cache hit that costs nothing.
                    self.measure(root, root_c);
                    continue;
                };
                self.measure(b, c);
            }
            rounds += 1;
            assert!(
                rounds < 16,
                "layout did not settle: a builder keeps dirtying what it produced"
            );
        }
    }

    fn render_depth(&self, mut r: RenderId) -> u32 {
        let mut d = 0;
        while let Some(p) = self.render.get(r).and_then(|n| n.parent) {
            d += 1;
            r = p;
        }
        d
    }

    /// The root is a child of the frame. `Auto` there means "fill", and an
    /// explicit request is honoured so a subtree can be measured on its own
    /// terms.
    fn root_constraints(&self, root: RenderId, frame: Size) -> Constraints {
        let n = &self.render[root];
        let axis = |s: Sizing, extent: u16| -> (u16, u16) {
            match s {
                Sizing::Cells(v) => {
                    let v = v.min(extent);
                    (v, v)
                }
                Sizing::Pct(p) => {
                    let v = prim::pct(extent, p);
                    (v, v)
                }
                Sizing::Auto | Sizing::Flex(_) => (extent, extent),
            }
        };
        let (min_w, max_w) = axis(n.w, frame.w);
        let (min_h, max_h) = axis(n.h, frame.h);
        Constraints::new(min_w, max_w, min_h, max_h)
    }

    // -- positioning ---------------------------------------------------------

    pub(crate) fn arrange(&mut self, r: RenderId, origin: Point, clip: Rect) {
        let (
            size,
            clips,
            clip_inset,
            translate,
            scroll,
            kids,
            dirty,
            was,
            cached,
            direction,
            window,
        ) = {
            let Some(n) = self.render.get(r) else { return };
            (
                n.data.size,
                n.clips,
                n.clip_inset,
                n.data.translate,
                n.data.scroll,
                n.children.clone(),
                n.data.arrange_dirty || n.data.child_arrange_dirty,
                (n.data.rect, n.data.clip),
                n.data.layers.clone(),
                n.direction,
                n.data
                    .window
                    .filter(|_| n.data.scroll_axis == crate::event::Axis::Vertical),
            )
        };
        let rtl = direction.unwrap_or(self.arranged_rtl);
        // What a right-to-left UI mirrors the children across: the node's
        // width, or a vertical window's — narrower by the scrollbar's column,
        // which stays at the right edge, so the content mirrors beside it
        // rather than under it.
        let mirror_w = match window {
            Some(w) if w.w < size.w => w.w,
            _ => size.w,
        };
        let rect = Rect::at(origin, size);
        // Nothing below was laid out and this node lands where it already is:
        // every rectangle in the subtree is the one it already has. The layers
        // it published are re-published so paint order does not depend on how
        // much work the pass did.
        if !dirty && !self.force_arrange && was == (rect, clip) {
            self.pending_layers.extend(cached);
            return;
        }
        {
            let n = self.render.get_mut(r).expect("live");
            n.data.rect = rect;
            n.data.clip = clip;
            n.data.arrange_dirty = false;
            n.data.child_arrange_dirty = false;
        }
        let start = self.pending_layers.len();
        // A clipping node bounds its descendants at its *content* rect, not at
        // its outer edge: a bordered box owns the ring it drew, so content that
        // reaches it has escaped rather than arrived.
        let child_clip = if clips {
            clip.intersect(rect.deflate(clip_inset.0, clip_inset.1))
        } else {
            clip
        };
        let sc = if clips && translate {
            scroll
        } else {
            Point::ZERO
        };
        for k in kids {
            if self.render.get(k).map(|n| n.out_of_flow).unwrap_or(false) {
                self.pending_layers.push((k, r));
                continue;
            }
            let off = self.render[k].data.offset;
            // A right-to-left UI mirrors every box: a child's offset from its
            // parent's left edge becomes its offset from the right. Applied
            // at each level, the whole in-flow tree mirrors, and hit-testing,
            // focus geometry and paint all read the mirrored rectangles.
            let x = if rtl {
                let cw = self.render[k].data.size.w as i32;
                origin.x + mirror_w as i32 - (off.x - sc.x) - cw
            } else {
                origin.x + off.x - sc.x
            };
            self.arrange(k, Point::new(x, origin.y + off.y - sc.y), child_clip);
        }
        let found = self.pending_layers[start..].to_vec();
        if let Some(n) = self.render.get_mut(r) {
            n.data.layers = found;
        }
    }

    /// Layers resolve after the main walk: one anchored to a node needs that
    /// node's rectangle, which does not exist until its subtree has laid out.
    /// `fit` is applied here, against the frame.
    fn resolve_layers(&mut self, frame: Size) {
        let mut i = 0;
        while i < self.pending_layers.len() {
            let (lr, parent) = self.pending_layers[i];
            i += 1;
            let Some(props) = self.layer_geom(lr) else {
                continue;
            };
            // Where this layer may go. The frame unless it named a region —
            // resolved the same way an `Anchor::Node` is, so a region the tree
            // does not contain yet can still be named.
            let bounds = props
                .within
                .as_ref()
                .and_then(|k| {
                    self.find_by_key(k)
                        .and_then(|e| self.render_for(e))
                        .map(|r| self.render[r].data.rect)
                        .or_else(|| self.host_anchors.get(k).copied())
                })
                .unwrap_or(Rect::from_size(frame));
            let anchor = match &props.anchor {
                Anchor::Parent => self.render[parent].data.rect,
                // An element carrying the key first; then a rectangle the
                // host published for it, for a thing that lives inside a host
                // leaf and has no element of its own; then the parent, which is
                // what a name nobody answers has always fallen back to.
                Anchor::Node(k) => self
                    .find_by_key(k)
                    .and_then(|e| self.render_for(e))
                    .map(|r| self.render[r].data.rect)
                    .or_else(|| self.host_anchors.get(k).copied())
                    .unwrap_or(self.render[parent].data.rect),
                // In `bounds`' space, origin included — the frame when the
                // layer named no region. A region "moves the origin as well as
                // the limit" for a screen anchor already; a point was the one
                // that did not, so a caller holding coordinates inside a panel
                // had to add the panel's origin itself, and that addition is
                // the second source of geometry naming a region removes.
                Anchor::Point(x, y) => Rect::new(bounds.x + *x as i32, bounds.y + *y as i32, 0, 0),
                // One cell, which is the whole difference: `Place::Below` a
                // cell is the row after it, while below a point is the point's
                // own row.
                Anchor::Cell(x, y) => Rect::new(bounds.x + *x as i32, bounds.y + *y as i32, 1, 1),
                Anchor::Screen(_) => bounds,
            };
            // Where the layer's real anchor is, when it is inside a leaf the
            // tree cannot name — a button inside a row a widget runtime laid
            // out, a row of a sub-render with no node of its own. Applied to
            // the anchor rather than to the result, so the placement, the
            // cross-axis alignment and the fit all work against the real one:
            // a dropdown that flips above clears the button it hangs off.
            // `Anchor::Screen` has no anchor rectangle and is left alone.
            let anchor = match props.anchor {
                Anchor::Screen(_) => anchor,
                _ => anchor.translate(props.offset.0 as i32, props.offset.1 as i32),
            };
            let c = if props.place == Place::Fill {
                Constraints::tight(anchor.size())
            } else if props.align == Some(Align::Stretch) {
                // Free axis pinned to the anchor, the other still free. What
                // makes a dropdown the width of its button without the caller
                // measuring the button.
                let a = anchor.size();
                match props.place {
                    Place::Above | Place::Below => Constraints::new(a.w, a.w, 0, bounds.h),
                    Place::LeftOf | Place::RightOf => Constraints::new(0, bounds.w, a.h, a.h),
                    Place::Over | Place::Fill => Constraints::loose(bounds.size()),
                }
            } else {
                Constraints::loose(bounds.size())
            };
            let c = match props.fit.shrink {
                true => shrink_to_room(c, mirror_place(props.place), anchor, bounds),
                false => c,
            };
            self.render.get_mut(lr).expect("live").data.needs_layout = true;
            let size = self.measure(lr, c);
            let origin = place(
                &props.anchor,
                props.place,
                props.fit,
                props.align,
                anchor,
                size,
                bounds,
            );
            self.arrange(lr, origin, Rect::from_size(frame));
        }
    }

    /// The first element carrying this key, in tree order. What an `Anchor`
    /// addressed by key resolves through, and what a test uses to name a node.
    pub fn find_by_key(&self, k: &crate::key::Key) -> Option<ElementId> {
        let root = self.root?;
        self.find_key_from(root, k)
    }

    fn find_key_from(&self, id: ElementId, k: &crate::key::Key) -> Option<ElementId> {
        let el = self.arena.get(id)?;
        if el.key.as_ref() == Some(k) {
            return Some(id);
        }
        for c in &el.children {
            if let Some(f) = self.find_key_from(*c, k) {
                return Some(f);
            }
        }
        None
    }
}

/// `Fit::shrink`: cap the placed axis at the room between the anchor and the
/// edge of `bounds` on the placed side. A box of fixed height then gives up
/// rows rather than being clamped back over its anchor.
fn shrink_to_room(c: Constraints, p: Place, anchor: Rect, bounds: Rect) -> Constraints {
    let room = |n: i32| n.clamp(0, u16::MAX as i32) as u16;
    let cap_h = |h: u16| Constraints::new(c.min_w, c.max_w, c.min_h.min(h), c.max_h.min(h));
    let cap_w = |w: u16| Constraints::new(c.min_w.min(w), c.max_w.min(w), c.min_h, c.max_h);
    match p {
        Place::Above => cap_h(room(anchor.y - bounds.y)),
        Place::Below => cap_h(room(bounds.bottom() - anchor.bottom())),
        Place::LeftOf => cap_w(room(anchor.x - bounds.x)),
        Place::RightOf => cap_w(room(bounds.right() - anchor.right())),
        Place::Over | Place::Fill => c,
    }
}

#[allow(clippy::too_many_arguments)]
fn place(
    anchor_kind: &Anchor,
    p: Place,
    fit: Fit,
    align: Option<Align>,
    anchor: Rect,
    size: Size,
    // Where the layer may go: the frame, or the region it named. Every edge
    // below is this rectangle's, not the screen's.
    bounds: Rect,
) -> Point {
    let (left, top) = (bounds.x, bounds.y);
    let right = bounds.right();
    let bottom = bounds.bottom();
    let sw = size.w as i32;
    let sh = size.h as i32;
    let rtl = crate::render::bidi::ui_rtl();
    // Right to left, a layer placed after its anchor goes before it, and
    // the start of an edge is its right end.
    let p = mirror_place(p);
    // The alignment is mirrored only where it is horizontal: above or below
    // the anchor. Beside it (LeftOf/RightOf) it is vertical.
    let align = align.map(|a| {
        if rtl && matches!(p, Place::Above | Place::Below | Place::Over) {
            mirror_align(a)
        } else {
            a
        }
    });

    if let Anchor::Screen(a) = anchor_kind {
        let ax = if rtl { mirror_align(*a) } else { *a };
        let x = match ax {
            Align::Stretch | Align::Start => left,
            Align::Center => left + (bounds.w as i32 - sw) / 2,
            Align::End => right - sw,
        };
        let y = match a {
            Align::Stretch | Align::Start => top,
            Align::Center => top + (bounds.h as i32 - sh) / 2,
            Align::End => bottom - sh,
        };
        return Point::new(x.max(left), y.max(top));
    }

    // Right to left, a layer grows leftward from its anchor's right edge
    // (a dropdown under its label, a context menu from the pointer).
    let start_x = if rtl { anchor.right() - sw } else { anchor.x };
    let (mut x, mut y) = match p {
        Place::Below => (start_x, anchor.bottom()),
        Place::Above => (start_x, anchor.y - sh),
        Place::RightOf => (anchor.right(), anchor.y),
        Place::LeftOf => (anchor.x - sw, anchor.y),
        Place::Over => (start_x, anchor.y),
        Place::Fill => (anchor.x, anchor.y),
    };

    // Where the layer sits against the anchor on the axis the placement did
    // not use. `Stretch` was already applied as a constraint and needs no
    // origin of its own; the rest slide within the anchor's extent.
    match (align, p) {
        (Some(a), Place::Above | Place::Below) => {
            x = match a {
                Align::Stretch | Align::Start => anchor.x,
                Align::Center => anchor.x + (anchor.w as i32 - sw) / 2,
                Align::End => anchor.right() - sw,
            }
        }
        (Some(a), Place::LeftOf | Place::RightOf) => {
            y = match a {
                Align::Stretch | Align::Start => anchor.y,
                Align::Center => anchor.y + (anchor.h as i32 - sh) / 2,
                Align::End => anchor.bottom() - sh,
            }
        }
        _ => {}
    }

    if fit.flip {
        match p {
            Place::Below if y + sh > bottom && anchor.y - sh >= top => y = anchor.y - sh,
            Place::Above if y < top && anchor.bottom() + sh <= bottom => y = anchor.bottom(),
            Place::RightOf if x + sw > right && anchor.x - sw >= left => x = anchor.x - sw,
            Place::LeftOf if x < left && anchor.right() + sw <= right => x = anchor.right(),
            _ => {}
        }
    }
    if fit.shift || fit.clamp {
        x = x.min(right - sw).max(left);
    }
    if fit.clamp {
        y = y.min(bottom - sh).max(top);
    }
    Point::new(x, y)
}

/// `p` as a right-to-left UI means it: after its anchor is to its left.
fn mirror_place(p: Place) -> Place {
    if !crate::render::bidi::ui_rtl() {
        return p;
    }
    match p {
        Place::RightOf => Place::LeftOf,
        Place::LeftOf => Place::RightOf,
        other => other,
    }
}

/// Start and End trade places right to left.
fn mirror_align(a: Align) -> Align {
    match a {
        Align::Start => Align::End,
        Align::End => Align::Start,
        other => other,
    }
}
