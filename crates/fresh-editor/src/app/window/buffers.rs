//! Per-window buffer storage. The inner map and split tree are
//! module-private so every add/remove and every multi-field mutation
//! goes through this surface — that's the seam where the "every
//! BufferId reachable from the split tree is in here" invariant
//! (issue #1939) will eventually be enforced.

use fresh_core::BufferId;
use std::collections::{HashMap, HashSet};
use std::path::PathBuf;

use crate::app::shared_docs::DocSync;
use crate::model::event::LeafId;
use crate::services::authority::Machine;
use crate::state::EditorState;
use crate::view::split::{BufferViewState, SplitManager, SplitViewState};

type Splits = (SplitManager, HashMap<LeafId, SplitViewState>);

/// What keeps a buffer's text, which every buffer put in a window is put
/// there with ([`WindowBuffers::insert`]).
///
/// Nothing but the workspace server writes a file, so a file can be edited
/// only while its window holds the server's document of it. A buffer that
/// looked editable and had none could never be saved (#4090): naming the
/// backing where the buffer goes in is what rules that out.
pub(crate) enum Backing {
    /// A file: its document on the window's workspace server.
    Document(DocSync),
    /// A file that is no document of the server's: shown, never edited.
    ReadOnlyFile,
    /// No file the user edits: an untitled buffer (Save As makes it a
    /// document), a plugin's, a terminal's.
    NoFile,
}

pub struct WindowBuffers {
    map: HashMap<BufferId, EditorState>,
    /// The document of each buffer that has one. Only this type adds and
    /// drops them, with the buffer they are of.
    docs: HashMap<BufferId, DocSync>,
    /// The files that lost their document as the window changed
    /// connections, until they are opened again, with the machine each is
    /// on: shown, not edited. Not the files that never had one here (the
    /// editor's logs, a container's own files).
    left_behind: HashMap<BufferId, Machine>,
    splits: Option<Splits>,
}

impl WindowBuffers {
    pub fn new() -> Self {
        Self {
            map: HashMap::new(),
            docs: HashMap::new(),
            left_behind: HashMap::new(),
            splits: None,
        }
    }

    // -- single-buffer access --------------------------------------------

    pub fn get(&self, id: &BufferId) -> Option<&EditorState> {
        self.map.get(id)
    }

    pub fn get_mut(&mut self, id: &BufferId) -> Option<&mut EditorState> {
        self.map.get_mut(id)
    }

    /// Put buffer `id` in the window, in place of the one it had under
    /// that id.
    pub(crate) fn insert(&mut self, id: BufferId, mut state: EditorState, backing: Backing) {
        self.docs.remove(&id);
        self.left_behind.remove(&id);
        match backing {
            Backing::Document(sync) => {
                self.docs.insert(id, sync);
            }
            Backing::ReadOnlyFile => state.editing_disabled = true,
            Backing::NoFile => {}
        }
        self.map.insert(id, state);
    }

    /// Take buffer `id` out of the window. Its document is let go first
    /// (`Window::leave_shared_doc`), or handed to the window the buffer
    /// goes to (`Editor::backing_in_window`).
    pub fn remove(&mut self, id: &BufferId) -> Option<EditorState> {
        self.docs.remove(id);
        self.left_behind.remove(id);
        self.map.remove(id)
    }

    // -- documents ---------------------------------------------------------

    /// The buffers that are documents of the workspace server's, and their
    /// sync with them.
    pub(crate) fn docs(&self) -> &HashMap<BufferId, DocSync> {
        &self.docs
    }

    pub(crate) fn doc_mut(&mut self, id: &BufferId) -> Option<&mut DocSync> {
        self.docs.get_mut(id)
    }

    /// Buffer `id`, which is in the window, is document `sync` from now on:
    /// an untitled one saved, or a file whose window changed servers.
    /// Whether it is in the window.
    pub(crate) fn set_doc(&mut self, id: BufferId, sync: DocSync) -> bool {
        let here = self.map.contains_key(&id);
        if here {
            self.left_behind.remove(&id);
            self.docs.insert(id, sync);
        }
        here
    }

    /// File `id`, on `machine`, lost its document as the window changed
    /// connections.
    pub(crate) fn leave_behind(&mut self, id: BufferId, machine: Machine) {
        if self.map.contains_key(&id) && !self.docs.contains_key(&id) {
            self.left_behind.insert(id, machine);
        }
    }

    pub(crate) fn left_behind(&self) -> &HashMap<BufferId, Machine> {
        &self.left_behind
    }

    /// Buffer `id` is closing: its document, for the caller to release.
    pub(crate) fn take_doc(&mut self, id: &BufferId) -> Option<DocSync> {
        self.docs.remove(id)
    }

    /// Every document, for the caller to release or replace.
    pub(crate) fn take_docs(&mut self) -> HashMap<BufferId, DocSync> {
        std::mem::take(&mut self.docs)
    }

    pub fn contains_key(&self, id: &BufferId) -> bool {
        self.map.contains_key(id)
    }

    pub fn len(&self) -> usize {
        self.map.len()
    }

    pub fn is_empty(&self) -> bool {
        self.map.is_empty()
    }

    pub fn iter(&self) -> std::collections::hash_map::Iter<'_, BufferId, EditorState> {
        self.map.iter()
    }

    /// Read-only handle to the buffer state map, for rendering helpers
    /// that take `&HashMap<BufferId, EditorState>`. Mutation is not
    /// available through this path — go through one of the named
    /// methods.
    pub fn as_map(&self) -> &HashMap<BufferId, EditorState> {
        &self.map
    }

    /// Mutable handle to the buffer state map, for the render path
    /// which needs to walk every buffer and mutate per-render
    /// scratch state. *Doesn't* hand out the splits, so the
    /// "BufferId-in-splits-is-in-buffers" invariant is bounded by
    /// the size of `insert`/`remove`: render won't add or remove
    /// buffers, it just mutates their contents. Prefer the `with_*`
    /// methods at any new call site.
    pub fn as_map_mut(&mut self) -> &mut HashMap<BufferId, EditorState> {
        &mut self.map
    }

    /// Owned snapshot of every buffer id — for callers that need to
    /// mutate `self` while iterating.
    pub fn ids(&self) -> Vec<BufferId> {
        self.map.keys().copied().collect()
    }

    pub fn find_id<F>(&self, mut predicate: F) -> Option<BufferId>
    where
        F: FnMut(BufferId, &EditorState) -> bool,
    {
        self.map
            .iter()
            .find(|(id, state)| predicate(**id, state))
            .map(|(id, _)| *id)
    }

    pub fn count_where<F>(&self, mut predicate: F) -> usize
    where
        F: FnMut(BufferId, &EditorState) -> bool,
    {
        self.map
            .iter()
            .filter(|(id, state)| predicate(**id, state))
            .count()
    }

    pub fn paths(&self) -> Vec<PathBuf> {
        self.map
            .values()
            .filter_map(|state| state.buffer.file_path().map(PathBuf::from))
            .collect()
    }

    pub fn languages(&self) -> HashSet<String> {
        self.map
            .values()
            .map(|state| state.language.clone())
            .collect()
    }

    pub fn any_needs_semantic_redraw(&self) -> bool {
        self.map.values().any(|state| {
            state
                .reference_highlight_overlay
                .needs_redraw()
                .is_some_and(|remaining| remaining.is_zero())
        })
    }

    // -- splits (read) ---------------------------------------------------

    pub fn splits(&self) -> Option<&Splits> {
        self.splits.as_ref()
    }

    pub fn split_manager(&self) -> Option<&SplitManager> {
        self.splits.as_ref().map(|(m, _)| m)
    }

    pub fn split_view_states(&self) -> Option<&HashMap<LeafId, SplitViewState>> {
        self.splits.as_ref().map(|(_, vs)| vs)
    }

    pub fn has_splits(&self) -> bool {
        self.splits.is_some()
    }

    // -- splits (mut, no buffer interaction) -----------------------------
    //
    // Used alone these are safe; the borrow checker prevents any caller
    // from holding one of these alongside a `get_mut` / `insert` / etc.
    // To touch a buffer state and a split together, use one of the
    // `with_*` methods below.

    pub fn splits_mut(&mut self) -> Option<&mut Splits> {
        self.splits.as_mut()
    }

    pub fn split_manager_mut(&mut self) -> Option<&mut SplitManager> {
        self.splits.as_mut().map(|(m, _)| m)
    }

    pub fn split_view_states_mut(&mut self) -> Option<&mut HashMap<LeafId, SplitViewState>> {
        self.splits.as_mut().map(|(_, vs)| vs)
    }

    pub fn set_splits(&mut self, splits: Splits) {
        self.splits = Some(splits);
    }

    pub fn clear_splits(&mut self) {
        self.splits = None;
    }

    // -- combined mutation (closure-based) -------------------------------
    //
    // These methods own the disjoint sub-borrow internally so callers
    // can't accidentally write a stale `BufferId` into the split tree
    // (or remove a buffer the split tree still points at) — the
    // closure's lifetime is tied to a single owning borrow.

    /// Run `f` with the buffer state and **that buffer's** view state in
    /// the named split. Returns `None` if the buffer or the split is
    /// missing, or the split keeps no view state for the buffer.
    ///
    /// The view state is looked up by `buf`, not taken from whatever
    /// buffer the split has as its tab: a caller names the buffer it means,
    /// and a split whose tab is another buffer — or one showing a group,
    /// whose tab is behind it — must not have that other buffer's cursors
    /// or viewport handed over in its place.
    pub fn with_buffer_and_split<F, R>(&mut self, buf: BufferId, split: LeafId, f: F) -> Option<R>
    where
        F: FnOnce(&mut EditorState, &mut BufferViewState) -> R,
    {
        let state = self.map.get_mut(&buf)?;
        let (_, vs_map) = self.splits.as_mut()?;
        let view = vs_map.get_mut(&split)?.buffer_state_mut(buf)?;
        Some(f(state, view))
    }

    /// Run `f` with the buffer state and the full per-leaf view-state
    /// map. Used by fold/cursor operations that touch every split
    /// hosting `buf`.
    pub fn with_buffer_and_view_states<F, R>(&mut self, buf: BufferId, f: F) -> Option<R>
    where
        F: FnOnce(&mut EditorState, &mut HashMap<LeafId, SplitViewState>) -> R,
    {
        let state = self.map.get_mut(&buf)?;
        let (_, vs_map) = self.splits.as_mut()?;
        Some(f(state, vs_map))
    }

    /// Run `f` with mutable refs to the buffer map, the split
    /// manager, and the per-leaf view state map. The render path
    /// and per-frame plugin-state snapshot need all three live at
    /// once — closure scope bounds the joint borrow.
    pub fn with_all_mut<F, R>(&mut self, f: F) -> Option<R>
    where
        F: FnOnce(
            &mut HashMap<BufferId, EditorState>,
            &mut SplitManager,
            &mut HashMap<LeafId, SplitViewState>,
        ) -> R,
    {
        let buffer_map = &mut self.map;
        let (mgr, vs_map) = self.splits.as_mut()?;
        Some(f(buffer_map, mgr, vs_map))
    }
}

impl Default for WindowBuffers {
    fn default() -> Self {
        Self::new()
    }
}

impl<'a> IntoIterator for &'a WindowBuffers {
    type Item = (&'a BufferId, &'a EditorState);
    type IntoIter = std::collections::hash_map::Iter<'a, BufferId, EditorState>;
    fn into_iter(self) -> Self::IntoIter {
        self.map.iter()
    }
}

impl<'a> IntoIterator for &'a mut WindowBuffers {
    type Item = (&'a BufferId, &'a mut EditorState);
    type IntoIter = std::collections::hash_map::IterMut<'a, BufferId, EditorState>;
    fn into_iter(self) -> Self::IntoIter {
        self.map.iter_mut()
    }
}
