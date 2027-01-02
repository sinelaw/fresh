//! Plugin widgets as descriptions — the first half of C.1.
//!
//! `crates/fresh-editor/src/widgets/` is a complete widget runtime: seventeen
//! thousand lines that lay a `WidgetSpec` out, paint it into
//! `TextPropertyEntry` rows, record a `HitArea` per interactive range and a
//! `LayoutBox` arena beside it, and hit-test a click by scanning byte ranges.
//! It is the largest thing this migration has left, and goal 5 — one source of
//! geometry — is what it is in tension with.
//!
//! **What moves and what does not.** The runtime's *formatting* is domain
//! knowledge and stays: `render_hint_bar` knows what a hint row looks like,
//! `Raw` is entries the plugin wrote, a `List`'s items arrive pre-rendered.
//! What moves is layout, paint and hit — the three things the tree does. So a
//! variant's migration is usually "call the same formatter, carry its row as
//! runs" rather than a rewrite, which is why this is far less than seventeen
//! thousand lines of new code.
//!
//! **How it is checked.** Every variant here is asserted equal to
//! the runtime's text projection's own answer, over the shapes it branched
//! on — the same arrangement that made the split separators a safe swap
//! (`the_dividers_are_where_the_separators_are`). The runtime is the oracle
//! while it is still the implementation, so a variant cannot be migrated
//! wrongly without a red test, and the oracle goes when the last variant does.
//!
//! **Coverage is explicit** ([`covered`]) because a panel is either described
//! or painted, never half of each: a spec using a variant this module has no
//! arm for takes the old path whole. That is the same seam as a `Host` leaf.
//! It now answers `true` for everything but `WindowEmbed`, which is a `Host`
//! leaf by rule and never crosses.
//!
//! **Read `covered` as what it says: the adapter has an arm for this variant.**
//! It does not say the arm is native, and this doc twice used to imply more
//! than was true — first that the gate was "what remains of a boundary that has
//! closed", then that three variants still passed whole through a generic
//! adapter over the immediate-mode runtime.
//!
//! Every variant is now written out below as nodes. The generic adapter is
//! gone, and so is the text projection itself: no press is resolved by
//! matching a byte range in a row a painter produced.
//!
//! What has *not* gone is the runtime as a **formatter**. Each arm still asks
//! it what a row says — `render_dropdown` for a trigger, `render_text_input`
//! for a field, the tree's own row renderer for indent guides — because what a
//! widget's row says is domain knowledge, and rewriting it would be rewriting
//! thousands of lines to get the same cells. What moved is where the row is,
//! what a press on it means, and who owns the window it sits in.
//!
//! One call into the collector remains, and it renders a *nested spec* rather
//! than routing a widget: a markdown document view asks it for the whole
//! reflowed document the viewport windows. It is named at its arm, with what
//! blocks it. The card list's per-item call is gone — each card is
//! `node_in`'d like any other subtree, and the band it sits in is measured by
//! layout rather than counted off rows that had been formatted to find it.
//!
//! `Dropdown` and `Text` have left it (Phase 2.2): each is built from its own
//! spec, calling the runtime's *formatter* through the pure functions
//! `kinds::dropdown::{resolve, anchor_col, popup_of}`,
//! `kinds::text::{resolve, single_line, completion_popup}` and
//! `render::{text_area_geom, text_area_row}`, which the collector calls too —
//! one copy of each rule rather than two that can drift.
//!
//! **A plain text area wraps up front**, which is what let the multi-line field
//! cross: `render::text_area_geom` splits the value on `\n` and soft-wraps each
//! line to the field width into rows, so a row is a function of one byte range
//! and the field's window can format the rows it draws and no others.
//! The wrapping engine is the *markdown* path only (`wrap_styled_lines` over a
//! parsed document, with a shadow editor over the result), and that is the one
//! multi-line shape still going through the collector.

use fresh_core::api::{OverlayColorSpec, OverlayOptions, WidgetSpec};
use fresh_core::text_property::TextPropertyEntry;
use fresh_ui::{col, row, text, text_runs, Node, Run, Sizing};

use crate::app::shell_host::shell_theme::{pair, Attrs, Ink, Paint};

use super::msg::UiMsg;

/// The plugin panel surface's own colours, which every row of one starts
/// from. Other surfaces say their own — see [`Ctx::surface`].
const BASE_FG: &str = "ui.suggestion_fg";
const BASE_BG: &str = "ui.suggestion_bg";

/// The ink a plugin panel's rows start from: the default [`Ctx::surface`].
pub fn panel_surface() -> Ink {
    Ink::keys(BASE_FG, BASE_BG)
}

/// The ink a panel *mounted into a pane* starts from.
///
/// **A mounted panel is not standing on a panel.** Its rows were the text of a
/// virtual buffer, painted on the editor's own ground like every other line of
/// every other buffer — so the surface it says is the editor's, not the
/// suggestion palette the floating and dock panels sit on. Naming
/// [`panel_surface`] here would repaint the search panel in the popup's
/// background and make it look like a floating box welded to the bottom of the
/// window.
pub fn pane_surface() -> Ink {
    Ink::keys("editor.fg", "editor.bg")
}

/// Which panel a description belongs to.
///
/// The view layer's own spelling of `app::PanelSlot`, mirrored the way
/// `modal::Slot` is, so a description carries no app types.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Slot {
    Dock,
    Floating,
    /// The settings dialog's card body. Not a plugin panel — the same
    /// `WidgetSpec`s, on a different surface, whose hits become
    /// `SettingsHit`s rather than reaching a plugin's `widget_event`.
    Settings,
    /// A settings entry-edit dialog's field. The same again, one surface in:
    /// its item indices are the dialog's, not the page's.
    SettingsEntry,
    /// A panel mounted into a pane's buffer (`mountWidgetPanel`) — the
    /// review-diff sidebar, Search & Replace.
    ///
    /// **It names the pane, because that is the only thing about it that is
    /// different.** Everything in this module is slot-agnostic: a `Ctx` says
    /// where the facts go and nothing in the translation asks where the
    /// surface lives, which is what made C.5 a decision about drawing rather
    /// than about the vocabulary. What the host cannot recover without this
    /// is *which* mounted panel a hit belongs to, and a pane is one buffer.
    Pane(crate::model::event::LeafId),
    /// A section of the sidebar column (`mountSidebarSection`), by section
    /// index. The dock's case with a different slot: the same interior, the
    /// same keys layer, and hits that route to the panel the section holds.
    Sidebar(usize),
    /// The floating-overlay prompt's toolbar (`editor.setPromptToolbar`):
    /// the plugin's panel `PROMPT_TOOLBAR_PANEL_ID`, described in the card's
    /// header band. Its widgets are on the prompt's Tab ring beside the
    /// query input, and its hits and keys route to that panel.
    PromptToolbar,
}

impl Slot {
    /// Whether the surface's focusable widgets are stops on the tree's ring.
    ///
    /// A plugin panel's are: the tree's Tab walks them, and a landing is the
    /// panel's focus fact (`UiFact::WidgetFocus`). The settings dialogs' are
    /// not — there the unit of navigation is the card (or the entry dialog's
    /// row) around the control, which is the stop, and the control becomes
    /// live by the host's decision (Enter) under the edit-mode model
    /// `view/settings` still keeps. Wrapping the control too would put two
    /// stops on the ring for one card. §3.6 of the design makes the control
    /// the stop when that model goes.
    pub fn widgets_on_ring(self) -> bool {
        !matches!(self, Slot::Settings | Slot::SettingsEntry)
    }
}

/// What a panel's widgets need beyond their spec.
///
/// All of it is host state the text projection read off its own context: which
/// widget has the panel's focus, which one the pointer is on, whether the
/// focus-marker gutter is reserved. Passed down rather than looked up,
/// because a description is a pure function of what it is handed.
#[derive(Clone, Debug)]
pub struct Ctx<'a> {
    pub slot: Slot,
    /// The panel's widget instance state, by key.
    ///
    /// **Read, not written.** Some kinds are authoritative once they have
    /// rendered — a `Number`'s clamped value, a `List`'s scroll offset and
    /// selection — and the spec's field is a seed the first time only. The
    /// runtime read it out of `prev` and wrote the next value into
    /// `next_state` in the same walk; a description is a pure function of what
    /// it is handed, so it reads and the host resolves. Turning these into
    /// element state proper is C.2.
    pub states: &'a std::collections::HashMap<String, crate::widgets::WidgetInstanceState>,
    /// The panel's focused widget key, or empty.
    pub focus_key: String,
    /// Whether the panel holds the keyboard — the host's focus fact for the
    /// slot (`FloatingWidgetState::focused`; the active pane, for a
    /// pane-mounted panel). `focus_key` names the widget the panel *would*
    /// hand the keyboard to and paints the marker either way; only a panel
    /// that holds it marks that widget `autofocus`, so a blurred panel's
    /// widgets never pull the tree's focus back in.
    pub keyboard: bool,
    /// The widget key the pointer is over, if any.
    pub hovered_key: Option<String>,
    /// Whether focusable controls reserve the `▸ ` gutter.
    pub marker_gutter: bool,
    /// Which way form controls align their labels in the shared column.
    /// Panel-wide, as `marker_gutter` is; see `api::LabelAlign`.
    pub label_align: fresh_core::api::LabelAlign,
    /// The `List`/`Tree` row the pointer is over. Every row of one list
    /// shares the list's own key, so the row identity travels separately.
    pub hovered_item_key: String,
    /// The open dropdown pop-over's hovered option, as a decimal index, or
    /// empty. A pop-over's rows are not panel rows, so the runtime's own hover
    /// probe never sees them; the tree reports this one and hands it back here
    /// for the sub-render that draws the rows.
    pub hovered_popup_row: String,
    /// Row budget for auto-sized `List`/`Tree` widgets, when the host knows
    /// the surface's inner height.
    pub avail_height: Option<u32>,
    /// Whether the surface was asked to fill a height of its own — a
    /// floating panel opened with `FloatingPanelControl` `"fill"`. Only then
    /// does a column, row or frame around a filler fill too, and a table take
    /// the width it is given: in a box that hugs its content those would make
    /// the box as tall (or as wide) as its bounds instead.
    pub fill: bool,
    /// Whether the surface is as wide as its content — an anchored popup —
    /// rather than given a width (a centred panel's percentage, the dock's
    /// column). The width a description is built at is then only the most it
    /// may take, so nothing in it is split out of that: a row of blocks lays
    /// each at its own width, as a menu of two columns wants.
    pub hugs: bool,
    /// Whether this panel's scrollbars are *overlay* bars, and if so whether
    /// they are being revealed right now.
    ///
    /// `None` — a bar whenever the content overflows, which is what every
    /// panel but the dock has. `Some(shown)` — the dock's: a bar that appears
    /// while the pointer is over the column or a keyboard move just flashed
    /// it, and is gone otherwise, *even while the list holds focus*. Focus is
    /// not attention: the dock keeps the keyboard for as long as you are
    /// working in it, and a bar that stayed for all of that would be a
    /// permanent stripe down the column rather than an answer to "how far
    /// through am I".
    ///
    /// It is a fact rather than a policy because neither half is the tree's
    /// to know: the flash is a deadline the plugin arms through
    /// `WidgetEffects::flash_scrollbar` and the editor ticks, and the hover
    /// is a memo the dock's own column reports.
    pub scrollbar_reveal: Option<bool>,
    /// The ink every row on this panel starts from.
    ///
    /// **A widget does not know what it is sitting on.** The same
    /// `WidgetSpec` is a row of a plugin's dock panel, a floating panel, and
    /// a settings card — three surfaces with three backgrounds — and the
    /// runtime painted entries whose `bg` was simply *unset*, so whatever the
    /// painter had already put in the cell showed through. A description has
    /// no "already": every run carries both halves, so the surface has to be
    /// said rather than inherited. This is where it is said.
    pub surface: Ink,
    /// The live theme and grammars a `markdown: true` `Text` renders through.
    ///
    /// **Host resources, and the only ones a described widget still needs.**
    /// The markdown document view is the one arm that calls the collector
    /// (see the `WidgetSpec::Text` markdown arm below), and the collector
    /// takes this pair to style headings and highlight fences. Handed `None`
    /// it does not fail — it renders the *source* as plain wrapped lines,
    /// which is the deliberate fallback for unit tests and plugin-less hosts
    /// — so omitting it here is silent, and it was: every described panel
    /// showed its markdown with the `##` and `**` still in it.
    ///
    /// `None` where there is genuinely no theme to render through: the unit
    /// tests, and `Ctx::plain`.
    pub markdown: Option<crate::widgets::MarkdownCtx<'a>>,
    /// How far each keyed rows widget is panned sideways, in display columns.
    ///
    /// The runtime's fold, read here for the same reason `states` is: the rows
    /// are fitted to the panel's width before the description sees them, so
    /// the pan has to be applied where they are fitted. Empty for a surface
    /// with no plugin panel behind it (`Ctx::plain`).
    pub h_pan: &'a std::collections::HashMap<String, i32>,
    /// See `panel::Interior::reveal`.
    pub reveal: std::rc::Rc<fresh_ui::behavior::anchor::Anchor>,
    /// The panel's memoised tree projections. See [`Projections`].
    pub projections: &'a Projections,
}

/// **A plugin `Tree`'s visible projection, derived by its owner and kept
/// until its inputs change.**
///
/// Which nodes are on screen is `collect_visible_tree_indices` over the whole
/// node array and the resolved expansion — O(nodes) — and it was walked on
/// every frame whether or not anything had moved. The inputs are the tree's
/// two collections, which are shared storage (`api::Collection`) that a
/// mutation replaces, and its expanded set: so the projection is cached per
/// tree key against the collections' identity and the set's contents, and a
/// frame whose tree did not change gets back the same `Rc` it got last time.
/// That identity is what lets the tree's subtree memo (`memo_rows`) skip the
/// whole rebuild too.
///
/// One per mounted panel, held by the editor across frames the way
/// `Interior::reveal` is. A surface with no panel behind it gets
/// [`no_projections`], which keeps nothing.
#[derive(Default)]
pub struct Projections {
    keep: bool,
    trees: std::cell::RefCell<std::collections::HashMap<String, Projection>>,
    /// Each `Scroll`'s window handle, by the scroll's key: kept across
    /// frames for the same reason, since an anchor binds to its element
    /// when mounted. See [`Projections::scroll_window`].
    scrolls: std::cell::RefCell<std::collections::HashMap<String, std::rc::Rc<ScrollWindow>>>,
}

/// A `Scroll`'s handle on its window, and the focused key it last brought
/// into view.
#[derive(Default)]
pub struct ScrollWindow {
    pub anchor: std::rc::Rc<fresh_ui::behavior::anchor::Anchor>,
    pub followed: std::cell::RefCell<String>,
}

/// The widget keyed `key` in `spec`, itself or a descendant.
fn keyed_spec<'s>(spec: &'s WidgetSpec, key: &str) -> Option<&'s WidgetSpec> {
    if spec.key() == Some(key) {
        return Some(spec);
    }
    spec.children().find_map(|c| keyed_spec(c, key))
}

impl std::fmt::Debug for Projections {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Projections")
            .field("keep", &self.keep)
            .field("trees", &self.trees.borrow().len())
            .finish()
    }
}

struct Projection {
    nodes: fresh_core::api::Collection<fresh_core::api::TreeNode>,
    keys: fresh_core::api::Collection<String>,
    expanded: std::rc::Rc<std::collections::HashSet<String>>,
    visible: std::rc::Rc<Vec<usize>>,
}

impl Projections {
    /// A cache that keeps what it computes, for one panel.
    pub fn kept() -> Self {
        Projections {
            keep: true,
            ..Default::default()
        }
    }

    /// The window handle of the `Scroll` keyed `key` (unkeyed: `""`), the
    /// same one each frame while the panel is mounted. A surface that keeps
    /// nothing gets a new one, and its scroll windows do not follow focus.
    pub fn scroll_window(&self, key: &str) -> std::rc::Rc<ScrollWindow> {
        if !self.keep {
            return std::rc::Rc::new(ScrollWindow::default());
        }
        self.scrolls
            .borrow_mut()
            .entry(key.to_string())
            .or_default()
            .clone()
    }

    /// Drop the projections of trees `spec` no longer has. A tree leaves a
    /// panel only by a new spec, so this runs there; without it a panel
    /// that renames or removes a tree keeps the old one's arrays alive for
    /// as long as it is mounted.
    pub fn retain_trees_of(&self, spec: &WidgetSpec) {
        fn keys(spec: &WidgetSpec, out: &mut std::collections::HashSet<String>) {
            if let WidgetSpec::Tree { key: Some(k), .. } = spec {
                out.insert(k.clone());
            }
            for c in spec.children() {
                keys(c, out);
            }
        }
        let mut live = std::collections::HashSet::new();
        keys(spec, &mut live);
        self.trees.borrow_mut().retain(|k, _| live.contains(k));
    }

    /// The visible node indices of the tree keyed `tree_key`, and the
    /// expanded set they were projected through: the cached pair when its
    /// collections and expansion are the ones they were computed from, a
    /// fresh walk otherwise. Both come back as the *same* `Rc`s while nothing
    /// changed, which is what a memo downstream compares.
    fn visible(
        &self,
        tree_key: &str,
        nodes: &fresh_core::api::Collection<fresh_core::api::TreeNode>,
        keys: &fresh_core::api::Collection<String>,
        expanded: std::collections::HashSet<String>,
    ) -> (
        std::rc::Rc<Vec<usize>>,
        std::rc::Rc<std::collections::HashSet<String>>,
    ) {
        let keep = self.keep && !tree_key.is_empty();
        if keep {
            if let Some(p) = self.trees.borrow().get(tree_key) {
                if std::sync::Arc::ptr_eq(&p.nodes, nodes)
                    && std::sync::Arc::ptr_eq(&p.keys, keys)
                    && *p.expanded == expanded
                {
                    return (p.visible.clone(), p.expanded.clone());
                }
            }
        }
        collection_stats::note_projection();
        let visible = std::rc::Rc::new(crate::widgets::collect_visible_tree_indices(
            nodes, keys, &expanded,
        ));
        let expanded = std::rc::Rc::new(expanded);
        if keep {
            self.trees.borrow_mut().insert(
                tree_key.to_string(),
                Projection {
                    nodes: nodes.clone(),
                    keys: keys.clone(),
                    expanded: expanded.clone(),
                    visible: visible.clone(),
                },
            );
        }
        (visible, expanded)
    }
}

/// The projection cache for a surface with no panel behind it: it computes
/// and keeps nothing, so nothing outlives the frame that asked.
pub fn no_projections() -> &'static Projections {
    thread_local! {
        static NONE: &'static Projections = Box::leak(Box::default());
    }
    NONE.with(|p| *p)
}

/// A shared handle compared by identity, for a memo's props.
///
/// Two frames that describe the same collection hold the same allocation —
/// a mutation is what makes a new one — so identity *is* "unchanged", and it
/// costs a pointer compare where equality would walk every item.
struct Same<T>(T);

impl<T> PartialEq for Same<std::sync::Arc<T>> {
    fn eq(&self, other: &Self) -> bool {
        std::sync::Arc::ptr_eq(&self.0, &other.0)
    }
}

impl<T> PartialEq for Same<std::rc::Rc<T>> {
    fn eq(&self, other: &Self) -> bool {
        std::rc::Rc::ptr_eq(&self.0, &other.0)
    }
}

/// What a plugin collection costs per frame, counted for the tests that pin
/// it: tree projections walked, and rows built by the `List` and `Tree`
/// arms' row builders.
///
/// Thread-local and debug-only, like `geometry::stats`: the editor renders
/// on one thread, tests run one editor per thread, and the release build
/// pays nothing.
pub mod collection_stats {
    #[cfg(debug_assertions)]
    use std::cell::Cell;

    #[cfg(debug_assertions)]
    thread_local! {
        static PROJECTIONS: Cell<u32> = const { Cell::new(0) };
        static ROWS: Cell<u32> = const { Cell::new(0) };
    }

    /// The counts since the last [`take`].
    #[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
    pub struct Counts {
        /// `collect_visible_tree_indices` walks.
        pub projections: u32,
        /// Calls into a plugin `List`'s or `Tree`'s row builder.
        pub rows: u32,
    }

    #[inline]
    pub(super) fn note_projection() {
        #[cfg(debug_assertions)]
        PROJECTIONS.with(|c| c.set(c.get().saturating_add(1)));
    }

    #[inline]
    pub(super) fn note_row() {
        #[cfg(debug_assertions)]
        ROWS.with(|c| c.set(c.get().saturating_add(1)));
    }

    /// The counts since the last call, which resets them.
    #[cfg(debug_assertions)]
    pub fn take() -> Counts {
        Counts {
            projections: PROJECTIONS.with(|c| c.replace(0)),
            rows: ROWS.with(|c| c.replace(0)),
        }
    }
}

/// The empty instance-state map, for a spec with no host state behind it.
///
/// A settings field or a one-off `Text` is *stateless*: the caller hands the
/// whole value down every frame and nothing is authoritative but the spec. The
/// map is what the stateful kinds read, and there is nothing to read.
pub fn no_state() -> &'static std::collections::HashMap<String, crate::widgets::WidgetInstanceState>
{
    use std::sync::OnceLock;
    static EMPTY: OnceLock<std::collections::HashMap<String, crate::widgets::WidgetInstanceState>> =
        OnceLock::new();
    EMPTY.get_or_init(Default::default)
}

/// The empty pan map, for a surface with no plugin panel behind it.
pub fn no_pan() -> &'static std::collections::HashMap<String, i32> {
    use std::sync::OnceLock;
    static EMPTY: OnceLock<std::collections::HashMap<String, i32>> = OnceLock::new();
    EMPTY.get_or_init(Default::default)
}

impl Ctx<'static> {
    /// A context for a spec that carries all of its own state: no instance
    /// map, no focus key, no hover, no gutter, no row budget.
    pub fn plain(slot: Slot) -> Self {
        Ctx {
            slot,
            states: no_state(),
            focus_key: String::new(),
            keyboard: false,

            hovered_key: None,
            marker_gutter: false,
            label_align: Default::default(),
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
            reveal: fresh_ui::behavior::anchor::Anchor::new(),
            avail_height: None,
            fill: false,
            hugs: false,
            scrollbar_reveal: None,
            surface: panel_surface(),
            markdown: None,
            h_pan: no_pan(),
            projections: no_projections(),
        }
    }
}

impl Ctx<'_> {
    fn is_focused(&self, key: Option<&str>) -> bool {
        key.is_some_and(|k| !k.is_empty() && k == self.focus_key)
    }

    fn is_hovered(&self, key: Option<&str>) -> bool {
        match (key, self.hovered_key.as_deref()) {
            (Some(k), Some(h)) => !k.is_empty() && k == h,
            _ => false,
        }
    }
}

/// The editor's one pair of scrollbar colours.
///
/// **A bar with no name of its own is a solid stripe.** The fold writes the
/// thumb in the item's foreground and the track in its background, both as
/// the cell's ground — so a bar that inherits the ambient ink inherits a
/// foreground and a background that were chosen for *text*, and the two come
/// out the same colour with no thumb to see. Named here for the same reason
/// the overlay prompt's list names it: it is the editor's one scrollbar,
/// wherever it appears.
fn bar_ink() -> String {
    pair("ui.scrollbar_thumb_fg", "ui.scrollbar_track_fg")
}

/// The colour of the bar down a focused picture's side
/// (`WidgetSpec::Image`): the accent the dialogs' keys and checks wear.
const IMAGE_FOCUS_BAR: &str = crate::widgets::render::KEY_HELP_KEY_FG;

/// Whether every node of this spec is a variant this module describes.
///
/// A panel is described or painted, never half of each — a `Row` of migrated
/// children with one unmigrated child among them has nothing sensible to be.
/// So the whole tree is asked, and the answer gates the panel.
///
/// **The one no left is `WindowEmbed`**, which is a real editor window inside
/// a panel: cells, like every other `Host`, and G's rule says it never
/// migrates. Everything else crossed — see the arms below for what each one
/// needed, and `every_variant_but_the_host_leaf_is_covered` for the list.
/// The element key for a stateful widget, from the spec's own key.
///
/// **Identity is declared, not positional.** A `List`, `Tree` or scrolling
/// `Text` is the only thing in a panel's subtree that owns element state — a
/// scroll offset, a hover, a reveal — and reconciliation matched them by
/// position among their siblings and by component *type*. Two consequences,
/// both live before this: a plugin re-emitting its spec with one extra sibling
/// above a list shifted every following node and **remounted** it, silently
/// resetting its scroll; and two different lists at the same position updated
/// in place, so one inherited the other's offset. Plugins rebuild their spec
/// trees freely and nothing stopped either.
///
/// A widget with no key of its own stays positional, because there is nothing
/// stable to name it by — that is the plugin's choice to make, and a synthetic
/// index would only move the same bug behind a name that looks deliberate.
fn state_key(key: &Option<String>) -> Option<fresh_ui::Key> {
    key.as_deref()
        .filter(|k| !k.is_empty())
        .map(|k| fresh_ui::Key::Str(k.into()))
}

/// The same, for a node built where only the spec is in hand.
fn spec_state_key(spec: &WidgetSpec) -> Option<fresh_ui::Key> {
    match spec {
        WidgetSpec::Text { key, .. }
        | WidgetSpec::List { key, .. }
        | WidgetSpec::Tree { key, .. }
        | WidgetSpec::Scroll { key, .. } => state_key(key),
        _ => None,
    }
}

/// **A tree drawn as a table** (`Tree::columns`, `TreeNode::cells`).
///
/// A cell row is three pieces side by side: its prefix (indent, disclosure
/// glyph, checkbox — `lead` cells, the same on every cell row), its cells laid
/// on `layout`, and a button column as wide as the widest row's button
/// (`action`). The cells are text nodes, each cut at its column's end
/// (`fresh_ui::Elide`), and `layout` is fresh-ui's `Columns`: every row and
/// the header fit the same natural widths to the same room, so the columns
/// line up down the whole table without anything measuring a width. The list
/// keeps its scrollbar's column whatever the bar is doing, which is what lets
/// the header — above the list — give its titles the same room.
#[derive(Clone)]
struct TreeTable {
    columns: std::rc::Rc<Vec<fresh_core::api::TableColumn>>,
    layout: std::rc::Rc<fresh_ui::Columns>,
    /// Indent, disclosure and checkbox cells before a cell row's first cell.
    lead: u16,
    /// Cells after the cells: the widest row button, its gap included.
    action: u16,
}

impl TreeTable {
    fn of(
        columns: &[fresh_core::api::TableColumn],
        nodes: &[fresh_core::api::TreeNode],
        indent: u32,
        checkable: bool,
    ) -> Option<TreeTable> {
        use crate::widgets::kinds::table;
        if columns.is_empty() {
            return None;
        }
        let rows = nodes.iter().filter(|n| !n.cells.is_empty());
        let natural = table::natural_widths(columns, rows.clone().map(|n| n.cells.as_slice()));
        // Cell rows share a depth in every table there is; the first one's
        // stands for all, so the columns line up down the whole table.
        let first = rows.clone().next();
        let depth = first.map(|n| n.depth).unwrap_or(0);
        let checkbox = match checkable && first.is_some_and(|n| n.checked.is_some()) {
            true => 4,
            false => 0,
        };
        let action = rows
            .map(crate::widgets::render::tree_row_action_cols)
            .max()
            .unwrap_or(0);
        Some(TreeTable {
            columns: std::rc::Rc::new(columns.to_vec()),
            layout: std::rc::Rc::new(fresh_ui::Columns::new(natural, table::MIN_COL)),
            lead: (depth * indent + 2 + checkbox).min(u16::MAX as u32) as u16,
            action: action.min(u16::MAX as usize) as u16,
        })
    }

    /// The row of `cells` on the table's columns.
    fn cells(&self, cells: &[fresh_core::api::TableCell], surface: &Ink) -> Node<UiMsg> {
        row()
            .h(Sizing::Cells(1))
            .gap(crate::widgets::kinds::table::GAP)
            .columns(self.layout.clone())
            .children(self.columns.iter().enumerate().map(|(i, c)| {
                let cell = cells.get(i);
                table_cell(
                    cell.map(|c| c.text.as_str()).unwrap_or(""),
                    cell.and_then(|c| c.style.as_ref()),
                    c.elide,
                    surface,
                )
            }))
    }

    /// The header: each title over its column, the prefix, button and
    /// scrollbar columns left blank so the titles get the room the cells do.
    fn header(&self, surface: &Ink) -> Node<UiMsg> {
        let ink = fresh_core::api::OverlayOptions {
            fg: Some(fresh_core::api::OverlayColorSpec::theme_key(
                "ui.menu_disabled_fg",
            )),
            bold: true,
            ..Default::default()
        };
        let titles =
            row()
                .h(Sizing::Cells(1))
                .gap(crate::widgets::kinds::table::GAP)
                .columns(self.layout.clone())
                .children(self.columns.iter().map(|c| {
                    table_cell(&c.title, Some(&ink), fresh_core::api::Elide::Tail, surface)
                }))
                .w(Sizing::Flex(1));
        row().h(Sizing::Cells(1)).children([
            row().w(Sizing::Cells(self.lead)),
            titles,
            row().w(Sizing::Cells(self.action + PANEL_BAR_COLS)),
        ])
    }
}

/// One cell of a table: its text in its style, cut at the end its column
/// names when the column is narrower than it.
fn table_cell(
    text: &str,
    style: Option<&fresh_core::api::OverlayOptions>,
    keep: fresh_core::api::Elide,
    surface: &Ink,
) -> Node<UiMsg> {
    let mut e = TextPropertyEntry::text(text);
    if let Some(style) = style {
        e.inline_overlays
            .push(fresh_core::text_property::InlineOverlay {
                start: 0,
                end: text.len(),
                style: style.clone(),
                properties: Default::default(),
                unit: fresh_core::text_property::OffsetUnit::Byte,
            });
    }
    let keep = match keep {
        fresh_core::api::Elide::None => fresh_ui::Elide::None,
        fresh_core::api::Elide::Tail => fresh_ui::Elide::Tail,
        fresh_core::api::Elide::Head => fresh_ui::Elide::Head,
    };
    text_runs(entry_runs(&e, &[], surface).into_iter().map(|(_, r)| r))
        .elide(keep)
        .h(Sizing::Cells(1))
}

/// The bytes `range` of `entry`, with the overlays that fall in it rebased
/// onto the slice (clipped to it).
fn slice_entry(entry: &TextPropertyEntry, range: std::ops::Range<usize>) -> TextPropertyEntry {
    let mut e = TextPropertyEntry::text(&entry.text[range.clone()]);
    e.inline_overlays = entry
        .inline_overlays
        .iter()
        .filter(|o| o.start < range.end && o.end > range.start)
        .map(|o| {
            let mut o = o.clone();
            o.start = o.start.max(range.start) - range.start;
            o.end = o.end.min(range.end) - range.start;
            o
        })
        .collect();
    e
}

/// One cell row of a [`TreeTable`]: the row's prefix (the tree row rendered
/// without a body — indent, disclosure glyph, checkbox, with their hits), its
/// cells on the table's columns, and its button in a column as wide as the
/// widest row's. The row-wide `select` is the cells' and the padding's; the
/// narrower targets keep the bytes they name, as on any tree row.
fn table_row(
    t: &TreeTable,
    r: &crate::widgets::render::RenderedTreeRow,
    hits: &[((usize, usize), crate::widgets::WidgetEvent)],
    cells: &[fresh_core::api::TableCell],
    slot: Slot,
    surface: &Ink,
) -> Node<UiMsg> {
    let end = r.entry.text.len();
    let split = r.body_start.min(end);
    let select = hits
        .iter()
        .rev()
        .find(|(_, h)| h.row_target)
        .map(|(_, h)| h.clone());
    // The narrow hits that fall in `lo..hi`, rebased to a piece that starts at
    // `lo` and is shifted right by `shift`.
    let within = |lo: usize, hi: usize, shift: usize| {
        hits.iter()
            .filter(|(_, h)| !h.row_target)
            .filter_map(|((a, b), h)| {
                let (a, b) = ((*a).max(lo), (*b).min(hi));
                (a < b).then(|| ((a - lo + shift, b - lo + shift), h.clone()))
            })
            .collect::<Vec<_>>()
    };
    let with_select = |mut hs: Vec<_>, len: usize| {
        if let Some(h) = &select {
            hs.push(((0, len), h.clone()));
        }
        hs
    };
    let head = slice_entry(&r.entry, 0..split);
    let head_hits = with_select(within(0, split, 0), split);
    let head = row_pieces(
        &head,
        slot,
        surface,
        &head_hits,
        None,
        Fill::ToRowEnd,
        false,
    )
    .w(Sizing::Cells(t.lead));
    let body = t.cells(cells, surface);
    let body = match &select {
        Some(h) => hit_node(body, slot, h.clone(), 0),
        None => body,
    }
    .w(Sizing::Flex(1));
    let mut kids = vec![head, body];
    if t.action > 0 {
        let own = slice_entry(&r.entry, split..end);
        let pad = t
            .action
            .saturating_sub(crate::primitives::display_width::str_width(&own.text) as u16)
            as usize;
        let mut tail = TextPropertyEntry::text(format!("{}{}", " ".repeat(pad), own.text));
        tail.inline_overlays = own
            .inline_overlays
            .iter()
            .map(|o| {
                let mut o = o.clone();
                o.start += pad;
                o.end += pad;
                o
            })
            .collect();
        let tail_hits = with_select(within(split, end, pad), tail.text.len());
        kids.push(
            row_pieces(
                &tail,
                slot,
                surface,
                &tail_hits,
                None,
                Fill::ToRowEnd,
                false,
            )
            .w(Sizing::Cells(t.action)),
        );
    }
    row().h(Sizing::Cells(1)).children(kids)
}

/// Whether `spec` asks for a share of its row's width (`width_pct`).
fn declares_share(spec: &WidgetSpec) -> bool {
    matches!(
        spec,
        WidgetSpec::LabeledSection {
            width_pct: Some(_),
            ..
        }
    )
}

/// Whether `spec`, in a row, takes the width the row's other children leave:
/// a single-line field or a button that asked to fill its container
/// (`full_width`: a button's share of the row, as its option says), or a
/// label that wraps or elides — it wraps, or is cut, at what is left of the
/// row after the pieces beside it (an indent, a bullet, the controls after
/// a title), not at the whole row.
fn fills_row(spec: &WidgetSpec) -> bool {
    matches!(spec, WidgetSpec::Text { rows, full_width: true, .. } if *rows <= 1)
        || matches!(
            spec,
            WidgetSpec::Button {
                full_width: true,
                ..
            }
        )
        || matches!(spec, WidgetSpec::Label { wrap: true, .. })
        || matches!(spec, WidgetSpec::Label { elide, .. } if *elide != fresh_core::api::Elide::None)
}

/// Apply [`state_key`]'s answer, if there is one.
fn keyed(node: Node<UiMsg>, key: Option<fresh_ui::Key>) -> Node<UiMsg> {
    match key {
        Some(k) => node.key(k),
        None => node,
    }
}

/// Whether `n` takes the rows its container leaves (`Sizing::Flex` down) —
/// an auto-sized list or tree, or a box around one. A container that hugs
/// its content has no leftover to give such a child, so a frame or a row
/// holding one fills too, and the height reaches it.
fn fills_down(n: &Node<UiMsg>) -> bool {
    matches!(n.h, Sizing::Flex(_))
}

/// **A tree's `visibleRows` is a window, not a height** — and a list's is a
/// height.
///
/// The two kinds differ, in the runtime, in a way nothing in the vocabulary
/// says out loud: `kinds/list.rs` pads its output to the advertised row count
/// ("so the List occupies its full `visible_rows`"), while `kinds/tree.rs`
/// emits at most that many and stops. A plugin can and does depend on the
/// difference — the orchestrator pads the gap *below* its dock tree with blank
/// rows so its hint bar lands on the dock's last two, and its comment says
/// why: "The host tree renders only its actual content rows (it does not pad
/// itself out to `visibleRows`)".
///
/// Giving both a fixed height made the dock's column taller than the dock by
/// exactly the padding, which pushed the hint bar off the bottom and hung four
/// e2e tests waiting for it. So a tree is as tall as its content, capped.
fn tree_rows(content: u32, visible: u32) -> u16 {
    content.min(visible).min(u16::MAX as u32) as u16
}

/// The column a panel's scrollbar floats in.
///
/// A revealed bar takes no gutter: it is painted over its window's last
/// column, deliberately, so a bar that comes and goes does not reflow the row
/// under the pointer. That is right wherever the row's last cell is padding —
/// which is every row a plugin builds to the panel's width, and why the rows
/// are built to that width at all. Reserving the column instead takes one
/// from every row, and a row that no longer fits the panel it was built for
/// is a worse thing than a bar over a blank cell.
///
/// It is wrong for one cell only: the action button the *host* draws at a
/// row's edge, which is chrome and cannot be padding. So a row carrying one
/// is built a column short — and nothing else changes.
const PANEL_BAR_COLS: u16 = 1;

/// The width to build one tree row at: the panel's, less the column a
/// floating bar would cut its button in half in.
fn tree_row_width(panel: u16, node: &fresh_core::api::TreeNode) -> u16 {
    match node.action.is_some() {
        true => panel.saturating_sub(PANEL_BAR_COLS),
        false => panel,
    }
}

/// How many rows a pane-mounted panel's `spec` draws laid out at `width`
/// (its widgets' state as `states` holds it), at least one: what a pane as
/// tall as its panel takes — a buffer group's fixed pane
/// (`Editor::fit_fixed_panels`), whose row of controls may wrap onto a
/// second line where the pane is narrow.
pub fn panel_rows(
    spec: &WidgetSpec,
    width: u16,
    states: &std::collections::HashMap<String, crate::widgets::WidgetInstanceState>,
) -> u16 {
    // Room enough below for any toolbar or footer to lay out in full.
    const ROOM: u16 = 256;
    let cx = Ctx {
        slot: Slot::Floating,
        states,
        h_pan: no_pan(),
        projections: no_projections(),
        focus_key: String::new(),
        keyboard: false,
        hovered_key: None,
        marker_gutter: false,
        label_align: Default::default(),
        hovered_item_key: String::new(),
        hovered_popup_row: String::new(),
        reveal: fresh_ui::behavior::anchor::Anchor::new(),
        avail_height: None,
        fill: false,
        hugs: false,
        scrollbar_reveal: None,
        surface: pane_surface(),
        markdown: None,
    };
    let mut ui: fresh_ui::Ui<UiMsg> = fresh_ui::Ui::new();
    ui.frame(
        node(spec, width.max(1), &cx),
        fresh_ui::Size::new(width.max(1), ROOM),
    );
    // The bottom of what it draws: its text, rules and boxes, not the ground
    // a row is laid on.
    let bottom = ui
        .spec()
        .in_flow()
        .iter()
        .filter_map(|item| {
            let r = item.rect;
            let h = match &item.draw {
                fresh_ui::Draw::Lines(lines) => lines.len().min(r.h as usize) as i32,
                fresh_ui::Draw::Rule(_) | fresh_ui::Draw::Border(_) => r.h as i32,
                _ => return None,
            };
            (h > 0).then_some(r.y + h)
        })
        .max()
        .unwrap_or(1);
    bottom.clamp(1, ROOM as i32) as u16
}

/// The description for a covered spec.
///
/// `width` is the panel's inner content width, which some variants still
/// take as a number before layout can run — a row's child allocation, a
/// card's column, a full-width button's fill, the runtime's row padding.
/// Passing it in rather than reading it back is the rule §4.4 states — this
/// is *content* resolved from a known extent, not geometry recorded from a
/// paint. A `Divider` used to be the first name on that list and is not on
/// it any more: it is a ground the backend tiles (`Node::rule`), sized by
/// layout, and needs no number at all. Every remaining reader of `width` is
/// the same kind of thing and retires the same way.
pub fn node(spec: &WidgetSpec, width: u16, cx: &Ctx<'_>) -> Node<UiMsg> {
    // A spec with no container above it is laid into a column: that is what
    // the panel body and the settings field are, and what the runtime's own
    // collector assumes when it walks a bare spec.
    node_in(spec, width, cx, Site::ROOT)
}

/// Which way the container above a node runs.
///
/// **Only a flexible spacer needs this, and it needs it absolutely.**
/// `Node::flex` sets *both* axes, and on a container's cross axis
/// `Sizing::Flex` means "fill the extent" — so a `flexSpacer()` inside a row
/// asked that row to be as tall as everything left in the column above it. One
/// of those in the New-Workspace form's tab row made the row twenty-six cells
/// tall, and every field under it was laid out at zero height against the
/// panel's bottom edge. A spacer flexes along the axis it sits on; nothing
/// else in the adapter cares which that is.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Axis {
    Across,
    Down,
}

/// Where in the panel a node is being laid: the axis of the container above
/// it, how far left of it a floating overlay row starts, and whether it is
/// inside the card a card list has selected.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
struct Site {
    axis: Axis,
    /// **The columns of chrome an overlay row re-adds.**
    ///
    /// A focused field's completion popup is emitted as *overlay rows* whose
    /// glyphs are `panel_width + 4` wide — "re-add section chrome", in
    /// `emit_completion_overlays`' own words — because the runtime draws every
    /// row of a panel as one flat, full-width entry and a `LabeledSection`'s
    /// `│ … │` is part of that text. The tree draws the section as a *box*
    /// instead, so its child starts two columns in, and an overlay hung off
    /// that child landed two columns right of the frame it is drawn to line up
    /// with. This is that offset, stated by the node that creates it.
    escape: u16,
    /// **This subtree is the selected card of a card list.**
    ///
    /// A card's box reads it to frame itself in heavy glyphs rather than
    /// rounded ones — the marker `render::mark_list_card_selected` used to
    /// apply by rewriting the cells it had already drawn. It rides here
    /// because it is a fact about *where* a node is (inside the item the
    /// owner picked) rather than about the spec, which is identical selected
    /// or not; the other half of the marker, the weight, is on
    /// [`Ctx::surface`], which every arm already reads.
    ///
    /// It propagates through containers, so a box nested inside a selected
    /// card is heavy too — which is what swapping every box glyph in the
    /// card's rows amounted to.
    card_selected: bool,
    /// **This subtree is a selected card the list marks with its band.**
    ///
    /// A card with no box of its own wears the selection ground (see the
    /// card list arm). A label whose role only dims its text — a note, a
    /// count, a heading — is drawn in the theme's disabled grey, which all
    /// but vanishes on that ground; on the band it takes the band's own
    /// ink instead, as a plain list's selected row does. A role that says
    /// something (a warning, an error, a key) keeps its colour.
    card_banded: bool,
}

impl Site {
    const ROOT: Site = Site {
        axis: Axis::Down,
        escape: 0,
        card_selected: false,
        card_banded: false,
    };
    fn across(self) -> Site {
        Site {
            axis: Axis::Across,
            ..self
        }
    }
    fn down(self) -> Site {
        Site {
            axis: Axis::Down,
            ..self
        }
    }
    /// Inside the selected card of a card list, or not — see
    /// [`Site::card_selected`].
    fn on_selected_card(self, selected: bool) -> Site {
        Site {
            card_selected: selected,
            ..self
        }
    }
    /// Inside a selected card that wears the band, or not — see
    /// [`Site::card_banded`].
    fn on_banded_card(self, banded: bool) -> Site {
        Site {
            card_banded: banded,
            ..self
        }
    }
}

/// The ground a row's own runs are built from, for each state the list reports.
///
/// **It has to agree with `row_theme` cell for cell.** The theme names the row
/// node, which fills the row; the builder's runs then paint over that fill, and
/// every run built from an editor `TextPropertyEntry` carries *both* halves —
/// a description has no "already" for a fill to show through. Built from the
/// plain ground while the theme filled a selection colour, a selected row came
/// out highlighted only in the gaps between its glyphs. That is what the
/// orchestrator dock's active session looked like: a band on the padding after
/// the name and nowhere else.
/// The whole-entry style a `Row`'s leading child would have tinted its merged
/// line with, if there is one.
///
/// **A Row of inline pieces is one line, and its ground is its leading
/// child's.** The runtime collapses such a row into a single
/// `TextPropertyEntry` (`assemble_inline_row`), and `merge_inline` keeps the
/// *first* piece's whole-entry `style` while dropping every later one's — so a
/// plugin tints the whole strip by putting the style on the first child and
/// says so out loud: "a Row's inline collapse keeps the leading child's entry
/// style for the merged line ... `base` tints the title, the spacer, and the
/// button alike" (`orchestrator.ts`, `dockTitleRow`).
///
/// Laid as separate nodes, that tint stopped where the first child's text
/// stopped: the dock's title bar was a band the width of the word
/// "Orchestrator" with the rest of the row on the editor's ground.
fn leading_row_style(children: &[WidgetSpec]) -> Option<&fresh_core::api::OverlayOptions> {
    match children.first()? {
        WidgetSpec::Raw { entries, .. } => entries.first()?.style.as_ref(),
        _ => None,
    }
}

/// The selection and expansion a controlled `Tree` actually has.
///
/// **The spec's `selected_index` and `expanded_keys` are seeds, not the live
/// values**, and the described arms were reading them as though they were.
/// `WidgetInstanceState::Tree` says so in as many words — it becomes
/// authoritative once a handler decides one, "so the host can mutate it via
/// `WidgetCommand::SelectMove` without racing the plugin's spec round-trip" —
/// and the collector obeys it (`kinds::tree::resolve`).
///
/// Reading the spec makes the stale copy the input, and the host's own
/// mutations then paint nothing: Search & Replace moves its match cursor with
/// `SetSelectedIndex`, which writes the instance state and never touches the
/// spec, so `Ctrl+Alt+→` moved the match and the highlight stayed on the row
/// it started on.
///
/// Expansion split the same way: a disclosure click, →/← and
/// `SetExpandedKeys` write only the instance state, so a tree drawn from the
/// spec's `expanded_keys` kept its old shape while its keys walked the new
/// one — the Markdown table of contents, which answers `expand` with
/// `SetExpandedKeys` alone, did not fold until something re-sent its spec.
///
/// This is `kinds::tree::resolve_seeded`, the one resolver every handler
/// reads through, called with the spec's fields because a description holds
/// those rather than the spec node. A `List`'s arms call
/// `kinds::list::resolve` directly, because that one also clamps — there is
/// nothing left in this codebase that sanitises a stored list index, so
/// every reader has to.
fn live_tree(
    cx: &Ctx<'_>,
    key: &Option<String>,
    selected_seed: i32,
    expanded_seed: &[String],
) -> crate::widgets::kinds::tree::Resolved {
    crate::widgets::kinds::tree::resolve_seeded(
        selected_seed,
        expanded_seed,
        key.as_deref().unwrap_or_default(),
        cx.states,
    )
}

/// The selection a controlled `List` actually has — [`live_tree`]'s
/// sibling, through the kind's own resolver so the clamp is the same one
/// the painter and every handler apply.
fn live_list_selection(cx: &Ctx<'_>, key: &Option<String>, seed: i32, total: usize) -> i32 {
    crate::widgets::kinds::list::resolve(total as u32, seed, key.as_deref(), cx.states).selected
}

/// What a plain plugin `List` reads to describe itself — every input of
/// [`list_rows`], so the memo around it is sound.
#[derive(PartialEq)]
struct ListRows {
    items: Same<fresh_core::api::Collection<TextPropertyEntry>>,
    keys: Same<fresh_core::api::Collection<String>>,
    sel: i32,
    key: Option<String>,
    slot: Slot,
    surface: Ink,
    reveal: Option<bool>,
}

/// A plain plugin `List`, from its props alone.
fn list_rows(p: &ListRows) -> Node<UiMsg> {
    use std::rc::Rc;
    let n = p.items.0.len();
    // Handles on the panel's storage: the row builder reads item `i` out of
    // the owner's collection when layout asks for it.
    let rows = p.items.0.clone();
    let keys = p.keys.0.clone();
    let list_key = p.key.clone().unwrap_or_default();
    let slot = p.slot;
    let sel = p.sel;
    let hit_keys = keys.clone();
    let list = fresh_ui::List::windowed_stateful(
        n,
        {
            let keys = keys.clone();
            move |i| fresh_ui::Key::Str(keys[i].clone().into())
        },
        {
            let rows = rows.clone();
            let surface = p.surface.clone();
            move |i, st| {
                collection_stats::note_row();
                entry_row_given(&rows[i], &row_surface(st, &surface))
            }
        },
    )
    // The panel's focus is the host's — the runtime resolves a focus
    // key across every widget — so the list declines the ring and
    // keeps its mouse, which is what that flag means since #3108.
    .focusable(false)
    .scrollbar_when(p.reveal)
    .scrollbar_theme(bar_ink())
    .row_theme({
        let plain = p.surface.clone();
        move |_, st| row_surface(st, &plain).to_string()
    })
    .on_activate_handler(Rc::new(move |i, e: &fresh_ui::Event| {
        Some(UiMsg::Ui(super::msg::UiFact::WidgetHit {
            slot,
            event: crate::widgets::WidgetEvent {
                row_target: true,
                // **What the runtime's own row says** (`kinds/list.rs`
                // sets it too). It cost nothing while the probe
                // supplied the hit for a right press; now that the
                // tree is the only answer and the probe stands down
                // for a described panel, a row that does not declare
                // the capability raises no context menu at all.
                context_click: true,
                drag_source: false,
                widget_key: hit_keys[i].clone(),
                widget_kind: "list",
                payload: serde_json::json!({
                    "index": i,
                    "key": hit_keys[i].clone(),
                }),
                event_type: "select",
                // A row's hit names the List that owns it: focus moves
                // there, and the arrows after a row click keep driving
                // the list's selection.
                owner_key: Some(list_key.clone()),
            },
            byte: None,
            clicks: e.clicks,
        }))
    }));
    // **`-1` is a controlled empty selection, not "no opinion".** A
    // `WidgetSpec::List` says which row is selected and says `-1` when
    // none is — the settings `[+] Add new` sentinel is a one-row list
    // that is only selected when the arrows are on it. Leaving the
    // element to its own selection highlighted row zero, so the
    // sentinel looked focused whether it was or not, and on a selected
    // card the real row highlight was the same colour as the band it
    // sat in.
    let list = list.selection(match sel >= 0 {
        true => Some(sel as usize),
        false => None,
    });
    fresh_ui::ComponentExt::node(list)
}

/// What a plain plugin `Tree` reads to describe itself — every input of
/// [`tree_rows_plain`], so the memo around it is sound. The projection and
/// the expanded set are the owner's cached `Rc`s ([`Projections`]), so an
/// unchanged tree compares equal by identity.
#[derive(PartialEq)]
struct TreeRows {
    nodes: Same<fresh_core::api::Collection<fresh_core::api::TreeNode>>,
    keys: Same<fresh_core::api::Collection<String>>,
    visible: Same<std::rc::Rc<Vec<usize>>>,
    expanded: Same<std::rc::Rc<std::collections::HashSet<String>>>,
    sel_abs: i32,
    key: Option<String>,
    h_pan: i32,
    slot: Slot,
    checkable: bool,
    indent: u32,
    surface: Ink,
    width: u16,
    columns: Vec<fresh_core::api::TableColumn>,
    reveal: Option<bool>,
    visible_rows: Option<u32>,
    /// How far one wheel notch scrolls it; `None` is the host's notch.
    wheel_step: Option<u16>,
    /// The surface fills (`Ctx::fill`): a table takes the width it is given.
    fill: bool,
    /// The row the pointer is over, selected or not: `RowState` says `Hover`
    /// only for an unselected row, and a selected row shows its
    /// `hoverAction` under the pointer too.
    hovered_item_key: String,
}

/// The key a memoised rows subtree reconciles under among its siblings.
///
/// Distinct from the widget's own key, which stays on the node the element
/// state hangs off (the list inside): the memo is a wrapper around that node,
/// and a wrapper with no key of its own would pass the widget's key down onto
/// the first box beneath it, which is not always the list.
fn rows_key(key: &Option<String>) -> Option<fresh_ui::Key> {
    key.as_deref()
        .filter(|k| !k.is_empty())
        .map(|k| fresh_ui::Key::Str(format!("rows:{k}").into()))
}

/// A plain plugin `Tree`, from its props alone.
fn tree_rows_plain(p: &TreeRows) -> Node<UiMsg> {
    use std::rc::Rc;
    let key = &p.key;
    let (sel_abs, width) = (p.sel_abs, p.width);
    let visible = p.visible.0.clone();
    let expanded = p.expanded.0.clone();
    let nodes = p.nodes.0.clone();
    let keys = p.keys.0.clone();
    let columns = &p.columns;
    let tree_key = key.clone().unwrap_or_default();
    let h_pan = p.h_pan;
    let (slot, checkable, indent) = (p.slot, p.checkable, p.indent);
    let surface = p.surface.clone();
    let n = visible.len();
    let droppable = takes_drops(&nodes);

    // **A table** (`columns`): the rows that carry cells lay them on
    // the table's columns, and a header row of titles stands over
    // them. See [`TreeTable`].
    let table = TreeTable::of(columns, &nodes, indent, checkable);
    // One row, at the width it is laid out at: the node, its index,
    // whether the projection has it open, its state, and the width.
    type BuildRow = Rc<
        dyn Fn(
            &fresh_core::api::TreeNode,
            usize,
            bool,
            fresh_ui::widgets::RowState,
            u16,
        ) -> Node<UiMsg>,
    >;
    let hovered_item_key = Rc::new(p.hovered_item_key.clone());
    let build_row: BuildRow = {
        let keys = keys.clone();
        let hovered_item_key = hovered_item_key.clone();
        let tree_key = tree_key.clone();
        let table = table.clone();
        Rc::new(
            move |node: &fresh_core::api::TreeNode,
                  abs: usize,
                  open: bool,
                  st: fresh_ui::widgets::RowState,
                  width: u16|
                  -> Node<UiMsg> {
                let surface = row_surface(st, &surface);
                let mut node = node.clone();
                node.text.normalize_widths();
                let item_key = keys[abs].clone();
                // The pointer is over this row: it shows what can be done
                // with it (its `hoverAction`) where its status was.
                if matches!(st, fresh_ui::widgets::RowState::Hover)
                    || (!hovered_item_key.is_empty() && *hovered_item_key == item_key)
                {
                    crate::widgets::render::with_hover_action(&mut node);
                }
                let table = table.as_ref().filter(|_| !node.cells.is_empty());
                let r = match table {
                    // A cell row's body is its cells, which are nodes
                    // of their own: the row is rendered without one,
                    // for its prefix and its button.
                    Some(_) => {
                        let mut head = node.clone();
                        head.text = TextPropertyEntry::text("");
                        crate::widgets::render_tree_row(
                            &head, open, checkable, 1, false, 0, indent, 0,
                        )
                    }
                    None => crate::widgets::render_tree_row(
                        &node,
                        open,
                        checkable,
                        1,
                        false,
                        tree_row_width(width, &node) as u32,
                        indent,
                        h_pan,
                    ),
                };
                let end = r.entry.text.len();
                let hit = |kind: &'static str,
                           a: usize,
                           b: usize,
                           payload: serde_json::Value,
                           row_target: bool| {
                    (
                        (a, b),
                        crate::widgets::WidgetEvent {
                            row_target,
                            context_click: row_target,
                            drag_source: false,
                            widget_key: tree_key.clone(),
                            widget_kind: "tree",
                            payload,
                            event_type: kind,
                            owner_key: None,
                        },
                    )
                };
                // Order is the collector's: the narrow targets are named
                // before the row-wide one, so a byte inside the glyph or
                // the box belongs to it rather than to `select`.
                let mut hits = Vec::new();
                if let Some((a, b)) = r.disclosure_range {
                    hits.push(hit(
                        "expand",
                        a,
                        b,
                        serde_json::json!({
                            "index": abs, "key": item_key, "expanded": !open,
                        }),
                        false,
                    ));
                }
                if let Some((a, b)) = r.checkbox_range {
                    hits.push(hit(
                        "toggle",
                        a,
                        b,
                        serde_json::json!({
                            "index": abs,
                            "key": item_key,
                            "checked": !node.checked.unwrap_or(false),
                        }),
                        false,
                    ));
                }
                if let Some((a, b)) = r.action_range {
                    hits.push(hit(
                        "action",
                        a,
                        b,
                        serde_json::json!({ "index": abs, "key": item_key }),
                        false,
                    ));
                }
                let mut select = hit(
                    "select",
                    0,
                    end,
                    serde_json::json!({ "index": abs, "key": item_key }),
                    true,
                );
                select.1.drag_source = node.draggable;
                let row_event = select.1.clone();
                hits.push(select);
                let piece = match table {
                    Some(t) => table_row(t, &r, &hits, &node.cells, slot, &surface),
                    None => entry_row_hits(&r.entry, slot, &surface, &hits),
                };
                // **In the sidebar, the selected row wears the explorer's
                // `▌`** (design §5.1): a section's tree sits in the same
                // column as the file tree, and the two read as one family
                // when selection looks the same in both. The mark replaces
                // the row's first cell exactly as the explorer's caret
                // does, over the band the row already has, and only in
                // this slot — the dock's and a pane's trees keep the band
                // alone. Like the caret, the overlay is out of the hit
                // (`Ignore`), so a press on that cell reaches what the mark
                // covers: an indent or a leaf's gutter is the row's
                // `select`, and a depth-0 branch's first cell is its
                // disclosure glyph, which expands or collapses it. An
                // opaque overlay ended the hit there, and a selected
                // top-level row could not be collapsed with the mouse
                // (#3828).
                let selected = matches!(
                    st,
                    fresh_ui::widgets::RowState::Selected
                        | fresh_ui::widgets::RowState::SelectedBlur
                );
                let piece = if selected && matches!(slot, Slot::Sidebar(_)) {
                    let ink = surface.with_fg(Paint::key("editor.cursor")).to_string();
                    fresh_ui::stack().h(Sizing::Cells(1)).children([
                        piece,
                        row()
                            .h(Sizing::Cells(1))
                            .pointer_mode(fresh_ui::PointerMode::Ignore)
                            .children([fresh_ui::text("▌").theme(ink).w(Sizing::Cells(1))]),
                    ])
                } else {
                    piece
                };
                match droppable {
                    true => drop_row(piece, slot, row_event),
                    false => piece,
                }
            },
        )
    };
    // **The projection is the tree's one statement of each row**: which
    // node, its depth, whether it has children and whether the resolved
    // expansion has it open. The window asks it for the rows on screen.
    let row_at = {
        let (nodes, visible) = (nodes.clone(), visible.clone());
        let build_row = build_row.clone();
        move |i: usize, row: fresh_ui::widgets::TreeRow, st: fresh_ui::widgets::RowState| {
            let abs = visible[i];
            collection_stats::note_row();
            build_row(&nodes[abs], abs, row.open, st, width)
        }
    };
    let list = fresh_ui::Tree::windowed(
        n,
        {
            let (keys, visible) = (keys.clone(), visible.clone());
            move |i| fresh_ui::Key::Str(keys[visible[i]].clone().into())
        },
        {
            let (nodes, keys, visible) = (nodes.clone(), keys.clone(), visible.clone());
            move |i| {
                let abs = visible[i];
                let node = &nodes[abs];
                fresh_ui::widgets::TreeRow {
                    depth: node.depth as usize,
                    has_children: node.has_children,
                    open: node.has_children && expanded.contains(&keys[abs]),
                }
            }
        },
        row_at,
    )
    .list()
    .focusable(false)
    .scrollbar_when(p.reveal)
    .scrollbar_theme(bar_ink())
    .row_theme({
        let plain = p.surface.clone();
        move |_, st| row_surface(st, &plain).to_string()
    });
    // The spec's selection is an index into the *whole* array; the
    // list's is into the visible window, which is the same array with
    // the collapsed subtrees taken out.
    // A selection the window does not contain is *no* selection here,
    // not the element's own — see the `List` arm above.
    let list = list.selection(visible.iter().position(|&a| a as i32 == sel_abs));
    // A notch of 0 is the host's own.
    let list = list.wheel_notch(p.wheel_step.unwrap_or(0));
    // A table keeps its scrollbar's column whether the bar is there or
    // not: its rows' room must not change when the list grows past its
    // window, and the header above the list reserves the same column.
    let list = match table {
        Some(_) => list.scrollbar_gutter(),
        None => list,
    };
    let node = keyed(fresh_ui::ComponentExt::node(list), state_key(key));
    let node = pan_to_widget(node, slot, &tree_key);
    let node = match p.visible_rows {
        Some(r) => node.h(Sizing::Cells(tree_rows(n as u32, r))),
        // Height only. `flex(1)` set both axes, and a flexible width
        // on a column's cross axis is measured at the whole extent —
        // frame-wide under an `Auto` box. The width stays `Auto`;
        // the column stretches it.
        None => node.h(Sizing::Flex(1)),
    };
    // The table's header row: each title over its column, fitted the
    // way the rows fit their cells.
    match table {
        None => node,
        // A tree left to size itself fills its container, and the header's
        // column must too: hugging, it would hand the rows no height at all.
        Some(t) => {
            // As wide as it is given: the columns fit the width the table
            // is laid out at (the widest gives first), so a table that hugged
            // its cells stopped at their natural widths wherever its siblings
            // left it room — at the left of a wide panel, and narrower again
            // as scrolling changed what was being measured.
            // Columns that all go untitled (a list whose box names it) have
            // no header row: nothing would be said in it.
            let header = t
                .columns
                .iter()
                .any(|c| !c.title.is_empty())
                .then(|| t.header(&p.surface));
            let table = col().children(header.into_iter().chain([node]));
            let table = match p.fill {
                true => table.w(Sizing::Flex(1)),
                false => table,
            };
            match p.visible_rows {
                Some(_) => table,
                None => table.h(Sizing::Flex(1)),
            }
        }
    }
}

/// What a `card_borders` plugin `Tree` reads — every input of
/// [`tree_rows_cards`]. The hovered row is here because this arm lights a
/// whole card itself, rather than leaving hover to the list's element state.
#[derive(PartialEq)]
struct CardTreeRows {
    nodes: Same<fresh_core::api::Collection<fresh_core::api::TreeNode>>,
    keys: Same<fresh_core::api::Collection<String>>,
    visible: Same<std::rc::Rc<Vec<usize>>>,
    expanded: Same<std::rc::Rc<std::collections::HashSet<String>>>,
    sel_abs: i32,
    key: Option<String>,
    h_pan: i32,
    slot: Slot,
    checkable: bool,
    indent_cols: u32,
    item_height: u32,
    surface: Ink,
    width: u16,
    hovered_item_key: String,
    reveal: Option<bool>,
    visible_rows: Option<u32>,
    /// How far one wheel notch scrolls it; `None` is the host's notch.
    wheel_step: Option<u16>,
}

/// A `card_borders` plugin `Tree`, from its props alone.
///
/// **Windowed in cells, over the projection.** A card is several rows and a
/// folder header one, and both are known from the node alone
/// ([`crate::widgets::tree_row_rows`]), so the tree places every row without
/// rendering any and builds only the blocks that overlap the window. It was
/// every visible node's block, rendered whenever the tree rebuilt.
/// The width a bordered card is drawn at: the tree's, less the scrollbar's
/// column outside the dock (see the gutter in [`tree_rows_cards`]).
fn card_width(width: u16, slot: Slot) -> u16 {
    match slot == Slot::Dock {
        true => width,
        false => width.saturating_sub(PANEL_BAR_COLS).max(1),
    }
}

fn tree_rows_cards(p: &CardTreeRows) -> Node<UiMsg> {
    use std::rc::Rc;
    let key = &p.key;
    let (sel_abs, width) = (p.sel_abs, card_width(p.width, p.slot));
    let (checkable, indent_cols, item_height) = (p.checkable, p.indent_cols, p.item_height);
    let (nodes, item_keys) = (p.nodes.0.clone(), p.keys.0.clone());
    let (visible, expanded) = (p.visible.0.clone(), p.expanded.0.clone());
    let tree_key = key.clone().unwrap_or_default();
    let (h_pan, slot) = (p.h_pan, p.slot);
    let n = visible.len();
    let droppable = takes_drops(&nodes);
    let rows_of = {
        let (nodes, visible) = (nodes.clone(), visible.clone());
        move |i: usize| {
            crate::widgets::tree_row_rows(&nodes[visible[i]], checkable, item_height, true)
        }
    };
    // Where each block starts, for the one thing that needs to know: the
    // dock's active card scooping the divider across exactly its own rows.
    let starts: Rc<std::cell::OnceCell<Vec<u32>>> = Rc::default();
    let start_of = {
        let (rows_of, starts) = (rows_of.clone(), starts.clone());
        move |i: usize| {
            starts.get_or_init(|| {
                let mut at = 0u32;
                std::iter::once(0)
                    .chain((0..n).map(|j| {
                        at += rows_of(j);
                        at
                    }))
                    .collect()
            })[i]
        }
    };
    let block = {
        let (nodes, item_keys, visible) = (nodes.clone(), item_keys.clone(), visible.clone());
        let start_of = start_of.clone();
        let surface = p.surface.clone();
        let hovered_item_key = Rc::new(p.hovered_item_key.clone());
        let tree_key = tree_key.clone();
        move |i: usize, row: fresh_ui::widgets::TreeRow, _: fresh_ui::widgets::RowState| {
            let abs = visible[i];
            let hovered_item_key = &hovered_item_key;
            collection_stats::note_row();
            let mut n = nodes[abs].clone();
            let open = row.open;
            n.text.normalize_widths();
            for line in n.extra_lines.iter_mut() {
                line.normalize_widths();
            }
            let item_key = item_keys[abs].clone();
            let r = crate::widgets::render_tree_row(
                &n,
                open,
                checkable,
                item_height,
                true,
                tree_row_width(width, &n) as u32,
                indent_cols,
                h_pan,
            );
            let is_selected = abs as i32 == sel_abs;
            // A card marks selection in its glyphs; a folder header takes
            // the band. Hover lights every row of the block, because the
            // block selects as one unit and so must light as one — and
            // selection outranks it.
            let as_card = crate::widgets::render::tree_node_is_card(&n, checkable);
            // **In the dock, the selected card is the seamless tab.**
            // There the card sits against a wall — `dock::grip_ink`'s
            // divider, in the column's last cell — and the active session
            // is the one mirrored in the editor beside it, so its card
            // opens onto the editor instead of being boxed off from it
            // (F.8). That is the whole marker, and it is made of glyphs:
            // nothing here depends on a colour. Everywhere else there is
            // no wall to open onto, so the heavy frame stays what
            // selection looks like.
            let tab = is_selected && as_card && matches!(slot, Slot::Dock);
            let hovered =
                !is_selected && !hovered_item_key.is_empty() && **hovered_item_key == item_key;
            let dress = |e: &mut TextPropertyEntry| {
                if is_selected {
                    match (as_card, tab) {
                        (true, true) => open_card_edge(e),
                        (true, false) => crate::widgets::render::mark_list_card_selected(e),
                        (false, _) => {
                            let mut st = e.style.clone().unwrap_or_default();
                            st.bg = Some(OverlayColorSpec::theme_key("ui.popup_selection_bg"));
                            st.extend_to_line_end = true;
                            e.style = Some(st);
                        }
                    }
                } else if hovered {
                    crate::widgets::render::apply_hover_band(e);
                }
            };
            // The row's three targets differ only in what they fire and
            // where they are; `row_target` is the difference between the
            // body (a press anywhere on the row is its) and the two glyphs
            // (a press inside their own bytes only). Where each one is is
            // the range beside it in `hits`, not anything this states.
            let select = |row_target: bool| crate::widgets::WidgetEvent {
                row_target,
                context_click: row_target,
                drag_source: row_target && n.draggable,
                widget_key: tree_key.clone(),
                widget_kind: "tree",
                payload: serde_json::json!({ "index": abs, "key": item_key }),
                event_type: "select",
                owner_key: None,
            };
            let mut rows: Vec<Node<UiMsg>> = Vec::new();
            let mut primary = r.entry.clone();
            dress(&mut primary);
            let end = primary.text.len();
            let mut hits: Vec<((usize, usize), crate::widgets::WidgetEvent)> = Vec::new();
            if let Some((a, b)) = r.disclosure_range {
                let mut h = select(false);
                h.event_type = "expand";
                h.payload = serde_json::json!({ "index": abs, "key": item_key, "expanded": !open });
                hits.push(((a, b), h));
            }
            if let Some((a, b)) = r.checkbox_range {
                let mut h = select(false);
                h.event_type = "toggle";
                h.payload = serde_json::json!({
                    "index": abs,
                    "key": item_key,
                    "checked": !n.checked.unwrap_or(false),
                });
                hits.push(((a, b), h));
            }
            if let Some((a, b)) = r.action_range {
                let mut h = select(false);
                h.event_type = "action";
                hits.push(((a, b), h));
            }
            // The body starts after whatever prefix the glyphs took —
            // the collector's own rule, so a press on the glyph is the
            // glyph's and the rest of the row is the card's.
            let body = match (r.checkbox_range, r.disclosure_range) {
                (Some((_, e)), _) => e + 1,
                (None, Some((_, e))) => e,
                (None, None) => 0,
            };
            if body < end {
                hits.push(((body, end), select(true)));
            }
            rows.push(entry_row_hits(&primary, slot, &surface, &hits));
            for extra in r.extra_entries.iter() {
                let mut e = extra.clone();
                dress(&mut e);
                let b = e.text.len();
                rows.push(match b > 0 {
                    true => entry_row_hit(&e, (0, b), slot, &surface, select(true)),
                    false => entry_row(&e, &surface),
                });
            }
            let h = rows.len() as u32;
            debug_assert_eq!(
                h,
                crate::widgets::tree_row_rows(&nodes[abs], checkable, item_height, true)
            );
            let edge = tab.then(|| {
                tab_scoop(
                    fresh_ui::Key::Str(item_key.clone().into()),
                    start_of(i),
                    h,
                    &surface,
                )
            });
            let block = col().children(rows);
            let block = match edge {
                Some(e) => block.child(e),
                None => block,
            };
            match droppable {
                true => drop_row(block, slot, select(true)),
                false => block,
            }
        }
    };
    let selected = visible.iter().position(|&a| a as i32 == sel_abs);
    let list = fresh_ui::Tree::windowed(
        n,
        {
            let (item_keys, visible) = (item_keys.clone(), visible.clone());
            move |i| fresh_ui::Key::Str(item_keys[visible[i]].clone().into())
        },
        {
            let (nodes, item_keys, visible) = (nodes.clone(), item_keys.clone(), visible.clone());
            move |i| {
                let node = &nodes[visible[i]];
                fresh_ui::widgets::TreeRow {
                    depth: node.depth as usize,
                    has_children: node.has_children,
                    open: node.has_children && expanded.contains(&item_keys[visible[i]]),
                }
            }
        },
        block,
    )
    .list()
    .row_heights({
        let rows_of = rows_of.clone();
        move |i| rows_of(i).min(u16::MAX as u32) as u16
    })
    // A card marks selection and hover in its own glyphs and bands, so the
    // row under it keeps the panel's surface whatever its state.
    .row_theme({
        let plain = p.surface.clone();
        move |_, _| plain.to_string()
    })
    .focusable(false)
    .selection(selected)
    .scrollbar_when(p.reveal)
    .scrollbar_theme(bar_ink());
    // **The bar has a column of its own, outside the dock.** An overlay bar
    // in the last column painted over every card's right border. The cards
    // are rendered one column narrower (`card_width`) and the list keeps
    // that column for its bar, as a table does. The dock keeps the overlay:
    // its selected card opens onto the editor across that edge.
    let list = match p.slot == Slot::Dock {
        true => list,
        false => list.scrollbar_gutter(),
    };
    // A notch of 0 is the host's own.
    let list = list.wheel_notch(p.wheel_step.unwrap_or(0));
    let node = keyed(fresh_ui::ComponentExt::node(list), state_key(key));
    // **As wide as the panel, not as wide as its rows.** The rows
    // arrive pre-rendered at the runtime's wrap width, so a window
    // sized to its content stops where the text does — and the two
    // things that belong at the panel's edge, the row band and the
    // overlay scrollbar, stop with it.
    // `Auto`, not `Pct(100)`: a percentage of an `Auto` column's
    // incoming extent is the frame. The column's `Stretch` widens an
    // `Auto` child to the width it settled on, which in the dock is
    // the dock and in a box that hugs is the widest row.
    let node = node.w(Sizing::Auto);
    let node = pan_to_widget(node, p.slot, &tree_key);
    match p.visible_rows {
        Some(r) => node.h(Sizing::Cells(tree_rows(start_of(n), r))),
        // Height only. `flex(1)` set both axes, and a flexible width
        // on a column's cross axis is measured at the whole extent —
        // frame-wide under an `Auto` box. The width stays `Auto`;
        // the column stretches it.
        None => node.h(Sizing::Flex(1)),
    }
}

/// Columns between two of a board's columns.
const BOARD_GUTTER: u16 = 2;

/// **A kanban board** (`WidgetSpec::Board`): a row of columns, each a heading,
/// a rule in the column's accent, and a window of bordered cards that scrolls
/// on its own, a row per wheel notch.
///
/// Every card is a press target (`select`, a drag when it is draggable) and a
/// drop target, and so is each column as a whole — a drop below its last
/// card lands at its end. A gap the host laid in ([`api::BoardGap`]) is a
/// drop target that says where it stands. What the drag does with them is
/// `app::board_motion`'s; this only says what each place is.
fn board_node(
    spec: &WidgetSpec,
    columns: &[fresh_core::api::BoardColumn],
    key: &Option<String>,
    width: u16,
    cx: &Ctx<'_>,
) -> Node<UiMsg> {
    use std::rc::Rc;
    let board_key = key.clone().unwrap_or_default();
    let slot = cx.slot;
    let n = columns.len().max(1) as u16;
    let col_w = (width.saturating_sub(BOARD_GUTTER * (n - 1)) / n).max(6);
    // One column of each is the scrollbar's, outside the cards.
    let card_w = col_w.saturating_sub(1).max(4) as u32;
    // While a card is dragged the cards slide under a still pointer, so
    // what it was last over is not what it is over: no hover then.
    let dragging = columns
        .iter()
        .any(|c| c.cards.iter().any(|x| x.gap.is_some()));
    // A card lifted or sliding is out of the columns drawn: while it is, the
    // selection is nowhere, not the first card a lookup falls back to — that
    // would scroll the first column to its top for the length of the slide.
    let stored = match cx.states.get(&board_key) {
        Some(crate::widgets::WidgetInstanceState::Board { selected, .. }) => selected.as_deref(),
        _ => None,
    };
    let held_out = dragging
        && stored.is_some_and(|k| crate::widgets::kinds::board::locate(columns, k).is_none());
    let selected = match held_out {
        true => None,
        false => crate::widgets::kinds::board::resolve(spec, &board_key, cx.states).map(|a| a.key),
    };
    let event = |payload: serde_json::Value, drag: bool| crate::widgets::WidgetEvent {
        row_target: true,
        context_click: true,
        drag_source: drag,
        widget_key: board_key.clone(),
        widget_kind: "board",
        payload,
        event_type: "select",
        owner_key: None,
    };
    let mut out: Vec<Node<UiMsg>> = Vec::with_capacity(columns.len() * 2);
    for (ci, column) in columns.iter().enumerate() {
        if ci > 0 {
            out.push(row().w(Sizing::Cells(BOARD_GUTTER)));
        }
        let accent = column
            .accent
            .clone()
            .unwrap_or_else(|| crate::widgets::render::KEY_CARD_RING_FG.to_string());
        let rule = row()
            .rule("─")
            .theme(cx.surface.clone().with_fg(Paint::key(accent)).to_string())
            .w(Sizing::Auto)
            .h(Sizing::Cells(1));
        let mut heading = column.heading.clone();
        heading.normalize_widths();
        let head = entry_row_elided(&heading, &cx.surface, fresh_ui::desc::Elide::Tail);
        // Each block: the card's rows, or the gap's, built once here — a
        // column holds a handful of cards, not thousands.
        let blocks: Vec<(String, Vec<Node<UiMsg>>)> = column
            .cards
            .iter()
            .map(|card| {
                if let Some(gap) = &card.gap {
                    let mut lines = card.lines.clone();
                    for l in lines.iter_mut() {
                        l.normalize_widths();
                    }
                    let rows = crate::widgets::render::render_board_gap(gap, &lines, card_w)
                        .iter()
                        .map(|e| entry_row(e, &cx.surface))
                        .collect::<Vec<_>>();
                    let ev = event(
                        serde_json::json!({ "column": gap.column, "index": gap.index, "gap": true }),
                        false,
                    );
                    let block = col().children(rows).w(Sizing::Auto);
                    return (card.key.clone(), vec![drop_row(block, slot, ev)]);
                }
                let mut lines = card.lines.clone();
                for l in lines.iter_mut() {
                    l.normalize_widths();
                }
                let mut rows = crate::widgets::render::render_board_card(&lines, card_w);
                // While a card is dragged its gap is the place to look, not
                // the selection it may have left behind.
                let is_selected = !dragging && selected.as_deref() == Some(card.key.as_str());
                let hovered = !is_selected && !dragging && cx.hovered_item_key == card.key;
                for r in rows.iter_mut() {
                    if is_selected {
                        crate::widgets::render::mark_list_card_selected(r);
                    } else if hovered {
                        crate::widgets::render::apply_hover_band(r);
                    }
                }
                let press = event(
                    serde_json::json!({ "key": card.key, "column": column.key }),
                    card.draggable,
                );
                let rows: Vec<Node<UiMsg>> = rows
                    .iter()
                    .map(|e| entry_row_hit(e, (0, e.text.len()), slot, &cx.surface, press.clone()))
                    .collect();
                let block = col().children(rows).w(Sizing::Auto);
                (card.key.clone(), vec![drop_row(block, slot, press)])
            })
            .collect();
        let heights: Vec<u16> = column
            .cards
            .iter()
            .map(|c| match &c.gap {
                Some(g) => g.rows as u16,
                None => crate::widgets::render::board_card_rows(&c.lines) as u16,
            })
            .collect();
        let body: Node<UiMsg> = if column.cards.is_empty() {
            let mut e = TextPropertyEntry::text(format!(
                " {}",
                column.empty_text.as_deref().unwrap_or("nothing here")
            ));
            e.style = Some(OverlayOptions {
                fg: Some(OverlayColorSpec::theme_key(
                    crate::widgets::render::KEY_COMPLETION_DIM_FG,
                )),
                italic: true,
                ..Default::default()
            });
            // Cut to the column, as its heading is: unclipped, a narrow
            // board's placeholders run on into the gutter and the next one.
            col()
                .child(entry_row_elided(
                    &e,
                    &cx.surface,
                    fresh_ui::desc::Elide::Tail,
                ))
                .h(Sizing::Flex(1))
                .w(Sizing::Auto)
        } else {
            let keys: Rc<Vec<String>> = Rc::new(blocks.iter().map(|(k, _)| k.clone()).collect());
            let blocks: Rc<Vec<Node<UiMsg>>> =
                Rc::new(blocks.into_iter().map(|(_, mut b)| b.remove(0)).collect());
            let at = selected.as_deref().and_then(|k| {
                column
                    .cards
                    .iter()
                    .position(|c| c.key == k && c.gap.is_none())
            });
            let list = fresh_ui::List::windowed(
                keys.len(),
                {
                    let keys = keys.clone();
                    move |i| fresh_ui::Key::Str(keys[i].clone().into())
                },
                move |i| blocks[i].clone(),
            )
            .row_heights(move |i| heights[i])
            .row_theme({
                let plain = cx.surface.clone();
                move |_, _| plain.to_string()
            })
            .focusable(false)
            .selection(at)
            // Keep the selected card in view on every layout, re-armed
            // whenever it moves: a card moved to another place keeps its
            // key, which alone does not count as a move to reveal, and a
            // resize leaves a one-shot reveal answered against the old
            // height. A wheel still scrolls away until the next move.
            .follow_selection({
                use std::hash::{Hash, Hasher};
                let mut h = std::collections::hash_map::DefaultHasher::new();
                (selected.as_deref(), at).hash(&mut h);
                h.finish()
            })
            .scrollbar_when(cx.scrollbar_reveal)
            .scrollbar_theme(bar_ink())
            .scrollbar_gutter()
            .wheel_notch(1);
            fresh_ui::ComponentExt::node(list)
                .key(fresh_ui::Key::Str(
                    format!("board:{board_key}:{}", column.key).into(),
                ))
                .w(Sizing::Auto)
                .h(Sizing::Flex(1))
        };
        let whole = col()
            .children([head, rule, body])
            .w(Sizing::Cells(col_w))
            .h(Sizing::Flex(1));
        let end = event(
            serde_json::json!({ "column": column.key, "end": true }),
            false,
        );
        out.push(drop_row(whole, slot, end));
    }
    row().children(out).w(Sizing::Auto).h(Sizing::Flex(1))
}

/// The role a label takes on a selection band: one that only dims its text
/// gives the dimming up (a heading keeps its weight), and one that says
/// something keeps it. See [`Site::card_banded`].
fn role_on_band(role: fresh_core::api::LabelRole) -> fresh_core::api::LabelRole {
    use fresh_core::api::LabelRole;
    match role {
        LabelRole::Note | LabelRole::Count => LabelRole::Plain,
        LabelRole::Heading => LabelRole::Title,
        other => other,
    }
}

fn row_surface(st: fresh_ui::widgets::RowState, plain: &Ink) -> Ink {
    use fresh_ui::widgets::RowState;
    match st {
        RowState::Selected | RowState::SelectedBlur => Ink::new(
            Paint::key("ui.popup_selection_fg"),
            Paint::key("ui.popup_selection_bg"),
        ),
        RowState::Hover => Ink::new(
            Paint::key("ui.menu_hover_fg"),
            Paint::key("ui.menu_hover_bg"),
        ),
        RowState::Normal | RowState::Pinned => plain.clone(),
    }
}

fn node_in(spec: &WidgetSpec, width: u16, cx: &Ctx<'_>, site: Site) -> Node<UiMsg> {
    let body = node_body(spec, width, cx, site);
    // **Every keyed widget is findable in the tree by its key**, focusable or
    // not: a page's section banner is a bare, unfocusable button the page
    // names when it asks to be scrolled there (`scrollToWidget` →
    // `Anchor::top_key`). A stateful kind's body already carries its own key
    // (`state_key`, which names its window) and keeps it; every other keyed
    // body takes one in its own namespace. [`node_key_of`] is the one
    // answer to "which key names this widget's node".
    let body = match body.key.is_some() {
        true => body,
        false => keyed(body, spec.key().map(widget_node_key)),
    };
    // **The ring's wrapper keeps the body's floor.** It is the node a row
    // sizes (`fills_row` flexes it), and floors are carried down from a
    // wrapper, never up from what it wraps: a floor left on the body alone
    // is one the row never reads.
    let floor = body.min_w;
    on_the_ring(spec, cx, body).min_w(floor)
}

/// The key the tree carries for plugin widget `k` when its kind has no key
/// of its own. See [`node_in`] and [`node_key_of`].
pub fn widget_node_key(k: &str) -> fresh_ui::Key {
    fresh_ui::Key::Str(format!("widget:{k}").into())
}

/// The key that names `spec`'s node in the tree: a stateful kind's own
/// ([`spec_state_key`]), else the widget namespace ([`widget_node_key`]).
/// `None` for an unkeyed widget. What the host hands an `Anchor` to move a
/// page to a widget.
/// The key a markdown document's **run** carries — distinct from the
/// viewport's, which keeps the widget's own key (`spec_state_key`) so the
/// window facts and the focus ring find it where every other widget's is.
/// The run is what `Ui::text_rows_in` and `Anchor::reveal_byte` address:
/// the rows are the run's, and a viewport has none.
pub(crate) fn prose_run_key(widget_key: &str) -> fresh_ui::Key {
    fresh_ui::Key::Str(format!("widget_run:{widget_key}").into())
}

pub fn node_key_of(spec: &WidgetSpec) -> Option<fresh_ui::Key> {
    spec_state_key(spec).or_else(|| spec.key().map(widget_node_key))
}

/// **Put a plugin widget on the tree's focus ring, if it is one.**
///
/// Eight kinds are focusable — button, toggle, number, text, dropdown, list,
/// tree and dual list — and two of them conditionally: a disabled or opted-out
/// button is not, and a list is only when its spec says so. Those rules are
/// *not* restated here. `box_meta` is where each kind already answers "am I
/// focusable, and what is my key", and it is the same call the runtime's own
/// ring makes, so asking it is what keeps there being one answer. Writing the
/// eight arms out again would be the ninth copy of a rule, which is the shape
/// this migration exists to remove.
///
/// The wrapper reports only a *gain*, and reports it as the widget's key. That
/// demotes the registry's focused-key string from an authority — resolved
/// host-side across a whole spec, read back by this description — to a mirror
/// of what the tree decided. Same move Phase 2.1 made for the scroll folds.
///
/// **It goes on every interactive kind at once, and that is deliberate.** A
/// ring holding only buttons would let Tab cycle buttons and step over the
/// fields between them, which is worse than a ring the tree does not own: the
/// unit of this change is a panel, not a widget kind.
/// Whether describing `spec` would put anything on the tree's ring.
///
/// **A build input, and the only one that has to be answered before the build.**
/// `panel::keys_layer` names the interior as its focus scope only when there is
/// something in it to focus; a scope with nothing in it makes `apply_autofocus`
/// drop focus, and with focus nowhere the containment questions report no
/// keyboard layer and the panel's keys leak to the buffer behind it
/// (`panel::Interior::has_focus_targets`).
///
/// So this is the one question about the tree that cannot be put to the tree,
/// and the answer has to be the *same rule* the tree will apply — which is why
/// it walks the spec through [`crate::widgets::kinds::focusable_key`] rather
/// than reading a list somebody else collected. It replaces the read of
/// `WidgetPanelState::tabbable`, which was the runtime's `collect_tabbable`
/// output recorded at whatever render ran last — the same rule computed
/// somewhere else and then allowed to go stale against the spec it describes.
///
/// **What it does not see, stated rather than implied.** The walk is
/// `spec.children()`, which yields the container kinds' children only — a
/// card list's `item_specs` are not children, and a closed `Popup`'s child
/// is. So a panel whose only focusable lives inside a card, or inside a
/// pop-over that is shut, is answered wrongly in one direction each: `false`
/// for the card (the panel keeps its sink, which is what it had before any of
/// this), `true` for the shut pop-over (the scope is declared and
/// `apply_autofocus` finds nowhere to land). Both are exactly what
/// `collect_tabbable` answered, because it walks the same accessor — this
/// changes the *authority*, not the reach. Closing the second one means
/// asking the built tree instead, and the answer is needed before the tree
/// exists.
pub fn any_on_the_ring(spec: &WidgetSpec) -> bool {
    crate::widgets::kinds::focusable_key(spec).is_some() || spec.children().any(any_on_the_ring)
}

/// Whether `focus_key` names a focusable widget in `spec` — that is, whether
/// a description of it with the keyboard marks a widget inside.
pub fn marks(spec: &WidgetSpec, focus_key: &str) -> bool {
    !focus_key.is_empty()
        && (crate::widgets::kinds::focusable_key(spec).is_some_and(|k| k == focus_key)
            || spec.children().any(|c| marks(c, focus_key)))
}

/// The key the tree's focusable wrapper for plugin widget `k` carries.
///
/// Written on one side and read on the other, so it is named once:
/// [`on_the_ring`] puts it on the wrapper it builds, the tree names the
/// wrapper by it when it reports a landing, and `PanelHost::handle_widget_focus_advance`
/// reads the panel's ring off the wrappers that carry it. Two copies of the
/// format string would be two answers to "which element is this widget",
/// which is the shape the focus mirror exists to remove.
pub fn widget_focus_key(k: &str) -> fresh_ui::Key {
    fresh_ui::Key::Str(format!("widget_focus:{k}").into())
}

/// The inverse of [`widget_focus_key`]: the widget a wrapper's key names.
pub fn widget_key_of(k: &fresh_ui::Key) -> Option<&str> {
    match k {
        fresh_ui::Key::Str(s) => s.strip_prefix("widget_focus:"),
        _ => None,
    }
}

/// The widget an element's key names, whichever of the two namespaces it is
/// in: the focus wrapper's ([`widget_focus_key`]) or the node's
/// ([`widget_node_key`]).
///
/// **A widget is more than one element, and both halves answer for it.** The
/// wrapper is what the ring walks; the node is what layout placed, and a
/// widget the plugin emitted per row — a card several rows tall — is several
/// nodes under one key with a wrapper on the row that takes focus. A caller
/// asking "where is this widget" wants all of them.
pub fn widget_key_of_any(k: &fresh_ui::Key) -> Option<&str> {
    match k {
        fresh_ui::Key::Str(s) => s
            .strip_prefix("widget_focus:")
            .or_else(|| s.strip_prefix("widget:")),
        _ => None,
    }
}

fn on_the_ring(spec: &WidgetSpec, cx: &Ctx<'_>, n: Node<UiMsg>) -> Node<UiMsg> {
    if !cx.slot.widgets_on_ring() {
        return n;
    }
    let Some(k) = crate::widgets::kinds::focusable_key(spec) else {
        return n;
    };
    let (slot, widget) = (cx.slot, k.clone());
    // **The wrapper adopts the child's sizing, because it is not transparent.**
    //
    // Focus properties only attach to a `Focusable` node, so putting a widget
    // on the ring means a node *around* it rather than a flag on it — and a
    // wrapper left at its default `Auto` is a second opinion about the child's
    // extent. A text area asked for six rows of a thirty-line document and the
    // wrapper reported all thirty, because `Auto` measured the content the
    // viewport exists to window.
    let (w, h) = (n.w, n.h);
    let n = fresh_ui::focusable(n).w(w).h(h).key(widget_focus_key(&k));
    // **Where the tree's focus lands when it enters this panel, and it is the
    // widget the panel already says has it.**
    //
    // `apply_autofocus` picks the scope's first focusable when nothing is
    // marked, and the registry's focus key is what the description paints the
    // focus marker from — so an unmarked scope put the tree's focus on the
    // panel's *first* control while the user was looking at the marker on
    // another. The next Tab then started from a widget they had already left:
    // the New-Workspace form opened on its Project Path field and Shift+Tab
    // wrapped to Cancel, because the tree was on the Launch-in dropdown.
    //
    // Marking it here rather than seeding the tree from the registry is what
    // makes focus a property of the description: focus entering the panel
    // goes where the panel already says it is, and a focus move made while
    // the panel is already focused — a plugin's `setFocusKey`, the dock's `/`
    // landing on its filter — is the mark *moving*, which `fresh_ui`
    // re-settles onto on the frame that carries it. The registry's key is the
    // one fact; every decision writes it and the tree follows.
    let n = match cx.keyboard && cx.is_focused(Some(&k)) {
        true => n.autofocus(),
        false => n,
    };
    // **A pane-mounted panel's widgets are on the ring too.** Its plugin's
    // `defineMode` bindings are a keymap on its interior (`panel::Keymap`),
    // so a Tab the mode binds is the plugin's before the ring sees it and a
    // Tab it does not bind is the tree's, confined to the panel by the
    // pane's keyboard layer. The ring the host's advance walks
    // (`PanelHost::handle_widget_focus_advance`, through `Ui::next_in`) is read
    // off these wrappers, which is why they are not `skip_traversal`: a
    // skipped node is off every ring, the host's included, and Search &
    // Replace could not move off its search field.
    n.on_focus_change(move |e: &fresh_ui::Event| {
        match e.kind == fresh_ui::GestureKind::FocusGained {
            // A loss is not reported: focus is never nowhere while a panel
            // is up, so a loss paired with the matching gain would race,
            // and the gain is the one that names the new holder.
            false => None,
            true => Some(UiMsg::Ui(super::msg::UiFact::WidgetFocus {
                slot,
                widget: widget.clone(),
            })),
        }
    })
}

/// A row's children (`kids`, built from `children`), with a cell after a
/// button that shows its key, where a control follows it straight on: a
/// row of controls has no gap of its own here, and the key would read as
/// the next button's. A spacer after it already parts them; at the row's
/// end there is nothing to part it from.
fn parted(children: &[WidgetSpec], kids: Vec<Node<UiMsg>>) -> Vec<Node<UiMsg>> {
    let hinted =
        |c: &WidgetSpec| matches!(c, WidgetSpec::Button { hint: Some(h), .. } if !h.is_empty());
    let mut out = Vec::with_capacity(kids.len());
    for (i, n) in kids.into_iter().enumerate() {
        out.push(n);
        let next = children.get(i + 1);
        if children.get(i).is_some_and(hinted)
            && next.is_some_and(|c| !matches!(c, WidgetSpec::Spacer { .. }))
        {
            out.push(text(" "));
        }
    }
    out
}

fn node_body(spec: &WidgetSpec, width: u16, cx: &Ctx<'_>, site: Site) -> Node<UiMsg> {
    let axis = site.axis;
    match spec {
        WidgetSpec::Row {
            children,
            wrap,
            justify_end,
            ..
        } => {
            // **A row of blocks splits its width; a row of inline pieces does
            // not.** `allocate_row_child_widths` is the runtime's own rule —
            // a `LabeledSection` with a `width_pct` takes its declared share,
            // the rest split what is left equally, and an inline child gets
            // the full width as a soft cap — and it is *called* here rather
            // than restated, because the plugin API's `width_pct` means what
            // that function says it means.
            //
            // Laid out as `Auto` instead, a block measured against the room
            // that was left and the first one took all of it: the
            // orchestrator's two-column picker came out as its sessions list
            // alone, with the preview pane — and the bulk-action bar inside
            // it — allocated no width at all.
            let widths = crate::widgets::kinds::containers::allocate_row_child_widths(
                children,
                width as u32,
            );
            // An inline-only row's ground is its leading child's — see
            // `leading_row_style`. A themed node emits its own fill, so the
            // band spans the row; the children are built *from* the same ink
            // so their own runs do not paint the editor's ground back over it.
            let inline_only = !children
                .iter()
                .any(crate::widgets::kinds::containers::predicts_block);
            let band = match inline_only {
                true => leading_row_style(children).map(|st| ink_of(st, &cx.surface)),
                false => None,
            };
            let inner = Ctx {
                surface: band.clone().unwrap_or_else(|| cx.surface.clone()),
                states: cx.states,
                h_pan: cx.h_pan,
                projections: cx.projections,
                focus_key: cx.focus_key.clone(),
                hovered_key: cx.hovered_key.clone(),
                hovered_item_key: cx.hovered_item_key.clone(),
                hovered_popup_row: cx.hovered_popup_row.clone(),
                reveal: cx.reveal.clone(),
                ..*cx
            };
            let kids = children
                .iter()
                .zip(widths)
                .map(|(c, w)| {
                    let w = (w as u16).max(1);
                    let n = node_in(c, w, &inner, site.across());
                    match crate::widgets::kinds::containers::predicts_block(c) {
                        // In a box that hugs, the width is a bound, not a
                        // share to hand out; a declared `width_pct` is
                        // still a share of it.
                        true if cx.hugs && !declares_share(c) => n,
                        true => n.w(Sizing::Cells(w)),
                        // A field that fills its row takes what the
                        // row's other children leave (R5).
                        false if fills_row(c) => n.w(Sizing::Flex(1)),
                        false => n,
                    }
                })
                .collect::<Vec<_>>();
            let kids = parted(children, kids);
            // A row holding a block that fills down (a board of columns, each
            // an auto-sized tree) fills down too, or its columns get no rows.
            let fills = cx.fill && kids.iter().any(fills_down);
            let r = row().children(kids);
            let r = match fills {
                true => r.h(Sizing::Flex(1)),
                false => r,
            };
            let r = match &band {
                Some(ink) => r.theme(ink.to_string()),
                None => r,
            };
            match (wrap, justify_end) {
                (true, true) => r.wrap_children().justify_end(),
                (true, false) => r.wrap_children(),
                _ => r,
            }
        }
        WidgetSpec::Col { children, .. } => {
            let kids = children
                .iter()
                .map(|c| node_in(c, width, cx, site.down()))
                .collect::<Vec<_>>();
            // A column holding a filler fills, like a frame or a row around
            // one (see `fills_down`): a heading over a tree left to size
            // itself is a column of a board.
            let fills = cx.fill && kids.iter().any(fills_down);
            let c = col().children(kids);
            match fills {
                true => c.h(Sizing::Flex(1)),
                false => c,
            }
        }
        // **A column in a window.** The children are laid out one column
        // short of the width, and the bar's column is kept whether or not it
        // is drawn: rows are built to a width before layout says whether
        // they overflow, so a gutter that came with the bar would cut the
        // last cell off every row at the moment it appeared.
        //
        // The window takes the rows its container leaves, which is why it
        // needs a container with rows to leave (`fill`); in a panel that
        // hugs its rows it hugs its own, and never scrolls.
        //
        // **The keyboard takes the window with it.** Focus is the runtime's
        // (`focus_key`), so the window is told when it moves onto one of its
        // controls — once per move, through the anchor the panel keeps for
        // it (`Projections::scroll_window`): a reveal every frame would pull
        // the window back each time the wheel moved it.
        WidgetSpec::Scroll { children, key } => {
            let inner = width.saturating_sub(1).max(1);
            let kids = children
                .iter()
                .map(|c| node_in(c, inner, cx, site.down()))
                .collect::<Vec<_>>();
            let window = cx.projections.scroll_window(key.as_deref().unwrap_or(""));
            if window.followed.replace(cx.focus_key.clone()) != cx.focus_key
                && !cx.focus_key.is_empty()
            {
                if let Some(target) = children
                    .iter()
                    .find_map(|c| keyed_spec(c, &cx.focus_key))
                    .and_then(node_key_of)
                {
                    window.anchor.reveal_key(target);
                }
            }
            let port = fresh_ui::viewport(col().children(kids))
                .anchor_to(window.anchor.clone())
                .scrollbar_gutter()
                .scrollbar_theme(bar_ink());
            let port = match cx.fill {
                true => port.h(Sizing::Flex(1)),
                false => port,
            };
            keyed(port, spec_state_key(spec))
        }
        // `flex` fills the container's remainder *on its own axis*. A fixed
        // spacer is `cols` blank cells in a row and **one blank line** in a
        // column, however wide it says it is: `kinds::spacer` pushes exactly
        // one entry, and a column of entries is a column of rows. Sized by
        // `cols` in both, every `spacer(0)` between a form's sections
        // vanished and the fields closed up against each other.
        WidgetSpec::Spacer { cols, flex, .. } => match (flex, axis) {
            (true, Axis::Across) => row().w(Sizing::Flex(1)),
            (true, Axis::Down) => row().h(Sizing::Flex(1)),
            (false, Axis::Across) => row().w(Sizing::Cells(*cols as u16)),
            (false, Axis::Down) => row().h(Sizing::Cells(1)),
        },
        // Full width by definition — "so the separator always matches the
        // rendered width, including a user-dragged dock, without the plugin
        // computing the width itself".
        // **A rule fills; it does not measure.**
        //
        // This was `glyph.repeat(width)` — text of a computed length, which
        // needed the caller's number and then *was* that number wide. Under
        // an `Auto` box that made it the thing deciding the width it had been
        // asked about, which is why an anchored panel could not say `Auto`
        // and kept the mirror's column count instead
        // (`panel::Panel::anchored_width`, now gone).
        //
        // As a ground the backend tiles (`Node::rule`), it is neither. Its
        // width is `Auto`, not `Flex`: on a column's cross axis a flexible
        // child is measured at the whole extent, definite or not
        // (`prim::range`), which would be the same loop again. An `Auto` box
        // with no children measures nothing, so it contributes nothing to
        // the column's width, and the column's `Stretch` then widens it to
        // whatever that width settled on. The dock's one-column divergence
        // goes with it — there is no parameter left to disagree with the
        // laid width.
        WidgetSpec::Divider {
            ch, style, title, ..
        } => {
            let glyph = match ch.is_empty() {
                true => "─",
                false => ch.as_str(),
            };
            let ink = match style {
                Some(o) => ink_of(o, &cx.surface),
                None => cx.surface.clone(),
            };
            let rule = row()
                .rule(glyph)
                .theme(ink.to_string())
                .w(Sizing::Auto)
                .h(Sizing::Cells(1));
            // A titled rule: its title, a heading, painted over the start of
            // the rule it heads (`NAME ───`).
            match title.as_deref().filter(|t| !t.is_empty()) {
                Some(t) => rule.child(entry_row(
                    &crate::widgets::render_label(
                        &format!("{t} "),
                        None,
                        0,
                        cx.marker_gutter,
                        width as u32,
                        &[],
                        fresh_core::api::LabelRole::Heading,
                    ),
                    &cx.surface,
                )),
                None => rule,
            }
        }
        // The formatter is the runtime's own: what a hint row *says* is domain
        // knowledge and does not move.
        WidgetSpec::HintBar { entries, .. } => entry_row(
            &crate::widgets::render_hint_bar(entries, Some(width as u32)),
            &cx.surface,
        ),
        // **Tabs, drawn as the editor's own tab strip draws its tabs**: the
        // chosen one filled and bold, between the theme's caps when it has
        // them (`chrome.tab_cap_left`/`right`, the strip's), the others in
        // the inactive ink, a hovered one on the hover ground. Each tab is a
        // hit: a press fires `select` `{ index }`, and the plugin moves the
        // choice by sending the spec again. A tab's `hint` is its key, in the
        // ink the hint bar gives keys (the tab's own on the filled one).
        WidgetSpec::Tabs {
            tabs,
            selected_index,
            key,
        } => {
            use crate::app::shell_host::shell_theme::attrs;
            let (cap_l, cap_r) = cx
                .markdown
                .as_ref()
                .map(|m| {
                    let g = m.theme.chrome.glyphs();
                    (g.tab_cap_left.clone(), g.tab_cap_right.clone())
                })
                .unwrap_or_default();
            let hovered = cx
                .is_hovered(key.as_deref())
                .then(|| cx.hovered_item_key.clone());
            let ground = cx.surface.clone();
            let blank = |s: &str| {
                text(" ".repeat(crate::primitives::display_width::str_width(s)))
                    .theme(ground.to_string())
            };
            let mut kids: Vec<Node<UiMsg>> = Vec::new();
            for (i, t) in tabs.iter().enumerate() {
                let active = i as u32 == *selected_index;
                let over = hovered.as_deref() == Some(i.to_string().as_str());
                let ink = match (active, over) {
                    (true, _) => attrs("ui.tab_active_fg", "ui.tab_active_bg", &["bold"]),
                    (false, true) => attrs("ui.tab_inactive_fg", "ui.tab_hover_bg", &[]),
                    (false, false) => attrs("ui.tab_inactive_fg", "ui.tab_inactive_bg", &[]),
                };
                let tab_ink = Ink::parse(&ink);
                let cap_ink = tab_ink
                    .as_ref()
                    .map(|t| Ink::new(t.bg.clone(), ground.bg.clone()).to_string())
                    .unwrap_or_else(|| ground.to_string());
                let mut runs: Vec<Run> = vec![Run::themed(format!(" {}", t.label), ink.clone())];
                // Its key after its name, as a button says its key.
                if let Some(hint) = t.hint.as_deref().filter(|h| !h.is_empty()) {
                    let hint_ink = match (active, tab_ink.as_ref()) {
                        (true, _) | (false, None) => ink.clone(),
                        (false, Some(t)) => Ink::new(Paint::key("ui.help_key_fg"), t.bg.clone())
                            .with_attrs(Attrs::BOLD)
                            .to_string(),
                    };
                    runs.push(Run::themed(" ", ink.clone()));
                    runs.push(Run::themed(hint.to_string(), hint_ink));
                }
                runs.push(Run::themed(" ", ink.clone()));
                let body = text_runs(runs).h(Sizing::Cells(1));
                let mut span: Vec<Node<UiMsg>> = Vec::new();
                match active {
                    true if !cap_l.is_empty() => {
                        span.push(text(cap_l.clone()).theme(cap_ink.clone()))
                    }
                    _ => span.push(blank(&cap_l)),
                }
                span.push(body);
                match active {
                    true if !cap_r.is_empty() => {
                        span.push(text(cap_r.clone()).theme(cap_ink.clone()))
                    }
                    _ => span.push(blank(&cap_r)),
                }
                let tab = row().h(Sizing::Cells(1)).children(span);
                kids.push(hit_node(
                    tab,
                    cx.slot,
                    crate::widgets::WidgetEvent {
                        row_target: false,
                        context_click: false,
                        drag_source: false,
                        widget_key: key.clone().unwrap_or_default(),
                        widget_kind: "tabs",
                        payload: serde_json::json!({ "index": i, "key": i.to_string() }),
                        event_type: "select",
                        owner_key: None,
                    },
                    0,
                ));
            }
            row().h(Sizing::Cells(1)).gap(1).children(kids)
        }
        // A static row: the same formatter as the runtime, no hit.
        WidgetSpec::Label {
            text,
            style,
            label_width,
            caption,
            segments,
            wrap,
            elide,
            role,
            ..
        } => {
            let entry = crate::widgets::render_label_captioned(
                text,
                style.as_ref(),
                *label_width,
                caption.as_deref().map(|c| (c, cx.label_align)),
                cx.marker_gutter,
                width as u32,
                segments,
                match site.card_banded {
                    true => role_on_band(*role),
                    false => *role,
                },
            );
            match wrap {
                true => entry_rows_wrapped(&entry, &cx.surface),
                false => entry_row_elided(&entry, &cx.surface, elide_of(*elide)),
            }
        }
        // Entries the plugin wrote, inlined without interpretation. That is
        // the variant's whole contract, and it is one row per entry.
        WidgetSpec::Raw { entries, .. } => col().children(
            entries
                .iter()
                .map(|e| entry_row_given(e, &cx.surface))
                .collect::<Vec<_>>(),
        ),
        // **The first variant whose value the host owns.** Instance state is
        // authoritative once the widget has rendered and the spec's `value` is
        // a seed only, so the current value is read from the state map rather
        // than from the spec. The runtime read it and wrote the clamped result
        // back in the same walk; the description only reads, and the host
        // resolves — which is C.2's shape before C.2 lands.
        //
        // The hit is the value cell alone: "a click on the value cell begins
        // in-place editing host-side", and a click on the label does not.
        WidgetSpec::Number {
            value,
            min,
            max,
            integer,
            percent,
            label,
            focused,
            label_width,
            key,
            ..
        } => {
            let key = key.as_deref();
            let is_focused = match key.is_some_and(|k| !k.is_empty()) {
                true => cx.is_focused(key),
                false => *focused,
            };
            // The value and the draft being typed into it are the kind's
            // resolution of the spec and the state map, the same read the
            // collector makes.
            let resolved =
                crate::widgets::kinds::number::resolve(*value, *min, *max, key, cx.states);
            let rendered = crate::widgets::render_number(
                resolved.value,
                *integer,
                *percent,
                label,
                is_focused,
                *label_width,
                cx.label_align,
                resolved
                    .draft
                    .as_ref()
                    .map(crate::widgets::NumberEdit::from),
                cx.marker_gutter,
            );
            entry_row_hit(
                &rendered.entry,
                rendered.value_range,
                cx.slot,
                &cx.surface,
                crate::widgets::WidgetEvent {
                    row_target: false,
                    context_click: false,
                    drag_source: false,
                    widget_key: key.unwrap_or("").to_string(),
                    widget_kind: "number",
                    payload: serde_json::json!({}),
                    event_type: "number_value",
                    owner_key: None,
                },
            )
        }
        // **Not the library's `Component`, and it must not become one.**
        //
        // Its documented job is two things: trap Tab among the focusables
        // *inside* it so a picker or dialog subtree keeps its own ring, and
        // name the subtree for keyed reconciliation. Those are `focus_scope`
        // and `key`, exactly. It owns no state, so making it a library
        // `Component` would hand a plugin's subtree host state it never asked
        // for — the names collide, the concepts do not.
        WidgetSpec::Component { child, key } => {
            // Transparent to layout, so it is transparent to the axis too:
            // a `component()` wrapping a `flexSpacer()` sits wherever the
            // component sits.
            // The scope is a registration, not a stop: Tab inside it goes
            // round its controls, never onto the component itself.
            let n = fresh_ui::focusable(node_in(child, width, cx, site))
                .focus_scope()
                .skip_traversal();
            match key.as_deref().filter(|k| !k.is_empty()) {
                Some(k) => n.key(fresh_ui::Key::Str(k.into())),
                None => n,
            }
        }
        // **Floats over the rows it would have occupied.** "Placed inside a
        // `Col`, the overlay anchors at the row it would have occupied if it
        // were a regular child — but the rows below it do not shift down."
        // That is a layer anchored to its own slot: out of flow, so the column
        // lays out as if it were not there, placed where it would have been.
        //
        // The runtime says the same thing by collecting the child's rows into
        // a separate `overlays` list carrying an anchor row, which the host
        // paints after the main entries — a second paint pass, ordered by
        // hand, for what paint order already does.
        WidgetSpec::Overlay { child, key } => {
            let k = match key.as_deref() {
                Some(k) if !k.is_empty() => fresh_ui::Key::Str(k.into()),
                _ => fresh_ui::Key::Str("overlay".into()),
            };
            let anchor = row().h(Sizing::Cells(0)).key(k.clone());
            // **When it closes is the layer's to say**, as for the dropdown
            // pop-over. Only a keyed overlay is dismissed — an unkeyed one
            // has nothing the plugin could answer for — and the press goes
            // on to its target, so a non-menu overlay is not charged a click.
            let widget_key = key.clone().unwrap_or_default();
            let slot = cx.slot;
            let mut layer = fresh_ui::layer()
                .anchor(fresh_ui::Anchor::Node(k))
                .place(fresh_ui::Place::Over)
                .child(node(child, width, cx));
            if !widget_key.is_empty() {
                layer = layer
                    .dismiss(fresh_ui::Dismiss {
                        pass_through: true,
                        ..fresh_ui::Dismiss::OUTSIDE_POINTER
                    })
                    .on_dismiss(move |_| {
                        UiMsg::Ui(super::msg::UiFact::WidgetOverlayDismiss {
                            slot,
                            key: widget_key.clone(),
                        })
                    });
            }
            fresh_ui::stack().children([anchor, layer])
        }
        // **The same node, and its two modes are one property.** A popup is
        // an `Overlay` that may escape the panel's clipping: `screen_space`
        // "escapes the panel's clipping and is painted at screen level",
        // otherwise it "keeps panel-clipped like `Overlay`". A layer already
        // distinguishes those — `within` names the region it may be placed
        // inside, and its absence means the frame. Before that existed these
        // would have been two mechanisms; the runtime has two (`overlays` and
        // `popups`), which is why.
        WidgetSpec::Popup {
            child,
            key,
            anchor,
            screen_space,
        } => {
            let k = match key.as_deref() {
                Some(k) if !k.is_empty() => fresh_ui::Key::Str(k.into()),
                _ => fresh_ui::Key::Str("popup".into()),
            };
            let slot = row().h(Sizing::Cells(0)).key(k.clone());
            // **Panel-inner coordinates, and the panel is what they are inner
            // to.** A description cannot turn one into a frame coordinate — it
            // does not know where the panel is — so it anchors to the body and
            // says how far inside. Which is also the difference `screen_space`
            // names: both are positioned in the panel's space, and only one is
            // *confined* to it.
            let l = fresh_ui::layer()
                .place(fresh_ui::Place::Over)
                .fit(fresh_ui::Fit::CLAMP);
            let l = match anchor {
                Some([r, c]) => l
                    .anchor(fresh_ui::Anchor::Node(super::panel::body_key()))
                    .offset(*c as i16, *r as i16),
                None => l.anchor(fresh_ui::Anchor::Node(k)),
            };
            let l = match screen_space {
                true => l,
                false => l.within(super::panel::body_key()),
            };
            fresh_ui::stack().children([slot, l.child(node(child, width, cx))])
        }
        // **A hit that is not the whole row.** Form layout (`label: [v]`)
        // restricts the press to the chip so a click on the label does not
        // flip the value — the settings dialog's long-standing contract — and
        // the runtime said that with a pair of byte offsets it compared a
        // clicked byte against. `entry_row_hit` splits the row there instead,
        // so the restriction is where the nodes are.
        WidgetSpec::Toggle {
            checked,
            label,
            focused,
            indeterminate,
            label_first,
            label_width,
            mnemonic,
            disabled,
            key,
        } => {
            let key = key.as_deref();
            let is_focused = !*disabled
                && match key.is_some_and(|k| !k.is_empty()) {
                    true => cx.is_focused(key),
                    false => *focused,
                };
            let mut extra: Vec<TextPropertyEntry> = Vec::new();
            let (mut entry, chip) = match label_first {
                true => crate::widgets::render_toggle_form(
                    *checked,
                    *indeterminate,
                    label,
                    is_focused,
                    *label_width,
                    cx.label_align,
                    width as u32,
                    cx.marker_gutter,
                ),
                false => {
                    // A label wider than its column wraps under itself
                    // (`render_toggle_rows`); the first row is the toggle's
                    // and the rest follow it, each answering the same press.
                    let mut rows = crate::widgets::render_toggle_rows(
                        *checked,
                        label,
                        is_focused,
                        cx.marker_gutter,
                        *label_width,
                        width as u32,
                    );
                    let mut e = rows.remove(0);
                    if let Some(m) = mnemonic {
                        if rows.is_empty() {
                            crate::widgets::apply_mnemonic(&mut e, label, m, is_focused);
                        }
                    }
                    extra = rows;
                    let end = e.text.len();
                    (e, (0, end))
                }
            };
            // The pointer lights the whole chip and label the way it lights a
            // button. Focus paints its own band, so hover only shows where
            // focus is not.
            // A disabled toggle is drawn dimmed and answers nothing.
            if *disabled {
                let dim = |e: &mut TextPropertyEntry| {
                    let mut style = e.style.clone().unwrap_or_default();
                    style.fg = Some(fresh_core::api::OverlayColorSpec::theme_key(
                        "ui.menu_disabled_fg",
                    ));
                    e.style = Some(style);
                    e.inline_overlays.clear();
                };
                dim(&mut entry);
                let first = entry_row(&entry, &cx.surface);
                if extra.is_empty() {
                    return first;
                }
                let mut nodes = vec![first];
                for mut e in extra {
                    dim(&mut e);
                    nodes.push(entry_row(&e, &cx.surface));
                }
                return col().children(nodes);
            }
            let hovered = cx.is_hovered(key) && !is_focused;
            if hovered {
                crate::widgets::apply_hover_band(&mut entry);
            }
            let event = crate::widgets::WidgetEvent {
                row_target: false,
                context_click: false,
                drag_source: false,
                widget_key: key.unwrap_or("").to_string(),
                widget_kind: "toggle",
                payload: serde_json::json!({ "checked": !checked }),
                event_type: "toggle",
                owner_key: None,
            };
            let first = entry_row_hit(&entry, chip, cx.slot, &cx.surface, event.clone());
            if extra.is_empty() {
                return first;
            }
            let mut nodes = vec![first];
            for mut e in extra {
                if hovered {
                    crate::widgets::apply_hover_band(&mut e);
                }
                let end = e.text.len();
                nodes.push(entry_row_hit(
                    &e,
                    (0, end),
                    cx.slot,
                    &cx.surface,
                    event.clone(),
                ));
            }
            col().children(nodes)
        }
        // **One row, one hit per option.** The runtime told the options
        // apart by comparing a clicked byte against a range per option;
        // `entry_row_hits` splits the row at those same edges so each
        // `(•) name` cell is its own target, and the kind's `on_pointer`
        // owns the index — the plugin sees the `change`, never the click.
        WidgetSpec::Radio {
            options,
            selected_index,
            label,
            focused,
            label_width,
            key,
        } => {
            use crate::widgets::kinds::radio as rd;
            let key = key.as_deref();
            let is_focused = match key.is_some_and(|k| !k.is_empty()) {
                true => cx.is_focused(key),
                false => *focused,
            };
            let selected = rd::resolve(options, *selected_index, key, cx.states);
            // A radio wider than its column wraps its options onto further
            // rows (`render_radio_rows`), each option still its own hit.
            let rows = crate::widgets::render_radio_rows(
                options,
                selected,
                label,
                is_focused,
                *label_width,
                cx.label_align,
                cx.marker_gutter,
                width as u32,
            );
            let hovered = cx.is_hovered(key) && !is_focused;
            let widget_key = key.unwrap_or("").to_string();
            let mut nodes: Vec<Node<UiMsg>> = rows
                .into_iter()
                .map(|mut r| {
                    if hovered {
                        crate::widgets::apply_hover_band(&mut r.entry);
                    }
                    let hits: Vec<_> = r
                        .options
                        .iter()
                        .map(|(index, range)| {
                            (
                                *range,
                                crate::widgets::WidgetEvent {
                                    row_target: false,
                                    context_click: false,
                                    drag_source: false,
                                    widget_key: widget_key.clone(),
                                    widget_kind: "radio",
                                    payload: serde_json::json!({ "index": index }),
                                    event_type: "radio_select",
                                    owner_key: None,
                                },
                            )
                        })
                        .collect();
                    entry_row_hits(&r.entry, cx.slot, &cx.surface, &hits)
                })
                .collect();
            match nodes.len() {
                1 => nodes.remove(0),
                _ => col().children(nodes),
            }
        }
        // **The first interactive variant, and the seam the rest ride.**
        //
        // Its *text* is the label; the frame is the node's own
        // (`button_node`, reading `Frame::BUTTON`). What moved first was the
        // hit: the runtime recorded a
        // `HitArea` spanning the row's bytes and a click was resolved by
        // scanning those ranges; the node carries the `WidgetEvent` half of
        // that same value and hands it over when it is pressed, so everything
        // downstream — `deliver_widget_hit`, the kind's `on_pointer`, the
        // plugin's `widget_event` — is untouched. The byte range does not come
        // with it: it said where the row was drawn, and the node is where the
        // row is.
        //
        // A disabled button has no hit at all, matching the runtime: the
        // renderer excludes it from the tab cycle, so a click that focused and
        // activated it would be acting on a stale focus.
        WidgetSpec::Button {
            label,
            focused,
            intent,
            key,
            disabled,
            bare,
            full_width,
            hover_style,
            focusable,
            style,
            hint,
            ..
        } => {
            let key = key.as_deref();
            // `focusable: false` drops the button from the Tab cycle, so it
            // can never be what focus is on — and must not render as though
            // it were. Several buttons sharing one key act as a single
            // control: the focus clamp lands on the one tabbable member, and
            // without this gate every other member paints itself focused too.
            let is_focused = !disabled
                && *focusable
                && match key.is_some_and(|k| !k.is_empty()) {
                    true => cx.is_focused(key),
                    false => *focused,
                };
            // A `hover_style` applies only while the pointer is on this
            // widget, and never to a disabled one — an inert control
            // advertising itself as live would lie.
            let hovered = !disabled && cx.is_hovered(key);
            let hover = hover_style.as_ref().filter(|_| hovered);
            let (n, natural) = button_node(
                label,
                *intent,
                *bare,
                is_focused,
                hovered,
                *disabled,
                cx.marker_gutter,
                *full_width,
                hover,
                style.as_ref(),
                &cx.surface,
            );
            // Its key, bold in the key-hint ink after the button, as the
            // tabs say theirs; one control, so one hit over both (the row
            // it is in sets it off from what follows: `parted`).
            let n = match hint.as_deref().filter(|h| !h.is_empty()) {
                Some(h) => {
                    let ink = Ink::new(Paint::key("ui.help_key_fg"), cx.surface.bg.clone())
                        .with_attrs(Attrs::BOLD)
                        .to_string();
                    row()
                        .h(Sizing::Cells(1))
                        .gap(1)
                        .children([n, text(h.to_string()).theme(ink)])
                }
                None => n,
            };
            let n = match disabled {
                true => n,
                false => hit_node(
                    n,
                    cx.slot,
                    crate::widgets::WidgetEvent {
                        row_target: false,
                        context_click: false,
                        drag_source: false,
                        widget_key: key.unwrap_or("").to_string(),
                        widget_kind: "button",
                        payload: serde_json::json!({}),
                        event_type: "activate",
                        owner_key: None,
                    },
                    // The whole row is the button, and it is one node: the
                    // press's byte is already the row's.
                    0,
                ),
            };
            // **A button that fills its row is never narrower than its
            // label.** In a row it flexes (`fills_row`), and a flexible child
            // adds only its floor to a measure that has no width yet (rule
            // L15): with none, a menu that hugs its rows measured each entry
            // at nothing and cut every label to the widest line that was not a
            // button. `node_in` hands it on to the wrapper the row flexes.
            match *full_width && hint.as_deref().is_none_or(str::is_empty) {
                true => n.min_w(natural),
                false => n,
            }
        }
        // **A border, drawn as a border.** The runtime draws this one as
        // *text*: `render_section_top_border` writes `╭─ label ─…─╮` into an
        // entry and `wrap_in_side_border` wraps every child row in `│ … │`,
        // because entries are all it has. So this is the first variant whose
        // migration is not cell-for-cell — the tree has a border, and using it
        // is the point.
        //
        // What is preserved exactly is the *geometry*, which is what anything
        // downstream depends on: one column of ring plus one of padding on
        // each side, so the child gets `panel_width - 4`, offset a row down
        // and two columns in. That is `inner_width` and `shift_channels`'
        // translation, stated as layout instead of as an arithmetic shift
        // applied to six recorded channels.
        WidgetSpec::LabeledSection { label, child, .. } => {
            // **Rounded, because that is what this box has always been —
            // heavy, when it is the card a card list has selected.**
            // `render_section_top_border` writes `╭─ label ─…─╮`; the fold's
            // border was unconditionally `┌┐└┘`, so describing the section
            // squared it off. `BorderStyle` is the description saying which
            // corner set it meant — see `fresh_ui::BorderStyle`.
            //
            // The heavy set with the border colour over it is
            // `mark_list_card_selected`'s marker, said here rather than
            // stamped over the cells this box had already drawn: the swap it
            // performed was `╭─│` for `┏━┃` plus `ui.popup_border_fg` on the
            // ring, which is one `BorderStyle` and one ink. The ring names the
            // legend too, which is how the label came out tinted when the
            // whole top row was recoloured. See the card list arm for the
            // other half of the marker and for why it is a redesign.
            // A box around a field that has the keys says so on its ring,
            // in the ink a focused field's brackets wear: a multi-line field
            // has no brackets, and its focused rows differ from the rest by
            // a shade of background that a dark theme all but hides.
            let child_focused = cx.is_focused(child.key());
            let (corners, ring) = match site.card_selected {
                false if child_focused => (
                    fresh_ui::BorderStyle::Rounded,
                    cx.surface
                        .clone()
                        .with_fg(Paint::key(crate::widgets::render::KEY_FOCUSED_BG))
                        .plus(Attrs::BOLD)
                        .to_string(),
                ),
                false => (fresh_ui::BorderStyle::Rounded, cx.surface.to_string()),
                true => (
                    fresh_ui::BorderStyle::Heavy,
                    cx.surface
                        .clone()
                        .with_fg(Paint::key("ui.popup_border_fg"))
                        .plus(Attrs::BOLD)
                        .to_string(),
                ),
            };
            // The child is handed the width less this box's four columns of
            // chrome, which is the contract `emit_completion_overlays` reads
            // when it widens a completion popup back out by four. Two of those
            // columns are on this side, so an overlay the child floats starts
            // two left of where the child does.
            let inner = node_in(
                child,
                width.saturating_sub(4).max(1),
                cx,
                Site {
                    axis: Axis::Down,
                    escape: 2,
                    ..site
                },
            );
            // **A frame around a filler fills.** A child that takes the rows
            // left over (an auto-sized tree) inside a box that hugs it gets
            // none: the box asks for its content, and the content's answer is
            // "whatever I am given". See `fills_down`.
            let fills = cx.fill && fills_down(&inner);
            let framed = col()
                .theme(ring.clone())
                .border_style(corners)
                .pad(1, 0)
                .child(inner);
            let framed = match fills {
                true => framed.h(Sizing::Flex(1)),
                false => framed,
            };
            match label.is_empty() {
                true => framed,
                // The legend rides the top edge, the way every other titled
                // frame in the shell does it — a transparent strip stacked
                // over the box rather than text spliced into the ring.
                // The strip is one row and says so. A `flex` filler under it
                // — there to push it to the top edge, which is where a
                // stack's children start anyway — made the legend column ask
                // for every row left in the form, and the box it labels is
                // three.
                false => {
                    let labelled = fresh_ui::stack().children([
                        framed,
                        col()
                            .pointer_mode(fresh_ui::PointerMode::Transparent)
                            .h(Sizing::Cells(1))
                            .children([row().h(Sizing::Cells(1)).children([
                                row().w(Sizing::Cells(2)),
                                text_runs([Run::themed(format!(" {label} "), ring)]),
                            ])]),
                    ]);
                    match fills {
                        true => labelled.h(Sizing::Flex(1)),
                        false => labelled,
                    }
                }
            }
        }
        // **The first kind whose state the tree owns** (C.2), and the reason
        // it could cross the boundary the others have not: `widgets::List`
        // windows its own rows out of a `viewport`, so the scroll is the
        // element's and `scrollbar()` is the bar — where the runtime windowed
        // the rows itself and reported an offset for the painter to draw one
        // from.
        //
        // Selection stays *controlled*: the plugin sets it, the host's key
        // dispatch moves it, and it arrives here each frame. The list's own
        // `Anchor` reveals it whenever it moves — "the owner passing a new one
        // down" included — which is the auto-clamp the runtime did by hand.
        //
        // The rows are still the runtime's: a `List`'s items arrive
        // pre-rendered, and what a row *says* is not this migration's
        // business. What moved is where it is, what a press on it means, and
        // who owns the window it sits in.
        WidgetSpec::List {
            items,
            item_specs,
            item_keys,
            selected_index,
            visible_rows,
            key,
            ..
        } if item_specs.is_empty() => {
            // **Built under a memo on what it reads**, so a frame in which
            // none of it changed reconciles by identity and describes no row:
            // the collections are compared as handles (`Same`), and a
            // mutation is what makes new ones.
            let props = ListRows {
                items: Same(items.clone()),
                keys: Same(item_keys.clone()),
                sel: live_list_selection(cx, key, *selected_index, items.len()),
                key: key.clone(),
                slot: cx.slot,
                surface: cx.surface.clone(),
                reveal: cx.scrollbar_reveal,
            };
            let node = keyed(fresh_ui::memo(props, list_rows), state_key(key));
            match visible_rows {
                Some(r) => node.h(Sizing::Cells(*r as u16)),
                // Height only. `flex(1)` set both axes, and a flexible width
                // on a column's cross axis is measured at the whole extent —
                // frame-wide under an `Auto` box. The width stays `Auto`;
                // the column stretches it.
                None => node.h(Sizing::Flex(1)),
            }
        }
        // **A card list is a list whose items are blocks.**
        //
        // `item_specs` makes each item a `WidgetSpec` of its own — the
        // orchestrator's session pills are a `LabeledSection` around a `Col`
        // of two `Row`s and a `Raw` — and the list stacks those blocks a band
        // at a time. Everything else about it is the plain list above: the
        // window is in items, the selection is the owner's, `-1` is a
        // controlled empty selection, and a press anywhere on the card
        // selects it.
        //
        // **Each card is described, not formatted.** This arm used to run the
        // immediate-mode collector once per card on every frame and stack the
        // rows that came back. `node_in` builds the item's own subtree
        // instead — the same recursion the panel body takes — which is
        // available because `node_body` is *total*: every `WidgetSpec`
        // variant has an arm, `WindowEmbed` included since it became a `Host`
        // leaf, and the wildcard under them is `unreachable_patterns`.
        //
        // **The cards are built here rather than inside the row builder**,
        // and that is a lifetime fact rather than a preference: `List`'s
        // builder is `'static`, and describing a card needs this panel's
        // `Ctx`, which borrows the instance-state map. Built up front, the
        // builder has owned nodes to hand back — `List::keyed`'s shape with
        // the windowed form's key function — and nothing is lost by it,
        // because a measured band describes every item anyway.
        //
        // **The band is measured, not counted.** `RowHeight::UniformMeasured`
        // lays every item out at the current width inside layout and takes
        // the tallest; the number that existed only because every card had
        // already been formatted into rows is now layout's answer to its own
        // question. Two caveats that mode carries are met here rather than
        // assumed. It measures with every row in `RowState::Normal`, and a
        // card is exactly as tall selected as not — the marker below is a
        // border style and a weight, and neither adds a row. And it describes
        // and discards the items once per measurement, so a card carrying
        // element state would pay a mount and an unmount for each one; the
        // pills carry none. The measurement is O(items) whenever this
        // description is rebuilt, which for the shell is still every frame —
        // the same order as the render-per-card it replaces, minus a whole
        // second rendering engine and the scratch state map it threw away.
        // What removes the "every frame" is memoisation (Phase 3.1), not
        // this.
        //
        // **The gutter is one column, reserved whether the bar is there or
        // not.** The runtime re-rendered every card one column narrower the
        // moment the list overflowed, so adding one session reflowed all of
        // them; the card asks for `width - 1` and keeps asking for it, which
        // is the same column whether the bar carves a gutter or — the dock's
        // case — floats over it and carves none.
        //
        // **A short card pads below itself, not around itself.** The band is
        // the tallest card's, and a card handed the band as its own height
        // would draw its box that tall. So the row is a column holding the
        // card at its natural height, and the difference stays blank under
        // it: the `blank_list_row`s the runtime emitted, said as layout.
        //
        // **The selection marker is a description now, and that is a redesign
        // rather than a port.** `render::mark_list_card_selected` is defined
        // over rendered cells — it rewrites `╭─│` into `┏━┃`, bolds the entry
        // and tints the leading and trailing bars, deliberately avoiding a
        // background band because one "reads garish over a multi-row card".
        // None of that survives as cell surgery here and none of it needs to:
        // `selected` travels down the [`Site`] to the card's own box, which
        // picks `BorderStyle::Heavy` over `Rounded` and tints its ring, while
        // the subtree's surface ink carries `+bold`, which every run built
        // under it inherits. The three facts are the same three — heavy
        // frame, bold text, no band — said by the description that draws them
        // instead of stamped over what it drew. A card that is not a box gets
        // the weight and no frame, which is what the substitution did with no
        // glyphs to swap. `a_selected_card_is_marked_in_its_own_glyphs` still
        // pins the glyphs and now pins where they come from.
        WidgetSpec::List {
            item_specs,
            item_keys,
            selected_index,
            visible_rows,
            key,
            ..
        } if !item_specs.is_empty() => {
            use std::rc::Rc;
            let card_width = width.saturating_sub(1).max(1);
            let sel = live_list_selection(cx, key, *selected_index, item_specs.len());
            // The bold half of the marker. Said on the surface every arm
            // already reads, so it reaches the whole card without a second
            // rule per kind — `ink_of` merges an overlay's attributes over
            // the ones under it rather than replacing them.
            let marked = Ctx {
                surface: cx.surface.clone().plus(Attrs::BOLD),
                ..cx.clone()
            };
            // **A card with no box of its own is marked by the band.** The
            // heavy frame is the boxed card's marker; a card that is a row
            // of labels — a package browser's line — has no frame to make
            // heavy, and bold alone is all but invisible on a one-line row.
            // So it wears what a plain list's selected row wears: the
            // selection ground, over the row (`row_theme` below) and under
            // its own runs (this surface), which have to agree cell for cell
            // — see [`row_surface`]. Which marker a card gets is read off its
            // kind, so a list of boxes and a list of rows each say the right
            // thing without the owner choosing.
            let banded = Ctx {
                surface: row_surface(fresh_ui::widgets::RowState::Selected, &cx.surface)
                    .plus(Attrs::BOLD),
                ..cx.clone()
            };
            let boxed: Rc<Vec<bool>> = Rc::new(
                item_specs
                    .iter()
                    .map(|item| matches!(item, WidgetSpec::LabeledSection { .. }))
                    .collect(),
            );
            let cards: Rc<Vec<Node<UiMsg>>> = Rc::new(
                item_specs
                    .iter()
                    .enumerate()
                    .map(|(i, item)| {
                        let selected = i as i32 == sel;
                        col().w(Sizing::Cells(card_width)).child(node_in(
                            item,
                            card_width,
                            match (selected, boxed[i]) {
                                (true, true) => &marked,
                                (true, false) => &banded,
                                (false, _) => cx,
                            },
                            site.down()
                                .on_selected_card(selected)
                                .on_banded_card(selected && !boxed[i]),
                        ))
                    })
                    .collect(),
            );
            let n = cards.len();
            let keys = item_keys.clone();
            let list_key = key.clone().unwrap_or_default();
            let slot = cx.slot;
            let hit_keys = keys.clone();
            let list = fresh_ui::List::windowed(
                n,
                {
                    let keys = keys.clone();
                    move |i| fresh_ui::Key::Str(keys[i].clone().into())
                },
                move |i| cards[i].clone(),
            )
            .focusable(false)
            .row_height(fresh_ui::RowHeight::UniformMeasured)
            .scrollbar_gutter()
            .scrollbar_when(cx.scrollbar_reveal)
            .scrollbar_theme(bar_ink())
            .row_theme({
                let plain = cx.surface.to_string();
                let hover = cx
                    .surface
                    .clone()
                    .with_bg(Paint::key("ui.menu_hover_bg"))
                    .to_string();
                let band =
                    row_surface(fresh_ui::widgets::RowState::Selected, &cx.surface).to_string();
                let boxed = boxed.clone();
                move |i, st| match st {
                    fresh_ui::widgets::RowState::Hover => hover.clone(),
                    // A boxed card is marked in its own glyphs, not by a
                    // band; a card with no box takes the band.
                    fresh_ui::widgets::RowState::Selected
                    | fresh_ui::widgets::RowState::SelectedBlur
                        if !boxed.get(i).copied().unwrap_or(true) =>
                    {
                        band.clone()
                    }
                    _ => plain.clone(),
                }
            })
            .on_activate_handler(Rc::new(move |i, e: &fresh_ui::Event| {
                let item_key = hit_keys[i].clone();
                Some(UiMsg::Ui(super::msg::UiFact::WidgetHit {
                    slot,
                    event: crate::widgets::WidgetEvent {
                        row_target: true,
                        context_click: true,
                        drag_source: false,
                        widget_key: item_key.clone(),
                        widget_kind: "list",
                        payload: serde_json::json!({
                            "index": i,
                            "key": item_key,
                            "list_key": list_key,
                        }),
                        event_type: "select",
                        owner_key: Some(list_key.clone()),
                    },
                    byte: None,
                    clicks: e.clicks,
                }))
            }));
            // **`-1` is a controlled empty selection, not "no opinion"** —
            // the same rule the plain list states above, and the card list
            // was the arm still missing it. Left to its own the element
            // selects row zero, which here would ask the window to reveal a
            // card the owner did not pick.
            let list = list.selection(match sel >= 0 {
                true => Some(sel as usize),
                false => None,
            });
            let node = keyed(fresh_ui::ComponentExt::node(list), state_key(key));
            match visible_rows {
                Some(r) => node.h(Sizing::Cells(*r as u16)),
                // Height only. `flex(1)` set both axes, and a flexible width
                // on a column's cross axis is measured at the whole extent —
                // frame-wide under an `Auto` box. The width stays `Auto`;
                // the column stretches it.
                None => node.h(Sizing::Flex(1)),
            }
        }
        // **A tree is a flat list whose expansion belongs to the host's
        // instance state.**
        //
        // `WidgetSpec::Tree` is not the library's `Tree`: it arrives already
        // flattened, each node carrying a `depth` and a `has_children` flag;
        // its `expanded_keys` is a seed, and the live set is the widget's
        // instance state, which the kind's handlers and `SetExpandedKeys`
        // write. The library's `Tree` builds its own nesting and owns
        // `expanded` in element state, so it would be a second owner of that
        // one fact. What this is, is a controlled list of pre-rendered rows —
        // `widgets::List`, again.
        //
        // Which nodes are *visible* is the resolved set ([`live_tree`])
        // applied to the flat array, and `collect_visible_tree_indices` is
        // that rule.
        // Reused rather than restated: an ancestor-open walk written twice is
        // two answers to "what is on screen".
        //
        // Each row carries up to three hits — the disclosure glyph expands,
        // the checkbox toggles, the rest selects — which is why a row had to
        // stop being one target.
        // **A tree of cards scrolls in rows, so the rows are the content.**
        //
        // With `card_borders` a node is a folder header one row tall or a
        // bordered card `item_height + 2` tall, and the runtime's offset is a
        // *row* into the flattened list: a card straddling either edge is
        // emitted and clipped. A window that snapped to whole nodes would be a
        // different behaviour, so this is a `viewport` over every visible row
        // — the library's cells-scrolling window, which clips at both edges by
        // construction and owns the offset itself.
        //
        // The rows are the runtime's, and so is most of the marking: a
        // selected card gets a box frame rather than a band, because a band
        // "reads garish over a multi-row card". Which frame is this module's,
        // and it depends on what the card is standing next to — the heavy one
        // everywhere, and in the dock the seamless tab, which is
        // [`open_card_edge`] and [`tab_scoop`] together.
        WidgetSpec::Board { columns, key, .. } => board_node(spec, columns, key, width, cx),
        WidgetSpec::Tree {
            nodes,
            item_keys,
            selected_index,
            visible_rows,
            key,
            expanded_keys,
            checkable,
            indent_cols,
            item_height,
            card_borders,
            toggle_on_click: _,
            wheel_step,
            columns: _,
        } if *card_borders => {
            let crate::widgets::kinds::tree::Resolved {
                selected: sel_abs,
                expanded,
            } = live_tree(cx, key, *selected_index, expanded_keys);
            let tree_key = key.clone().unwrap_or_default();
            // The same two memos as the plain arm below: the owner's
            // projection, and the subtree on everything it reads.
            let (visible, expanded) = cx
                .projections
                .visible(&tree_key, nodes, item_keys, expanded);
            // **One marked card per panel.** Outside the dock — where the
            // selected card is the open tab, there whatever has focus — a
            // card tree whose panel has its focus on *another tree* does not
            // mark its cursor. A panel of several card trees side by side (a
            // board of columns) otherwise wore a heavy frame in every column,
            // and which one the keys would act on was anyone's guess. Focus on
            // any other control (a filter field over the cards) leaves the
            // cursor showing.
            let focus_elsewhere = !cx.focus_key.is_empty()
                && !cx.is_focused(key.as_deref())
                && matches!(
                    cx.states.get(&cx.focus_key),
                    Some(crate::widgets::WidgetInstanceState::Tree { .. })
                );
            let sel_abs = match cx.slot != Slot::Dock && focus_elsewhere {
                true => -1,
                false => sel_abs,
            };
            let props = CardTreeRows {
                nodes: Same(nodes.clone()),
                keys: Same(item_keys.clone()),
                visible: Same(visible),
                expanded: Same(expanded),
                sel_abs,
                key: key.clone(),
                h_pan: cx.h_pan.get(&tree_key).copied().unwrap_or(0),
                slot: cx.slot,
                checkable: *checkable,
                indent_cols: *indent_cols,
                item_height: *item_height,
                surface: cx.surface.clone(),
                width,
                hovered_item_key: cx.hovered_item_key.clone(),
                reveal: cx.scrollbar_reveal,
                visible_rows: *visible_rows,
                wheel_step: *wheel_step,
            };
            let rows = keyed(fresh_ui::memo(props, tree_rows_cards), rows_key(key));
            // **The memo is what the enclosing column sizes**, not the window
            // built inside it: a component node carries its own sizing. Left
            // `Auto`, a tree that fills (`visibleRows` omitted) was measured
            // as content and took every row still free when its turn came —
            // the rows declared after it (a dialog's key hints) got none.
            match visible_rows {
                None => rows.h(Sizing::Flex(1)),
                Some(_) => rows,
            }
        }
        WidgetSpec::Tree {
            nodes,
            item_keys,
            selected_index,
            visible_rows,
            key,
            expanded_keys,
            checkable,
            indent_cols,
            item_height,
            card_borders,
            toggle_on_click: _,
            wheel_step,
            columns,
        } if !*card_borders => {
            let crate::widgets::kinds::tree::Resolved {
                selected: sel_abs,
                expanded,
            } = live_tree(cx, key, *selected_index, expanded_keys);
            let tree_key = key.clone().unwrap_or_default();
            // The projection is the owner's, kept until the collections or
            // the expansion change; and the subtree is built under a memo on
            // everything it reads, so a frame in which none of that moved
            // walks no node and describes no row.
            let (visible, expanded) = cx
                .projections
                .visible(&tree_key, nodes, item_keys, expanded);
            let props = TreeRows {
                nodes: Same(nodes.clone()),
                keys: Same(item_keys.clone()),
                visible: Same(visible),
                expanded: Same(expanded),
                sel_abs,
                key: key.clone(),
                h_pan: cx.h_pan.get(&tree_key).copied().unwrap_or(0),
                slot: cx.slot,
                checkable: *checkable,
                indent: *indent_cols,
                surface: cx.surface.clone(),
                width,
                columns: columns.clone(),
                reveal: cx.scrollbar_reveal,
                visible_rows: *visible_rows,
                wheel_step: *wheel_step,
                fill: cx.fill,
                // Only a tree whose rows change under the pointer carries
                // it: the memo compares this, and a pointer moving over any
                // other tree must not rebuild its rows.
                hovered_item_key: if nodes.iter().any(|n| {
                    n.text
                        .properties
                        .contains_key(crate::widgets::render::HOVER_ACTION_PROPERTY)
                }) {
                    cx.hovered_item_key.clone()
                } else {
                    String::new()
                },
            };
            let rows = keyed(fresh_ui::memo(props, tree_rows_plain), rows_key(key));
            // **The memo is what the enclosing column sizes**, not the window
            // built inside it: a component node carries its own sizing. Left
            // `Auto`, a tree that fills (`visibleRows` omitted) was measured
            // as content and took every row still free when its turn came —
            // the rows declared after it (a dialog's key hints) got none.
            match visible_rows {
                None => rows.h(Sizing::Flex(1)),
                Some(_) => rows,
            }
        }
        // **A multi-line field's rows are built one at a time, from lines.**
        //
        // The collector windows the document itself, reports the offset on a
        // `LayoutBox`, and the panel's scrollbar pass draws a bar over the
        // rightmost column from it — the last kind whose bar the painter drew.
        // The window is the tree's instead: a `List::windowed` over one row
        // per line, with the library's own bar, and the caret is what it
        // reveals.
        //
        // **What made that cheap is that a text area wraps once, up front.**
        // `render::text_area_geom` splits the value on `\n` and soft-wraps
        // each line to the field width, so the row `i` is a function of its
        // byte range and of five facts resolved once for the whole value —
        // width, focus, the selection in line coordinates, the caret's line,
        // and the placeholder. Those are `render::text_area_geom`, and
        // `render::text_area_row` is the row; the collector is built from the
        // same two, so there is one answer per row rather than two that can
        // drift. This arm therefore formats the rows the window asks for and
        // no others, where it used to ask the collector for the whole
        // document on every frame so that the list could window the answer.
        //
        // A label stays out of the window: it is its own row above the
        // viewport, which is where the collector put it too — it emitted the
        // label as row zero and windowed only the text under it, and scrolling
        // it away would be a different field.
        WidgetSpec::Text {
            rows,
            min_rows,
            max_rows,
            label,
            value,
            key,
            cursor_byte,
            focused,
            placeholder,
            field_width,
            full_width,
            block_caret,
            sel_start,
            sel_end,
            markdown,
            ..
        } if *rows > 1 && !*markdown => {
            use crate::widgets::kinds::text as tx;
            use crate::widgets::render as fmt;
            let k = key.as_deref().filter(|k| !k.is_empty());
            // A keyed widget takes focus from the host's resolved focus key;
            // an unkeyed one falls back to the spec's initial-only hint. Same
            // rule the collector applies, and `resolve` is the same call it
            // makes for the value and the caret. Its stored window is
            // deliberately not read: the viewport owns that one now, and
            // reading a fold another party wrote at another width is the
            // disagreement 2.1 exists to end.
            let is_focused = match k {
                Some(_) => cx.is_focused(k),
                None => *focused,
            };
            let st = tx::resolve(value, *cursor_byte, true, k, cx.states);
            let doc = std::rc::Rc::new(st.editor.value());
            let caret_byte = match is_focused {
                true => st.editor.flat_cursor_byte() as i32,
                false => -1,
            };
            let selection = tx::selection_of(&st.editor, is_focused, (*sel_start, *sel_end));
            // **Wrapped at the width layout gives the box, every layout.** The
            // rows are a fold of the value at a width, and the only width that
            // is real is the one this node is laid out at — not the one the
            // description arithmetic handed down, which a row sharing its
            // width with a button, or a scrollbar gutter, makes a guess. So
            // the block is built in a layout reader from its constraints; the
            // description's `width` is only the fallback for an unbounded
            // measure.
            let (placeholder, label) = (placeholder.clone(), label.clone());
            let (fw, fullw, gutter) = (*field_width, *full_width, cx.marker_gutter);
            let (rows, min_rows, max_rows) = (*rows, *min_rows, *max_rows);
            let widget_key = k.unwrap_or("").to_string();
            let (slot, surface) = (cx.slot, cx.surface.clone());
            let places = places_cursor(cx);
            let block_caret = *block_caret;
            let bar = cx.scrollbar_reveal;
            let state_key = spec_state_key(spec);
            let fallback_width = width;
            // A box of a fixed row count knows its height before layout: say
            // so, or the reader stretches to whatever it is offered (a tight
            // constraint, a root). One that grows with its text is `Auto` —
            // its content's height at the width it is laid out at.
            let fixed_height =
                (max_rows == 0).then(|| rows.max(1) as u16 + u16::from(!label.is_empty()));
            let reader = fresh_ui::layout_reader(move |info: fresh_ui::LayoutInfo| {
                let max_w = info.constraints.max_w;
                let width = match max_w > 0 && max_w < u16::MAX {
                    true => max_w,
                    false => fallback_width,
                };
                let geom = std::rc::Rc::new(fmt::text_area_geom(
                    &doc,
                    caret_byte,
                    selection,
                    is_focused,
                    placeholder.as_deref(),
                    // A multi-line field takes the plugin's `field_width`
                    // verbatim — the rows fill the panel width themselves —
                    // and its label is its own row, so neither the
                    // form-column rule nor the gutter reserve applies.
                    tx::effective_text_field_width(fullw, true, &label, width as u32, fw, gutter),
                    width as u32,
                ));
                // **How tall the editing region is.** `rows`, as the plugin
                // said — or, for a box that grows with its text, as many rows
                // as the value wraps to at this width, between `min_rows` and
                // `max_rows`, past which it scrolls.
                let height = tx::text_area_height(rows, min_rows, max_rows, geom.rows() as u32);
                // **The window is padded out, because the editing region is a
                // block.** A field asked for six rows and given a two-line
                // document draws four blank rows under them — `text_area_row`
                // answers for a line past the end with a padded blank, which
                // is what keeps the focused input-bg rectangle rectangular
                // rather than the shape of the text in it.
                let n = geom.rows().max(height as usize);
                // "Selected" here means "the row the caret is on". The list
                // keeps it in view on *every* layout, not just the one after it
                // moved (`List::follow_selection`) — at this width and this
                // height, whichever frame they arrive on — and a wheel over the
                // box wins until the caret next moves: the token is the caret's
                // byte and the document's length, so typing, a paste or a caret
                // key re-arms it.
                let sel = is_focused.then(|| geom.cursor_line());
                let token = ((caret_byte.max(0) as u64) << 32) ^ doc.len() as u64;
                let list =
                    fresh_ui::List::windowed(n, |i| fresh_ui::Key::Str(i.to_string().into()), {
                        let (doc, geom) = (doc.clone(), geom.clone());
                        let widget_key = widget_key.clone();
                        let surface = surface.clone();
                        move |i| {
                            let (mut e, caret) = fmt::text_area_row(&doc, &geom, i);
                            // A modal surface paints the caret as a reversed
                            // cell in the row itself — there is no hardware
                            // cursor over a modal — and the tree's own marker
                            // still goes where `row_pieces` puts it, which is
                            // what a non-modal surface's cursor follows.
                            if block_caret {
                                if let Some(b) = caret {
                                    tx::push_block_caret_overlay(&mut e, b);
                                }
                            }
                            // Clicking any row of the editing region focuses
                            // the field — one hit per row, stated where the
                            // row is.
                            let mine: Vec<((usize, usize), crate::widgets::WidgetEvent)> =
                                match widget_key.is_empty() {
                                    true => Vec::new(),
                                    false => vec![(
                                        (0, e.text.len()),
                                        crate::widgets::WidgetEvent {
                                            row_target: false,
                                            context_click: false,
                                            drag_source: false,
                                            widget_key: widget_key.clone(),
                                            widget_kind: "text",
                                            payload: serde_json::json!({}),
                                            event_type: "focus",
                                            owner_key: None,
                                        },
                                    )],
                                };
                            match mine.is_empty() && caret.is_none() {
                                true => entry_row(&e, &surface),
                                false => row_pieces(
                                    &e,
                                    slot,
                                    &surface,
                                    &mine,
                                    caret,
                                    Fill::ToRowEnd,
                                    places,
                                ),
                            }
                        }
                    })
                    .focusable(false)
                    .scrollbar_when(bar)
                    .scrollbar_theme(bar_ink())
                    // The rows carry their own colours — a focused field paints
                    // its own background band per row — so the list's row states
                    // must not paint over them.
                    .row_theme({
                        let plain = surface.to_string();
                        move |_, _| plain.clone()
                    })
                    .selection(sel)
                    .follow_selection(token);
                let body = keyed(fresh_ui::ComponentExt::node(list), state_key.clone())
                    .h(Sizing::Cells(height as u16));
                match label.is_empty() {
                    true => body,
                    false => {
                        col().children([entry_row(&fmt::text_area_label(&label), &surface), body])
                    }
                }
            });
            match fixed_height {
                Some(h) => reader.h(Sizing::Cells(h)),
                None => reader,
            }
        }
        // **A markdown document is a wrapped run in a viewport.** The whole
        // rendered document is one logical string (`markdown_document`, the
        // indent already breakable), wrapped by *layout* at the width it
        // settled on, with a byte of that string as the one coordinate the
        // caret, the selection, a press and the key path share. The caret is
        // a one-byte wash and a selection is a wider one — the block caret
        // this surface always had, said as a byte rather than a row overlay.
        // A press answers with `Event::text_byte`, the run captures the
        // pointer for the drag, and `Up`/`Down` are resolved host-side from
        // the rows the tree shaped (`PanelHost::prose_vertical_key`). The
        // document's state holds the document, so Copy yields it.
        //
        // This was the last widget kind whose description ran the old
        // immediate-mode renderer inside `build` — a full re-shape of the
        // document per frame, to recover a caret row — and the reason the
        // text projection outlived every other consumer.
        WidgetSpec::Text {
            rows,
            label,
            value,
            key,
            ..
        } if *rows > 1 => {
            use fresh_ui::{Event, GestureKind, MouseButton};
            let doc = crate::widgets::kinds::text::markdown_document(value, cx.markdown);
            let text_len = doc.text.trim_end_matches('\n').len();
            let wk = key.as_deref().filter(|k| !k.is_empty());
            let editor = wk.and_then(|k| cx.states.get(k)).and_then(|st| match st {
                crate::widgets::WidgetInstanceState::Text { editor, .. } => Some(editor),
                _ => None,
            });
            let mut run = text_runs(
                entry_runs(&doc, &[], &cx.surface)
                    .into_iter()
                    .map(|(_, r)| r),
            )
            .wrapping(fresh_ui::desc::Wrap::Hanging);
            if let Some(k) = wk {
                run = run.key(prose_run_key(k));
            }
            if let (Some(k), Some(ed)) = (wk, editor) {
                if cx.is_focused(Some(k)) {
                    let caret = ed.flat_cursor_byte().min(text_len);
                    match ed.selection_flat_range() {
                        Some((a, b)) if a != b => {
                            run = run.selection_bytes(
                                a.min(b).min(text_len)..a.max(b).min(text_len),
                                "ui.popup_selection_fg/ui.popup_selection_bg",
                            );
                        }
                        // **A caret, not a one-byte selection.** It was the
                        // latter: the range from the caret to the next
                        // character, washed reversed. A selection is the cells
                        // its bytes are *drawn* in, and the byte at the end of
                        // a rendered line is the `\n` the wrap dropped — drawn
                        // nowhere — so the caret painted nothing at all and
                        // vanished the moment a click or a drag put it there.
                        // `block_caret_byte` is placed through the run's own
                        // `cell_of`, which answers the trailing edge of a row
                        // like every other position.
                        _ => {
                            run = run.block_caret_byte(
                                caret,
                                cx.surface.clone().plus(Attrs::REVERSED).to_string(),
                            );
                        }
                    }
                }
            }
            let body = match wk {
                None => run,
                Some(k) => {
                    let slot = cx.slot;
                    let (kp, km, kr) = (k.to_string(), k.to_string(), k.to_string());
                    fresh_ui::gesture(run)
                        .on(
                            GestureKind::Press,
                            std::rc::Rc::new(move |e: &Event| {
                                if e.button != MouseButton::Left {
                                    return None;
                                }
                                let byte = e.text_byte?;
                                e.capture_pointer();
                                e.stop();
                                Some(UiMsg::Ui(super::msg::UiFact::WidgetProsePress {
                                    slot,
                                    widget: kp.clone(),
                                    byte,
                                    mods: e.mods,
                                }))
                            }),
                        )
                        .on(
                            GestureKind::Move,
                            std::rc::Rc::new(move |e: &Event| {
                                // A move is this run's drag only while it holds
                                // the pointer; a bare hover across it is not one
                                // and must travel on — and the drag itself must
                                // not, or a pointer crossing a terminal pane
                                // mid-selection has its motion forwarded into
                                // that PTY (what the deleted `PointerGrab`
                                // guard used to stop).
                                if !e.captured {
                                    return None;
                                }
                                e.stop();
                                Some(UiMsg::Ui(super::msg::UiFact::WidgetProseDrag {
                                    slot,
                                    widget: km.clone(),
                                    byte: e.text_byte,
                                    // Which end the pointer left by: only the
                                    // description has the rectangle to say.
                                    above: e.local.y < 0,
                                }))
                            }),
                        )
                        .on(
                            GestureKind::Release,
                            std::rc::Rc::new(move |e: &Event| {
                                e.stop();
                                Some(UiMsg::Ui(super::msg::UiFact::WidgetProseRelease {
                                    slot,
                                    widget: kr.clone(),
                                }))
                            }),
                        )
                }
            };
            let port = fresh_ui::viewport(body)
                .anchor_to(cx.reveal.clone())
                .h(Sizing::Cells(*rows as u16))
                .scrollbar_when(cx.scrollbar_reveal)
                .scrollbar_theme(bar_ink());
            let port = keyed(port, spec_state_key(spec));
            match label.is_empty() {
                true => port,
                false => col().children([
                    entry_row(&TextPropertyEntry::text(label), &cx.surface),
                    port,
                ]),
            }
        }
        // **The first of the five collected variants to stop being collected.**
        //
        // A `Dropdown` is a trigger row and, when it is up, a floating list —
        // and neither half needed the collector. What it needed was the
        // collector's *formatter* (`render_dropdown` for the `[value ▼]` row,
        // and the option rows the pop-over paints), which is a pure function
        // of the spec and the resolved state, and the two rules the collector
        // buried in its walk: where the selection and the open flag come from,
        // and which column the list drops under. Those are now
        // `kinds::dropdown`'s `resolve`, `popup_of` and `anchor_col`, called
        // from here and from the collector both, so there is one copy of each.
        //
        // What goes away is the round trip. `collected` ran the whole
        // immediate-mode render to get rows and byte ranges, threw the state it
        // wrote into a scratch map, and then rebuilt nodes from the cells — so
        // a press was resolved by matching a byte range in a row the painter
        // had produced. Here the trigger *is* the node the press lands on, and
        // the pop-over hangs off it.
        //
        // The state is still read from `cx.states` rather than held by the
        // element: `selected_index` is what the plugin is told about through
        // `dropdown_select`, so it is model state and belongs to the host. The
        // *open* flag is view state and should become the element's — that is
        // 2.1, and it needs the runtime to stop writing it in its own walk
        // first.
        WidgetSpec::Dropdown {
            options,
            selected_index,
            label,
            focused,
            label_width,
            open,
            scroll_offset,
            placeholder,
            key,
        } => {
            use crate::widgets::kinds::dropdown as dd;
            let key = key.as_deref();
            // A keyed widget takes focus from the host's resolved focus key; an
            // unkeyed one falls back to the spec's initial-only `focused` hint.
            let is_focused = match key.is_some_and(|k| !k.is_empty()) {
                true => cx.is_focused(key),
                false => *focused,
            };
            let st = dd::resolve(
                options,
                *selected_index,
                *open,
                key,
                cx.states,
                is_focused,
                !placeholder.is_empty(),
            );
            // The placeholder is the closed button's only, never the list's; it
            // is measured with the options so choosing does not resize the button.
            let with_placeholder: Vec<String>;
            let (shown, shown_index) = match placeholder.is_empty() {
                true => (options.as_slice(), st.selected),
                false => {
                    with_placeholder = std::iter::once(placeholder.clone())
                        .chain(options.iter().cloned())
                        .collect();
                    (with_placeholder.as_slice(), st.selected + 1)
                }
            };
            let rendered = crate::widgets::render_dropdown(
                shown,
                shown_index,
                label,
                is_focused,
                *label_width,
                cx.label_align,
                st.open,
                *scroll_offset,
                cx.marker_gutter,
            );
            let widget_key = key.unwrap_or("").to_string();
            // A click on the `[value ▼]` button toggles the option list; a
            // click on the label does not. The hit is the button's range, and
            // `deliver_widget_hit` does the rest — the kind's `on_pointer`
            // owns both the open flag and the index, so the plugin never sees
            // this raw.
            let trigger = entry_row_hit(
                &rendered.entry,
                rendered.button_range,
                cx.slot,
                &cx.surface,
                crate::widgets::WidgetEvent {
                    row_target: false,
                    context_click: false,
                    drag_source: false,
                    widget_key: widget_key.clone(),
                    widget_kind: "dropdown",
                    payload: serde_json::json!({}),
                    event_type: "dropdown_toggle",
                    owner_key: None,
                },
            );
            if !st.open {
                return trigger;
            }
            // The list shows its *highlight*, which is not the value until
            // it is committed; the shared pop-up list's window follows it on
            // every layout (`popup_list::window`, inside `popup_of`).
            let popup = dd::popup_of(
                options,
                st.highlight,
                *scroll_offset,
                &cx.hovered_popup_row,
                &widget_key,
                crate::widgets::kinds::dropdown::anchor_col(
                    &rendered.entry.text,
                    rendered.button_range.0,
                ),
            );
            // **The row is named, not just the parent** — the same reason
            // `rows_with_hits` names it. The layer resolves to this rectangle
            // either way, but naming it says so to the *dismissal* as well: a
            // press on the trigger is a press on the thing the list belongs
            // to, so it closes the list once instead of dismissing it and
            // letting the trigger's own toggle re-open it in the same press.
            let anchor = dropdown_anchor_key(cx.slot, &widget_key);
            row().key(anchor.clone()).h(Sizing::Cells(1)).children([
                trigger,
                popup_layer(&popup, cx).anchor(fresh_ui::Anchor::Node(anchor)),
            ])
        }
        // **The single-line field stops going through the collector** — the
        // second of the five to leave it, after `Dropdown`. The multi-line arm
        // above has since followed it, so what is left on the collector is a
        // markdown document view, which is a different renderer.
        //
        // A single-line field is one row and, when the plugin has pushed
        // candidates, a list floating under it — and neither half needed the
        // collector. What it needed was the collector's *formatter*
        // (`render_text_input` for the `label: [value]` cell, and the
        // separator / item / border rows the completion box paints), plus the
        // rules the collector had buried in its walk: where the value, cursor
        // and candidate list come from, how the label is padded into the form
        // column, how wide the value cell is left, where the focus-marker
        // gutter shifts everything, and how the candidate window is clamped.
        // Those are now `kinds::text`'s `resolve`, `single_line` and
        // `completion_popup`, called from here and from the collector both, so
        // there is one copy of each.
        //
        // What goes away is the round trip. `collected` ran the whole
        // immediate-mode render to get one row and its byte ranges, threw the
        // state it wrote into a scratch map, and rebuilt the node from the
        // cells — so a click that has to land on a *column* of the value was
        // resolved by matching a byte range in a row the painter had produced.
        //
        // The state is still read from `cx.states`: the value and the cursor
        // are what the plugin is told about through `text_change`, and the
        // candidate list is what it pushed through `SetCompletions`. Making
        // the field's own view state — the horizontal window — the element's
        // is 2.1, and it needs the runtime to stop writing it in its own walk
        // first. Until then the window `render_text_input` picks here is
        // *read*, never written back: the runtime's pass persists it, and this
        // description reads what that pass last left.
        WidgetSpec::Text {
            value,
            cursor_byte,
            focused,
            label,
            placeholder,
            rows,
            field_width,
            max_visible_chars,
            full_width,
            completions: _,
            completions_visible_rows,
            min_rows: _,
            max_rows: _,
            block_caret,
            sel_start,
            sel_end,
            label_width,
            read_only: _,
            // `markdown` only means anything to a multi-line field — the arm
            // above owns that — so a one-row field renders as input chrome
            // whatever it says.
            markdown: _,
            combo,
            elide,
            key,
        } if *rows <= 1 => {
            use crate::widgets::kinds::text as tx;
            let key = key.as_deref();
            // A keyed widget takes focus from the host's resolved focus key; an
            // unkeyed one falls back to the spec's initial-only `focused` hint.
            let is_focused = match key.is_some_and(|k| !k.is_empty()) {
                true => cx.is_focused(key),
                false => *focused,
            };
            let st = tx::resolve(value, *cursor_byte, false, key, cx.states);
            // **The window becomes the element's here.**
            //
            // Which character the value starts at is a fold — "move just far
            // enough that the caret shows" depends on where the window already
            // was — and it lived in the runtime's registry, written by its
            // walk at the width the *registry* recorded while this description
            // draws at the width layout gave. The two agree only while those
            // widths do. [`windowed`] gives it to the element, which is the
            // one party that renders it, at the one width that is real. The
            // registry's value seeds the cell on mount and is not read again.
            //
            // The candidate list's forward-only offset is the same shape and
            // is *not* moved: it still comes from `st`, because it is the
            // runtime's `SetCompletions` state that carries it. Named so the
            // remaining half is visible.
            let ed = st.editor.clone();
            let label_s = label.clone();
            let placeholder_s = placeholder.clone();
            let key_s = key.map(|k| k.to_string());
            let keep_end = *elide == fresh_core::api::Elide::Head;
            let (fw, mvc, fullw, bc, sel, lw, la, gutter) = (
                *field_width,
                *max_visible_chars,
                *full_width,
                *block_caret,
                (*sel_start, *sel_end),
                *label_width,
                cx.label_align,
                cx.marker_gutter,
            );
            let build_line = move |window: u32, w32: u32| {
                tx::single_line(
                    &ed,
                    window,
                    &label_s,
                    placeholder_s.as_deref(),
                    fw,
                    mvc,
                    fullw,
                    bc,
                    sel,
                    lw,
                    la,
                    is_focused,
                    key_s.as_deref(),
                    gutter,
                    w32,
                    keep_end,
                )
            };
            // Measured once, before the builder moves into the window: the
            // value's column does not depend on the window, and nor does where
            // the field's `[…]` ends — the `]` is the row's last one.
            let (value_col, field_end) = {
                let probe = build_line(st.scroll, width as u32);
                let text = &probe.entry.text;
                let end = text
                    .rfind(']')
                    .map(|b| crate::primitives::display_width::str_width(&text[..b]) as u32 + 1);
                (probe.value_col, end)
            };
            // One press or none — an unkeyed field has none, because an event
            // with no widget to name could not say what it focused — spanning
            // the whole row, and the caret's marker rides in the same split:
            // the `block_caret` overlay is already on the entry, and this is
            // the *cell* the host drops a hardware cursor into.
            // **Where the list stands decides how it is framed.** Inside a
            // `LabeledSection` (`site.escape` columns of chrome) it joins the
            // section's frame: as wide as the section, its candidates lined up
            // under the value. Anywhere else there is no frame to join, so it
            // is a box of its own, drawn the way a dropdown's option list is:
            // bordered, directly under the field and exactly as wide as its
            // `[…]`, its candidates starting in the value's column — rather
            // than a section-wide strip that ran past the dialog's edge.
            let list_open = !st.completions.is_empty();
            let field_start = value_col.saturating_sub(1);
            let boxed = match (site.escape, field_end) {
                (0, Some(end)) if end > field_start + 2 => Some(end - field_start),
                _ => None,
            };
            // A combo field's arrow turns over while its list is up.
            let combo = *combo;
            let make_field = {
                let (slot, surface) = (cx.slot, cx.surface.clone());
                let places = places_cursor(cx);
                let (state, seed) = (state_key(&key.map(|k| k.to_string())), st.scroll);
                move |w32: u32| {
                    let build_line = build_line.clone();
                    let surface = surface.clone();
                    windowed(state.clone(), seed, move |window| {
                        let mut line = build_line(window, w32);
                        let arrow = match combo {
                            true => tx::mark_combo(&mut line, list_open),
                            false => None,
                        };
                        let next = line.scroll;
                        // A combo box's arrow is a press of its own — it toggles
                        // the list rather than placing the caret — listed first
                        // so it wins the cell over the row's `focus`.
                        let toggle = arrow.zip(line.event.clone()).map(|(at, e)| {
                            let toggle = crate::widgets::WidgetEvent {
                                event_type: "combo_toggle",
                                payload: serde_json::json!({}),
                                ..e
                            };
                            (at, toggle)
                        });
                        let hits: Vec<((usize, usize), crate::widgets::WidgetEvent)> = toggle
                            .into_iter()
                            .chain(
                                line.event
                                    .into_iter()
                                    .map(|event| ((0, line.entry.text.len()), event)),
                            )
                            .collect();
                        let node = match hits.is_empty() && line.caret.is_none() {
                            true => entry_row(&line.entry, &surface),
                            false => row_pieces(
                                &line.entry,
                                slot,
                                &surface,
                                &hits,
                                line.caret,
                                Fill::ToRowEnd,
                                places,
                            ),
                        };
                        (node, next)
                    })
                }
            };
            // **A field that fills its row is sized by layout** (R5): its
            // value cell is as wide as what the row leaves it — beside a
            // `Browse…` button, say — read from the width this node is laid
            // out at, not guessed from the terminal's by the plugin. The row
            // gives such a field the flexible share (`fills_row`).
            let field = match fullw {
                true => {
                    let fallback = width as u32;
                    fresh_ui::layout_reader(move |info: fresh_ui::LayoutInfo| {
                        let max_w = info.constraints.max_w;
                        let w = match max_w > 0 && max_w < u16::MAX {
                            true => max_w as u32,
                            false => fallback,
                        };
                        make_field(w)
                    })
                }
                false => make_field(width as u32),
            };
            let (frame, popup_cols, lead, float_x) = match boxed {
                Some(cols) => (tx::CompletionFrame::Box, cols, 0, field_start as i16),
                None => (
                    tx::CompletionFrame::Section,
                    width as u32,
                    tx::completion_lead(value_col, site.escape as u32),
                    -(site.escape as i16),
                ),
            };
            let Some(popup) = tx::completion_popup(
                &st.completions,
                *completions_visible_rows,
                popup_cols,
                st.completion_index,
                st.completion_navigated,
                st.completion_scroll,
                lead,
                frame,
            ) else {
                return field;
            };
            // **The candidate list is one float, not one float per row.**
            //
            // The collector emits it as N+2 *overlay rows* and
            // `rows_with_hits` gives each its own layer, which is the shape an
            // immediate-mode renderer can express — a row is all it has. A box
            // that clamps row by row is not the same box: near the frame's
            // bottom edge each row clamps independently and the list piles up
            // on the last one. One layer holding the rows clamps as a unit,
            // which is what a floating box means, and it is the shape the
            // described `Dropdown`'s pop-over already has.
            //
            // It is *not* [`popup_layer`], though, because this box's chrome
            // is not that box's. A completion list has no top border of its
            // own: its first row is a dashed separator that paints *over* the
            // enclosing `LabeledSection`'s bottom border, so the two read as
            // one frame — and its side walls and its scrollbar column live in
            // the row text itself (`render_completion_item_overlay`), not in a
            // `Draw::Border`. Wrapping it in a bordered box would draw a
            // second frame around a frame. Its placement and dismissal are
            // the shared pop-up's, though — see the layer below.
            //
            // The rows are `panel_width + 4` wide because they re-add the
            // section chrome they paint over, so the float starts `escape`
            // columns left of the child — see [`Site::escape`].
            let ground = Ink::new(Paint::key(BASE_FG), Paint::key("ui.popup_bg")).to_string();
            // Which rows are candidates: a section-joined list leads with its
            // separator row; a box's rows are all candidates. A candidate row
            // of a keyed field answers a press by accepting it
            // (`completion_pick`), naming its absolute index.
            let first_item = match frame {
                tx::CompletionFrame::Section => 1,
                tx::CompletionFrame::Box => 0,
            };
            let pick = |i: usize| -> Option<crate::widgets::WidgetEvent> {
                let k = key.filter(|k| !k.is_empty())?;
                let at = i.checked_sub(first_item)?;
                (at < popup.visible as usize).then(|| crate::widgets::WidgetEvent {
                    row_target: true,
                    context_click: false,
                    drag_source: false,
                    widget_key: k.to_string(),
                    widget_kind: "text",
                    payload: serde_json::json!({ "index": popup.scroll as usize + at }),
                    event_type: "completion_pick",
                    owner_key: None,
                })
            };
            let ground_ink = Ink::new(Paint::key(BASE_FG), Paint::key("ui.popup_bg"));
            let box_rows: Vec<Node<UiMsg>> = popup
                .rows
                .iter()
                .enumerate()
                .map(|(i, e)| {
                    let body = match pick(i) {
                        Some(hit) => {
                            entry_row_hit_boxed(e, (0, e.text.len()), cx.slot, &ground_ink, hit)
                        }
                        None => entry_row(e, &cx.surface),
                    };
                    row().h(Sizing::Cells(1)).theme(ground.clone()).child(body)
                })
                .collect();
            // Section-joined rows carry their own walls; a box's walls are its
            // node's border, in the same ink a dropdown's list takes.
            let list_node = match frame {
                tx::CompletionFrame::Section => col().children(box_rows),
                tx::CompletionFrame::Box => col()
                    .theme(
                        Ink::new(Paint::key("ui.popup_border_fg"), Paint::key("ui.popup_bg"))
                            .to_string(),
                    )
                    .border()
                    .children(box_rows),
            };
            // **Both halves take the wheel, because the runtime's rule was
            // "the popup's own box, or the field's".** `Text::on_wheel` reads
            // the notch as a statement about the candidate list wherever on
            // the widget it lands, and the field is the part of the widget
            // that is easiest to be over while reading the list under it.
            // Wrapped separately rather than around the `stack`: the box is a
            // layer's child and is hit on a path of its own.
            let wheel_key = key.unwrap_or_default();
            let slot = cx.slot;
            fresh_ui::stack().children([
                wheel_to_widget(field, cx.slot, wheel_key),
                // **The shared pop-up's placement and dismissal** — the same
                // as a dropdown's list (`popup_layer`): directly under the
                // field, where the section's bottom border is, or above it
                // when the frame has no room below; and a press outside the
                // list closes it (`UiFact::WidgetPopupDismiss`), as Escape
                // does from the keyboard.
                //
                // **Except a press on the field itself.** Anchored on the
                // field's own focus wrapper (the row it lays out in), the
                // layer counts its field as its trigger rather than as
                // outside: a press there is the field's — the caret moves, or
                // the combo arrow toggles the list — and does not also close
                // the list first, which left the arrow reopening a list the
                // same press had just closed. An unkeyed field has no wrapper
                // to name and keeps the parent.
                fresh_ui::layer()
                    .anchor(match key.filter(|k| !k.is_empty()) {
                        Some(k) => fresh_ui::Anchor::Node(widget_focus_key(k)),
                        None => fresh_ui::Anchor::Parent,
                    })
                    .place(fresh_ui::Place::Below)
                    .offset(float_x, 0)
                    .fit(fresh_ui::Fit::FLIP.or(fresh_ui::Fit::CLAMP))
                    .dismiss(fresh_ui::Dismiss::OUTSIDE_POINTER)
                    .on_dismiss(move |_| UiMsg::Ui(super::msg::UiFact::WidgetPopupDismiss { slot }))
                    .child(float_route(
                        wheel_to_widget(list_node, cx.slot, wheel_key),
                        cx.slot,
                    )),
            ])
        }
        // **The dual list stops going through the collector** — the third of
        // the five, after `Dropdown` and the single-line field.
        //
        // It never scrolled, which is why it crossed the coverage boundary
        // early and then sat behind the adapter anyway: it emits every row it
        // has, so there was no bar to lose and nothing but the round trip
        // keeping it there.
        //
        // The rules the collector buried in its walk are now
        // `kinds::dual_list`'s `resolve`, `header_row`, `body_row`,
        // `label_row` and `hint_row`, called from the collector and from here
        // both. `resolve` is the interesting one: which column the keyboard
        // drives and where each cursor sits survive in instance state, the
        // included set is sanitized against *this* spec's options, and each
        // cursor is clamped into its own column — because the option set can
        // change under a stored state and a cursor left past the end of a
        // shortened column would mark a row that is no longer there.
        //
        // **Each row carries two press targets, and the ranges come back with
        // the row.** A dual list's row is two cells side by side, each its own
        // `dual_focus` target, and `Some` means exactly what the collector's
        // `is_some()` guard meant: a value occupies the cell, so it can be
        // pressed. Handing the ranges back with the row is the point — a
        // caller given only the rendered text would have to measure it to find
        // where the columns are, and re-deriving geometry from painted output
        // is the duplication this migration exists to remove.
        WidgetSpec::DualList {
            options,
            included,
            excluded,
            label,
            focused,
            active_included,
            available_cursor,
            included_cursor,
            hint,
            visible_rows,
            key,
        } => {
            use crate::widgets::kinds::dual_list as dl;
            let key = key.as_deref();
            // A keyed widget takes focus from the host's resolved focus key; an
            // unkeyed one falls back to the spec's initial-only `focused` hint.
            let is_focused = match key.is_some_and(|k| !k.is_empty()) {
                true => cx.is_focused(key),
                false => *focused,
            };
            let st = dl::resolve(
                options,
                &dl::DualListSeed {
                    included,
                    excluded,
                    active_included: *active_included,
                    available_cursor: *available_cursor as usize,
                    included_cursor: *included_cursor as usize,
                },
                key,
                cx.states,
                is_focused,
            );
            let col_w = crate::widgets::render::dual_col_width(width as u32);
            let widget_key = key.unwrap_or("").to_string();
            let mut kids: Vec<Node<UiMsg>> = Vec::new();
            if let Some(e) = dl::label_row(label) {
                kids.push(entry_row(&e, &cx.surface));
            }
            kids.push(entry_row(&dl::header_row(&st, col_w), &cx.surface));
            for i in 0..st.body_rows(*visible_rows) {
                let r = dl::body_row(options, &st, i, col_w);
                let hits: Vec<((usize, usize), crate::widgets::WidgetEvent)> =
                    [(r.available, "available"), (r.included, "included")]
                        .into_iter()
                        .filter_map(|(range, column)| {
                            let (byte_start, byte_end) = range?;
                            Some((
                                (byte_start, byte_end),
                                crate::widgets::WidgetEvent {
                                    row_target: false,
                                    context_click: false,
                                    drag_source: false,
                                    widget_key: widget_key.clone(),
                                    widget_kind: "dual_list",
                                    payload: serde_json::json!({
                                        "column": column,
                                        "index": i,
                                    }),
                                    event_type: "dual_focus",
                                    owner_key: None,
                                },
                            ))
                        })
                        .collect();
                kids.push(match hits.is_empty() {
                    true => entry_row(&r.entry, &cx.surface),
                    false => entry_row_hits(&r.entry, cx.slot, &cx.surface, &hits),
                });
            }
            if let Some(e) = dl::hint_row(hint) {
                kids.push(entry_row(&e, &cx.surface));
            }
            col().children(kids)
        }
        // **A hole in the panel, at the rectangle layout gives it.**
        //
        // The runtime reserved this by emitting `rows` blank lines the width
        // of the panel and then *overlaying* the window's own paint on top of
        // them afterwards, from a rectangle it reconstructed out of the
        // panel's inner area plus the row and column the blanks landed on.
        // That is the reconstruct-from-paint shape this migration exists to
        // remove, and here it is simply a leaf: the description says how tall
        // the hole is, layout says where it is, and the fold hands the window
        // painter the rectangle it produced.
        //
        // Width is the panel's, which is what the blanks said too. Height is
        // the spec's `rows`, unchanged — a plugin sizes its own embed.
        WidgetSpec::WindowEmbed {
            window_id, rows, ..
        } => fresh_ui::host(super::frame::embed_host_id(window_id))
            .h(Sizing::Cells((*rows).min(u16::MAX as u32) as u16)),
        // A picture: a leaf as tall as the spec says, which the host painter
        // draws the picture into — the same leaf shape as an embed.
        //
        // **It starts where the panel's text does.** A panel that keeps a
        // focus-marker gutter opens every row two columns in, so the
        // picture's leaf does too: placed at the column's edge, it started
        // left of the heading above it, under the column beside it.
        //
        // **Focused, a bar runs down its gutter.** The `▸` marker a control
        // has on its row would mark one row of a picture, which a window
        // can scroll away; a bar down the picture's side shows on every row
        // that shows. Without a gutter it runs down the picture's first
        // column.
        WidgetSpec::Image {
            handle, rows, key, ..
        } => {
            let h = Sizing::Cells((*rows).min(u16::MAX as u32) as u16);
            let leaf = fresh_ui::host(super::frame::image_host_id(*handle)).h(h);
            let focused = cx.is_focused(key.as_deref())
                && crate::widgets::kinds::focusable_key(spec).is_some();
            // A filled column, not a glyph: a block glyph leaves a gap
            // between rows in a terminal whose lines are spaced.
            let bar = || {
                row().w(Sizing::Cells(1)).h(h).theme(
                    cx.surface
                        .clone()
                        .with_bg(Paint::key(IMAGE_FOCUS_BAR))
                        .to_string(),
                )
            };
            match (cx.marker_gutter, focused) {
                (true, _) => {
                    let gutter = crate::primitives::display_width::str_width(
                        crate::widgets::render::focus_gutter_prefix(false, true),
                    ) as u16;
                    let side = match focused {
                        true => row()
                            .w(Sizing::Cells(gutter))
                            .h(h)
                            .children([bar(), row().w(Sizing::Flex(1)).h(h)]),
                        false => row().w(Sizing::Cells(gutter)).h(h),
                    };
                    row().h(h).children([side, leaf.w(Sizing::Flex(1))])
                }
                (false, true) => row().h(h).children([bar(), leaf.w(Sizing::Flex(1))]),
                (false, false) => leaf,
            }
        }
        // **Unreachable, and the attribute is the proof**: the arms above are
        // exhaustive over `WidgetSpec`, which is what lets a card list build
        // its items through `node_in` without asking whether they are
        // describable. Kept so that a variant added to the vocabulary is loud
        // in debug and empty in release rather than silently dropping a
        // panel's content.
        #[allow(unreachable_patterns)]
        other => {
            debug_assert!(false, "widget variant not covered: {other:?}");
            row().h(Sizing::Cells(0))
        }
    }
}

/// One row of the dock's active card, with its right edge opened.
///
/// **The card keeps its own light glyphs; what changes is the last one.** A
/// border row's closing corner becomes another `─`, so the rule runs on to
/// where the wall is and [`tab_scoop`] turns it back with `╯` above and `╮`
/// below; a content row's closing `│` becomes a space, so the row flows into
/// the editor with no wall between them. The left border, the text and every
/// overlay on it are untouched — and so are the byte offsets, because the
/// glyph replaced is the row's last.
///
/// The emphasis is [`crate::widgets::render::mark_list_card_selected`]'s,
/// minus its glyph swap: the heavy frame is a marker for a card that has
/// nothing else to say selection with, and the tab says it by *shape*, which
/// no theme can wash out either.
fn open_card_edge(entry: &mut TextPropertyEntry) {
    let end = entry.text.trim_end_matches('\n').len();
    if let Some(edge) = entry.text[..end].chars().next_back() {
        let open = match edge {
            '╮' | '╯' => Some('─'),
            '│' => Some(' '),
            _ => None,
        };
        if let Some(open) = open {
            entry
                .text
                .replace_range(end - edge.len_utf8()..end, open.encode_utf8(&mut [0u8; 4]));
        }
    }
    let mut st = entry.style.clone().unwrap_or_default();
    st.bold = true;
    // `trim_start`: tree cards indent nested rows by depth, so the border
    // glyph may sit after leading spaces.
    let head = entry.text.trim_start();
    if head.starts_with('╭') || head.starts_with('╰') {
        // A pure border row, so a whole-row fg tints the whole rule.
        st.fg = Some(OverlayColorSpec::theme_key("ui.popup_border_fg"));
        entry.style = Some(st);
        return;
    }
    // A content row holds the session's text after the left border. A
    // whole-row fg would repaint that text, so only the border glyph is
    // tinted — and there is only one of them now.
    entry.style = Some(st);
    if let Some(bar) = entry.text.find('│') {
        entry
            .inline_overlays
            .push(fresh_core::text_property::InlineOverlay {
                start: bar,
                end: bar + '│'.len_utf8(),
                style: OverlayOptions {
                    fg: Some(OverlayColorSpec::theme_key("ui.popup_border_fg")),
                    bold: true,
                    ..Default::default()
                },
                properties: Default::default(),
                unit: fresh_core::text_property::OffsetUnit::Byte,
            });
    }
}

/// The dock's divider, interrupted across the active card's rows: `╯` where
/// the card's top rule meets it, spaces beside the card's open rows, `╮`
/// where its bottom rule does.
///
/// **The band never travels.** The two halves of the seamless tab are the
/// card's rows ([`open_card_edge`]) and this, and what they have to agree
/// about is *which rows* — a fact that was a screen band in the painter, read
/// back off the cells it had just written. Here the scoop is declared by the
/// card itself and anchored to the card's own block, so layout answers where
/// the band is, in the same frame that drew it: [`fresh_ui::Anchor::Node`] on
/// the key the block already carries, placed `RightOf` it, which is the
/// column's last cell because the block is as wide as the panel's rows.
///
/// **A layer, because the divider is drawn under it.** `dock::grip_ink` draws
/// one `│` per row of the whole column and does not know a card is there;
/// this is out of flow, so it paints above that column and takes those cells
/// back. It claims no pointer: the cell it covers is still the width grip's
/// to drag.
///
/// `start` and `rows` are the block's own place in the tree's content, and
/// they are here for the one thing layout will not do: a card scrolled half
/// out of the window still *has* a rectangle, and a scoop placed against it
/// would land on the toolbar above the list or the column below it. The
/// enclosing viewport's window is what says whether the whole card is on
/// screen, and inside the viewport it is there for the asking — this is the
/// guard the painter spelled as "only when both border rows survived".
fn tab_scoop(block: fresh_ui::Key, start: u32, rows: u32, surface: &Ink) -> Node<UiMsg> {
    let ink = surface
        .clone()
        .with_fg(Paint::key("ui.popup_border_fg"))
        .to_string();
    fresh_ui::layout_reader(move |i: fresh_ui::LayoutInfo| {
        let hidden = || row().h(Sizing::Cells(0));
        // Three rows at the least: a rule, something between, a rule.
        let Some(win) = i.scroll_window.filter(|_| rows >= 3) else {
            return hidden();
        };
        let (top, bottom) = (i64::from(start), i64::from(start + rows));
        let (win_top, win_bottom) = (i64::from(win.y), i64::from(win.y) + i64::from(win.h));
        if top < win_top || bottom > win_bottom {
            return hidden();
        }
        let ink = ink.clone();
        fresh_ui::layer()
            .anchor(fresh_ui::Anchor::Node(block.clone()))
            .place(fresh_ui::Place::RightOf)
            .pointer_mode(fresh_ui::PointerMode::Ignore)
            .child(col().children((0..rows).map(|r| {
                let glyph = match r {
                    0 => "╯",
                    r if r + 1 == rows => "╮",
                    _ => " ",
                };
                fresh_ui::text(glyph)
                    .theme(ink.clone())
                    .w(Sizing::Cells(1))
                    .h(Sizing::Cells(1))
            })))
    })
    .h(Sizing::Cells(0))
}

/// **A fold the element owns**, for a builder that computes one while it
/// renders.
///
/// Most of what the widget runtime kept in its instance-state map is a
/// *derivation* — a clamp, a sanitize, a focus gate — recomputed identically on
/// every read, so storing it only made the render walk a second writer. Those
/// have been deleted. What is left is the other kind: a value whose own
/// previous value is an input. "Move the window just far enough that the caret
/// is visible" answers differently for the same caret depending on where the
/// window already sat, so it cannot be recomputed and has to be remembered.
///
/// A component's state is the right home for it, and the argument is the one
/// `fresh_ui::widgets::FieldState` already makes about a caret: it exists
/// exactly as long as the thing is on screen. Held instead in a host-side map,
/// the fold is written by whoever renders first at whatever width *they* were
/// working at, and read by whoever renders second — which for a text field
/// meant the runtime deciding the window at the width its registry recorded
/// while the description drew it at the width layout gave.
///
/// `build` is handed the current value and returns its node together with the
/// value this render chose. `seed` is used once, on mount.
fn windowed(
    key: Option<fresh_ui::Key>,
    seed: u32,
    build: impl Fn(u32) -> (Node<UiMsg>, u32) + 'static,
) -> Node<UiMsg> {
    struct Windowed {
        seed: u32,
        build: std::rc::Rc<dyn Fn(u32) -> (Node<UiMsg>, u32)>,
    }
    impl fresh_ui::Component<UiMsg> for Windowed {
        type State = std::cell::Cell<u32>;

        fn init(&self, _cx: &mut fresh_ui::InitCx<'_, UiMsg>) -> std::cell::Cell<u32> {
            std::cell::Cell::new(self.seed)
        }

        /// **Written during the build, through a `Cell`.**
        ///
        /// `build` takes `&Self::State`, which is the right signature: a
        /// component's state is not the reconciler's to mutate mid-build, and
        /// nothing here asks it to. This is the component's own scratch — no
        /// reconciliation decision reads it, and `memo` compares props — so
        /// interior mutability is the whole mechanism, and no library change
        /// was needed to own a fold.
        fn build(
            &self,
            w: &std::cell::Cell<u32>,
            _cx: &mut fresh_ui::BuildCx<'_, UiMsg>,
        ) -> Node<UiMsg> {
            let (node, next) = (self.build)(w.get());
            w.set(next);
            node
        }
    }
    let n = fresh_ui::ComponentExt::node(Windowed {
        seed,
        build: std::rc::Rc::new(build),
    });
    keyed(n, key)
}

/// Send a float's wheel and hover where the rows behind it would have sent
/// them.
///
/// **A layer is the first thing asked at a point, and a hit does not continue
/// past it.** So a pop-over or an overlay row that answers only presses does
/// not let a wheel *through* — it eats it, and the list under the pointer
/// stops scrolling the moment a float covers it. Every float in a panel owes
/// this, which is why it is one function: the same statement `shell::settings`
/// makes about its own box, for the same reason.
///
/// A float that has something better to say about the wheel says it *inside*
/// this and stops there — [`wheel_to_widget`] on the candidate list, whose
/// notch belongs to a window the runtime holds. This is the default, not the
/// only answer.
fn float_route(n: Node<UiMsg>, slot: Slot) -> Node<UiMsg> {
    let route = move |e: &fresh_ui::Event| -> Option<UiMsg> {
        e.stop();
        match (slot, e.kind) {
            // The floating panel owns its pointer through its own layer, and
            // a float over it swallows what it covers, as a pane's does.
            (Slot::Floating, _) => None,
            // The dock is not a modal: its column answers each gesture with a
            // fact of its own, and a float over it swallows what it covers —
            // the notch included, since the column's own lists are viewports
            // that would otherwise take a wheel aimed at the float.
            (Slot::Dock, _) => None,
            // A sidebar section is a described interior like the dock's, and
            // its rows scroll themselves; a float over it swallows the
            // notch, as a pane's does.
            (Slot::Sidebar(_), _) => None,
            // A pane-mounted panel's float covers the panel and nothing else:
            // there is no scrolling surface *behind* it to hand the notch on
            // to the way the dock's column takes it, and `e.stop()` above has
            // already kept it off the pane underneath. So the float swallows
            // it, which is what no fact means here.
            (Slot::Pane(_), _) => None,
            // The settings dialog and its entry stack are exclusive layers;
            // a float over either swallows what it covers.
            (Slot::Settings | Slot::SettingsEntry, _) => None,
            // The prompt card is mouse-modal already; a float over its
            // toolbar swallows what it covers, as a pane's does.
            (Slot::PromptToolbar, _) => None,
        }
    };
    let mut n = fresh_ui::gesture(n);
    for kind in [fresh_ui::GestureKind::Wheel, fresh_ui::GestureKind::Move] {
        n = n.on(kind, std::rc::Rc::new(route));
    }
    n
}

/// Send a wheel over this node to the named widget's own `on_wheel`.
///
/// **The tree names the widget; the runtime moves the window.** The text
/// projection's box arena, which used to resolve a wheel by rectangle, is in
/// the wrong coordinate space for a described panel and is deleted; for every
/// scrolling surface but one that costs nothing, because the surface is a
/// `viewport` and the library scrolls it. The one it does cost is a `Text`'s
/// completion list, whose window lives in `WidgetInstanceState::Text` — so the
/// half the tree can do is say *which* widget was under the pointer, which is
/// exactly what the arena was consulted for. See [`UiFact::WidgetWheel`].
/// Claim the **sideways** notch on a rows widget and send it to the runtime.
///
/// The vertical notch is the library's — the description gives the element a
/// viewport and it scrolls. Sideways has no such window to move: the rows
/// arrive fitted to the panel's width, so the only thing that can honour a pan
/// is the runtime that fits them. This names the widget and lets the vertical
/// notch through untouched, so the two axes keep their separate owners.
///
/// Issue #1580.
fn pan_to_widget(n: Node<UiMsg>, slot: Slot, widget_key: &str) -> Node<UiMsg> {
    if widget_key.is_empty() {
        return n;
    }
    let key = widget_key.to_string();
    fresh_ui::gesture(n).on(
        fresh_ui::GestureKind::Wheel,
        std::rc::Rc::new(move |e: &fresh_ui::Event| {
            // Vertical is not ours: let it reach the viewport beneath.
            if e.axis != fresh_ui::Axis::Horizontal {
                return None;
            }
            e.stop();
            Some(UiMsg::Ui(super::msg::UiFact::WidgetPan {
                slot,
                widget: key.clone(),
                delta: e.delta,
            }))
        }),
    )
}

fn wheel_to_widget(n: Node<UiMsg>, slot: Slot, widget_key: &str) -> Node<UiMsg> {
    // An unkeyed widget has no instance state, so it has no window to move and
    // nothing to name — and claiming the notch anyway would swallow it on the
    // way to whatever *can* scroll. Unreachable for the one caller (candidates
    // arrive in instance state, which only a keyed widget has), and stated
    // rather than assumed because the next caller may not have that guarantee.
    if widget_key.is_empty() {
        return n;
    }
    let key = widget_key.to_string();
    fresh_ui::gesture(n).on(
        fresh_ui::GestureKind::Wheel,
        std::rc::Rc::new(move |e: &fresh_ui::Event| {
            // Claimed here rather than passed on: the notch was aimed at this
            // list, and a float that let it through would scroll whatever the
            // list is covering. `float_route` says the same thing one node
            // out, and stopping here is what keeps it from saying it twice.
            e.stop();
            Some(UiMsg::Ui(super::msg::UiFact::WidgetWheel {
                slot,
                widget: key.clone(),
                delta: e.delta,
            }))
        }),
    )
}

/// An open dropdown's option list, as a layer hanging off its trigger's row.
///
/// **Not confined to the panel**: it "extends past the panel/modal border
/// instead of growing/clipping it", which is a layer that names no region —
/// the frame is its bounds. Each row selects an absolute option index, which
/// is the payload the runtime's own hit carries.
///
/// The rows arrive already windowed: `render_dropdown` clamps the scroll and
/// slices, and `row_indices` carries the absolute index of each. So there is
/// no scroll for the tree to own here and no bar to lose — which is why
/// `Dropdown` crosses through the adapter rather than waiting for a
/// substitution, unlike the kinds whose scrollbar the painter draws.
/// The row an open pop-over hangs off, by name.
///
/// Keyed per slot and per row because two panels can each have a list open,
/// and a key that collided would anchor one to the other's trigger.
/// The anchor a *described* `Dropdown`'s pop-over hangs off.
///
/// [`popup_anchor_key`] names a pop-over by the collector row it was emitted
/// at, which is what distinguishes two of them in one panel on that path. A
/// described dropdown has no row index — it is a node, built from its spec
/// alone — so it is named by the thing that actually identifies it: its widget
/// key. Two dropdowns in one panel therefore anchor apart whenever the plugin
/// keyed them, which is the same condition under which they can hold separate
/// instance state at all; an unkeyed pair shares the collector path's row-0
/// name, and shares its open flag too, so there is nothing further to tell
/// apart.
fn dropdown_anchor_key(slot: Slot, widget_key: &str) -> fresh_ui::Key {
    if widget_key.is_empty() {
        return popup_anchor_key(slot, 0);
    }
    let scope = match slot {
        Slot::Dock => "dock".to_string(),
        Slot::Floating => "floating".to_string(),
        Slot::Settings => "settings".to_string(),
        Slot::SettingsEntry => "settings_entry".to_string(),
        Slot::Pane(leaf) => format!("pane:{}", leaf.0 .0),
        Slot::Sidebar(i) => format!("sidebar:{i}"),
        Slot::PromptToolbar => "prompt_toolbar".to_string(),
    };
    fresh_ui::Key::Str(format!("widget_dropdown_anchor:{scope}:{widget_key}").into())
}

fn popup_anchor_key(slot: Slot, row: usize) -> fresh_ui::Key {
    let tag = match slot {
        Slot::Dock => "widget_popup_anchor:dock",
        Slot::Floating => "widget_popup_anchor:floating",
        Slot::Settings => "widget_popup_anchor:settings",
        Slot::SettingsEntry => "widget_popup_anchor:settings_entry",
        Slot::PromptToolbar => "widget_popup_anchor:prompt_toolbar",
        // A pane's tag carries its leaf, because two panes *can* each hold an
        // open pop-over: a mounted panel is a subtree now, and a `Dropdown`
        // inside one raises the same layer the dock's does.
        Slot::Pane(leaf) => {
            return fresh_ui::Key::Pair(
                format!("widget_popup_anchor:pane:{}", leaf.0 .0).into(),
                row as u64,
            )
        }
        Slot::Sidebar(i) => {
            return fresh_ui::Key::Pair(
                format!("widget_popup_anchor:sidebar:{i}").into(),
                row as u64,
            )
        }
    };
    fresh_ui::Key::Pair(tag.into(), row as u64)
}

fn popup_layer(p: &crate::widgets::PanelPopup, cx: &Ctx<'_>) -> Node<UiMsg> {
    // **A float sits on its own ground, not on its trigger's.** `cx.surface`
    // is whatever the widget that opened this is standing on — and in the
    // settings dialog that is the selected card's *band*, so every option in
    // the list came out painted in the selection colour and the one actually
    // selected was indistinguishable from the rest. The box names its ground
    // one line below; the rows are built from the same.
    let ground = Ink::new(Paint::key(BASE_FG), Paint::key("ui.popup_bg"));
    fn hover_row(slot: Slot, index: Option<usize>) -> fresh_ui::Handler<UiMsg> {
        std::rc::Rc::new(move |_: &fresh_ui::Event| {
            Some(UiMsg::Ui(super::msg::UiFact::WidgetPopupHover {
                slot,
                index,
            }))
        })
    }
    let rows: Vec<Node<UiMsg>> = p
        .entries
        .iter()
        .enumerate()
        .map(|(i, e)| match p.row_indices.get(i) {
            Some(idx) => entry_row_hit_boxed(
                e,
                (0, e.text.len()),
                cx.slot,
                &ground,
                crate::widgets::WidgetEvent {
                    row_target: true,
                    context_click: false,
                    drag_source: false,
                    widget_key: p.widget_key.clone(),
                    widget_kind: "dropdown",
                    payload: serde_json::json!({ "index": idx }),
                    event_type: "dropdown_select",
                    owner_key: None,
                },
            ),
            None => entry_row(e, &ground),
        })
        // The row's own hover, which nothing else can report: the runtime's
        // probe walks the panel's entries and a pop-over floats beside them.
        // See `UiFact::WidgetPopupHover`. A `gesture` of its own rather than
        // listeners on the piece the hit produced, because a row split into
        // several hit pieces is a plain `row` and only a gesture node listens.
        .enumerate()
        .map(|(i, n)| {
            fresh_ui::gesture(n)
                .on_enter(hover_row(cx.slot, p.row_indices.get(i).copied()))
                .on_leave(hover_row(cx.slot, None))
        })
        .collect();
    // A press anywhere in the box that is not on an option — its border — is
    // swallowed rather than allowed through: "so the modal isn't dismissed and
    // the list stays open". The runtime said that by testing the recorded
    // `popup_rect` before anything else; here the box is the rectangle and
    // taking the press is what claiming it means.
    let box_node = fresh_ui::gesture(
        col()
            .theme(
                Ink::new(Paint::key("ui.popup_border_fg"), Paint::key("ui.popup_bg")).to_string(),
            )
            .border()
            .children(rows),
    )
    .on(
        fresh_ui::GestureKind::Press,
        std::rc::Rc::new(|e: &fresh_ui::Event| {
            e.stop();
            None
        }),
    );
    let box_node = float_route(box_node, cx.slot);
    let slot = cx.slot;
    fresh_ui::layer()
        .anchor(fresh_ui::Anchor::Parent)
        .place(fresh_ui::Place::Below)
        .offset(p.anchor_col as i16, 0)
        .fit(fresh_ui::Fit::FLIP.or(fresh_ui::Fit::CLAMP))
        // **When it closes is the layer's to say.** A press outside an open
        // option list is spent closing it — that *is* the gesture, and the
        // list was in the way of it — and Escape means the same thing. Written
        // by hand it was written once (the settings dialog's own outside-click
        // rule) and missed once (the panel runtime had none, so a press inside
        // the dock but outside its dropdown left the list up).
        .dismiss(fresh_ui::Dismiss::OUTSIDE_POINTER.or(fresh_ui::Dismiss::ESCAPE))
        .on_dismiss(move |_| UiMsg::Ui(super::msg::UiFact::WidgetPopupDismiss { slot }))
        .child(box_node)
}

/// Whether a tree's rows take drops: it has a row that can be dragged
/// (`TreeNode::draggable`), and so somewhere to drag it to.
fn takes_drops(nodes: &[fresh_core::api::TreeNode]) -> bool {
    nodes.iter().any(|n| n.draggable)
}

/// **A tree row that takes drops**: the row whole, under a drag lifted from a
/// draggable row of its tree. It is a drop target by listening for
/// `GestureKind::Drop` — the library finds it under the pointer while the
/// drag holds the capture — and `row` is the row's own `select`, which is how
/// the applier knows where the drag is and where it landed.
///
/// A compact row is tinted by its list, which takes the drag's hover as
/// hover (`fresh_ui::GestureKind::DragEnter`). A card draws its hover band
/// from the panel's hover memo instead, so coming onto the row writes that
/// memo too, the way the pointer's own hover does.
fn drop_row(n: Node<UiMsg>, slot: Slot, row: crate::widgets::WidgetEvent) -> Node<UiMsg> {
    use fresh_ui::GestureKind;
    use std::rc::Rc;
    let (over, left, dropped) = (row.clone(), row.clone(), row);
    fresh_ui::gesture(n)
        .on(
            GestureKind::DragEnter,
            Rc::new(move |_: &fresh_ui::Event| {
                Some(UiMsg::Ui(super::msg::UiFact::WidgetDragOver {
                    slot,
                    event: over.clone(),
                }))
            }),
        )
        .on(
            GestureKind::DragLeave,
            Rc::new(move |_: &fresh_ui::Event| {
                Some(UiMsg::Ui(super::msg::UiFact::WidgetDragLeave {
                    slot,
                    event: left.clone(),
                }))
            }),
        )
        .on(
            GestureKind::Drop,
            Rc::new(move |_: &fresh_ui::Event| {
                Some(UiMsg::Ui(super::msg::UiFact::WidgetDrop {
                    slot,
                    event: dropped.clone(),
                }))
            }),
        )
}

/// Wrap a widget's node so a press on it delivers what that press means.
///
/// This is what replaces the byte-range scan. `deliver_widget_hit` — the
/// dispatch all three frontends share — takes a `WidgetEvent` and does the
/// rest: focus the owner, run the kind's `on_pointer`, fire the plugin's
/// event. It does not change; what changes is that the tree *finds* the
/// widget, by hit-testing a rectangle it laid out, instead of the host
/// reconstructing it from a row and a byte offset.
///
/// **And the event is all it carries.** Where the widget is is this node's
/// rectangle, so the row and byte range a `HitArea` also holds would be a
/// second answer to a question layout already answered — in the coordinate
/// space of rows this surface does not have. The caller hands the byte range
/// to `row_pieces` instead, which is where it belongs: it says where to *cut
/// the row*, not where the press was.
fn hit_node(
    n: Node<UiMsg>,
    slot: Slot,
    hit: crate::widgets::WidgetEvent,
    piece_at: usize,
) -> Node<UiMsg> {
    // **And the hover, for the same reason.** A widget's rectangle is what
    // answers "is the pointer on it", and this is the one wrapper every hit
    // piece goes through — a button, a list row, each of a tree row's three
    // targets — so one pair of listeners here is the whole vocabulary. What it
    // replaces is `update_widget_hover`: a second layout of the panel's spec
    // per motion event, hit-tested against the boxes it produced, followed by
    // a re-render request to the plugin.
    //
    // Only the panels. The settings dialog's rows carry their own hover facts
    // (`SettingsItemHover` and its siblings) onto settings state, and its
    // `Ctx` has no `hovered_key` to read, so a fact from here would be noise.
    //
    // **A pane's panel is one of the panels.** It was left out while
    // `update_widget_hover` was the only thing that lit a widget and it probed
    // two surfaces, so a mounted panel's controls did not answer the pointer
    // at all — the welcome page's links and cards stayed the same colour under
    // it. The memo the fact writes is the registry's, not a `Panel` record's,
    // because a pane has no slot to hold one.
    let hover = matches!(
        slot,
        Slot::Dock | Slot::Floating | Slot::Sidebar(_) | Slot::Pane(_)
    )
    .then(|| {
        let (widget, item) = (
            hit.widget_key.clone(),
            hit.payload
                .get("key")
                .and_then(|v| v.as_str())
                .unwrap_or_default()
                .to_string(),
        );
        move |entered: bool| {
            let (slot, widget, item) = (slot, widget.clone(), item.clone());
            std::rc::Rc::new(move |_: &fresh_ui::Event| {
                Some(UiMsg::Ui(super::msg::UiFact::WidgetHover {
                    slot,
                    widget: widget.clone(),
                    item: item.clone(),
                    entered,
                }))
            }) as fresh_ui::Handler<UiMsg>
        }
    });
    let n = fresh_ui::gesture(n).on(
        fresh_ui::GestureKind::Press,
        std::rc::Rc::new(move |e: &fresh_ui::Event| match e.button {
            fresh_ui::MouseButton::Left => {
                e.stop();
                // A row that can raise a menu says where the press landed,
                // as its right press does: a plugin that answers a click
                // with a menu anchors it at the pointer, not at a guess.
                let mut event = hit.clone();
                if hit.context_click {
                    if let Some(obj) = event.payload.as_object_mut() {
                        obj.insert("col".to_string(), serde_json::json!(e.pos.x.max(0)));
                        obj.insert("row".to_string(), serde_json::json!(e.pos.y.max(0)));
                    }
                }
                // The library's answer, not a column of our own: only the
                // shaping that drew the row knows where each character
                // landed in it. See `UiFact::WidgetHit::byte`.
                //
                // `text_byte` is measured from the start of the piece the
                // pointer is on, and the widget's breadcrumbs are measured
                // from the start of its row, so the piece says where it
                // began. For a hit drawn as one piece the two agree and
                // this adds nothing; for a field whose caret split its row
                // they do not.
                let byte = e.text_byte.map(|b| piece_at + b);
                // **A row that can be picked up acts on its release.** The
                // press lifts it — the library holds the pointer for the drag
                // and finds the row it is released on — and hands the press
                // over whole, to be delivered as the click it was if the
                // release comes back to this row.
                if hit.drag_source {
                    e.start_drag();
                    return Some(UiMsg::Ui(super::msg::UiFact::WidgetDragStart {
                        slot,
                        event,
                        byte,
                        clicks: e.clicks,
                    }));
                }
                Some(UiMsg::Ui(super::msg::UiFact::WidgetHit {
                    slot,
                    event,
                    byte,
                    clicks: e.clicks,
                }))
            }
            // **Only the kinds that declared the capability.** A right press
            // on a button or on padding is not this widget's, so it is left
            // unclaimed and reaches the column behind — which is where a
            // right press with no widget under it has always gone.
            fresh_ui::MouseButton::Right if hit.context_click => {
                e.stop();
                Some(UiMsg::Ui(super::msg::UiFact::WidgetContext {
                    slot,
                    event: hit.clone(),
                    x: e.pos.x.max(0) as u16,
                    y: e.pos.y.max(0) as u16,
                }))
            }
            _ => None,
        }),
    );
    match hover {
        None => n,
        Some(h) => n.on_enter(h(true)).on_leave(h(false)),
    }
}

/// The ground an entry asks to keep past the end of its text, if it asks.
///
/// **`extend_to_line_end` is a word the ink grammar does not have.** The
/// painter drew every widget row as a `Paragraph` over the whole row rect with
/// the entry's fill style, so an overlay carrying this flag coloured the
/// trailing cells too. A description's runs stop at the glyphs — there is no
/// rect behind them — so a hover band ended at the toggle's chip, a selected
/// dropdown option was highlighted over its word and not its padding, and a
/// selected folder header in the dock's card tree lit only its name.
///
/// Only a background can extend: a fill paints spaces, and a foreground on a
/// space is nothing. So this reports the ink of the last overlay that asks and
/// carries one — else the entry's own style, when that asks for the whole row
/// (the dock's drop-target folder) — and the row wears it, under its own runs,
/// which paint over it exactly where they have glyphs.
fn extended_ground(entry: &TextPropertyEntry, base: &Ink) -> Option<Ink> {
    let asks = |s: &&OverlayOptions| s.extend_to_line_end && s.bg.is_some();
    entry
        .inline_overlays
        .iter()
        .map(|o| &o.style)
        .rfind(asks)
        .or(entry.style.as_ref().filter(asks))
        .map(|s| ink_of(s, base))
}

/// A button, built from its **naked label** and the classes that say what it
/// is.
///
/// **The frame is not text.** The projection composed `"{marker}[ {label} ]"`
/// and handed it down as one string, which is why the web could neither find a
/// button nor tell its label from its brackets, and why a theme could only
/// re-colour the whole run. Here the description says *button, primary,
/// focused*, and its content is the word; the terminal's fold draws `[` and
/// `]` in the columns the rule reserved, and the web draws whatever CSS says a
/// button is on the very same item.
///
/// The focus-marker gutter stays outside the box, because it is the **row's**
/// and not the button's: every focusable kind in a marker-gutter panel reserves
/// the same two columns, so a row never reflows as focus moves between controls
/// of different kinds. It wears the button's ink so the focus band still runs
/// unbroken from the marker to the closing bracket.
#[allow(clippy::too_many_arguments)]
fn button_node(
    label: &str,
    intent: fresh_core::api::ButtonKind,
    bare: bool,
    focused: bool,
    hovered: bool,
    disabled: bool,
    marker_gutter: bool,
    full_width: bool,
    declared_hover: Option<&OverlayOptions>,
    resting: Option<&OverlayOptions>,
    surface: &Ink,
) -> (Node<UiMsg>, u16) {
    use crate::app::shell_style;

    let classes = shell_style::button_classes(intent, bare, focused, hovered, disabled);
    let resting_ink = resting.map(|o| ink_of(o, surface));
    let hover_ink = declared_hover.map(|o| ink_of(o, surface));
    let ink = shell_style::button_ink(&classes, surface, resting_ink.as_ref(), hover_ink.as_ref());
    let name = ink.to_string();

    // **The box is exactly as wide as the frame plus the label — unless it was
    // asked to fill its row.** Stated, not left to the cross-axis default: a
    // `col` inside a `col` stretches, and a stretched button paints its focus
    // band across the whole panel instead of hugging the word. The width comes
    // from the same `reserved_x` the padding does, so the frame, the room made
    // for it, and the box all move together.
    //
    // **`full_width` is that width, not a longer label.** It used to be spelled
    // by padding the label out to the panel's columns (`fill_button_label`) so
    // that a band which paints the button's own cells would reach the row's
    // end — geometry written into the content, which is the thing a caller
    // cannot know (a dock the user dragged) and the thing layout already
    // answers. `Auto` and not `Flex`, for the reason the extended-ground row
    // below states: a flexible child on a column's cross axis measures at the
    // whole extent, which would stretch a box that hugs. `Auto` contributes
    // the label's own width to that measure and the column's `Stretch` widens
    // it to whatever the column settled on.
    let reserved = shell_style::cascade(&classes).reserved_x();
    let inner = fresh_ui::glyph::width(label);
    let boxed = col()
        .classes(&classes)
        .theme(name.clone())
        .h(Sizing::Cells(1))
        .w(match full_width {
            true => Sizing::Auto,
            false => Sizing::Cells(inner.saturating_add(reserved.saturating_mul(2))),
        })
        .pad(reserved, 0)
        // Truncation is the run's to declare for the same reason the width is
        // the box's: only measurement knows whether the label fit. `Tail`
        // keeps the head and marks the cut, which is what a label wants (the
        // padding helper's `…` did the same by hand, at a width it had to be
        // told).
        .child(text(label).elide(fresh_ui::desc::Elide::Tail));

    // `bare` never took the gutter: the marker exists to give a *word* the
    // shape of a focused control, and a glyph affordance already has one.
    let marker =
        crate::widgets::render::focus_gutter_prefix(focused && !disabled, marker_gutter && !bare);
    // The width it takes when nothing stretches it: the floor a button that
    // fills its row keeps (see the `Button` arm).
    let natural = fresh_ui::glyph::width(marker)
        .saturating_add(inner)
        .saturating_add(reserved.saturating_mul(2));
    let n = match marker.is_empty() {
        true => boxed,
        false => {
            let gutter = fresh_ui::glyph::width(marker);
            row()
                .h(Sizing::Cells(1))
                .w(match full_width {
                    true => Sizing::Auto,
                    false => Sizing::Cells(
                        gutter
                            .saturating_add(inner)
                            .saturating_add(reserved.saturating_mul(2)),
                    ),
                })
                // The gutter wears the button's ink, so a focus band runs
                // unbroken from the marker to the closing bracket.
                .child(text(marker).theme(name))
                .child(boxed)
        }
    };

    // A declared style may ask for its background to run to the end of the
    // line — the same claim `extended_ground` reads off an entry's overlays,
    // and the same answer: flexed as well as themed, because a fill only
    // reaches the end of the line if the node does.
    let n = match [declared_hover, resting]
        .into_iter()
        .flatten()
        .rfind(|o| o.extend_to_line_end && o.bg.is_some())
        .filter(|_| !disabled)
    {
        // `Auto` wide, not `Flex`: on a column's cross axis a flexible child
        // is measured at the whole extent, frame-wide under a box that hugs.
        // The column's `Stretch` widens an `Auto` row to what it settled on.
        Some(o) => row()
            .h(Sizing::Cells(1))
            .w(Sizing::Auto)
            .theme(ink_of(o, surface).to_string())
            .child(n),
        None => n,
    };
    (n, natural)
}

/// One styled row, from a `TextPropertyEntry`.
/// One styled row, from a `TextPropertyEntry`.
///
/// **The load-bearing helper**: most variants of the runtime end in an entry,
/// so most of them migrate through here. It is the span walk
/// `render_widget_entry_line` does — split at inline-overlay boundaries, merge
/// overlapping overlays per property in declaration order — with the theme
/// *names* kept instead of resolved colours, because the fold resolves them
/// and that is what makes the row inspectable and the web able to paint it.
pub fn entry_row(entry: &TextPropertyEntry, surface: &Ink) -> Node<UiMsg> {
    entry_row_elided(entry, surface, fresh_ui::desc::Elide::None)
}

/// [`entry_row`] for a row a plugin sent as it is — a list's item, a raw
/// line — which may have an end group (`trailing`).
///
/// **A row with an end group is two runs**: its text takes the room the end
/// group leaves and is cut at its end, and the end group stays whole against
/// the row's end, one column apart at the least. (A tree's rows and a card's
/// lines are fitted by `render` before they get here; those are drawn whole.)
fn entry_row_given(entry: &TextPropertyEntry, surface: &Ink) -> Node<UiMsg> {
    let mut laid = entry.clone();
    laid.normalize_widths();
    let Some((mut left, mut right)) = crate::widgets::render::split_between_entry(&laid) else {
        return entry_row(entry, surface);
    };
    left.style = laid.style.clone();
    right.style = laid.style.clone();
    let start = entry_row_elided(&left, surface, fresh_ui::desc::Elide::Tail).w(Sizing::Flex(1));
    let end = entry_row(&right, surface);
    let gap = row().w(Sizing::Cells(1)).h(Sizing::Cells(1));
    row()
        .h(Sizing::Cells(1))
        .w(Sizing::Auto)
        .children([start, gap, end])
}

/// [`entry_row`] for a row that marks the cut when it does not fit.
///
/// Separate rather than a post-applied `.elide()`: `Node::elide` sets the
/// field only on a `TextRun`, so a row that turned out to carry an extended
/// ground — a `row()` wrapping the run — would have taken the call and
/// silently dropped it.
fn entry_row_elided(
    entry: &TextPropertyEntry,
    surface: &Ink,
    elide: fresh_ui::desc::Elide,
) -> Node<UiMsg> {
    let n = text_runs(entry_runs(entry, &[], surface).into_iter().map(|(_, r)| r))
        .h(Sizing::Cells(1))
        .elide(elide);
    match extended_ground(entry, surface) {
        // Themed, and `Auto` wide: "to the end of the line" is the enclosing
        // column's to grant, and it does — its `Stretch` widens an `Auto`
        // child to whatever width it settled on. `Flex` said the same thing
        // in a definite column and something else in an `Auto` one: on a
        // column's cross axis a flexible child is measured at the whole
        // extent, so a tinted row inside a box that hugs its content made
        // the box the width of the frame. A selected menu row is exactly
        // such a row.
        Some(ink) => row()
            .h(Sizing::Cells(1))
            .w(Sizing::Auto)
            .theme(ink.to_string())
            .child(n),
        None => n,
    }
}

/// The tree's name for a spec's [`api::Elide`]. Two enums rather than one
/// because `fresh-core` states the wire format and does not depend on the
/// tree; the mapping is the whole of the difference.
fn elide_of(e: fresh_core::api::Elide) -> fresh_ui::desc::Elide {
    match e {
        fresh_core::api::Elide::None => fresh_ui::desc::Elide::None,
        fresh_core::api::Elide::Tail => fresh_ui::desc::Elide::Tail,
        fresh_core::api::Elide::Head => fresh_ui::desc::Elide::Head,
    }
}

/// [`entry_row`] for text that breaks rather than clipping.
///
/// The runs are one logical string that *layout* wraps at the width it
/// settled on, so the node cannot say `Cells(1)`: its height is what the
/// wrap turned out to be. `Hanging` starts each continuation at the line's
/// own leading indent, and `render_label` writes the marker gutter and the
/// field column as real leading spaces, so a wrapped hint stays inside the
/// column its field opened.
///
/// No extended ground: a row-wide tint is one rect, and a wrapped entry has
/// as many rows as the width decides. Nothing wrapped wants one today.
fn entry_rows_wrapped(entry: &TextPropertyEntry, surface: &Ink) -> Node<UiMsg> {
    text_runs(entry_runs(entry, &[], surface).into_iter().map(|(_, r)| r))
        .wrapping(fresh_ui::desc::Wrap::Hanging)
        .h(Sizing::Auto)
}

/// One styled row whose `range` of bytes answers a press with `hit`.
///
/// **A byte range becomes a rectangle here.** The runtime kept the range and
/// compared a clicked byte against it; a toggle in form layout (`label: [v]`)
/// restricts its hit to the chip so clicking the label does not flip the
/// value, and that restriction was a pair of byte offsets. The row is split at
/// those offsets into up to three pieces and the middle one is the gesture, so
/// the same rule is expressed as where the nodes are.
pub fn entry_row_hit(
    entry: &TextPropertyEntry,
    range: (usize, usize),
    slot: Slot,
    surface: &Ink,
    hit: crate::widgets::WidgetEvent,
) -> Node<UiMsg> {
    entry_row_hits(entry, slot, surface, &[(range, hit)])
}

/// [`entry_row_hit`] for a row inside a box that hugs it — a pop-over's
/// options. See [`Fill`].
fn entry_row_hit_boxed(
    entry: &TextPropertyEntry,
    range: (usize, usize),
    slot: Slot,
    surface: &Ink,
    hit: crate::widgets::WidgetEvent,
) -> Node<UiMsg> {
    row_pieces(
        entry,
        slot,
        surface,
        &[(range, hit)],
        None,
        Fill::ToText,
        false,
    )
}

/// One styled row carrying several hits, each over the bytes it names.
///
/// **A row is not one target.** A tree row has three — the disclosure glyph
/// expands, the checkbox toggles, the rest selects — and the runtime told them
/// apart by comparing a clicked byte against three ranges. The row is split at
/// every range's edges and each piece carries its own hit, so the same three
/// answers come from three rectangles.
pub fn entry_row_hits(
    entry: &TextPropertyEntry,
    slot: Slot,
    surface: &Ink,
    hits: &[((usize, usize), crate::widgets::WidgetEvent)],
) -> Node<UiMsg> {
    row_pieces(entry, slot, surface, hits, None, Fill::ToRowEnd, false)
}

/// Whether the widget `focus_key` names draws a caret that takes the hardware
/// cursor while its surface holds the keyboard ([`places_cursor`]): a text
/// field, or a text area that is not a markdown document — a document's caret
/// is a block wash, not the terminal's cursor.
///
/// Asked by a surface that has a caret of its own to draw, so that it can
/// leave the cursor to the focused control rather than race it for the cell
/// (`splits::page_layers`, the page reader's caret).
pub fn focus_places_cursor(spec: &WidgetSpec, focus_key: &str) -> bool {
    !focus_key.is_empty()
        && matches!(
            crate::widgets::find_widget_by_key(spec, focus_key),
            Some(WidgetSpec::Text { rows, markdown, .. }) if !(*rows > 1 && *markdown)
        )
}

/// Whether a surface's caret marker places the hardware cursor: the surface
/// owns the keyboard, and it is one whose field takes a terminal caret — a
/// pane's panel, the dock's, the floating panel's. The settings surfaces and
/// the prompt's toolbar draw their carets as a reversed cell instead.
fn places_cursor(cx: &Ctx<'_>) -> bool {
    cx.keyboard && matches!(cx.slot, Slot::Pane(_) | Slot::Dock | Slot::Floating)
}

/// The key of the caret's cell, for the readers that anchor to it.
///
/// **The caret is a node, because its cell is layout's answer.** The runtime
/// reported a row and a byte offset and the painter turned that into a screen
/// cell with `inner.x + byte_to_screen_col(...)` — a second measurement of
/// text the row had already measured to paint it. A zero-width marker at the
/// caret's byte lands where the glyphs put it, and the host reads the
/// rectangle back rather than recomputing it.
///
/// **Keyed per surface, because more than one can carry a caret at once.**
/// A described panel emits this marker whenever *its own* focused field says
/// so, and that is plugin state rather than a claim on the keyboard: the
/// search panel mounted in a pane goes on reporting a focused query field
/// while you type in the pane above it. One key for all of them would let the
/// wrong surface's marker answer the lookup, and a hardware cursor would sit
/// in a panel nobody is editing.
pub fn caret_key(slot: Slot) -> fresh_ui::Key {
    let tag = match slot {
        Slot::Dock => "widget_caret:dock",
        Slot::Floating => "widget_caret:floating",
        Slot::Settings => "widget_caret:settings",
        Slot::SettingsEntry => "widget_caret:settings_entry",
        Slot::PromptToolbar => "widget_caret:prompt_toolbar",
        Slot::Pane(leaf) => {
            return fresh_ui::Key::Pair("widget_caret:pane".into(), leaf.0 .0 as u64)
        }
        Slot::Sidebar(i) => return fresh_ui::Key::Pair("widget_caret:sidebar".into(), i as u64),
    };
    fresh_ui::Key::Str(tag.into())
}

/// Whether a row's hit reaches the end of the row it is drawn in.
///
/// **A row in a panel's flow fills; a row inside a box does not.** The panel's
/// rows are as wide as the panel, so a row-wide hit has to be stated past the
/// text or a click in the empty part of the row lands on nothing. A pop-over's
/// option rows are the opposite case: the box hugs them, and a row that asks
/// to fill makes the *box* grow to whatever it is offered — the whole frame
/// for the settings dialog's dropdown, which then clamps to column 0 and
/// stops looking like it belongs to its trigger at all.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Fill {
    /// The row spans its container; a row-wide hit spans it too.
    ToRowEnd,
    /// The row is the width of its text, and its container is the width of the
    /// row. Nothing to reach past.
    ToText,
}

/// One row split into its hit pieces, with the caret's marker at `caret` if it
/// falls on this row.
fn row_pieces(
    entry: &TextPropertyEntry,
    slot: Slot,
    surface: &Ink,
    hits: &[((usize, usize), crate::widgets::WidgetEvent)],
    caret: Option<usize>,
    fill: Fill,
    places_cursor: bool,
) -> Node<UiMsg> {
    let mut cuts: Vec<usize> = Vec::with_capacity(hits.len() * 2 + 1);
    for ((a, b), _) in hits {
        cuts.push(*a);
        cuts.push(*b);
    }
    cuts.extend(caret);
    // **A right-to-left row's field keeps its own order around the caret.**
    // The caret cuts the row into pieces, each a paragraph of its own laid
    // out in a mirrored row: the field's tail — its padding and its `]` —
    // went left of its value and turned round. The field is an isolate
    // (`render_text_input`), so the pieces inside it go in a row of their
    // own, laid out in the value's direction, as the isolate reads them.
    let isolate = caret
        .filter(|_| fresh_core::bidi::ui_rtl())
        .and_then(|c| caret_isolate(&entry.text, c));
    if let Some((range, _)) = &isolate {
        cuts.push(range.start);
        cuts.push(range.end);
    }
    let runs = entry_runs(entry, &cuts, surface);
    // Group consecutive runs by which hit covers them. A byte covered by two
    // ranges takes the first that names it, which is the order the collector
    // pushed them — the same precedence the byte-range scan had.
    let owner = |at: &std::ops::Range<usize>| -> Option<usize> {
        hits.iter()
            .position(|((a, b), _)| at.start >= *a && at.end <= *b && b > a)
    };
    // The caret's marker: an empty run at the caret's byte, keyed for the
    // readers that anchor to it. When this surface owns the keyboard the
    // run carries the caret too (`cursor_byte(0)` of an empty run is its
    // own origin), so the hardware cursor is the display list's and no host
    // reads the marker's cell back to place one.
    let marker = || {
        let m = text("")
            .key(caret_key(slot))
            .w(Sizing::Cells(0))
            .h(Sizing::Cells(1));
        match places_cursor {
            true => m.cursor_byte(0),
            false => m,
        }
    };
    let mut kids: Vec<Node<UiMsg>> = Vec::new();
    let mut group: Vec<Run> = Vec::new();
    let mut group_of: Option<usize> = None;
    // **Where the piece starts in the row, because that is what a press on it
    // is reported against.** `Event::text_byte` is measured from the start of
    // the run the pointer landed on, and one hit can span several pieces — the
    // caret's marker cuts a field's row in two without changing whose the
    // bytes are. So a piece has to say its own origin or the byte comes back
    // in a space nothing else uses: `valueInnerStart` and every other
    // breadcrumb the `focus` event carries are measured from the row's start.
    //
    // This was the bug that came with the units fix. When the press carried a
    // column, `hit_node` was handed the *hit's* `byte_start`, and for a hit
    // that is one piece those two are the same number — every case anyone
    // checked. A focused single-line field is not: its caret splits the row,
    // and a second click anywhere right of the caret resolved to value byte 0.
    let mut group_at = 0usize;
    let flush =
        |kids: &mut Vec<Node<UiMsg>>, group: &mut Vec<Run>, of: Option<usize>, at: usize| {
            if group.is_empty() {
                return;
            }
            let piece = text_runs(std::mem::take(group)).h(Sizing::Cells(1));
            kids.push(match of {
                Some(i) => hit_node(piece, slot, hits[i].1.clone(), at),
                None => piece,
            });
        };
    let mut end = 0usize;
    // Which of `kids` are the isolate's: `iso_kids.0..iso_kids.1`.
    let mut iso_kids: (Option<usize>, Option<usize>) = (None, None);
    for (at, run) in runs {
        let of = owner(&at);
        let iso_edge = isolate
            .as_ref()
            .filter(|(r, _)| at.start == r.start || at.start == r.end);
        // The caret sits *between* two runs, so the group before it has to
        // close whether or not the hit changes there.
        if of != group_of || caret == Some(at.start) || iso_edge.is_some() {
            flush(&mut kids, &mut group, group_of, group_at);
            group_of = of;
            group_at = at.start;
        }
        if let Some((r, _)) = iso_edge {
            match at.start == r.start {
                true => iso_kids.0 = Some(kids.len()),
                false => iso_kids.1 = Some(kids.len()),
            }
        }
        if caret == Some(at.start) {
            kids.push(marker());
        }
        end = at.end;
        group.push(run);
    }
    flush(&mut kids, &mut group, group_of, group_at);
    // A caret past the last glyph — the usual place for one — is the row's
    // end, which no run starts at.
    if caret.is_some_and(|c| c >= end) {
        kids.push(marker());
    }
    if let (Some((_, rtl)), (Some(from), to)) = (&isolate, iso_kids) {
        let to = to.unwrap_or(kids.len()).max(from);
        let inner: Vec<Node<UiMsg>> = kids.drain(from..to).collect();
        kids.insert(
            from,
            row().h(Sizing::Cells(1)).direction(*rtl).children(inner),
        );
    }
    // **A row-wide hit has to be stated past the row's text.**
    //
    // A piece is a byte range, and past the last glyph there are no bytes —
    // so a row built only from its pieces answers for exactly as many columns
    // as it has characters. A compact dock row is a short name in a wide
    // column, and a right-click "past the end of its short text — where most
    // of a compact row's width is empty and where a user naturally aims"
    // (`dock_right_click_opens_context_menu_in_compact_mode`) landed on
    // nothing at all.
    //
    // The runtime answered this with a *second* resolver over the text
    // projection, which tried an exact byte hit and fell back to "the
    // row-body `select` hit of a list/tree row, regardless of column". That
    // resolver is deleted. The description needs no fallback and no second
    // pass — the row simply extends, carrying the hit its `row_target` flag
    // already declares.
    //
    // The last such hit wins, which is the collector's own precedence: "the
    // narrow targets are named before the row-wide one, so a byte inside the
    // glyph or the box belongs to it rather than to `select`".
    if fill == Fill::ToRowEnd {
        if let Some((_, h)) = hits.iter().rev().find(|(_, h)| h.row_target) {
            // Past the last glyph, which is where this node begins. It carries
            // no text, so no press on it reports a byte at all — the origin is
            // stated for the same reason the pieces state theirs, not because
            // anything reads it.
            kids.push(hit_node(
                row().w(Sizing::Flex(1)).h(Sizing::Cells(1)),
                slot,
                h.clone(),
                end,
            ));
        }
    }
    // A row that asks for its ground to reach the end of the line wears it
    // whole, as [`entry_row_elided`] does for a row with no hits.
    let r = row().h(Sizing::Cells(1)).children(kids);
    match extended_ground(entry, surface) {
        Some(ink) => r.theme(ink.to_string()),
        None => r,
    }
}

/// The first-strong isolate (FSI … PDI) of a row that holds the caret at
/// byte `caret`, and whether its text reads right to left: what
/// [`row_pieces`] lays out as a row of its own in a right-to-left UI.
/// `None` for a row with no such isolate, or a caret outside it.
fn caret_isolate(text: &str, caret: usize) -> Option<(std::ops::Range<usize>, bool)> {
    let start = text.find('\u{2068}')?;
    let body = start + '\u{2068}'.len_utf8();
    let end = text[body..]
        .find('\u{2069}')
        .map_or(text.len(), |e| body + e);
    let range = start..(end + '\u{2069}'.len_utf8()).min(text.len());
    if caret < body || caret > end {
        return None;
    }
    let rtl = fresh_core::bidi::first_strong_rtl(&text[body..end]).unwrap_or(false);
    Some((range, rtl))
}

/// The styled pieces of an entry, each with the byte range it covers.
///
/// **The load-bearing helper**: most variants of the runtime end in an entry,
/// so most of them migrate through here. It is the span walk
/// `render_widget_entry_line` does — split at inline-overlay boundaries, snap
/// each to a grapheme cluster, merge overlapping overlays per property in
/// declaration order so a later one can set `bg` without wiping an earlier
/// one's italic — with the theme **names** kept rather than resolved to
/// colours, because the fold resolves them and that is what makes the row
/// inspectable and lets the web paint it.
///
/// `extra` are additional byte offsets to split at, for a caller that needs a
/// piece boundary the overlays do not provide.
fn entry_runs(
    entry: &TextPropertyEntry,
    extra: &[usize],
    surface: &Ink,
) -> Vec<(std::ops::Range<usize>, Run)> {
    let mut normalized = entry.clone();
    normalized.normalize_widths();
    let mut text = normalized.text.clone();
    while text.ends_with('\n') {
        text.pop();
    }

    let base = match normalized.style.as_ref() {
        Some(o) => ink_of(o, surface),
        None => surface.clone(),
    };

    if text.is_empty() {
        return vec![(0..0, Run::themed("", base.to_string()))];
    }

    // Snap every boundary to a grapheme cluster. An overlay offset can land
    // mid-codepoint after a row is truncated with a multi-byte `…` — the
    // overlay's end is not re-clamped to the new text — and slicing there
    // panics. The runtime floors to the previous boundary; so does this.
    let snap = |i: usize| {
        let i = i.min(text.len());
        match text.is_char_boundary(i) {
            true => i,
            false => crate::primitives::grapheme::prev_grapheme_boundary(&text, i),
        }
    };
    let bounds: Vec<usize> = std::iter::once(0)
        .chain(std::iter::once(text.len()))
        .chain(extra.iter().map(|i| snap(*i)))
        .chain(
            normalized
                .inline_overlays
                .iter()
                .flat_map(|o| [snap(o.start), snap(o.end)]),
        )
        .collect::<std::collections::BTreeSet<usize>>()
        .into_iter()
        .collect();

    let mut out: Vec<(std::ops::Range<usize>, Run)> = Vec::with_capacity(bounds.len());
    for w in bounds.windows(2) {
        let (a, b) = (w[0], w[1]);
        if a >= b {
            continue;
        }
        // Merge, do not replace: a later overlay overrides individual
        // properties without wiping the earlier one's others. The text-input
        // renderer relies on it — a placeholder sets fg + italic and the
        // focused overlay sets bg only, and replacing would clear the italic.
        let mut ink = base.clone();
        let mut fade = None;
        for o in &normalized.inline_overlays {
            let (os, oe) = (o.start.min(text.len()), o.end.min(text.len()));
            if a >= os && b <= oe && oe > os {
                ink = ink_of(&o.style, &ink);
                if let Some(keep) = o
                    .properties
                    .get(crate::widgets::render::FADE_PROPERTY)
                    .and_then(|v| v.as_u64())
                {
                    fade = Some(keep.min(100) as u8);
                }
            }
        }
        // A cut row's tail fades into the run's own ground rather than ending
        // in `…` (see `widgets::render::FADE_KEEP`). Applied
        // after every other overlay, so it fades the colour actually drawn.
        if let Some(keep) = fade {
            ink = ink.clone().with_fg(Paint::mix(ink.fg, ink.bg, keep));
        }
        out.push((a..b, Run::themed(&text[a..b], ink.to_string())));
    }
    out
}

/// Apply an overlay's properties over an existing ink.
///
/// A colour the overlay does not set is inherited, which is the merge the
/// painter does. An `Rgb` becomes a literal, which is the one thing in the
/// display list with no theme entry behind it and is honest about that (F.2).
///
/// **A `ThemeKey` here is a name a *plugin* chose**, so it becomes
/// [`Paint::Asked`] rather than [`Paint::Key`]: the editor's table is under no
/// obligation to know it, and one the theme has never had must not take the
/// run's other half down with it. `git_history.ts` colours commit hashes
/// `syntax.number`, which is not a theme key and never has been — the painter
/// left the row's own foreground in place, and this is that fallback said out
/// loud rather than left to an unset field.
fn ink_of(o: &OverlayOptions, under: &Ink) -> Ink {
    let paint = |c: &OverlayColorSpec, beneath: &Paint| match c {
        OverlayColorSpec::ThemeKey(k) => Paint::asked(k.clone(), beneath.clone()),
        OverlayColorSpec::Rgb(r, g, b) => Paint::Lit(ratatui::style::Color::Rgb(*r, *g, *b)),
    };
    let mut attrs = under.attrs;
    for (on, a) in [
        (o.bold, Attrs::BOLD),
        (o.italic, Attrs::ITALIC),
        (o.underline, Attrs::UNDERLINE),
        (o.strikethrough, Attrs::STRIKETHROUGH),
        // The block caret. Dropping it left a focused field's bracketed cell
        // empty while it was being typed into — see `Attrs::REVERSED`.
        (o.reversed, Attrs::REVERSED),
    ] {
        if on {
            attrs = attrs | a;
        }
    }
    Ink {
        fg: o
            .fg
            .as_ref()
            .map(|c| paint(c, &under.fg))
            .unwrap_or_else(|| under.fg.clone()),
        bg: o
            .bg
            .as_ref()
            .map(|c| paint(c, &under.bg))
            .unwrap_or_else(|| under.bg.clone()),
        attrs,
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::super::msg::UiFact;
    use super::*;
    use fresh_ui::{Size, Ui};

    const WIDTH: u16 = 40;

    /// A focused field's caret cuts its row in pieces; right to left the
    /// field's own pieces are found by its isolate, in its value's
    /// direction, so they stay in their order around the caret.
    #[test]
    fn a_caret_isolate_is_the_field_that_holds_the_caret() {
        let row = "שמירה אל: \u{2068}[/tmp/a.html  ]\u{2069}";
        let fsi = row.find('\u{2068}').unwrap();
        let pdi_end = row.len();
        let open = fsi + 3;
        assert_eq!(caret_isolate(row, open + 5), Some((fsi..pdi_end, false)));
        assert_eq!(caret_isolate(row, 2), None, "the caret in the label");
        let hebrew = "שם: \u{2068}[קובץ.html]\u{2069}";
        let fsi = hebrew.find('\u{2068}').unwrap();
        assert_eq!(
            caret_isolate(hebrew, fsi + 4).map(|(_, rtl)| rtl),
            Some(true),
            "a Hebrew name reads right to left"
        );
        assert_eq!(caret_isolate("Name: [x]", 7), None, "no isolate");
    }

    fn no_state() -> &'static std::collections::HashMap<String, crate::widgets::WidgetInstanceState>
    {
        use std::sync::OnceLock;
        static EMPTY: OnceLock<
            std::collections::HashMap<String, crate::widgets::WidgetInstanceState>,
        > = OnceLock::new();
        EMPTY.get_or_init(Default::default)
    }

    pub(crate) fn cx() -> Ctx<'static> {
        Ctx {
            slot: Slot::Floating,
            states: no_state(),
            h_pan: no_pan(),
            projections: no_projections(),
            focus_key: String::new(),
            keyboard: true,

            hovered_key: None,
            marker_gutter: false,
            label_align: Default::default(),
            hovered_item_key: String::new(),
            hovered_popup_row: String::new(),
            reveal: fresh_ui::behavior::anchor::Anchor::new(),
            avail_height: None,
            fill: false,
            hugs: false,
            scrollbar_reveal: None,
            surface: panel_surface(),
            // No theme here: the collector's markdown arm answers a missing
            // context by rendering the source as plain wrapped lines, which is
            // what these tests compare against. See `Ctx::markdown`.
            markdown: None,
        }
    }

    /// What the tree says, laid out at the same width: the text of each row of
    /// the display list, in paint order.
    fn tree_rows(spec: &WidgetSpec) -> Vec<String> {
        tree_text(spec, &cx())
    }

    /// The export dialog's shape: a form column and a preview column, in a
    /// panel that keeps the focus-marker gutter, with a style radio and a
    /// toggle too wide for their column.
    fn two_columns() -> WidgetSpec {
        serde_json::from_value(serde_json::json!({
            "kind": "row", "wrap": false, "justifyEnd": false, "children": [
                {"kind": "spacer", "cols": 2, "flex": false},
                {"kind": "col", "children": [
                    {"kind": "radio", "options": ["Book", "Article", "Modern", "Magazine", "Terminal"],
                     "selectedIndex": 0, "label": "Style", "focused": false, "labelWidth": 12, "key": "style"},
                    {"kind": "toggle", "checked": true, "label": "Draw diagrams, formulas and music with their programs",
                     "focused": false, "indeterminate": false, "labelFirst": false, "labelWidth": 12, "key": "draw"}
                ]},
                {"kind": "spacer", "cols": 3, "flex": false},
                {"kind": "col", "children": [
                    {"kind": "divider", "ch": "─", "title": "Preview"},
                    {"kind": "image", "handle": 7, "rows": 3}
                ]},
                {"kind": "spacer", "cols": 2, "flex": false}
            ]
        }))
        .unwrap()
    }

    /// Every painted text item of a frame, with where it is.
    fn placed(spec: &WidgetSpec, w: u16, cx: &Ctx<'_>) -> Vec<(fresh_ui::Rect, String)> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(spec, w, cx), Size::new(w, 24));
        ui.spec()
            .in_flow()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => Some((i.rect, l.concat())),
                fresh_ui::Draw::Host(_) => Some((i.rect, "<picture>".to_string())),
                _ => None,
            })
            .collect()
    }

    fn gutter_cx() -> Ctx<'static> {
        Ctx {
            marker_gutter: true,
            label_align: fresh_core::api::LabelAlign::Right,
            ..cx()
        }
    }

    /// **A picture starts at its heading's column.** A panel with a
    /// focus-marker gutter opens its rows two columns in; the picture's leaf
    /// was placed at the column's edge, two columns left of its heading,
    /// over the end of the form column beside it.
    #[test]
    fn a_picture_starts_where_its_heading_does() {
        for w in [76u16, 99] {
            let items = placed(&two_columns(), w, &gutter_cx());
            let heading = items
                .iter()
                .find(|(_, t)| t.starts_with("Preview"))
                .unwrap()
                .0;
            let picture = items.iter().find(|(_, t)| t == "<picture>").unwrap().0;
            assert_eq!(picture.x, heading.x, "at {w} columns");
        }
    }

    /// **A radio too wide for its column wraps, and a long toggle label
    /// wraps under itself** — nothing is drawn past the column. Squeezed
    /// onto one row, the last options lost their names and their markers
    /// were drawn on top of each other; the label ran on under the preview.
    #[test]
    fn a_form_column_wraps_rather_than_overflowing() {
        let w = 76u16;
        let items = placed(&two_columns(), w, &gutter_cx());
        let heading = items
            .iter()
            .find(|(_, t)| t.starts_with("Preview"))
            .unwrap()
            .0;
        // The form column's right edge: the gap before the preview's.
        let form_end = heading.x - 2 - 3;
        for (r, t) in &items {
            if r.x < form_end {
                assert!(
                    r.x + i32::from(r.w) <= form_end,
                    "{t:?} at {r:?} runs past the form column (ends at {form_end})"
                );
            }
        }
        for name in ["Book", "Article", "Modern", "Magazine", "Terminal"] {
            let cell = items.iter().find(|(_, t)| t.ends_with(name));
            assert!(cell.is_some(), "{name} is drawn, with its marker");
        }
        let text: String = items
            .iter()
            .map(|(_, t)| t.trim())
            .collect::<Vec<_>>()
            .join(" ");
        assert!(
            text.contains("their programs"),
            "the label's end is drawn: {text}"
        );
    }

    /// A form of `n` toggles keyed `t0`… in a scroll window, and a footer
    /// row under it — the export dialog's body and buttons.
    fn scrolled_form(n: usize) -> WidgetSpec {
        let toggles: Vec<serde_json::Value> = (0..n)
            .map(|i| {
                serde_json::json!({"kind": "toggle", "checked": false, "label": format!("option {i}"),
                    "focused": false, "indeterminate": false, "labelFirst": false, "labelWidth": 0,
                    "key": format!("t{i}")})
            })
            .collect();
        serde_json::from_value(serde_json::json!({
            "kind": "col", "children": [
                {"kind": "scroll", "key": "form", "children": toggles},
                {"kind": "button", "label": "Export", "key": "run"}
            ]
        }))
        .unwrap()
    }

    /// One frame of `spec` at `w` × `h`, laid out a second time so a reveal
    /// the first queued is applied; its text items and whether a scrollbar
    /// was drawn.
    fn framed(
        spec: &WidgetSpec,
        w: u16,
        h: u16,
        cx: &Ctx<'_>,
    ) -> (Vec<(fresh_ui::Rect, String)>, bool) {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(spec, w, cx), Size::new(w, h));
        ui.frame(node(spec, w, cx), Size::new(w, h));
        let items = ui.spec().in_flow();
        let bar = items
            .iter()
            .any(|i| matches!(i.draw, fresh_ui::Draw::Scrollbar { .. }));
        let text = items
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => Some((i.rect, l.concat())),
                _ => None,
            })
            .filter(|(r, _)| r.y >= 0 && r.y < i32::from(h))
            .collect();
        (text, bar)
    }

    /// **What does not fit scrolls, and what follows stays put.** A form
    /// taller than its panel, in a panel with rows to fill, is a window with
    /// a bar; the button under it is on the panel's last row rather than
    /// pushed below it.
    #[test]
    fn a_scroll_window_keeps_what_follows_on_screen() {
        let cx = Ctx { fill: true, ..cx() };
        let (items, bar) = framed(&scrolled_form(20), 30, 8, &cx);
        assert!(bar, "a scrollbar is drawn: {items:?}");
        let run = items
            .iter()
            .find(|(_, t)| t.contains("Export"))
            .expect("the button is drawn");
        assert_eq!(run.0.y, 7, "the button is on the last row: {items:?}");
        assert!(
            items.iter().any(|(_, t)| t.contains("option 0")),
            "the window starts at the top"
        );
        assert!(
            !items.iter().any(|(_, t)| t.contains("option 19")),
            "the last option is scrolled out"
        );
    }

    /// **The keyboard takes the window with it.** Focus on a control below
    /// the window brings it into view.
    #[test]
    fn a_scroll_window_follows_focus() {
        let kept = Projections::kept();
        let cx = Ctx {
            fill: true,
            focus_key: "t18".into(),
            projections: &kept,
            ..cx()
        };
        let (items, _) = framed(&scrolled_form(20), 30, 8, &cx);
        let focused = items.iter().find(|(_, t)| t.contains("option 18"));
        assert!(
            focused.is_some_and(|(r, _)| r.y < 7),
            "the focused option is in the window: {items:?}"
        );
    }

    /// **A picture in a scrolled window is handed the part that shows.** A
    /// page taller than its window, scrolled down (here by focus on what
    /// follows it): its painter gets the rectangle it was laid out at, which
    /// starts above the window, and the part of it inside the window, so it
    /// draws the rows scrolled to rather than its top squeezed in.
    #[test]
    fn a_scrolled_picture_is_painted_from_where_it_was_laid_out() {
        let spec: WidgetSpec = serde_json::from_value(serde_json::json!({
            "kind": "scroll", "key": "preview", "children": [
                {"kind": "image", "handle": 7, "rows": 20},
                {"kind": "toggle", "checked": false, "label": "below", "focused": false,
                    "indeterminate": false, "labelFirst": false, "labelWidth": 0, "key": "below"}
            ]
        }))
        .unwrap();
        let kept = Projections::kept();
        let cx = Ctx {
            fill: true,
            focus_key: "below".into(),
            projections: &kept,
            ..cx()
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, 30, &cx), Size::new(30, 8));
        ui.frame(node(&spec, 30, &cx), Size::new(30, 8));
        #[derive(Default)]
        struct Seen(Vec<(fresh_ui::Rect, ratatui::layout::Rect)>);
        impl super::super::fold::HostPainter for Seen {
            fn paint_host(
                &mut self,
                _: super::super::frame::HostTarget,
                _: ratatui::layout::Rect,
                _: &mut ratatui::buffer::Buffer,
            ) {
                panic!("a picture is painted through paint_host_in");
            }
            fn paint_host_in(
                &mut self,
                _: super::super::frame::HostTarget,
                laid: fresh_ui::Rect,
                area: ratatui::layout::Rect,
                _: &mut ratatui::buffer::Buffer,
            ) {
                self.0.push((laid, area));
            }
        }
        struct Plain;
        impl super::super::fold::Palette for Plain {
            fn style(&self, _: &fresh_ui::ThemeKey) -> ratatui::style::Style {
                ratatui::style::Style::default()
            }
        }
        let mut seen = Seen::default();
        let area = ratatui::layout::Rect::new(0, 0, 30, 8);
        let mut buf = ratatui::buffer::Buffer::empty(area);
        super::super::fold::fold(ui.spec(), &mut buf, &Plain, &mut seen);
        let [(rect, shown)] = seen.0[..] else {
            panic!("one picture painted: {:?}", seen.0);
        };
        assert_eq!(rect.h, 20, "laid out whole: {rect:?} {shown:?}");
        assert!(shown.height < 20 && shown.height > 0, "{shown:?}");
        assert!(rect.y < 0, "it starts above the window: {rect:?}");
        assert_eq!(
            i32::from(shown.y + shown.height),
            rect.y + i32::from(rect.h),
            "scrolled down, the page's foot shows: {rect:?} {shown:?}"
        );
    }

    /// **In a panel as tall as its rows, a scroll is just a column.**
    #[test]
    fn a_scroll_window_without_rows_to_fill_hugs_its_children() {
        let (items, bar) = framed(&scrolled_form(5), 30, 24, &cx());
        assert!(!bar, "nothing to scroll: {items:?}");
        let run = items.iter().find(|(_, t)| t.contains("Export")).unwrap();
        assert_eq!(run.0.y, 5, "the button follows the five options: {items:?}");
    }

    fn raw(text: &str) -> TextPropertyEntry {
        TextPropertyEntry::text(text)
    }

    fn col_of(children: Vec<WidgetSpec>) -> WidgetSpec {
        WidgetSpec::Col {
            children,
            key: None,
        }
    }

    /// The tree's rows for a spec under a context.
    ///
    /// **Grouped by row, because a styled row is many items.** A `text_runs`
    /// node emits one display item per run — that is how a run carries its own
    /// theme — so a toggle whose chip is styled differently from its label
    /// arrives as two items on one line. The runtime's unit is the entry,
    /// which is a line, so the comparison has to be made at that unit.
    fn tree_text(spec: &WidgetSpec, c: &Ctx<'_>) -> Vec<String> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(spec, WIDTH, c), Size::new(WIDTH, 24));
        rows_of(&ui)
    }

    /// The display list folded into a grid, and the grid read back as rows.
    ///
    /// **A tiny `fold_native`, and it has to be**: the runtime's unit is an
    /// entry — a line of text, spaces and box glyphs included — so anything
    /// less than a grid cannot see what it is being compared against. Joining
    /// a row's runs end to end cannot see the gap a `Spacer` opened between
    /// them; skipping a row nothing painted on cannot see a blank line, which
    /// is what a `Spacer` in a column *is*; and ignoring `Draw::Border`
    /// cannot see a `LabeledSection`'s frame at all.
    fn rows_of(ui: &Ui<UiMsg>) -> Vec<String> {
        rows_of_width(ui, WIDTH)
    }

    /// The text of row `y` as the runs on it, joined in `x` order — the
    /// string a press's byte is measured in, which the cell grid of
    /// [`rows_of`] is not once a wide glyph is on the row.
    fn row_text(ui: &Ui<UiMsg>, y: i32) -> String {
        let mut runs: Vec<(i32, String)> = ui
            .spec()
            .in_flow()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) if i.rect.y == y => {
                    l.first().map(|s| (i.rect.x, s.to_string()))
                }
                _ => None,
            })
            .collect();
        runs.sort_by_key(|(x, _)| *x);
        runs.into_iter().map(|(_, s)| s).collect()
    }

    /// The rows of `spec` laid out at `width`, for a test outside this
    /// module that wants what the tree draws for a spec it built.
    pub(crate) fn rows_at(spec: &WidgetSpec, width: u16) -> Vec<String> {
        rows_of_width(&laid_out_at(spec, width), width)
    }

    /// The display list of `spec` laid out at `width` — every in-flow item,
    /// for a test that asks about a row's theme rather than its text.
    pub(crate) fn items_at(spec: &WidgetSpec, width: u16) -> Vec<fresh_ui::Item> {
        laid_out_at(spec, width).spec().in_flow().to_vec()
    }

    fn laid_out_at(spec: &WidgetSpec, width: u16) -> Ui<UiMsg> {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(spec, width, &cx()), Size::new(width, 64));
        ui
    }

    fn rows_of_width(ui: &Ui<UiMsg>, width: u16) -> Vec<String> {
        const H: usize = 64;
        let mut grid: Vec<Vec<char>> = vec![vec![' '; width as usize]; H];
        let mut bottom: Option<usize> = None;
        let put =
            |grid: &mut Vec<Vec<char>>, bottom: &mut Option<usize>, x: i32, y: i32, c: char| {
                if x < 0 || y < 0 || y as usize >= H || x >= width as i32 {
                    return;
                }
                grid[y as usize][x as usize] = c;
                *bottom = Some(bottom.map_or(y as usize, |b: usize| b.max(y as usize)));
            };
        for item in ui.spec().in_flow() {
            let r = item.rect;
            match &item.draw {
                // A rule is one cluster the backend tiles across the item's
                // rect — the mirror is a second backend, and it learns the
                // kind the same day the fold does (the button's sides taught
                // that: a mirror that knows `Border` but not the new kind
                // draws nothing and the parity test reads as a regression).
                fresh_ui::Draw::Rule(g) => {
                    let w = fresh_ui::glyph::width(g).max(1) as i32;
                    let c = g.chars().next().unwrap_or(' ');
                    for y in r.y..r.y + r.h as i32 {
                        let mut x = r.x;
                        while x + w <= r.x + r.w as i32 {
                            put(&mut grid, &mut bottom, x, y, c);
                            x += w;
                        }
                    }
                }
                fresh_ui::Draw::Lines(lines) => {
                    for (i, l) in lines.iter().enumerate() {
                        for (j, c) in l.chars().enumerate() {
                            put(&mut grid, &mut bottom, r.x + j as i32, r.y + i as i32, c);
                        }
                    }
                }
                // The glyphs `fold::border` writes, so the two agree on what a
                // bordered node looks like — including which corner set, now
                // that a description can name one. A mirror that hard-coded
                // `┌┐└┘` would put square corners into the text a user copies
                // out of a rounded box.
                fresh_ui::Draw::Border(bs) if r.w >= 2 && r.h >= 2 => {
                    let (right, low) = (r.x + r.w as i32 - 1, r.y + r.h as i32 - 1);
                    let (h, v, tl, tr, br, bl) = bs.glyphs();
                    for x in r.x..=right {
                        put(&mut grid, &mut bottom, x, r.y, h);
                        put(&mut grid, &mut bottom, x, low, h);
                    }
                    for y in r.y..=low {
                        put(&mut grid, &mut bottom, r.x, y, v);
                        put(&mut grid, &mut bottom, right, y, v);
                    }
                    put(&mut grid, &mut bottom, r.x, r.y, tl);
                    put(&mut grid, &mut bottom, right, r.y, tr);
                    put(&mut grid, &mut bottom, r.x, low, bl);
                    put(&mut grid, &mut bottom, right, low, br);
                }
                // The frame a class draws on the box it names — `fold::sides`,
                // through the very same placement, so the mirror cannot spell
                // `[ Label ]` differently from the terminal it is mirroring.
                //
                // **On the fill, and only the fill.** The label run wears the
                // same class — it has to, in a flat list, or nothing would say
                // which control it belongs to — so a mirror that matched the
                // class alone would draw the brackets twice, and put one of
                // them through the first letter of the label.
                fresh_ui::Draw::Fill if !item.classes.is_empty() => {
                    let rule = crate::app::shell_style::cascade(item.classes.as_str());
                    for (x, y, g) in rule.side_glyphs(r) {
                        for (j, c) in g.chars().enumerate() {
                            put(&mut grid, &mut bottom, x + j as i32, y, c);
                        }
                    }
                }
                _ => {}
            }
        }
        let Some(bottom) = bottom else {
            return Vec::new();
        };
        grid[..=bottom]
            .iter()
            .map(|r| r.iter().collect::<String>().trim_end().to_string())
            .collect()
    }

    fn button(label: &str, key: Option<&str>, disabled: bool, bare: bool) -> WidgetSpec {
        WidgetSpec::Button {
            label: label.into(),
            focused: false,
            intent: Default::default(),
            key: key.map(|k| k.into()),
            disabled,
            focusable: true,
            bare,
            full_width: false,
            hover_style: None,
            style: None,
            hint: None,
        }
    }

    /// **`fullWidth` is a width, not a longer label.**
    ///
    /// The band a focused or hovered button paints is its box's ground, so
    /// "spans the row" is a question about the box: a plain button hugs its
    /// word, a full-width one reaches the row's end, and the label is the
    /// label in both. It used to be spelled by padding the label with spaces
    /// out to a width the caller supplied (`fill_button_label`) — geometry
    /// written into the content, and the reason the same request could not be
    /// made inside a popup that hugs what it holds.
    #[test]
    fn full_width_widens_the_box_and_leaves_the_label_alone() {
        let filled = |full: bool| {
            let mut b = button("Go", Some("go"), false, false);
            if let WidgetSpec::Button { full_width, .. } = &mut b {
                *full_width = full;
            }
            b
        };
        let spec = WidgetSpec::Col {
            children: vec![filled(false), filled(true)],
            key: None,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 8));
        // The ground each button's box paints, by the row it is on.
        let ground = |y: i32| {
            ui.spec()
                .in_flow()
                .iter()
                .filter(|i| matches!(i.draw, fresh_ui::Draw::Fill) && i.rect.y == y)
                .map(|i| i.rect.w)
                .max()
                .expect("a button paints a ground")
        };
        assert!(
            ground(0) < WIDTH,
            "a plain button hugs its word: {} of {WIDTH}",
            ground(0)
        );
        assert_eq!(ground(1), WIDTH, "a full-width one reaches the row's end");
        // Same word on both rows, and the frame follows the box: the closing
        // bracket sits at the end of the row it was widened to.
        let rows = rows_of(&ui);
        assert_eq!(rows[0].trim(), "[ Go ]");
        assert!(
            rows[1].starts_with("[ Go"),
            "the label, unpadded: {:?}",
            rows[1]
        );
        assert_eq!(
            rows[1].trim_end().chars().count(),
            WIDTH as usize,
            "and its frame closes at the row's end: {:?}",
            rows[1]
        );
    }

    /// **The seam.** A press delivers the widget's own event — the identity
    /// half of the `HitArea` the runtime recorded — so `deliver_widget_hit`
    /// behind it does not change. What changed is that the tree found the
    /// widget.
    #[test]
    fn pressing_a_button_delivers_the_hit_the_runtime_recorded() {
        let spec = button("Go", Some("go"), false, false);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let got: Vec<UiFact> = ui
            .dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(1, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .filter_map(|m| match m {
                UiMsg::Ui(f) => Some(f),
                _ => None,
            })
            .collect();
        let UiFact::WidgetHit {
            slot, event: hit, ..
        } = got.first().expect("a hit")
        else {
            panic!("expected a widget hit, got {got:?}");
        };
        assert_eq!(*slot, Slot::Floating);
        assert_eq!(hit.widget_key, "go");
        assert_eq!(hit.widget_kind, "button");
        assert_eq!(hit.event_type, "activate");
    }

    /// **The whole event, not a field of it.**
    ///
    /// A plugin sees one `widget_event` whether the press came from a TUI
    /// cell, from a node the tree hit-tested, or from the web's index, so the
    /// event a node delivers is pinned whole: `WidgetEvent` is `PartialEq`
    /// so a payload key added or dropped is caught here rather than being
    /// silent everywhere else.
    #[test]
    fn the_event_a_press_delivers_is_the_widgets_own() {
        let press = |spec: &WidgetSpec| -> crate::widgets::WidgetEvent {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(spec, WIDTH, &cx()), Size::new(WIDTH, 24));
            let got = facts(ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(1, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )));
            match got.into_iter().next() {
                Some(UiFact::WidgetHit { event, .. }) => event,
                other => panic!("expected a widget hit, got {other:?}"),
            }
        };
        let event = |key: &str, kind: &'static str, event_type: &'static str, payload| {
            crate::widgets::WidgetEvent {
                row_target: false,
                context_click: false,
                drag_source: false,
                widget_key: key.into(),
                widget_kind: kind,
                payload,
                event_type,
                owner_key: None,
            }
        };
        for (label, spec, want) in [
            (
                "button",
                button("Go", Some("go"), false, false),
                event("go", "button", "activate", serde_json::json!({})),
            ),
            (
                "bare button",
                button("Go", Some("go"), false, true),
                event("go", "button", "activate", serde_json::json!({})),
            ),
            (
                "toggle",
                toggle("Case", false, false),
                event(
                    "t",
                    "toggle",
                    "toggle",
                    serde_json::json!({ "checked": true }),
                ),
            ),
            (
                "checked toggle",
                toggle("Case", true, false),
                event(
                    "t",
                    "toggle",
                    "toggle",
                    serde_json::json!({ "checked": false }),
                ),
            ),
        ] {
            assert_eq!(press(&spec), want, "{label}");
        }
    }

    /// A disabled button has no hit at all — the runtime excludes it from the
    /// tab cycle, so a click that focused and activated it would be acting on
    /// a stale focus. The node simply is not a gesture.
    #[test]
    fn a_disabled_button_answers_no_press() {
        let spec = button("Go", Some("go"), true, false);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let got = ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(1, 0),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ));
        assert!(
            !got.msgs
                .iter()
                .any(|m| matches!(m, UiMsg::Ui(UiFact::WidgetHit { .. }))),
            "a disabled button is inert"
        );
    }

    fn toggle(label: &str, checked: bool, label_first: bool) -> WidgetSpec {
        WidgetSpec::Toggle {
            checked,
            label: label.into(),
            focused: false,
            indeterminate: false,
            label_first,
            label_width: 0,
            mnemonic: None,
            disabled: false,
            key: Some("t".into()),
        }
    }

    fn radio(selected: i32, label_width: u32) -> WidgetSpec {
        WidgetSpec::Radio {
            // Short enough to fit `WIDTH` with the gutter or the label column
            // on — the description clips at the width, the formatter does not.
            options: vec!["Local".into(), "SSH".into(), "K8s".into()],
            selected_index: selected,
            label: "Run in".into(),
            focused: false,
            label_width,
            key: Some("r".into()),
        }
    }

    /// **One target per option.** The row is one entry; the description
    /// splits it at the formatter's own option ranges, so a press on `SSH`
    /// names index 1 and a press on `K8s` index 2.
    #[test]
    fn a_radios_options_are_separate_targets() {
        let spec = radio(0, 0);
        let c = cx();
        assert_eq!(
            tree_text(&spec, &c),
            vec!["Run in: (\u{2022}) Local   ( ) SSH   ( ) K8s"]
        );
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &c), Size::new(WIDTH, 24));
        let press_at = |ui: &mut Ui<UiMsg>, x: i32| -> Option<i64> {
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(x, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHit { event, .. }) => {
                    Some(event.payload["index"].as_i64().unwrap())
                }
                _ => None,
            })
        };
        // The columns come from the formatter's own ranges, not from counting
        // the row by eye — the split landing on them is the point.
        let rendered = crate::widgets::render_radio(
            &["Local".to_string(), "SSH".to_string(), "K8s".to_string()],
            0,
            "Run in",
            false,
            0,
            Default::default(),
            false,
            WIDTH as u32,
        );
        assert_eq!(rendered.option_ranges.len(), 3, "one range per option");
        for (index, (start, _)) in rendered.option_ranges.iter().enumerate() {
            let col = rendered.entry.text[..*start].chars().count() as i32;
            assert_eq!(
                press_at(&mut ui, col),
                Some(index as i64),
                "press on option {index}"
            );
        }
    }

    /// **The chip, and only the chip.** In form layout a click on the label
    /// must not flip the value — the settings dialog's contract, which the
    /// runtime kept as a byte range and this keeps as where the nodes are.
    #[test]
    fn a_form_toggle_answers_on_its_chip_and_not_on_its_label() {
        let spec = toggle("wrap", false, true);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let hit_at = |ui: &mut Ui<UiMsg>, x: i32| -> Option<UiFact> {
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(x, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(f @ UiFact::WidgetHit { .. }) => Some(f),
                _ => None,
            })
        };
        // The label is first, so column 0 is on it.
        assert!(
            hit_at(&mut ui, 0).is_none(),
            "a press on the label does not flip the value"
        );
        // The chip is at the end of the row; find its column from the
        // formatter's own byte range rather than guessing.
        let (entry, chip_range) = crate::widgets::render_toggle_form(
            false,
            false,
            "wrap",
            false,
            0,
            Default::default(),
            WIDTH as u32,
            false,
        );
        let chip_col = entry.text[..chip_range.0].chars().count() as i32;
        let got = hit_at(&mut ui, chip_col).expect("a press on the chip is the toggle's");
        let UiFact::WidgetHit { event: hit, .. } = got else {
            unreachable!()
        };
        assert_eq!(hit.widget_kind, "toggle");
        assert_eq!(hit.event_type, "toggle");
    }

    /// **The value cell, and only the value cell.** "A click on the value cell
    /// begins in-place editing"; a click on the label does not.
    #[test]
    fn a_number_answers_on_its_value_and_not_on_its_label() {
        let spec = WidgetSpec::Number {
            value: 42.0,
            min: None,
            max: None,
            step: 1.0,
            integer: true,
            percent: false,
            label: "size".into(),
            focused: false,
            label_width: 8,
            key: Some("n".into()),
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let press = |ui: &mut Ui<UiMsg>, x: i32| {
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(x, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(f @ UiFact::WidgetHit { .. }) => Some(f),
                _ => None,
            })
        };
        assert!(press(&mut ui, 0).is_none(), "the label is not the value");
        // The value cell's column, from the formatter's own byte range.
        let rendered = crate::widgets::render_number(
            42.0,
            true,
            false,
            "size",
            false,
            8,
            Default::default(),
            None,
            false,
        );
        let col = rendered.entry.text[..rendered.value_range.0]
            .chars()
            .count() as i32;
        let UiFact::WidgetHit { event: hit, .. } = press(&mut ui, col).expect("the value cell")
        else {
            unreachable!()
        };
        assert_eq!(hit.widget_kind, "number");
        assert_eq!(hit.event_type, "number_value");
    }

    /// **`Component` is a focus scope with a key, and nothing else.** It
    /// renders its child transparently — no chrome, no rows of its own — so
    /// the rows are exactly the child's.
    #[test]
    fn a_component_is_transparent_and_adds_no_rows() {
        let inner = WidgetSpec::Raw {
            entries: vec![raw("one"), raw("two")],
            key: None,
        };
        let wrapped = WidgetSpec::Component {
            child: Box::new(inner.clone()),
            key: Some("picker".into()),
        };
        assert_eq!(tree_text(&wrapped, &cx()), tree_text(&inner, &cx()));
    }

    /// **An overlay consumes no vertical space.** "The rows below it do not
    /// shift down" — so a column containing one lays out as though it were not
    /// there, and the floated rows are placed over what follows.
    #[test]
    fn an_overlay_does_not_push_the_rows_below_it_down() {
        let plain = col_of(vec![
            WidgetSpec::Raw {
                entries: vec![raw("first")],
                key: None,
            },
            WidgetSpec::Raw {
                entries: vec![raw("second")],
                key: None,
            },
        ]);
        let floated = col_of(vec![
            WidgetSpec::Raw {
                entries: vec![raw("first")],
                key: None,
            },
            WidgetSpec::Overlay {
                child: Box::new(WidgetSpec::Raw {
                    entries: vec![raw("hint")],
                    key: None,
                }),
                key: None,
            },
            WidgetSpec::Raw {
                entries: vec![raw("second")],
                key: None,
            },
        ]);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&floated, WIDTH, &cx()), Size::new(WIDTH, 24));
        let row_of = |ui: &Ui<UiMsg>, text: &str| -> i32 {
            ui.spec()
                .in_flow()
                .iter()
                .chain(ui.spec().layers().iter())
                .find_map(|i| match &i.draw {
                    fresh_ui::Draw::Lines(l) if l.iter().any(|s| &**s == text) => Some(i.rect.y),
                    _ => None,
                })
                .unwrap_or(-1)
        };
        assert_eq!(row_of(&ui, "second"), 1, "the row below did not shift");
        let _ = plain;
    }

    /// **The boundary is closed.** Every variant but `WindowEmbed` is
    /// described.
    ///
    /// It was the *scrollbar*, never the scroll offset: a kind whose painter
    /// drew a bar from a recorded offset could not be described without
    /// silently losing it. Each of the five that were behind it turned out to
    /// be on the near side for its own reason — a dual list does not scroll, a
    /// dropdown's pop-over paints no bar, a plain list and a plain tree are
    /// `widgets::List`, a card list is that with a taller row — and the last
    /// two, a card tree and a multi-line field, crossed by giving the window
    /// to a `viewport`, which is what owning the scroll means.
    ///
    /// `WindowEmbed` is a `Host` leaf by G's rule and never crosses.
    #[test]
    fn every_variant_is_covered() {
        let plain_list = WidgetSpec::List {
            items: vec![raw("one")].into(),
            item_specs: Vec::new().into(),
            item_keys: vec!["a".into()].into(),
            selected_index: 0,
            visible_rows: Some(1),
            key: Some("l".into()),
            focusable: true,
            type_ahead: false,
        };
        let multiline = |rows: u32| WidgetSpec::Text {
            elide: Default::default(),
            value: "a\nb\nc".into(),
            cursor_byte: -1,
            focused: false,
            label: String::new(),
            placeholder: None,
            rows,
            field_width: 10,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("t2".into()),
        };
        for (what, spec) in [
            ("a plain list", plain_list),
            ("a card list", card_list(3, 0, 9)),
            ("an open dropdown", dropdown(&["fast", "slow"], 0, true, 0)),
            ("a single-line field", multiline(1)),
            ("a multi-line field", multiline(6)),
            ("a card tree", card_tree(3, 0, 15)),
        ] {
            // **The loop had no body**, which made the list above a comment
            // with brackets round it. Each of these describes rows, and a
            // variant that had no arm would describe none: `node_body`'s
            // fallback is an empty node, and it is `unreachable_patterns`
            // because the match over `WidgetSpec` is exhaustive.
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
            assert!(!rows_of(&ui).is_empty(), "{what} described nothing");
        }

        // And the one that used to be excluded: `WindowEmbed` is a `Host`
        // leaf, which is what "paints its own cells" has meant everywhere else
        // in this migration. It was held out on the reading that cells and a
        // description are alternatives; they are not, and that exclusion was
        // the last thing keeping a whole second panel painter alive. There is
        // no coverage predicate left to assert it against — every variant is
        // described, so the gate has been deleted — and this case simply
        // renders, like the rest.
        let embed = WidgetSpec::WindowEmbed {
            window_id: fresh_core::WindowId::from_string("ws-1"),
            rows: 3,
            key: None,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&embed, WIDTH, &cx()), Size::new(WIDTH, 24));
        assert!(
            ui.spec()
                .in_flow()
                .iter()
                .any(|i| matches!(i.draw, fresh_ui::Draw::Host(_))),
            "a window embed describes a host leaf for the fold to hand a rect"
        );

        // A picture is the same kind of leaf, as tall as it says, naming the
        // picture its painter draws.
        let picture = WidgetSpec::Image {
            handle: 7,
            rows: 4,
            key: None,
            focusable: false,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&picture, WIDTH, &cx()), Size::new(WIDTH, 24));
        let host = ui.spec().in_flow().iter().find_map(|i| match i.draw {
            fresh_ui::Draw::Host(id) => Some((id, i.rect.h)),
            _ => None,
        });
        assert_eq!(
            host.map(|(id, h)| (super::super::frame::HostTarget::from_host_id(id), h)),
            Some((Some(super::super::frame::HostTarget::Image(7)), 4)),
            "a picture describes a host leaf naming its handle, its rows tall"
        );
    }

    fn a_list(n: usize, selected: i32, visible: u32) -> WidgetSpec {
        WidgetSpec::List {
            items: (0..n)
                .map(|i| raw(&format!("row{i}")))
                .collect::<Vec<_>>()
                .into(),
            item_specs: Vec::new().into(),
            item_keys: (0..n).map(|i| format!("k{i}")).collect::<Vec<_>>().into(),
            selected_index: selected,
            visible_rows: Some(visible),
            key: Some("l".into()),
            focusable: true,
            type_ahead: false,
        }
    }

    /// **A list's scroll follows its key, not its position.**
    ///
    /// Reconciliation matched these by position among their siblings and by
    /// component type, so a plugin that re-emitted its spec with one extra
    /// sibling above a list remounted it — dropping the scroll offset the
    /// element existed to hold — and two lists that swapped places swapped
    /// offsets with each other. Both are things plugins do freely.
    #[test]
    fn a_lists_scroll_survives_a_sibling_appearing_above_it() {
        let scrolled = |ui: &Ui<UiMsg>| {
            ui.spec()
                .in_flow()
                .iter()
                .filter_map(|i| match &i.draw {
                    fresh_ui::Draw::Lines(l) => l.first().map(|r| r.to_string()),
                    _ => None,
                })
                .find(|t| t.starts_with("row"))
                .expect("some row is on screen")
        };
        // Alone in a column, then with a sibling inserted above it. The list
        // is the same list both times, and says so with its key.
        let alone = WidgetSpec::Col {
            children: vec![a_list(50, 0, 5)],
            key: None,
        };
        let with_sibling = WidgetSpec::Col {
            children: vec![
                WidgetSpec::Raw {
                    entries: vec![raw("a new heading")],
                    key: None,
                },
                a_list(50, 0, 5),
            ],
            key: None,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&alone, WIDTH, &cx()), Size::new(WIDTH, 24));
        assert_eq!(scrolled(&ui), "row0", "starts at the top");

        // Scroll it, so there is state worth losing.
        let at = ui.rect_of(
            ui.find_by_key(&fresh_ui::Key::Str("l".into()))
                .expect("the list is keyed"),
        );
        ui.dispatch(fresh_ui::Input::Wheel {
            pos: fresh_ui::Point::new(at.x + 1, at.y + 1),
            delta: 3,
            axis: fresh_ui::Axis::Vertical,
            mods: fresh_ui::Mods::NONE,
        });
        ui.frame(node(&alone, WIDTH, &cx()), Size::new(WIDTH, 24));
        let after_wheel = scrolled(&ui);
        assert_ne!(after_wheel, "row0", "the wheel moved the window");

        // Now the sibling appears. Same list, one position further down.
        ui.frame(node(&with_sibling, WIDTH, &cx()), Size::new(WIDTH, 24));
        assert_eq!(
            scrolled(&ui),
            after_wheel,
            "the list kept its window when a sibling appeared above it"
        );
    }

    /// **The bar comes free, and that is the whole reason `List` crossed.**
    /// The viewport owns the window, so an overflowing list gets a scrollbar
    /// from the library rather than from a painter reading a recorded offset.
    #[test]
    fn an_overflowing_list_has_a_scrollbar() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&a_list(50, 0, 5), WIDTH, &cx()), Size::new(WIDTH, 24));
        assert!(
            ui.spec()
                .in_flow()
                .iter()
                .any(|i| matches!(i.draw, fresh_ui::Draw::Scrollbar { .. })),
            "fifty rows in five do not fit"
        );

        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&a_list(3, 0, 5), WIDTH, &cx()), Size::new(WIDTH, 24));
        assert!(
            !ui.spec()
                .in_flow()
                .iter()
                .any(|i| matches!(i.draw, fresh_ui::Draw::Scrollbar { .. })),
            "three rows in five do"
        );
    }

    /// The window follows the selection without anyone clamping it by hand:
    /// the list's own `Anchor` reveals a selection that moved, "the owner
    /// passing a new one down" included, which is what the runtime's
    /// auto-clamp did.
    #[test]
    fn the_window_follows_a_selection_it_is_given() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&a_list(50, 0, 5), WIDTH, &cx()), Size::new(WIDTH, 24));
        ui.frame(node(&a_list(50, 40, 5), WIDTH, &cx()), Size::new(WIDTH, 24));
        let shown = tree_text(&a_list(50, 40, 5), &cx());
        // Row 40 is in the window, and row 0 is not.
        assert!(
            shown.iter().any(|r| r.contains("row40")),
            "the selection was revealed, got {shown:?}"
        );
    }

    /// A row press carries the hit `deliver_widget_hit` expects, naming the
    /// List as its owner — so focus moves to the list and the arrows after a
    /// row click keep driving its selection.
    #[test]
    fn a_list_row_press_names_the_list_that_owns_it() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&a_list(4, 0, 4), WIDTH, &cx()), Size::new(WIDTH, 24));
        let at = fresh_ui::Point::new(1, 2);
        let mut msgs = ui
            .dispatch(fresh_ui::Input::press(
                at,
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs;
        msgs.extend(
            ui.dispatch(fresh_ui::Input::release(
                at,
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs,
        );
        let hit = msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHit { event: hit, .. }) => Some(hit),
                _ => None,
            })
            .expect("a row press");
        assert_eq!(hit.widget_kind, "list");
        assert_eq!(hit.event_type, "select");
        assert_eq!(hit.owner_key.as_deref(), Some("l"));
        assert_eq!(hit.payload["index"], 2);
        assert_eq!(hit.payload["key"], "k2");
    }

    /// **A right press on a row is that row's, and it carries the screen
    /// cell.** The probe used to answer which row a right press belonged to,
    /// from a second layout of the same spec; the node has the rectangle, so
    /// it answers itself. The cell rides along because the plugin anchors its
    /// popup at the click and the payload carries only the row index.
    #[test]
    fn a_right_press_on_a_tree_row_raises_its_own_context_menu() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&a_tree(&["r"], 0), WIDTH, &cx()), Size::new(WIDTH, 24));
        let at = fresh_ui::Point::new(8, 2);
        let msgs = ui
            .dispatch(fresh_ui::Input::press(
                at,
                fresh_ui::MouseButton::Right,
                fresh_ui::Mods::NONE,
            ))
            .msgs;
        let (hit, x, y) = msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetContext {
                    event: hit, x, y, ..
                }) => Some((hit, x, y)),
                _ => None,
            })
            .expect("a right press on a tree row");
        assert_eq!(hit.widget_kind, "tree");
        assert!(hit.context_click, "only a kind that declared it claims");
        assert_eq!((x, y), (8, 2), "the screen cell, not the widget's own");
    }

    /// And a widget that declared no context menu leaves the press alone, so
    /// it reaches the surface behind — which is where a right press with no
    /// widget under it has always gone.
    #[test]
    fn a_right_press_on_a_button_is_left_to_the_surface_behind_it() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&button("Go", Some("go"), false, false), WIDTH, &cx()),
            Size::new(WIDTH, 24),
        );
        let msgs = ui
            .dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(2, 0),
                fresh_ui::MouseButton::Right,
                fresh_ui::Mods::NONE,
            ))
            .msgs;
        assert!(
            !msgs
                .iter()
                .any(|m| matches!(m, UiMsg::Ui(UiFact::WidgetContext { .. }))),
            "a button raises no menu: {msgs:?}"
        );
    }

    /// **The hover the runtime probed for.** Entering a row names the widget
    /// *and* the row, because every row of one tree shares the tree's key;
    /// leaving names the same pair, so two pieces of one row can hand the
    /// hover between them without the leave undoing the enter.
    #[test]
    fn entering_a_tree_row_reports_it_and_leaving_gives_it_back() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&a_tree(&["r"], 0), WIDTH, &cx()), Size::new(WIDTH, 24));
        let hover = |ui: &mut Ui<UiMsg>, x: i32, y: i32| -> Vec<(String, String, bool)> {
            ui.dispatch(fresh_ui::Input::Move {
                pos: fresh_ui::Point::new(x, y),
                mods: fresh_ui::Mods::NONE,
            })
            .msgs
            .into_iter()
            .filter_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHover {
                    widget,
                    item,
                    entered,
                    ..
                }) => Some((widget, item, entered)),
                _ => None,
            })
            .collect()
        };

        let entered = hover(&mut ui, 8, 2);
        assert!(
            entered.iter().any(|(w, _, e)| w == "tr" && *e),
            "entering a row names the tree it belongs to: {entered:?}"
        );

        // Off every row: the same pair comes back, released.
        let left = hover(&mut ui, 8, 20);
        assert!(
            left.iter().any(|(w, _, e)| w == "tr" && !*e),
            "leaving names what it is leaving: {left:?}"
        );
    }

    fn tree_node(text: &str, depth: u32, has_children: bool) -> fresh_core::api::TreeNode {
        fresh_core::api::TreeNode {
            text: raw(text),
            depth,
            has_children,
            flush: false,
            draggable: false,
            checked: None,
            extra_lines: Vec::new(),
            window_anchor: None,
            cells: Vec::new(),
            action: None,
        }
    }

    fn a_tree(expanded: &[&str], selected: i32) -> WidgetSpec {
        WidgetSpec::Tree {
            nodes: vec![
                tree_node("root", 0, true),
                tree_node("child", 1, false),
                tree_node("sibling", 0, false),
            ]
            .into(),
            item_keys: vec!["r".into(), "c".into(), "s".into()].into(),
            selected_index: selected,
            visible_rows: Some(5),
            key: Some("tr".into()),
            expanded_keys: expanded.iter().map(|s| s.to_string()).collect(),
            checkable: false,
            item_height: 1,
            card_borders: false,
            toggle_on_click: false,
            wheel_step: None,
            columns: Vec::new(),
            indent_cols: 2,
        }
    }

    /// **The seed is drawn until the host has a set of its own.** A collapsed
    /// root hides its child; an expanded one shows it. With no instance state
    /// the spec's `expanded_keys` is the answer, and
    /// `collect_visible_tree_indices` is the same rule the runtime applies,
    /// reused rather than restated.
    #[test]
    fn a_trees_visible_rows_are_the_plugins_expansion() {
        let collapsed = tree_text(&a_tree(&[], -1), &cx());
        assert!(
            !collapsed.iter().any(|r| r.contains("child")),
            "a collapsed root hides its child, got {collapsed:?}"
        );
        assert!(collapsed.iter().any(|r| r.contains("sibling")));

        let open = tree_text(&a_tree(&["r"], -1), &cx());
        assert!(
            open.iter().any(|r| r.contains("child")),
            "an expanded one shows it, got {open:?}"
        );
    }

    /// **Once the host holds a tree's expansion, the spec's is only a seed.**
    ///
    /// A disclosure click, →/← and `SetExpandedKeys` all write
    /// `WidgetInstanceState::Tree` and none re-sends the spec, so a tree
    /// drawn from the spec's `expanded_keys` shows the old shape while the
    /// keys already walk the new one. Both ways, and for both arms — the
    /// plain rows and the `card_borders` viewport.
    #[test]
    fn a_trees_drawn_expansion_is_the_hosts_once_it_has_one() {
        fn with_expanded(keys: &[&str]) -> Ctx<'static> {
            let mut states = std::collections::HashMap::new();
            states.insert(
                "tr".to_string(),
                crate::widgets::WidgetInstanceState::Tree {
                    selected_index: -1,
                    expanded_keys: keys.iter().map(|k| k.to_string()).collect(),
                },
            );
            Ctx {
                states: Box::leak(Box::new(states)),
                ..cx()
            }
        }
        fn carded(spec: WidgetSpec) -> WidgetSpec {
            match spec {
                WidgetSpec::Tree {
                    nodes,
                    item_keys,
                    selected_index,
                    key,
                    expanded_keys,
                    checkable,
                    indent_cols,
                    toggle_on_click,
                    columns,
                    ..
                } => WidgetSpec::Tree {
                    nodes,
                    item_keys,
                    selected_index,
                    visible_rows: Some(12),
                    key,
                    expanded_keys,
                    checkable,
                    indent_cols,
                    item_height: 1,
                    card_borders: true,
                    toggle_on_click,
                    wheel_step: None,
                    columns,
                },
                other => other,
            }
        }
        for (arm, spec_of) in [
            ("plain", (|s| s) as fn(WidgetSpec) -> WidgetSpec),
            ("card_borders", carded),
        ] {
            let opened = tree_text(&spec_of(a_tree(&[], -1)), &with_expanded(&["r"]));
            assert!(
                opened.iter().any(|r| r.contains("child")),
                "{arm}: the host opened the root, the spec's seed did not: {opened:?}"
            );
            let shut = tree_text(&spec_of(a_tree(&["r"], -1)), &with_expanded(&[]));
            assert!(
                !shut.iter().any(|r| r.contains("child")),
                "{arm}: the host shut the root the spec seeded open: {shut:?}"
            );
            assert!(
                shut.iter().any(|r| r.contains("sibling")),
                "{arm}: {shut:?}"
            );
        }
    }

    /// **In the sidebar, the selected row wears the explorer's `▌`** (design
    /// §5.1): the mark replaces the row's first cell, once, over the band —
    /// and only there. The same spec in a floating panel or the dock marks
    /// its selection by colour alone, so the glyph never appears.
    #[test]
    fn a_sidebar_trees_selected_row_wears_the_explorers_mark() {
        let spec = a_tree(&["r"], 1);
        let floating = tree_text(&spec, &cx());
        let child = floating
            .iter()
            .find(|r| r.contains("child"))
            .expect("child row");
        assert!(
            !child.contains('▌'),
            "a floating tree marks selection by colour alone: {child:?}"
        );

        let mut sidebar = cx();
        sidebar.slot = Slot::Sidebar(1);
        let rows = tree_text(&spec, &sidebar);
        let child = rows
            .iter()
            .find(|r| r.contains("child"))
            .expect("child row");
        assert!(
            child.starts_with('▌'),
            "the selected row's first cell is the mark: {child:?}"
        );
        assert_eq!(
            rows.iter().filter(|r| r.contains('▌')).count(),
            1,
            "one mark, on the selected row alone: {rows:?}"
        );
    }

    /// **A press on the mark reaches what it covers** (#3828). A depth-0
    /// branch has no indent, so on that row the mark sits on the disclosure
    /// glyph, as the explorer's caret sits on its root row's. The overlay
    /// took the press, so a selected top-level row could not be collapsed
    /// with the mouse. The glyph's cell expands or collapses the node whether
    /// or not the row is selected, and the mark over an indent still selects.
    #[test]
    fn a_press_on_a_sidebar_trees_mark_reaches_what_it_covers() {
        let mut sidebar = cx();
        sidebar.slot = Slot::Sidebar(1);
        let press = |spec: &WidgetSpec, y: i32| {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(spec, WIDTH, &sidebar), Size::new(WIDTH, 24));
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(0, y),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHit { event: hit, .. }) => {
                    Some((hit.event_type, hit.payload.clone()))
                }
                _ => None,
            })
        };

        // The open root, selected: the mark is on its first cell, the glyph.
        let root_selected = a_tree(&["r"], 0);
        let rows = tree_text(&root_selected, &sidebar);
        assert!(
            rows[0].starts_with('▌') && rows[0].contains("root"),
            "the mark is on the selected root's first cell: {rows:?}"
        );
        let (kind, payload) = press(&root_selected, 0).expect("the glyph's cell answers");
        assert_eq!(kind, "expand", "the cell under the mark is the glyph");
        assert_eq!(payload["key"], "r");
        assert_eq!(
            payload["expanded"], false,
            "pressing it closes the open node"
        );

        // The child, selected: the mark is on its indent, which is the row's.
        let child_selected = a_tree(&["r"], 1);
        let (kind, payload) = press(&child_selected, 1).expect("the indent answers");
        assert_eq!(kind, "select");
        assert_eq!(payload["index"], 1);
    }

    /// A tree row's three targets, over the ranges the runtime named: the
    /// disclosure glyph expands, the rest selects.
    #[test]
    fn a_tree_rows_glyph_expands_and_its_label_selects() {
        let spec = a_tree(&[], -1);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let at = |ui: &mut Ui<UiMsg>, x: i32| -> Option<(&'static str, serde_json::Value)> {
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(x, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHit { event: hit, .. }) => {
                    Some((hit.event_type, hit.payload.clone()))
                }
                _ => None,
            })
        };
        // The runtime's own answer for where the glyph is.
        let r = crate::widgets::render_tree_row(
            &tree_node("root", 0, true),
            false,
            false,
            1,
            false,
            WIDTH as u32,
            2,
            0,
        );
        let (gs, _) = r.disclosure_range.expect("a branch has a glyph");
        let col = r.entry.text[..gs].chars().count() as i32;
        let (kind, payload) = at(&mut ui, col).expect("the glyph");
        assert_eq!(kind, "expand");
        assert_eq!(payload["key"], "r");
        assert_eq!(payload["expanded"], true, "pressing it opens the node");

        let end = r.entry.text.chars().count() as i32;
        let (kind, payload) = at(&mut ui, end - 1).expect("the label");
        assert_eq!(kind, "select");
        assert_eq!(payload["index"], 0);
    }

    /// The selection is an index into the *whole* array, and the list's is
    /// into the visible window — the same array with the collapsed subtrees
    /// taken out. Selecting `sibling` (absolute 2) must land on it whether or
    /// not the root is open.
    #[test]
    fn a_trees_selection_survives_the_collapse_of_what_is_above_it() {
        for (expanded, label) in [(&[][..], "collapsed"), (&["r"][..], "expanded")] {
            let shown = tree_text(&a_tree(expanded, 2), &cx());
            assert!(
                shown.iter().any(|r| r.contains("sibling")),
                "{label}: the selected node is on screen, got {shown:?}"
            );
        }
    }

    fn a_dual_list() -> WidgetSpec {
        WidgetSpec::DualList {
            options: vec![
                fresh_core::api::DualListOption {
                    value: "a".into(),
                    label: "Alpha".into(),
                },
                fresh_core::api::DualListOption {
                    value: "b".into(),
                    label: "Beta".into(),
                },
            ],
            included: vec!["b".into()],
            excluded: Vec::new(),
            label: "cols".into(),
            focused: false,
            active_included: false,
            available_cursor: 0,
            included_cursor: 0,
            hint: String::new(),
            visible_rows: 3,
            key: Some("dl".into()),
        }
    }

    /// **Both columns answer.** Each row is two cells with a `dual_focus`
    /// gesture apiece over its own byte range — the case that needed a row to
    /// stop being one target, and the one where keeping only the first would
    /// have left the right-hand column dead.
    #[test]
    fn both_columns_of_a_dual_list_answer_a_press() {
        let spec = a_dual_list();
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        // Where each cell's label sits, read off the rows the tree laid out.
        let rows = rows_of(&ui);
        let cell = |label: &str| -> (i32, i32) {
            let (row, text) = rows
                .iter()
                .enumerate()
                .find(|(_, r)| r.contains(label))
                .map(|(i, r)| (i, r.as_str()))
                .expect("the label is on a body row");
            let col = text[..text.find(label).unwrap()].chars().count() as i32;
            (col, row as i32)
        };
        let column_at = |ui: &mut Ui<UiMsg>, (col, row): (i32, i32)| -> Option<String> {
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(col, row),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHit { event: hit, .. })
                    if hit.event_type == "dual_focus" =>
                {
                    Some(hit.payload["column"].as_str().unwrap_or("").to_string())
                }
                _ => None,
            })
        };
        assert_eq!(
            column_at(&mut ui, cell("Alpha")).as_deref(),
            Some("available"),
            "the left column answers"
        );
        assert_eq!(
            column_at(&mut ui, cell("Beta")).as_deref(),
            Some("included"),
            "and so does the right"
        );
    }

    /// **A row is not one target.** A tree row has three — the disclosure
    /// glyph expands, the checkbox toggles, the rest selects — and the runtime
    /// told them apart by comparing a clicked byte against three ranges. Three
    /// rectangles give the same three answers, and keeping only the first
    /// would make the other two unclickable without failing anything.
    #[test]
    fn a_row_with_several_hits_answers_each_over_its_own_bytes() {
        let e = raw("[v] > label");
        let hit = |kind: &'static str| crate::widgets::WidgetEvent {
            row_target: false,
            context_click: false,
            drag_source: false,
            widget_key: "t".into(),
            widget_kind: "tree",
            payload: serde_json::json!({}),
            event_type: kind,
            owner_key: None,
        };
        let node = entry_row_hits(
            &e,
            Slot::Floating,
            &panel_surface(),
            &[
                ((0, 3), hit("toggle")),
                ((4, 5), hit("expand")),
                ((6, 11), hit("select")),
            ],
        );
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node, Size::new(WIDTH, 4));
        let at = |ui: &mut Ui<UiMsg>, x: i32| -> Option<&'static str> {
            ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(x, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            ))
            .msgs
            .into_iter()
            .find_map(|m| match m {
                UiMsg::Ui(UiFact::WidgetHit { event: hit, .. }) => Some(hit.event_type),
                _ => None,
            })
        };
        assert_eq!(at(&mut ui, 1), Some("toggle"), "the checkbox");
        assert_eq!(at(&mut ui, 4), Some("expand"), "the disclosure glyph");
        assert_eq!(at(&mut ui, 8), Some("select"), "the label");
    }

    /// **The footer is flush with the panel, not with its widest sibling.**
    ///
    /// `justify_end` settles a wrapping row's lines against the row's own main
    /// extent, and `node()` gives the footer row no width — so it is carried
    /// to the panel's edge only by the enclosing column stretching it. The
    /// `fresh-ui` tests for `Justify` all build the row with an explicit
    /// width, which is the one shape where that cannot go wrong; this builds
    /// it the way the form does, with the widest sibling *narrower* than the
    /// panel, so a footer that settled against the content box would stop
    /// short and this would catch it.
    #[test]
    fn a_justified_footer_row_ends_at_the_panel_edge() {
        const W: u16 = 40;
        let button = |label: &str| WidgetSpec::Button {
            label: label.into(),
            focused: false,
            intent: Default::default(),
            key: None,
            disabled: false,
            focusable: true,
            bare: false,
            full_width: false,
            hover_style: None,
            style: None,
            hint: None,
        };
        let spec = WidgetSpec::Col {
            children: vec![
                // The widest sibling, and deliberately short of the panel.
                a_label("a narrow row", false, 0),
                WidgetSpec::Row {
                    children: vec![button("Cancel"), button("Create")],
                    wrap: true,
                    justify_end: true,
                    key: None,
                },
            ],
            key: None,
        };

        let rows = rows_at(&spec, W);
        let footer = rows
            .iter()
            .find(|r| r.contains("Create"))
            .unwrap_or_else(|| panic!("the footer must render. Rows:\n{rows:#?}"));
        assert_eq!(
            footer.trim_end().chars().count(),
            W as usize,
            "the last button must end in the panel's last column, not at the \
             width of the widest other row. Rows:\n{rows:#?}",
        );
    }

    /// **A button's key is parted from the next control, once.** A row of
    /// hinted buttons keeps a cell after each key, so a key does not read as
    /// the next button's; a spacer after one parts them already, and the
    /// row's last ends at its key.
    #[test]
    fn a_hinted_buttons_key_is_parted_from_what_follows_it_once() {
        let button = |label: &str, hint: &str| WidgetSpec::Button {
            label: label.into(),
            focused: false,
            intent: Default::default(),
            key: None,
            disabled: false,
            focusable: true,
            bare: false,
            full_width: false,
            hover_style: None,
            style: None,
            hint: Some(hint.into()),
        };
        let row = |children: Vec<WidgetSpec>| WidgetSpec::Row {
            children,
            wrap: false,
            justify_end: false,
            key: None,
        };
        let spacer = WidgetSpec::Spacer {
            cols: 1,
            flex: false,
            key: None,
        };
        let line = |spec: &WidgetSpec| rows_at(spec, 60)[0].trim_end().to_string();
        assert_eq!(
            line(&row(vec![button("Open", "Enter"), button("Quit", "Q")])),
            "[ Open ] Enter [ Quit ] Q",
        );
        assert_eq!(
            line(&row(vec![
                button("Cancel", "Esc"),
                spacer,
                button("Go", "Enter")
            ])),
            "[ Cancel ] Esc [ Go ] Enter",
        );
    }

    /// A fixed pane showing a panel is as tall as the panel draws: a row of
    /// buttons that wraps where the pane is narrow takes the line it wraps
    /// onto, and one that fits takes one.
    #[test]
    fn a_panels_rows_are_the_lines_its_wrapping_toolbar_takes() {
        let button = |label: &str| WidgetSpec::Button {
            label: label.into(),
            focused: false,
            intent: Default::default(),
            key: None,
            disabled: false,
            focusable: true,
            bare: false,
            full_width: false,
            hover_style: None,
            style: None,
            hint: Some("K".into()),
        };
        let toolbar = WidgetSpec::Row {
            children: vec![button("Switch pane"), button("Open file"), button("Quit")],
            wrap: true,
            justify_end: false,
            key: None,
        };
        let states = std::collections::HashMap::new();
        // "[ Switch pane ] K [ Open file ] K [ Quit ] K" is 44 cells.
        assert_eq!(panel_rows(&toolbar, 60, &states), 1);
        assert_eq!(panel_rows(&toolbar, 30, &states), 2);
        assert_eq!(panel_rows(&toolbar, 20, &states), 3);
    }

    /// A `Label` spec, for the wrap and elide tests below.
    fn a_label(text: &str, wrap: bool, label_width: u32) -> WidgetSpec {
        a_label_elided(text, wrap, label_width, fresh_core::api::Elide::None)
    }

    fn a_label_elided(
        text: &str,
        wrap: bool,
        label_width: u32,
        elide: fresh_core::api::Elide,
    ) -> WidgetSpec {
        WidgetSpec::Label {
            text: text.into(),
            style: None,
            label_width,
            caption: None,
            segments: Vec::new(),
            wrap,
            elide,
            role: Default::default(),
        }
    }

    /// **A wrapping label wraps to the box, not to its own natural width.**
    /// The thing that could have sunk this: a run whose height is `Auto`
    /// measuring at the width it wants and widening the column it sits in,
    /// instead of breaking inside the width the column settled on.
    #[test]
    fn a_wrapping_label_breaks_inside_the_width_it_is_given() {
        let text = "a reason long enough that no terminal this narrow holds it on one row";
        let flat = rows_at(&a_label(text, false, 0), 30);
        let wrapped = rows_at(&a_label(text, true, 0), 30);

        assert_eq!(
            flat.len(),
            1,
            "an unwrapped label is still one row. Rows:\n{flat:#?}",
        );
        assert!(
            wrapped.len() > 1,
            "the label must break rather than clip. Rows:\n{wrapped:#?}",
        );
        for row in &wrapped {
            assert!(
                row.trim_end().chars().count() <= 30,
                "no row may exceed the width the box gave it. Rows:\n{wrapped:#?}",
            );
        }
        let joined: String = wrapped
            .iter()
            .map(|r| r.trim().to_string())
            .collect::<Vec<_>>()
            .join(" ");
        assert!(
            joined.contains("holds it on one row"),
            "the tail of the text must survive the wrap, not be clipped away. Rows:\n{wrapped:#?}",
        );
    }

    /// **The cut is marked by the run, not by the caller.** A row too wide for
    /// its box is clipped silently by default — right where the border already
    /// explains it — and says so with an ellipsis when it asks to. Which end
    /// survives is the difference between a message and a path.
    #[test]
    fn an_eliding_label_marks_where_it_was_cut() {
        use fresh_core::api::Elide;
        let text = "the agent is waiting for an answer to a question it printed";
        let at = |e: Elide| rows_at(&a_label_elided(text, false, 0, e), 24).join("");

        let silent = at(Elide::None);
        assert!(
            !silent.contains('\u{2026}'),
            "the default clips without a mark: {silent:?}",
        );

        let tail = at(Elide::Tail);
        assert!(tail.contains('\u{2026}'), "`Tail` marks the cut: {tail:?}",);
        assert!(
            tail.trim_start().starts_with("the agent"),
            "`Tail` keeps the head: {tail:?}",
        );

        let head = at(Elide::Head);
        assert!(head.contains('\u{2026}'), "`Head` marks the cut: {head:?}",);
        assert!(
            head.trim_end().ends_with("printed"),
            "`Head` keeps the tail: {head:?}",
        );
    }

    /// `Wrap::Hanging` indents a continuation to the line's own leading
    /// whitespace, and `render_label` writes the field column as real leading
    /// spaces — so a wrapped hint stays inside the column its field opened
    /// instead of falling back to the panel's left edge.
    #[test]
    fn a_wrapped_hint_stays_inside_the_field_column() {
        let text = "blank means the remote account's home directory on that machine";
        let rows = rows_at(&a_label(text, true, 8), 44);
        assert!(rows.len() > 1, "the hint must wrap. Rows:\n{rows:#?}");
        let indent = |s: &str| s.chars().take_while(|c| *c == ' ').count();
        for row in &rows[1..] {
            assert_eq!(
                indent(row),
                indent(&rows[0]),
                "every continuation starts in the field column. Rows:\n{rows:#?}",
            );
        }
    }

    /// **The variant whose parity is geometric, not textual.** The runtime
    /// draws this frame as text — `╭─ label ─…─╮` in an entry, `│ … │` around
    /// every child row — because entries are all it has. The tree has a
    /// border and uses it, so the cells differ on purpose.
    ///
    /// What must not differ is the content rectangle, because everything
    /// downstream is addressed against it: the runtime gives the child
    /// `panel_width - 4` and then shifts six recorded channels by one row and
    /// the `│ ` prefix. Layout says the same thing once, and this is the
    /// assertion that it says the same thing.
    #[test]
    fn a_labeled_section_gives_its_child_the_rectangle_the_runtime_gave_it() {
        let inner_key = fresh_ui::Key::Str("ls_child".into());
        for label in ["", "Options"] {
            let spec = WidgetSpec::LabeledSection {
                label: label.into(),
                child: Box::new(WidgetSpec::Raw {
                    entries: vec![raw("body")],
                    key: None,
                }),
                width_pct: None,
                key: None,
                hover_style: None,
                width_cols: None,
            };
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(
                node(&spec, WIDTH, &cx()).key(fresh_ui::Key::Str("ls".into())),
                Size::new(WIDTH, 24),
            );
            // The child is the only text the section contains besides the
            // legend, so find it by content rather than by index — the strip
            // changes the shape of the tree when a label is present.
            let body = ui
                .spec()
                .in_flow()
                .iter()
                .find_map(|i| match &i.draw {
                    fresh_ui::Draw::Lines(l) if l.iter().any(|s| &**s == "body") => Some(i.rect),
                    _ => None,
                })
                .expect("the child's row");
            assert_eq!(
                (body.x, body.y),
                (2, 1),
                "a column of ring and a column of padding, label={label:?}"
            );
            let _ = &inner_key;
        }
    }

    /// The child is laid out at `panel_width - 4`, which is `inner_width` —
    /// the number the runtime hands down before it starts shifting channels.
    #[test]
    fn a_labeled_sections_child_is_four_columns_narrower_than_the_panel() {
        let spec = WidgetSpec::LabeledSection {
            label: "L".into(),
            child: Box::new(WidgetSpec::Divider {
                ch: "─".into(),
                style: None,
                title: None,
                key: None,
            }),
            width_pct: None,
            key: None,
            hover_style: None,
            width_cols: None,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        // A divider is as wide as the column it sits in, and that width is
        // the rule item's own rectangle — not a glyph count. It used to be:
        // the rule was `"─".repeat(width)`, so its text reported the number
        // it was handed. As a ground the backend tiles, the description
        // carries one cluster and layout decides how many, so the width is
        // read where every other width is read.
        let rule = ui
            .spec()
            .in_flow()
            .iter()
            .find_map(|i| match &i.draw {
                fresh_ui::Draw::Rule(g) if g.as_ref() == "─" => Some(i.rect.w),
                _ => None,
            })
            .expect("the rule");
        assert_eq!(rule, WIDTH - 4);
    }

    /// An entry's inline overlays become runs, split at the overlay
    /// boundaries and merged in declaration order — the walk the painter does,
    /// with the theme *names* kept so the fold resolves them.
    #[test]
    fn inline_overlays_become_runs_at_their_boundaries() {
        use fresh_core::text_property::InlineOverlay;
        let mut e = raw("abcdef");
        e.inline_overlays = vec![InlineOverlay {
            start: 2,
            end: 4,
            style: OverlayOptions {
                bold: true,
                ..Default::default()
            },
            properties: Default::default(),
            unit: Default::default(),
        }];
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(entry_row(&e, &panel_surface()), Size::new(WIDTH, 4));
        let texts: Vec<String> = ui
            .spec()
            .in_flow()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => {
                    Some(l.iter().map(|s| s.to_string()).collect::<Vec<_>>())
                }
                _ => None,
            })
            .flatten()
            .collect();
        assert_eq!(
            texts,
            vec!["ab".to_string(), "cd".to_string(), "ef".to_string()],
            "three runs, split where the overlay starts and ends"
        );
    }

    fn dropdown(options: &[&str], selected: i32, open: bool, scroll: u32) -> WidgetSpec {
        WidgetSpec::Dropdown {
            options: options.iter().map(|o| (*o).into()).collect(),
            selected_index: selected,
            label: "Mode".into(),
            focused: false,
            label_width: 0,
            open,
            scroll_offset: scroll,
            placeholder: String::new(),
            key: Some("mode".into()),
        }
    }

    /// The pop-over the kind builds for a spec: the rows it windowed and the
    /// absolute index each of them selects, anchored at the trigger's column.
    fn runtime_popup(spec: &WidgetSpec) -> crate::widgets::PanelPopup {
        let WidgetSpec::Dropdown {
            options,
            selected_index,
            label,
            label_width,
            scroll_offset,
            key,
            ..
        } = spec
        else {
            panic!("a dropdown");
        };
        let rendered = crate::widgets::render_dropdown(
            options,
            *selected_index,
            label,
            false,
            *label_width,
            Default::default(),
            true,
            *scroll_offset,
            false,
        );
        crate::widgets::kinds::dropdown::popup_of(
            options,
            *selected_index,
            *scroll_offset,
            "",
            key.as_deref().unwrap_or(""),
            crate::widgets::kinds::dropdown::anchor_col(
                &rendered.entry.text,
                rendered.button_range.0,
            ),
        )
    }

    fn facts(got: fresh_ui::Dispatch<UiMsg>) -> Vec<UiFact> {
        got.msgs
            .into_iter()
            .filter_map(|m| match m {
                UiMsg::Ui(f) => Some(f),
                _ => None,
            })
            .collect()
    }

    /// **The box hangs off the trigger's row, at the button's own column.**
    /// The runtime worked this out in screen coordinates — `inner.y +
    /// anchor_row + 1`, `inner.x + anchor_col` — from a rectangle it had
    /// recorded at paint time. The description has neither, and does not need
    /// them: the row is a node and the column within it is the collector's own
    /// answer.
    #[test]
    fn the_pop_over_opens_under_the_trigger_at_the_buttons_column() {
        let spec = dropdown(&["fast", "slow", "off"], 0, true, 0);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let boxes = ui.spec().layers();
        let top = boxes
            .iter()
            .map(|i| i.rect)
            .min_by_key(|r| (r.y, r.x))
            .expect("a pop-over");
        assert_eq!(top.y, 1, "the row after the trigger's");
        assert_eq!(
            top.x,
            runtime_popup(&spec).anchor_col as i32,
            "the column the `[` is at"
        );
    }

    /// A press on an option row delivers `dropdown_select` with the option's
    /// **absolute** index — the window's offset is already in `row_indices`,
    /// which is why a scrolled list selects the right thing.
    #[test]
    fn pressing_an_option_selects_its_absolute_index() {
        let opts: Vec<String> = (0..12).map(|i| format!("opt{i}")).collect();
        let refs: Vec<&str> = opts.iter().map(|s| s.as_str()).collect();
        let spec = dropdown(&refs, 0, true, 4);
        let popup = runtime_popup(&spec);
        assert!(
            popup.entries.len() < opts.len(),
            "this list is windowed, or the test proves nothing"
        );
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        // Row 0 of the box's interior: one row down and one column in from the
        // box's own corner, because the box has a border.
        let boxes = ui.spec().layers();
        let top = boxes
            .iter()
            .map(|i| i.rect)
            .min_by_key(|r| (r.y, r.x))
            .expect("a pop-over");
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(top.x + 1, top.y + 1),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        let UiFact::WidgetHit { event: hit, .. } = got.first().expect("a hit") else {
            panic!("expected a widget hit, got {got:?}");
        };
        assert_eq!(hit.event_type, "dropdown_select");
        assert_eq!(hit.widget_key, "mode");
        assert_eq!(
            hit.payload.get("index").and_then(|v| v.as_i64()),
            Some(popup.row_indices[0] as i64),
            "the first *visible* row's absolute index"
        );
    }

    /// **The list opens under the trigger wherever the trigger is.**
    ///
    /// The collector path named a pop-over's anchor by the *row of the
    /// collector's own output* it was emitted at, which is only the panel's
    /// row because the collector rendered the whole panel. A described
    /// dropdown is a node built from its own spec and knows nothing about the
    /// rows above it, so it is named by its widget key and the column places
    /// it. With rows above it that distinction is visible: the box must drop
    /// under the trigger's row, not under row 0.
    #[test]
    fn the_pop_over_follows_its_trigger_down_the_panel() {
        let spec = col_of(vec![
            WidgetSpec::Raw {
                entries: vec![raw("above one")],
                key: None,
            },
            WidgetSpec::Raw {
                entries: vec![raw("above two")],
                key: None,
            },
            dropdown(&["fast", "slow", "off"], 0, true, 0),
        ]);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let top = ui
            .spec()
            .layers()
            .iter()
            .map(|i| i.rect)
            .min_by_key(|r| (r.y, r.x))
            .expect("a pop-over");
        assert_eq!(
            top.y, 3,
            "two rows above, the trigger, then the list: {top:?}"
        );
    }

    /// A press on the box's border is swallowed, not passed on. It selects
    /// nothing and — the reason the runtime tested `popup_rect` before
    /// anything else — it must not reach whatever dismissal is behind it.
    #[test]
    fn a_press_on_the_pop_overs_border_is_swallowed() {
        let spec = dropdown(&["fast", "slow", "off"], 0, true, 0);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let top = ui
            .spec()
            .layers()
            .iter()
            .map(|i| i.rect)
            .min_by_key(|r| (r.y, r.x))
            .expect("a pop-over");
        let got = ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(top.x, top.y),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ));
        assert!(got.claimed, "the box takes the press");
        assert!(
            !got.msgs
                .iter()
                .any(|m| matches!(m, UiMsg::Ui(UiFact::WidgetHit { .. }))),
            "and does nothing with it: {:?}",
            got.msgs
        );
    }

    /// A press on the trigger toggles the list — a `dropdown_toggle` over the
    /// `[value ▼]` button and not the label.
    #[test]
    fn pressing_the_trigger_toggles_and_the_label_does_not() {
        let spec = dropdown(&["fast", "slow"], 0, false, 0);
        let rendered = crate::widgets::render_dropdown(
            &["fast".to_string(), "slow".to_string()],
            0,
            "Mode",
            false,
            0,
            Default::default(),
            false,
            0,
            false,
        );
        let button_col = rendered.entry.text[..rendered.button_range.0]
            .chars()
            .count() as i32;
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let on_button = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(button_col, 0),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        assert!(
            matches!(
                on_button.first(),
                Some(UiFact::WidgetHit { event: hit, .. }) if hit.event_type == "dropdown_toggle"
            ),
            "the button toggles: {on_button:?}"
        );
        assert!(
            facts(ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(0, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )))
            .is_empty(),
            "the label does not"
        );
    }

    fn card(title: &str) -> WidgetSpec {
        WidgetSpec::LabeledSection {
            label: title.into(),
            child: Box::new(WidgetSpec::Raw {
                entries: vec![raw(title)],
                key: None,
            }),
            width_pct: None,
            key: None,
            hover_style: None,
            width_cols: None,
        }
    }

    fn card_list(n: usize, selected: i32, visible: u32) -> WidgetSpec {
        WidgetSpec::List {
            items: Vec::new().into(),
            item_specs: (0..n)
                .map(|i| card(&format!("card{i}")))
                .collect::<Vec<_>>()
                .into(),
            item_keys: (0..n).map(|i| format!("c{i}")).collect::<Vec<_>>().into(),
            selected_index: selected,
            visible_rows: Some(visible),
            key: Some("cards".into()),
            focusable: true,
            type_ahead: false,
        }
    }

    /// **A card is a band of rows, and the band is the item.** The runtime maps
    /// item `i` to rows `i * item_height ..`; `List::row_rows` is the same
    /// statement, made once, where the rows are placed.
    #[test]
    fn a_card_lists_items_take_a_band_of_rows_each() {
        let spec = card_list(6, 0, 9);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let band = |k: &str| {
            let id = ui
                .find_by_key(&fresh_ui::Key::Str(k.into()))
                .unwrap_or_else(|| panic!("card {k}"));
            let r = ui.rect_of(id);
            (r.y, r.h)
        };
        let (y0, h0) = band("c0");
        assert!(h0 > 1, "a card is taller than a line: {h0}");
        assert_eq!(band("c1"), (y0 + h0 as i32, h0), "the next band, stacked");
        assert_eq!(band("c2"), (y0 + 2 * h0 as i32, h0));
    }

    /// An unlabelled card `lines` rows tall inside its box.
    fn card_of(lines: usize) -> WidgetSpec {
        WidgetSpec::LabeledSection {
            label: String::new(),
            child: Box::new(WidgetSpec::Raw {
                entries: (0..lines).map(|i| raw(&format!("line{i}"))).collect(),
                key: None,
            }),
            width_pct: None,
            key: None,
            hover_style: None,
            width_cols: None,
        }
    }

    /// **The band is the tallest card's, and layout is what measures it.**
    ///
    /// Nobody can state the number: a card's height is what its own container
    /// rules come to at the width it ends up with, which is why this arm used
    /// to format every card through the immediate-mode collector purely to
    /// count the rows that came back. `RowHeight::UniformMeasured` asks the
    /// same question of the layout that is about to place them.
    ///
    /// The second half is what happens to the cards that are *not* the
    /// tallest. Handed the band as its own height, a short card would draw
    /// its box five rows tall; the padding belongs under it, which is what
    /// the runtime's `blank_list_row`s did.
    #[test]
    fn an_uneven_card_lists_band_is_the_tallest_and_a_short_card_keeps_its_own_box() {
        let spec = WidgetSpec::List {
            items: Vec::new().into(),
            item_specs: vec![card_of(1), card_of(3), card_of(1)].into(),
            item_keys: vec!["c0".into(), "c1".into(), "c2".into()].into(),
            selected_index: -1,
            visible_rows: Some(18),
            key: Some("cards".into()),
            focusable: true,
            type_ahead: false,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let band = |k: &str| {
            let r = ui.rect_of(
                ui.find_by_key(&fresh_ui::Key::Str(k.into()))
                    .unwrap_or_else(|| panic!("card {k}")),
            );
            (r.y, r.h)
        };
        // Three rows of box around three lines, so the tallest is five.
        assert_eq!(band("c0"), (0, 5), "a one-line card takes the tall band");
        assert_eq!(band("c1"), (5, 5), "which is the three-line card's own");
        assert_eq!(band("c2"), (10, 5));

        let boxes: Vec<(i32, u16)> = ui
            .spec()
            .in_flow()
            .iter()
            .filter_map(|i| match i.draw {
                fresh_ui::Draw::Border(_) => Some((i.rect.y, i.rect.h)),
                _ => None,
            })
            .collect();
        assert_eq!(
            boxes,
            vec![(0, 3), (5, 5), (10, 3)],
            "a short card's frame is its own height; the band pads below it"
        );

        // And the padding is still the card's: a press anywhere on the band
        // selects it, which is what the runtime's blank rows carried a `select`
        // hit for.
        let at = fresh_ui::Point::new(2, 4);
        ui.dispatch(fresh_ui::Input::press(
            at,
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ));
        let got = facts(ui.dispatch(fresh_ui::Input::release(
            at,
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        let hit = got
            .iter()
            .find_map(|f| match f {
                UiFact::WidgetHit { event: hit, .. } => Some(hit),
                _ => None,
            })
            .unwrap_or_else(|| panic!("a select from the blank row under a card, got {got:?}"));
        assert_eq!(hit.widget_key, "c0");
    }

    /// **The bar's column is reserved whether the bar is there or not.**
    ///
    /// The runtime re-rendered every card one column narrower the moment the
    /// list overflowed, so adding one session reflowed all of them — and the
    /// dock, whose bar is an overlay that carves no column at all, would have
    /// had its cards change width when one flashed. One column, always, in
    /// every one of those states.
    #[test]
    fn a_card_lists_gutter_is_the_same_column_however_the_bar_behaves() {
        let width_of = |n: usize, reveal: Option<bool>| -> u16 {
            let spec = card_list(n, 0, 9);
            let mut ui: Ui<UiMsg> = Ui::new();
            let c = Ctx {
                scrollbar_reveal: reveal,
                ..cx()
            };
            ui.frame(node(&spec, WIDTH, &c), Size::new(WIDTH, 24));
            ui.rect_of(
                ui.find_by_key(&fresh_ui::Key::Str("c0".into()))
                    .expect("c0"),
            )
            .w
        };
        // Two cards in a nine-row window do not overflow; twenty do.
        assert_eq!(width_of(2, None), WIDTH - 1, "the column is reserved");
        assert_eq!(
            width_of(20, None),
            WIDTH - 1,
            "and overflowing does not reflow the cards"
        );
        // The dock's bar takes no column of its own, so the card still has to
        // leave it one.
        assert_eq!(width_of(20, Some(false)), WIDTH - 1);
        assert_eq!(width_of(20, Some(true)), WIDTH - 1);
    }

    /// **The marker is the card's own description now, not a second pass over
    /// its cells — and this test changed with it.**
    ///
    /// It used to say only that the rows the runtime produced came back with
    /// heavy glyphs in them, which `mark_list_card_selected` achieved by
    /// rewriting `╭─│` into `┏━┃` in text it had already formatted. The
    /// glyphs are still pinned, because they are what the user sees and what
    /// survives a theme with no contrast to spare — but so is where they come
    /// from: a `Draw::Border(BorderStyle::Heavy)` the fold resolves, `+bold`
    /// on the runs inside it, and no band, which was the third of the three
    /// facts and the one with a reason attached ("it reads garish over a
    /// multi-row card").
    #[test]
    fn a_selected_card_is_marked_in_its_own_glyphs() {
        let plain = tree_rows(&card_list(3, -1, 12));
        let picked = tree_rows(&card_list(3, 0, 12));
        assert!(
            plain.iter().any(|r| r.contains('╭')),
            "unselected cards keep the light box: {plain:?}"
        );
        assert!(
            picked.iter().any(|r| r.contains('┏')),
            "the selected one is heavy: {picked:?}"
        );
        assert_eq!(
            plain.len(),
            picked.len(),
            "and marking does not change the layout"
        );

        let laid = |spec: &WidgetSpec| -> Vec<fresh_ui::Item> {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(spec, WIDTH, &cx()), Size::new(WIDTH, 24));
            ui.spec().in_flow().to_vec()
        };
        let corners = |items: &[fresh_ui::Item]| -> Vec<fresh_ui::BorderStyle> {
            items
                .iter()
                .filter_map(|i| match i.draw {
                    fresh_ui::Draw::Border(b) => Some(b),
                    _ => None,
                })
                .collect()
        };
        let (none, one) = (laid(&card_list(3, -1, 12)), laid(&card_list(3, 0, 12)));
        use fresh_ui::BorderStyle::{Heavy, Rounded};
        assert_eq!(
            corners(&none),
            vec![Rounded; 3],
            "three cards, three light boxes, and the glyphs are the border's"
        );
        assert_eq!(
            corners(&one),
            vec![Heavy, Rounded, Rounded],
            "the selected card names the heavy set; nothing rewrites a cell"
        );

        // The weight, which is the half of the marker a card with no box of
        // its own still wears.
        let bold = |items: &[fresh_ui::Item]| {
            items.iter().any(|i| {
                matches!(i.draw, fresh_ui::Draw::Lines(_))
                    && Ink::parse(i.theme.as_str()).is_some_and(|k| k.attrs.contains(Attrs::BOLD))
            })
        };
        assert!(
            !bold(&none),
            "nothing is emphasised while nothing is picked"
        );
        assert!(bold(&one), "the selected card's text is bold");

        // And no band: the row states are held at the panel's own ground, so
        // a selection is never a block of colour behind a multi-row card.
        let banded: Vec<&str> = one
            .iter()
            .map(|i| i.theme.as_str())
            .filter(|t| {
                Ink::parse(t).and_then(|k| k.bg.name().map(str::to_string))
                    == Some("ui.popup_selection_bg".into())
            })
            .collect();
        assert!(
            banded.is_empty(),
            "a selected card is not banded: {banded:?}"
        );
    }

    /// A press anywhere on a card selects it, and says which — the same
    /// `select` hit with the same payload the runtime recorded for every row
    /// of the band.
    #[test]
    fn pressing_a_card_selects_that_item() {
        let spec = card_list(6, 0, 9);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let r = ui.rect_of(
            ui.find_by_key(&fresh_ui::Key::Str("c1".into()))
                .expect("c1"),
        );
        // The card's *last* row, to prove the whole band is the target.
        let at = fresh_ui::Point::new(2, r.y + r.h as i32 - 1);
        ui.dispatch(fresh_ui::Input::press(
            at,
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        ));
        let got = facts(ui.dispatch(fresh_ui::Input::release(
            at,
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        let hit = got
            .iter()
            .find_map(|f| match f {
                UiFact::WidgetHit { event: hit, .. } => Some(hit),
                _ => None,
            })
            .unwrap_or_else(|| panic!("a select, got {got:?}"));
        assert_eq!(hit.event_type, "select");
        assert_eq!(hit.widget_key, "c1");
        assert_eq!(hit.owner_key.as_deref(), Some("cards"));
        assert_eq!(hit.payload.get("index").and_then(|v| v.as_i64()), Some(1));
    }

    /// The bar reads in items. Nine rows of window over three-row cards is a
    /// window of three *cards*, and a thumb sized from the nine would say the
    /// list is three times as visible as it is.
    #[test]
    fn a_card_lists_bar_measures_the_window_in_cards() {
        let spec = card_list(20, 0, 9);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let bar = ui
            .spec()
            .items
            .iter()
            .find_map(|i| match i.draw {
                fresh_ui::Draw::Scrollbar {
                    offset,
                    content,
                    window,
                    ..
                } => Some((offset, content, window)),
                _ => None,
            })
            .expect("twenty cards in nine rows overflow");
        let h0 = ui
            .rect_of(
                ui.find_by_key(&fresh_ui::Key::Str("c0".into()))
                    .expect("c0"),
            )
            .h;
        assert_eq!(bar.0, 0);
        assert_eq!(bar.1, 20, "twenty items");
        assert_eq!(bar.2, 9 / h0, "however many of them fit");
    }

    fn card_tree(n: usize, selected: i32, visible: u32) -> WidgetSpec {
        use fresh_core::api::TreeNode;
        WidgetSpec::Tree {
            nodes: (0..n)
                .map(|i| TreeNode {
                    text: raw(&format!("session {i}")),
                    depth: 0,
                    has_children: false,
                    flush: false,
                    draggable: false,
                    checked: None,
                    extra_lines: vec![raw(&format!("branch-{i}")), raw("2 files")],
                    window_anchor: None,
                    cells: Vec::new(),
                    action: None,
                })
                .collect::<Vec<_>>()
                .into(),
            item_keys: (0..n).map(|i| format!("s{i}")).collect::<Vec<_>>().into(),
            selected_index: selected,
            visible_rows: Some(visible),
            key: Some("sessions".into()),
            expanded_keys: Vec::new(),
            checkable: false,
            indent_cols: 2,
            item_height: 3,
            card_borders: true,
            toggle_on_click: false,
            wheel_step: None,
            columns: Vec::new(),
        }
    }

    /// **A card node is a bordered block, and the blocks stack.** Three
    /// content rows plus a top and a bottom border is five, which is
    /// `tree_node_rows`' answer, arrived at by laying the rows out rather
    /// than by computing a band.
    #[test]
    fn a_card_trees_nodes_are_bordered_blocks() {
        let spec = card_tree(6, 0, 15);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let band = |k: &str| {
            let id = ui
                .find_by_key(&fresh_ui::Key::Str(k.into()))
                .unwrap_or_else(|| panic!("node {k}"));
            let r = ui.rect_of(id);
            (r.y, r.h)
        };
        let (y0, h0) = band("s0");
        assert_eq!(h0, 5, "three content rows between two borders");
        assert_eq!(band("s1"), (y0 + 5, 5), "and the next block under it");
    }

    /// The selected card is framed in heavy glyphs, wherever there is no wall
    /// for it to open onto: a background band "reads garish over a multi-row
    /// card", and the frame is a marker no theme can wash out. In the dock it
    /// is the seamless tab instead — see below.
    /// **A card with no box of its own is marked by the band** — the package
    /// browser's rows, which are a row of labels each. Bold alone is all but
    /// invisible on a one-line row, so the selected one wears the selection
    /// ground a plain list's row wears, and a note on it gives up its
    /// disabled grey for the band's ink; the boxed cards above keep the
    /// heavy frame and no band.
    #[test]
    fn a_selected_card_with_no_box_wears_the_band() {
        let note = |text: &str| WidgetSpec::Label {
            text: text.into(),
            style: None,
            label_width: 0,
            caption: None,
            segments: Vec::new(),
            wrap: false,
            elide: fresh_core::api::Elide::None,
            role: fresh_core::api::LabelRole::Note,
        };
        let rows = |selected: i32| WidgetSpec::List {
            items: Vec::new().into(),
            item_specs: vec![note("alpha"), note("beta")].into(),
            item_keys: vec!["a".to_string(), "b".to_string()].into(),
            selected_index: selected,
            visible_rows: Some(4),
            key: Some("rows".into()),
            focusable: true,
            type_ahead: false,
        };
        let inks = |spec: &WidgetSpec| -> Vec<(String, Ink)> {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(spec, WIDTH, &cx()), Size::new(WIDTH, 24));
            ui.spec()
                .in_flow()
                .iter()
                .filter_map(|i| {
                    let text = match &i.draw {
                        fresh_ui::Draw::Lines(l) => format!("{l:?}"),
                        _ => String::new(),
                    };
                    Ink::parse(i.theme.as_str()).map(|k| (text, k))
                })
                .collect()
        };
        let on_band = |k: &Ink| k.bg.name() == Some("ui.popup_selection_bg");
        assert!(
            !inks(&rows(-1)).iter().any(|(_, k)| on_band(k)),
            "nothing is banded while nothing is picked"
        );
        let picked = inks(&rows(1));
        let beta: Vec<&Ink> = picked
            .iter()
            .filter(|(t, _)| t.contains("beta"))
            .map(|(_, k)| k)
            .collect();
        assert!(
            !beta.is_empty() && beta.iter().all(|k| on_band(k)),
            "the picked row's text sits on the band: {picked:?}"
        );
        assert!(
            beta.iter()
                .all(|k| k.fg.name() != Some("ui.menu_disabled_fg")),
            "and its note is not drawn in the disabled grey: {beta:?}"
        );
        assert!(
            picked
                .iter()
                .filter(|(t, _)| t.contains("alpha"))
                .all(|(_, k)| !on_band(k)),
            "the other row is not banded: {picked:?}"
        );
    }

    #[test]
    fn the_selected_card_is_framed_in_heavy_glyphs() {
        let picked = tree_rows(&card_tree(3, 1, 20));
        assert!(
            picked.iter().any(|r| r.contains('┏')),
            "a heavy frame somewhere: {picked:?}"
        );
        let plain = tree_rows(&card_tree(3, -1, 20));
        assert!(
            !plain.iter().any(|r| r.contains('┏')),
            "and only when something is selected: {plain:?}"
        );
    }

    /// **One marked card per panel, outside the dock.** A card tree keeps its
    /// cursor's heavy frame while nothing else, or a control that is not a
    /// tree (a filter field over the cards), holds focus — and drops it while
    /// *another tree* does: a board of card columns marks only the column the
    /// keys act on.
    #[test]
    fn a_card_tree_unmarks_its_cursor_only_while_another_tree_has_focus() {
        let spec = card_tree(3, 1, 20);
        let filter = Ctx {
            focus_key: "filter".into(),
            ..cx()
        };
        assert!(
            tree_text(&spec, &filter).iter().any(|r| r.contains('┏')),
            "a field above the cards keeps the cursor visible"
        );
        let states: &'static std::collections::HashMap<
            String,
            crate::widgets::WidgetInstanceState,
        > = Box::leak(Box::new(std::collections::HashMap::from([(
            "other-column".to_string(),
            crate::widgets::WidgetInstanceState::Tree {
                selected_index: 0,
                expanded_keys: Default::default(),
            },
        )])));
        let beside = Ctx {
            focus_key: "other-column".into(),
            states,
            ..cx()
        };
        assert!(
            !tree_text(&spec, &beside).iter().any(|r| r.contains('┏')),
            "focus in the column beside it takes the mark there"
        );
    }

    /// **Outside the dock, cards end before the scrollbar's column.** An
    /// overlay bar in the last column painted over every card's right border;
    /// the cards are one column narrower and the column is the bar's.
    #[test]
    fn cards_leave_the_last_column_to_the_scrollbar() {
        let rows = tree_rows(&card_tree(3, -1, 20));
        let longest = rows
            .iter()
            .map(|r| r.trim_end().chars().count())
            .max()
            .unwrap_or(0);
        assert_eq!(
            longest,
            WIDTH as usize - 1,
            "the widest card row stops one column short of the tree's width: {rows:?}"
        );
    }

    /// **In the dock the selected card is the seamless tab** (F.8): its rows
    /// keep the light box and lose the right border, so the active session's
    /// card flows into the editor mirroring it, and the column's divider is
    /// scooped away across exactly those rows — `╯` where the card's top rule
    /// meets it, `╮` where its bottom rule does.
    ///
    /// Both halves are asserted from one laid-out frame, because the whole
    /// point is that they agree without a band travelling between them: the
    /// scoop is anchored to the card's own block, so it is at the block's
    /// right edge and as tall as the block by construction rather than by
    /// arithmetic.
    #[test]
    fn the_docks_selected_card_opens_onto_the_editor() {
        let dock = Ctx {
            slot: Slot::Dock,
            ..cx()
        };
        let spec = card_tree(3, 1, 20);
        let rows = tree_text(&spec, &dock);
        assert!(
            !rows.iter().any(|r| r.contains('┏')),
            "the tab is the marker here, not a heavy frame: {rows:?}"
        );
        let open: Vec<&String> = rows
            .iter()
            .filter(|r| r.starts_with('╭') || r.starts_with('╰'))
            .collect();
        assert!(
            open.iter().any(|r| r.ends_with('─')),
            "the selected card's rules run on to the wall: {rows:?}"
        );
        assert!(
            open.iter().any(|r| r.ends_with('╮')) && open.iter().any(|r| r.ends_with('╯')),
            "and every other card still closes its box: {rows:?}"
        );

        // The scoop itself: one column wide, at the right edge of the card it
        // belongs to, top and bottom turning back into the divider.
        // The dock's own geometry: the panel is `WIDTH` wide and the column
        // has one more cell, which is the divider's.
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&spec, WIDTH, &dock).w(Sizing::Cells(WIDTH)),
            Size::new(WIDTH + 1, 24),
        );
        let card = ui.rect_of(
            ui.find_by_key(&fresh_ui::Key::Str("s1".into()))
                .expect("the selected card's block"),
        );
        let scoop: Vec<(i32, i32, String)> = ui
            .spec()
            .layers()
            .iter()
            .filter_map(|i| match &i.draw {
                fresh_ui::Draw::Lines(l) => Some((i.rect.x, i.rect.y, l.concat())),
                _ => None,
            })
            .collect();
        assert!(
            scoop.iter().all(|(x, ..)| *x == card.x + card.w as i32),
            "the scoop sits in the column's last cell, past the card: {scoop:?} vs {card:?}"
        );
        let glyphs: Vec<&str> = scoop.iter().map(|(_, _, g)| g.as_str()).collect();
        assert_eq!(
            glyphs,
            vec!["╯", " ", " ", " ", "╮"],
            "the divider turns away above the card and back below it"
        );
        assert_eq!(
            (scoop.first().map(|(_, y, _)| *y), scoop.len()),
            (Some(card.y), card.h as usize),
            "across the card's rows and no others"
        );
    }

    /// …and only in the dock: everywhere else the card has no wall beside it,
    /// so nothing is scooped and the heavy frame stays the marker.
    #[test]
    fn no_other_surface_scoops_a_divider() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&card_tree(3, 1, 20), WIDTH, &cx()),
            Size::new(WIDTH, 24),
        );
        assert!(
            ui.spec().layers().is_empty(),
            "a floating panel's selected card declares no edge: {:?}",
            ui.spec().layers()
        );
    }

    /// **A press anywhere on the card selects it**, continuation rows
    /// included — "a card selects as a unit, so clicking its branch line must
    /// behave like clicking its title line".
    #[test]
    fn pressing_any_row_of_a_card_selects_the_node() {
        let spec = card_tree(6, 0, 15);
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 24));
        let r = ui.rect_of(
            ui.find_by_key(&fresh_ui::Key::Str("s1".into()))
                .expect("s1"),
        );
        // Its second content row, which is a continuation line.
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(4, r.y + 3),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        let hit = got
            .iter()
            .find_map(|f| match f {
                UiFact::WidgetHit { event: hit, .. } => Some(hit),
                _ => None,
            })
            .unwrap_or_else(|| panic!("a select, got {got:?}"));
        assert_eq!(hit.event_type, "select");
        assert_eq!(hit.widget_kind, "tree");
        assert_eq!(hit.payload.get("index").and_then(|v| v.as_i64()), Some(1));
    }

    /// **The window scrolls to the selection, and the window is the tree's.**
    /// The runtime kept a row offset in its side table and wrote it as it
    /// rendered; here the offset is the viewport's and the only thing said is
    /// "put this row in the window".
    #[test]
    fn the_window_follows_a_selected_card_out_of_view() {
        let mut ui: Ui<UiMsg> = Ui::new();
        // Ten five-row cards in a ten-row window: two fit.
        ui.frame(
            node(&card_tree(10, 0, 10), WIDTH, &cx()),
            Size::new(WIDTH, 24),
        );
        let top = |ui: &Ui<UiMsg>, k: &str| {
            ui.rect_of(ui.find_by_key(&fresh_ui::Key::Str(k.into())).expect(k))
                .y
        };
        assert_eq!(top(&ui, "s0"), 0, "the window starts at the top");
        // Select the eighth: it is far below the window and the window moves.
        ui.frame(
            node(&card_tree(10, 7, 10), WIDTH, &cx()),
            Size::new(WIDTH, 24),
        );
        let y = top(&ui, "s7");
        assert!(
            (0..10).contains(&y),
            "the selected card is inside the window, at {y}"
        );
    }

    /// A card tree that fits needs no bar; one that overflows gets the
    /// viewport's, measured in rows because that is what it scrolls in.
    #[test]
    fn a_card_tree_that_overflows_shows_the_viewports_bar() {
        let bar_of = |spec: &WidgetSpec, h: u16| {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(spec, WIDTH, &cx()), Size::new(WIDTH, h));
            ui.spec().items.iter().find_map(|i| match i.draw {
                fresh_ui::Draw::Scrollbar {
                    offset,
                    content,
                    window,
                    ..
                } => Some((offset, content, window)),
                _ => None,
            })
        };
        assert_eq!(
            bar_of(&card_tree(2, 0, 10), 24),
            None,
            "two cards fit in ten rows"
        );
        assert_eq!(
            bar_of(&card_tree(10, 0, 10), 24),
            Some((0, 50, 10)),
            "ten five-row cards in a ten-row window"
        );
    }

    fn text_field(value: &str, cursor: i32, focused: bool) -> WidgetSpec {
        WidgetSpec::Text {
            elide: Default::default(),
            value: value.into(),
            cursor_byte: cursor,
            focused,
            label: String::new(),
            placeholder: None,
            rows: 1,
            field_width: 20,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("field".into()),
        }
    }

    /// **The caret is a node, and its cell is where the glyphs put it.**
    ///
    /// The runtime reported a row and a byte offset and the painter turned
    /// that into a screen cell by measuring the row's text a second time. A
    /// zero-width marker at the caret's byte lands after the same glyphs the
    /// row painted, so the host reads a rectangle instead of re-measuring.
    #[test]
    fn the_caret_is_a_cell_the_layout_placed() {
        let focused = Ctx {
            focus_key: "field".into(),
            ..cx()
        };
        let at = |value: &str, cursor: i32| {
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(
                node(&text_field(value, cursor, true), WIDTH, &focused),
                Size::new(WIDTH, 8),
            );
            ui.find_by_key(&caret_key(Slot::Floating))
                .map(|id| ui.rect_of(id).x)
        };
        let head = at("hello", 0).expect("a caret at the head");
        let mid = at("hello", 3).expect("a caret in the middle");
        let end = at("hello", 5).expect("a caret past the last glyph");
        assert_eq!(mid - head, 3, "three glyphs to the left of it");
        assert_eq!(end - head, 5, "and five at the end");
    }

    /// A caret only where there is one: an unfocused field has no marker, so
    /// the host has nothing to place and parks its cursor instead.
    #[test]
    fn an_unfocused_field_has_no_caret_node() {
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&text_field("hello", -1, false), WIDTH, &cx()),
            Size::new(WIDTH, 8),
        );
        assert!(ui.find_by_key(&caret_key(Slot::Floating)).is_none());
    }

    /// **A press on the field carries the value's layout, not just its key.**
    ///
    /// Click-to-position-cursor (#2573) needs to translate a clicked *column*
    /// back to a byte of the value, and a windowed field is showing a tail
    /// view with an `…` in front of it — so the row's own bytes are not the
    /// value's. The four breadcrumbs are how the click handler bridges that,
    /// and they are measured against the row *after* the focus-marker gutter
    /// was prepended. The row the runtime formats is the oracle: the payload
    /// has to name where the value really starts in it, or a click lands on
    /// the wrong character.
    #[test]
    fn a_field_press_carries_the_value_layout_the_click_handler_reads() {
        let value = "a value far wider than its cell";
        let spec = text_field(value, 0, true);
        let focused = Ctx {
            focus_key: "field".into(),
            marker_gutter: true,
            label_align: Default::default(),
            ..cx()
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &focused), Size::new(WIDTH, 8));
        let row = row_text(&ui, 0);
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(4, 0),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        let UiFact::WidgetHit { event: hit, .. } = got.first().expect("a hit") else {
            panic!("expected a widget hit, got {got:?}");
        };
        assert_eq!(hit.event_type, "focus");
        assert_eq!(hit.widget_key, "field");
        let inner = hit.payload["valueInnerStart"]
            .as_u64()
            .expect("the field stamps its value origin") as usize;
        assert!(
            row[..inner].starts_with('▸') && row[..inner].ends_with('['),
            "the origin is past the focus gutter and the cell's bracket: {row:?} at {inner}"
        );
        assert!(
            row[inner..].starts_with("a value"),
            "and is where the value starts on the row: {row:?} at {inner}"
        );
        assert_eq!(
            hit.payload["valueLen"].as_u64(),
            Some(value.len() as u64),
            "the value's full length rides with it"
        );
    }

    /// **The press's byte, through the field's layout, is the byte the user
    /// pointed at — with a label that is not ASCII.**
    ///
    /// This is the whole click-to-caret chain in one assertion, and every
    /// link in it was once a unit conversion. `fresh_ui::Event::text_byte`
    /// reports a *byte* from the shaping that drew the row; the `focus`
    /// event's `valueInnerStart` is a *byte* measured from the start of the
    /// same row; `value_byte_from_hit` subtracts one from the other. With an
    /// ASCII label a column would have passed all three — `"名前: "` is five
    /// glyphs, ten bytes and ten cells, so a column would land four bytes
    /// short of the value and put the caret inside the label.
    ///
    /// It also pins that the event carries no row offset to reconcile: the
    /// field is its own node, so the byte the library reports and the origin
    /// the payload names are already in one space. When the fact carried a
    /// `HitArea`, the applier added its `byte_start` on here and the dispatch
    /// took it back off.
    #[test]
    fn a_press_lands_on_the_clicked_grapheme_past_a_non_ascii_label() {
        let mut spec = text_field("abcdef", 0, true);
        if let WidgetSpec::Text { label, .. } = &mut spec {
            *label = "名前: ".into();
        }
        let focused = Ctx {
            focus_key: "field".into(),
            ..cx()
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &focused), Size::new(WIDTH, 8));
        // Where the value's glyphs are on screen, read off the runs the tree
        // laid out: the byte the value starts at is the origin the payload names.
        let row = row_text(&ui, 0);
        let inner = row.find("abcdef").expect("the value is on the row");
        assert!(
            row[..inner].contains('名'),
            "the label has to be non-ASCII for this test to mean anything: {row:?}"
        );
        // Column of the value's third character, in cells.
        let col = crate::primitives::display_width::str_width(&row[..inner + 2]) as i32;
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(col, 0),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        let UiFact::WidgetHit {
            event: hit, byte, ..
        } = got.first().expect("a hit")
        else {
            panic!("expected a widget hit, got {got:?}");
        };
        let byte = byte.expect("a press on a text run reports its byte");
        assert_eq!(
            hit.payload["valueInnerStart"].as_u64(),
            Some(inner as u64),
            "the payload names the value's origin on the row"
        );
        assert_eq!(
            crate::widgets::value_byte_from_hit(hit, byte),
            Some(2),
            "the third byte of \"abcdef\"; a column would have answered {}",
            col as usize - inner
        );
    }

    /// **A caret splits the row, and the press's byte still counts from the
    /// row's start.**
    ///
    /// The narrow case behind the fix above, isolated: one hit, two pieces.
    /// `row_pieces` cuts a row wherever the caret sits so a zero-width marker
    /// can go between the halves, and both halves are still the field's `focus`
    /// hit — but `Event::text_byte` counts from the start of the *piece* the
    /// pointer is on. A press to the right of the caret therefore arrived
    /// short by the caret's own offset, and `value_byte_from_hit` clamped the
    /// difference to the value's first byte: every click into a field that was
    /// already focused put the caret at byte 0.
    ///
    /// The first click was fine, which is why this survived — an *unfocused*
    /// field draws no caret and so is one piece. The assertion is the pair:
    /// the same press answers the same value byte with the caret before it and
    /// with no caret at all.
    #[test]
    fn a_caret_splitting_the_row_does_not_move_the_pressed_byte() {
        // Column of the value's fourth character. `field_width` is 20 and the
        // label is empty, so the row is `[abcdef…]` and the value starts at
        // column 1.
        let col = 4;
        let press_at = |spec: &WidgetSpec, focus: &str| -> Option<usize> {
            let c = Ctx {
                focus_key: focus.into(),
                ..cx()
            };
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(node(spec, WIDTH, &c), Size::new(WIDTH, 8));
            let got = facts(ui.dispatch(fresh_ui::Input::press(
                fresh_ui::Point::new(col, 0),
                fresh_ui::MouseButton::Left,
                fresh_ui::Mods::NONE,
            )));
            match got.first() {
                Some(UiFact::WidgetHit {
                    event: hit,
                    byte: Some(b),
                    ..
                }) => crate::widgets::value_byte_from_hit(hit, *b),
                other => panic!("expected a widget hit with a byte, got {other:?}"),
            }
        };
        // Focused, caret parked at the value's start: the row is cut there, so
        // the pressed piece begins three bytes into the row.
        let split = press_at(&text_field("abcdef", 0, true), "field");
        // The same press with no caret in the row at all — one piece.
        let whole = press_at(&text_field("abcdef", -1, false), "");
        assert_eq!(
            split, whole,
            "a caret in the row is not a coordinate change"
        );
        assert_eq!(split, Some(3), "the fourth byte of \"abcdef\"");
    }

    /// An unkeyed field answers nothing: `key.filter(|k| !k.is_empty())` gates
    /// the hit, because a hit with no widget to name could not say what it
    /// focused. The runtime records none either.
    #[test]
    fn an_unkeyed_field_answers_no_press() {
        let mut spec = text_field("hello", -1, false);
        if let WidgetSpec::Text { key, .. } = &mut spec {
            *key = None;
        }
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &cx()), Size::new(WIDTH, 8));
        let got = facts(ui.dispatch(fresh_ui::Input::press(
            fresh_ui::Point::new(2, 0),
            fresh_ui::MouseButton::Left,
            fresh_ui::Mods::NONE,
        )));
        assert!(
            !got.iter().any(|f| matches!(f, UiFact::WidgetHit { .. })),
            "an unkeyed field emits no hit: {got:?}"
        );
    }

    /// A field's instance state carrying a completion list.
    ///
    /// There is no other way to have one: candidates never come from the spec
    /// — plugins push them through `SetCompletions` — so a described field
    /// reads them from the same state map the collector does.
    fn field_states(
        value: &str,
        items: &[&str],
        selected: usize,
        navigated: bool,
        scroll: u32,
    ) -> std::collections::HashMap<String, crate::widgets::WidgetInstanceState> {
        let mut editor = crate::primitives::text_edit::TextEdit::single_line_with_text(value);
        editor.set_cursor_from_flat(value.len());
        let mut m = std::collections::HashMap::new();
        m.insert(
            "field".to_string(),
            crate::widgets::WidgetInstanceState::Text {
                editor,
                scroll: 0,
                completions: items.iter().map(|s| (*s).into()).collect(),
                completion_selected_index: selected,
                completion_scroll_offset: scroll,
                completion_navigated: navigated,
            },
        );
        m
    }

    /// A keyed single-line field inside the section that wraps a real form
    /// field, so the completion box's four columns of re-added chrome land on
    /// the section's own borders — which is the whole point of `Site::escape`.
    fn sectioned_field() -> WidgetSpec {
        WidgetSpec::LabeledSection {
            label: String::new(),
            child: Box::new(text_field("he", 2, true)),
            width_pct: None,
            key: None,
            hover_style: None,
            width_cols: None,
        }
    }

    /// **A wheel over the candidate list moves the list.**
    ///
    /// It is the one window in a described panel the tree does not own:
    /// `completion_scroll` is runtime state, written by the plugin's
    /// `SetCompletions` and read back by `completion_popup` to slice the rows,
    /// and scrolling it also sets `completion_navigated`, which is what makes
    /// Enter accept the highlighted row. So the notch cannot be answered by a
    /// viewport — and it was not answered at all: the float claimed it, handed
    /// it to the modal, and the runtime's arena declined a described panel
    /// outright, so the list under the pointer sat still. What
    /// the tree can say is *which widget* the notch landed on, and this is it
    /// saying so — from the box, and from the field the box hangs off, which
    /// are the two places `Text::on_wheel` has always accepted one from.
    #[test]
    fn a_wheel_over_the_candidate_list_names_the_field_it_scrolls() {
        let states = field_states(
            "he",
            &["hello", "help", "hedge", "heap", "heat", "heal", "heard"],
            0,
            false,
            0,
        );
        let spec = sectioned_field();
        let ctx = Ctx {
            focus_key: "field".into(),
            states: Box::leak(Box::new(states)),
            ..cx()
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &ctx), Size::new(WIDTH, 24));
        let notch = |ui: &mut Ui<UiMsg>, at: fresh_ui::Point| {
            facts(ui.dispatch(fresh_ui::Input::Wheel {
                pos: at,
                delta: 3,
                axis: fresh_ui::Axis::Vertical,
                mods: fresh_ui::Mods::NONE,
            }))
        };
        let named = |got: &[UiFact]| {
            got.iter().any(|f| {
                matches!(
                    f,
                    UiFact::WidgetWheel { widget, delta, .. } if widget == "field" && *delta == 3
                )
            })
        };
        // The box: its top-left is the separator row, so aim one row into it.
        let box_rect = ui
            .spec()
            .layers()
            .iter()
            .map(|i| i.rect)
            .min_by_key(|r| (r.y, r.x))
            .expect("a completion box");
        let on_box = notch(
            &mut ui,
            fresh_ui::Point::new(box_rect.x + 2, box_rect.y + 1),
        );
        assert!(
            named(&on_box),
            "a notch on the box names the field: {on_box:?}"
        );

        // And the input row above it — row 1 of the section, inside its
        // border.
        let on_field = notch(&mut ui, fresh_ui::Point::new(2, 1));
        assert!(
            named(&on_field),
            "a notch on the field names it too: {on_field:?}"
        );
    }

    /// **The list is one float, and it drops under the field wherever the
    /// field is.**
    ///
    /// The collector emits it as N+2 overlay *rows*, each of which
    /// `rows_with_hits` gives its own layer — a shape an immediate-mode
    /// renderer is stuck with, and one that clamps row by row near a frame
    /// edge. A described field floats the box whole, so its rows are
    /// contiguous and start one row under the input: the section's bottom
    /// border, which the dim separator is drawn to paint over.
    #[test]
    fn the_completion_list_opens_under_the_field_wherever_it_is() {
        let states = field_states("he", &["hello", "help", "hedge"], 0, false, 0);
        let spec = col_of(vec![
            WidgetSpec::Raw {
                entries: vec![raw("above one")],
                key: None,
            },
            WidgetSpec::Raw {
                entries: vec![raw("above two")],
                key: None,
            },
            sectioned_field(),
        ]);
        let ctx = Ctx {
            focus_key: "field".into(),
            states: Box::leak(Box::new(states)),
            ..cx()
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&spec, WIDTH, &ctx), Size::new(WIDTH, 24));
        let rects: Vec<fresh_ui::Rect> = ui.spec().layers().iter().map(|i| i.rect).collect();
        let top = rects
            .iter()
            .min_by_key(|r| (r.y, r.x))
            .copied()
            .expect("a completion box");
        // Two rows above, the section's top border, the input row: the
        // separator takes the row after it.
        assert_eq!(top.y, 4, "under the field, not under row 0: {rects:?}");
        // Four columns wider than the section's interior, which is what
        // "re-add section chrome" means — so it starts at the section's own
        // left border rather than two columns in.
        assert_eq!(top.x, 0, "flush with the section's frame: {rects:?}");
        assert!(
            rects.iter().all(|r| r.y >= top.y && r.y < top.y + 5),
            "one contiguous box, not a layer per row: {rects:?}"
        );
    }

    fn text_area(value: &str, cursor: i32, rows: u32, label: &str) -> WidgetSpec {
        WidgetSpec::Text {
            elide: Default::default(),
            value: value.into(),
            cursor_byte: cursor,
            focused: false,
            label: label.into(),
            placeholder: None,
            rows,
            field_width: 20,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("doc".into()),
        }
    }

    /// **The interactive widgets are on the tree's ring, and the ring is asked
    /// rather than restated.**
    ///
    /// Eight kinds are focusable and two of them conditionally, and those rules
    /// live in each kind's `box_meta` — the same answer the runtime's own ring
    /// reads. The adapter asks it, so there is one copy; this pins that a
    /// keyed, focusable widget acquires focus and a decorative one does not,
    /// which is what would break if the rules were ever written out a second
    /// time and drifted.
    #[test]
    fn a_keyed_interactive_widget_is_on_the_focus_ring() {
        let field = WidgetSpec::Text {
            elide: Default::default(),
            value: "hi".into(),
            cursor_byte: -1,
            focused: false,
            label: String::new(),
            placeholder: None,
            rows: 1,
            field_width: 8,
            max_visible_chars: 0,
            full_width: false,
            completions: Vec::new(),
            completions_visible_rows: 0,
            min_rows: 0,
            max_rows: 0,
            block_caret: false,
            sel_start: -1,
            sel_end: -1,
            label_width: 0,
            read_only: false,
            markdown: false,
            combo: false,
            key: Some("f".into()),
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&field, WIDTH, &cx()), Size::new(WIDTH, 8));
        assert!(
            ui.find_by_key(&fresh_ui::Key::Str("widget_focus:f".into()))
                .is_some(),
            "a keyed text field declares itself focusable"
        );

        // A divider has no key and no business holding focus. `box_meta` says
        // so; nothing here repeats the reason.
        let rule = WidgetSpec::Divider {
            ch: String::new(),
            style: None,
            title: None,
            key: None,
        };
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(node(&rule, WIDTH, &cx()), Size::new(WIDTH, 8));
        assert!(
            ui.spec().in_flow().iter().next().is_some_and(|_| ui
                .find_by_key(&fresh_ui::Key::Str("widget_focus:".into()))
                .is_none()),
            "a decorative widget stays off the ring"
        );
    }

    /// **A multi-line field takes the rows it asked for and no more**, however
    /// long the document is — which is what a window is.
    #[test]
    fn a_text_areas_height_is_its_row_budget() {
        let doc: String = (0..30).map(|i| format!("line {i}\n")).collect();
        let k = fresh_ui::Key::Str("area".into());
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&text_area(&doc, -1, 6, ""), WIDTH, &cx()).key(k.clone()),
            Size::new(WIDTH, 40),
        );
        assert_eq!(
            ui.rect_of(ui.find_by_key(&k).expect("the area")).h,
            6,
            "six rows of a thirty-line document"
        );
    }

    /// And the bar is the viewport's, measured in the rows it scrolls.
    #[test]
    fn a_text_area_that_overflows_shows_the_viewports_bar() {
        let bar = |lines: usize| {
            let doc: String = (0..lines).map(|i| format!("line {i}\n")).collect();
            let mut ui: Ui<UiMsg> = Ui::new();
            ui.frame(
                node(&text_area(&doc, -1, 6, ""), WIDTH, &cx()),
                Size::new(WIDTH, 40),
            );
            ui.spec().items.iter().find_map(|i| match i.draw {
                fresh_ui::Draw::Scrollbar {
                    content, window, ..
                } => Some((content, window)),
                _ => None,
            })
        };
        assert_eq!(bar(3), None, "a document that fits needs no bar");
        let (content, window) = bar(30).expect("a thirty-line document overflows six rows");
        assert!(
            content > window as u32,
            "{content} rows in a window of {window}"
        );
        assert_eq!(window, 6);
    }

    /// **The label does not scroll.** It is its own row above the window
    /// rather than the window's first row, which is where the collector put it
    /// too — scrolling it away would be a different field.
    #[test]
    fn a_text_areas_label_stays_out_of_the_window() {
        let doc: String = (0..30).map(|i| format!("line {i}\n")).collect();
        let k = fresh_ui::Key::Str("area".into());
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            col().child(node(&text_area(&doc, -1, 6, "Notes"), WIDTH, &cx()).key(k.clone())),
            Size::new(WIDTH, 40),
        );
        let rows = rows_of(&ui);
        assert!(rows[0].starts_with("Notes"), "the label leads: {rows:?}");
        assert!(rows[1].starts_with("line 0"), "then the window: {rows:?}");
        assert_eq!(
            ui.rect_of(ui.find_by_key(&k).expect("the area")).h,
            7,
            "the label plus the window's six"
        );
    }

    /// **A windowed field formats the rows it draws and no others.**
    ///
    /// This arm used to ask the collector for the whole document — widening
    /// the spec's `rows` to the line count so the collector would emit every
    /// line — and then let `List::windowed` window the answer, which made a
    /// frame cost the document's length rather than the window's, on every
    /// frame including a terminal tick. A text area does not wrap, so a row is
    /// a function of a line (`render::text_area_row`) and the builder formats
    /// what it builds.
    ///
    /// Pinned because the two are indistinguishable in the cells: every other
    /// test here would pass either way.
    #[cfg(debug_assertions)]
    #[test]
    fn a_text_area_formats_only_the_rows_in_its_window() {
        let doc: String = (0..3000).map(|i| format!("line {i}\n")).collect();
        crate::widgets::render::ROWS_FORMATTED.with(|c| c.set(0));
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&text_area(&doc, -1, 6, ""), WIDTH, &cx()),
            Size::new(WIDTH, 40),
        );
        let n = crate::widgets::render::ROWS_FORMATTED.with(|c| c.get());
        assert!(
            (6..200).contains(&n),
            "a six-row window onto three thousand lines formatted {n} rows"
        );
    }

    /// **The window follows the caret**, which is the whole of what the
    /// runtime's auto-clamp did — said as "put this row in the window" rather
    /// than as an offset written into the side table it also read.
    #[test]
    fn the_window_follows_the_caret() {
        let doc: String = (0..30).map(|i| format!("line {i}\n")).collect();
        let focused = Ctx {
            focus_key: "doc".into(),
            ..cx()
        };
        // The caret on line 25: byte offset is 25 lines of "line NN\n".
        let at: i32 = doc
            .char_indices()
            .filter(|(_, c)| *c == '\n')
            .nth(24)
            .map(|(i, _)| i as i32 + 1)
            .expect("line 25");
        let mut ui: Ui<UiMsg> = Ui::new();
        ui.frame(
            node(&text_area(&doc, at, 6, ""), WIDTH, &focused),
            Size::new(WIDTH, 40),
        );
        let rows = rows_of(&ui);
        assert!(
            rows.iter().any(|r| r.starts_with("line 25")),
            "the caret's line is in the window: {rows:?}"
        );
        assert!(
            !rows.iter().any(|r| r.starts_with("line 0 ")),
            "and the top of the document is not"
        );
    }
}
