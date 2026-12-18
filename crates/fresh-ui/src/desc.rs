//! Descriptions: the immutable input to reconciliation.
//!
//! A description tree is a pure function of state. Constructing one has no side
//! effects: no platform resources, no registration, no mutation of anything
//! outside itself. Descriptions are values with constructor arguments only, and
//! they never hand a durable reference back to the caller.
//!
//! ## Naming deviation from the design document
//!
//! The design document spells the container constructor `Box::col()`. A type
//! named `Box` in scope shadows `std::boxed::Box` for every user of the crate,
//! so the constructors here are the free functions [`col`], [`row`] and
//! [`stack`]. The description variant keeps the name [`Desc::Box`].

use std::any::TypeId;
use std::rc::Rc;

use crate::ambient::{AmbientKey, ProvideProps};
use crate::component::{AnyComponent, Component};
use crate::key::Key;

pub use crate::event::{Event, GestureKind};

/// A listener. Returns a message for the application, or nothing.
pub type Handler<M> = Rc<dyn Fn(&Event) -> Option<M>>;

/// One registration on a `Gesture`.
pub struct Listener<M> {
    pub kind: GestureKind,
    /// Run on the way down (root to target) rather than on the way up.
    pub capture: bool,
    pub handler: Handler<M>,
}

impl<M> Clone for Listener<M> {
    fn clone(&self) -> Self {
        Listener {
            kind: self.kind,
            capture: self.capture,
            handler: self.handler.clone(),
        }
    }
}

// ---------------------------------------------------------------------------
// Node
// ---------------------------------------------------------------------------

/// One description. Immutable once built.
pub struct Node<M> {
    pub key: Option<Key>,
    /// Cross-axis and main-axis sizing requested by the *parent* of this node.
    /// Sizing is a node-level attribute rather than a `Box` property because
    /// any node can be given an extent by its container, including a
    /// `Component` that does not itself lay anything out.
    pub w: Sizing,
    pub h: Sizing,
    /// Floors on the resolved extent, in cells. `0` is "no floor".
    ///
    /// A node-level attribute for the same reason [`Node::w`] is: the extent a
    /// container hands a child is negotiated between them, and the floor is the
    /// child's half of that negotiation. It is what makes a *gap that must not
    /// vanish* expressible — `Sizing::Flex` says "take what is left", which is
    /// nothing when nothing is left, and a separator or a padding column
    /// usually means "take what is left, but never less than this".
    pub min_w: u16,
    pub min_h: u16,
    /// Who keeps its size when there is not enough room; higher yields last.
    /// See [`Node::priority`]. `0` for everything that does not say.
    pub priority: u8,
    /// Whether pointer hits stop at this node. `None` leaves it to the render
    /// object, which is [`PointerMode::Opaque`] for everything that has one.
    ///
    /// Node-level, again for the same reason: any node can stand in front of
    /// another, so any node can need to say it is not what the pointer meant —
    /// an overlay strip carrying a title, a spacer inside one, a decorative
    /// frame drawn over a list. Before this, only a `Gesture` could say it, so
    /// a transparent overlay had to be a gesture with no listeners wrapped
    /// around every container inside it, and even that did not work: the
    /// wrapper became transparent while the container it wrapped stayed
    /// opaque.
    pub pointer: Option<PointerMode>,
    /// The direction this node and everything under it is laid out in:
    /// `Some(true)` right to left, `Some(false)` left to right, `None` the
    /// enclosing node's (at the root, the UI's). See [`Node::direction`].
    pub direction: Option<bool>,
    /// Per-item provenance for the display list. Inherited by descendants that
    /// do not set their own. The library never interprets it.
    pub theme: Option<Rc<str>>,
    /// What this node is — a space-separated class list, inherited the same
    /// way and interpreted just as little. See `render::spec::Classes`.
    pub classes: Option<Rc<str>>,
    /// An owner's handle to this element, bound when it mounts.
    pub anchor: Option<Rc<crate::behavior::Anchor>>,
    /// Told where the framework put a viewport's window — the reporting half
    /// of a controlled offset. See [`Node::on_scroll`]. Carried on the node,
    /// beside `anchor`, for the same reason: a handler is typed by the
    /// message, and [`ViewportProps`] is not.
    pub on_scroll: Option<Rc<dyn Fn(u32) -> M>>,
    pub desc: Desc<M>,
    pub children: Vec<Node<M>>,
}

/// The description variants.
pub enum Desc<M> {
    /// Constraint layout: row / column / stack, padding, gap, border.
    Box(BoxProps),
    /// Leaf paint.
    TextRun(TextProps),
    /// Clip plus scroll offset.
    Viewport(ViewportProps),
    /// Pointer region with listeners.
    Gesture(GestureProps<M>),
    /// Focus registration with key listeners.
    Focusable(FocusProps<M>),
    /// Out-of-flow content and a stacking context.
    Layer(LayerProps<M>),
    /// Foreign content owned by the host: a buffer split, a PTY grid.
    Host(HostSpec),
    /// Makes an ambient value visible to everything below it (§ambient). Not a
    /// primitive: it has no render object and contributes no geometry.
    Provide(ProvideProps),
    /// Structure that depends on the incoming constraints. Its builder runs
    /// during the layout pass, with the constraints as an argument, so the
    /// dependency is scoped to this node and evaluated in the right pass
    /// instead of becoming a build/layout cycle or a one-frame lag.
    LayoutReader(LayoutReaderProps<M>),
    /// A subtree the reconciler skips when the instance is unchanged.
    Shared(Rc<Node<M>>),
    /// Composition: builds a subtree from props and state.
    Component(Rc<dyn AnyComponent<M>>),
}

/// What the reconciler matches on, together with the key.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
pub enum ElemType {
    Box,
    TextRun,
    Viewport,
    Gesture,
    Focusable,
    Layer,
    Host,
    /// The ambient's identity is part of the type, so swapping one ambient for
    /// another at the same position remounts instead of aliasing.
    Provide(AmbientKey),
    LayoutReader,
    Component(TypeId),
}

// ---------------------------------------------------------------------------
// Props
// ---------------------------------------------------------------------------

#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Dir {
    Row,
    #[default]
    Col,
}

/// How a node asks to be sized along one axis.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Sizing {
    /// Whatever the content needs, within the incoming constraint.
    #[default]
    Auto,
    /// An exact extent in terminal cells.
    Cells(u16),
    /// A share of the remainder left after fixed children are placed.
    Flex(u16),
    /// A percentage of the incoming constraint, 0..=100.
    Pct(u8),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct Pad {
    pub x: u16,
    pub y: u16,
}

/// Cross-axis placement of a container's children.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Align {
    /// Fill the cross axis, when the container's cross extent is definite.
    /// Where it is not, this behaves as `Start`.
    #[default]
    Stretch,
    Start,
    Center,
    End,
}

/// Which end of the main axis a wrapping box's lines settle against.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Justify {
    /// Lines start at the main-axis origin. What every box did before.
    #[default]
    Start,
    /// Lines end at the box's main extent — a footer whose buttons sit
    /// flush right while it fits, and wrap from the left when it does not.
    End,
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct BoxProps {
    pub dir: Dir,
    /// Children share the whole rect instead of being placed in sequence.
    pub stack: bool,
    pub pad: Pad,
    pub gap: u16,
    pub border: Option<crate::render::spec::BorderStyle>,
    pub align: Align,
    /// Bound what descendants may paint and hit to this box's *content* rect —
    /// inside the border ring and the padding.
    ///
    /// Off by default: a plain `row()` or `col()` is a layout grouping, and
    /// clipping every one of them would cost a bound per node for no gain.
    /// [`border`](Node::border) turns it on, because a frame its own content
    /// can paint over is not a frame.
    pub clip: bool,
    /// Break onto a new line when the next child would not fit, instead of
    /// letting the row overflow. See [`Node::wrap_children`].
    pub wrap: bool,
    /// Which end of the **main** axis a wrapping box's lines settle against.
    ///
    /// `Align` is the cross axis and `Flex` is how a non-wrapping box fills
    /// the main one — neither answers "push these to the right, and wrap them
    /// when they do not fit", because `Flex` is deliberately `Auto` inside a
    /// wrapping box (one flexible child would fill every line and leave
    /// nothing to wrap). This does, and it is the reason a caller never has to
    /// measure the row to find out which of the two it wanted.
    ///
    /// Only read when [`BoxProps::wrap`] is set; `Start` is what every box did
    /// before it existed.
    pub justify: Justify,
    /// The box's ground is a wash: it recolours what is already painted
    /// under it and keeps the text. See [`Node::wash`].
    pub wash: bool,
    /// The box's ground is this cluster, tiled across its rect, rather than a
    /// blank fill. See [`Node::rule`].
    pub rule: Option<std::rc::Rc<str>>,
    /// A row whose children are the cells of a table row. See
    /// [`Node::columns`].
    pub columns: Option<Rc<Columns>>,
}

/// **The columns a table's rows lay their cells on.** Every row that shares
/// one is given the same widths for the same room, so the cells of a column
/// line up down the whole table without any row measuring another.
///
/// The natural widths are the description's to say: a table's rows are
/// usually a windowed list, which builds only the rows on screen, and a
/// column measured from those alone would change width as it scrolled. Layout
/// fits them to the room each row actually has ([`Columns::fit`]).
#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct Columns {
    /// Each column's natural width — its widest cell, capped as the table
    /// sees fit.
    pub natural: Vec<u16>,
    /// The narrowest a column is squeezed to when the table must fit.
    pub floor: u16,
}

impl Columns {
    pub fn new(natural: Vec<u16>, floor: u16) -> Self {
        Columns { natural, floor }
    }

    /// The widths the columns take in `room` cells (gaps already taken out).
    ///
    /// Too wide, the widest column gives one cell at a time — so a long path
    /// is cut before a short name is — and none goes below `floor` (nor below
    /// its own natural width, if that is smaller). Ties go to the leftmost.
    pub fn fit(&self, room: u16) -> Vec<u16> {
        let mut w = self.natural.clone();
        let total = |w: &[u16]| w.iter().map(|&v| v as u32).sum::<u32>();
        while total(&w) > room as u32 {
            let widest = w
                .iter()
                .enumerate()
                .filter(|(_, &v)| v > self.floor)
                .max_by_key(|(i, &v)| (v, std::cmp::Reverse(*i)));
            match widest {
                Some((i, _)) => w[i] -= 1,
                None => break,
            }
        }
        w
    }
}

/// How a run gives up cells it was not given.
///
/// Non-wrapping text measures at its natural width and is clipped to whatever
/// the parent allowed, which loses the fact that anything was cut. That was
/// tolerable while a host truncated its own strings first — but a host cannot,
/// once [`Node::priority`] lets layout decide a column's width: the width is
/// not known until measurement is over. So the run says how it yields, and the
/// end that survives is part of what it says.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Elide {
    /// Clip, silently. The default, and right for text whose overflow the
    /// enclosing box already explains.
    #[default]
    None,
    /// Keep the head, mark the cut at the end: a command name, a label, a
    /// message.
    Tail,
    /// Keep the tail, mark the cut at the start: a file path, whose filename
    /// is the part worth seeing.
    Head,
}

/// How a run breaks lines too long for the width it is given.
///
/// **Hanging is a text-layout rule, not a caller's post-process.** Only the
/// thing that wraps knows where it broke, so only it can say what the next row
/// starts with — a caller that wanted this had to wrap the text itself, which
/// means deciding the width, which is the layout's answer and not the
/// caller's. (The editor's popups did exactly that, and lost the indent the
/// moment their content became nodes.)
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Wrap {
    /// Lines break only where the text says `\n`.
    #[default]
    None,
    /// Greedy word wrap; a word too long for a line of its own is broken.
    Word,
    /// Word wrap, with each continuation row starting at the line's own
    /// leading whitespace — so a wrapped list item or parameter description
    /// stays visually inside its own entry instead of merging into the next.
    ///
    /// The indent is dropped when it would leave the text almost no room:
    /// below [`HANGING_MIN_TEXT`] columns for the text itself, a continuation
    /// row starts at the left edge instead.
    Hanging,
}

/// The columns a hanging indent must leave for the text, or it is not applied.
pub const HANGING_MIN_TEXT: usize = 10;

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct TextProps {
    /// The run's content, in pieces. One piece for ordinary text; several when
    /// parts of it are styled differently.
    ///
    /// The pieces are one logical string: measurement, wrapping and truncation
    /// treat them as a unit, and a wrap point may fall inside a piece. That is
    /// the difference between this and laying separate `TextRun`s side by side,
    /// which wrap and truncate independently.
    pub runs: Rc<[Run]>,
    pub wrap: Wrap,
    /// Which end survives when the run is given less than it measured at.
    /// Ignored when the run wraps: wrapped text has no overflow to mark.
    pub elide: Elide,
    /// Where the text cursor sits, in bytes of this run's own logical string.
    /// Set by whatever is being edited; the library places it and the backend
    /// shows it.
    ///
    /// **A byte and not a column, because a column is an answer and not a
    /// question.** Which row and which cell a caret is drawn in is decided by
    /// wrapping, and wrapping is the layout's — a caller stating a column has
    /// had to wrap the text itself to know it, which is the same duplication
    /// [`Wrap::Hanging`] exists to remove. Stated in bytes, the run's own
    /// shaping places it: see [`cell_of`](crate::render::prim::cell_of), whose
    /// inverse is what a press on the run reports as
    /// [`Event::text_byte`](crate::event::Event::text_byte).
    pub cursor: Option<usize>,
    /// The run draws its caret into its own cells as well (a glyph in the
    /// caret's colour), so a frontend that has no hardware cursor paints
    /// none at [`cursor`](Self::cursor): see [`CursorSpec::drawn`]. A
    /// terminal still shows its cursor there.
    ///
    /// [`CursorSpec::drawn`]: crate::render::spec::CursorSpec::drawn
    pub cursor_drawn: bool,
    /// A selected range of the run's own logical string, and the theme its
    /// ground is washed in — painted across every row the wrap put those bytes
    /// on.
    ///
    /// **Bytes for the same reason the caret is bytes**, and rows for the same
    /// reason: a selection is a fact about the string, and which cells of which
    /// rows it covers is the wrap's answer, changing with the width. A caller
    /// stating cells would have to shape the text to know them.
    ///
    /// The ground is a [`Draw::Wash`](crate::render::spec::Draw::Wash) — the
    /// text stays and takes the theme's background — so a styled run keeps its
    /// colours under a selection instead of being repainted in one.
    pub selection: Option<(std::ops::Range<usize>, crate::render::spec::ThemeKey)>,
    /// A caret drawn as a washed *cell* rather than as the terminal's own
    /// cursor: the byte it sits on, and the theme its cell takes.
    ///
    /// The companion of [`cursor`](Self::cursor) for a surface that cannot
    /// use the hardware cursor — a panel whose caret must not move the
    /// terminal's one, or one drawn inside a viewport the cursor would drag
    /// along with it.
    ///
    /// **Not expressible as a one-byte [`selection`](Self::selection).** A
    /// selection is the cells its bytes are *drawn* in, so a range covering a
    /// byte no row shows — the `\n` a wrap dropped, or the end of the text —
    /// covers no cells and paints nothing: a caret at the end of a line
    /// simply disappeared. A caret is a point between cells, which is what
    /// [`cell_of`](crate::render::prim::cell_of) answers and a range cannot.
    pub block_caret: Option<(usize, crate::render::spec::ThemeKey)>,
}

/// One piece of a text run, and the theme it paints in.
///
/// A piece with no theme of its own inherits the node's — so an unstyled run is
/// a single piece with `theme: None`, and adding styling means splitting the
/// content into more pieces rather than switching to a different mechanism.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Run {
    pub text: Rc<str>,
    pub theme: Option<crate::render::spec::ThemeKey>,
}

impl Run {
    /// A piece that paints in the node's own theme.
    pub fn plain(text: impl AsRef<str>) -> Run {
        Run {
            text: Rc::from(text.as_ref()),
            theme: None,
        }
    }

    /// A piece that paints in a theme of its own.
    pub fn themed(text: impl AsRef<str>, theme: impl AsRef<str>) -> Run {
        Run {
            text: Rc::from(text.as_ref()),
            theme: Some(crate::render::spec::ThemeKey(Some(Rc::from(
                theme.as_ref(),
            )))),
        }
    }
}

impl TextProps {
    /// The whole content as one string — what measurement and wrapping work on.
    pub fn plain(&self) -> String {
        self.runs.iter().map(|r| &*r.text).collect()
    }
}

/// How tall one item of an item-scrolled viewport is.
///
/// **Uniform either way; the question is only who counts.** Uniformity is what
/// makes the window index-addressable — item `i` starts at cell `i * height`,
/// so a scroll answers by arithmetic and nothing is measured to serve it. That
/// invariant is the same whichever variant is chosen. What differs is whether
/// the number can be stated up front.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ItemHeight {
    /// The caller states it. The viewport describes nothing to find the number
    /// out and measures nothing to use it: this is the million-item case.
    Cells(u16),
    /// Measured. The viewport asks its child, during layout, for the height of
    /// one item, and takes the answer as the band — see
    /// [`Band`](crate::render::object::Band) for the protocol.
    ///
    /// For content whose height is a function of the width: a list of cards,
    /// where the tallest card sets the band and shorter ones pad. The number
    /// does not exist before layout, so it cannot be stated, and a caller that
    /// computes it anyway is running a second layout engine over its own
    /// content.
    ///
    /// Measurement is not free — see [`Node::item_rows_measured`] for when it
    /// is paid — but it is never paid to *scroll*.
    Measured,
}

/// What a viewport's scroll offset counts.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum ScrollMode {
    /// Cells of content. The viewport translates its children.
    #[default]
    Cells,
    /// Items. The child renders only the window, so nothing is translated; the
    /// offset is an index. This is what lets a window onto a million rows exist
    /// at all: a cell extent that large does not fit a coordinate.
    ///
    /// `height` is how many cells one item occupies, and it is uniform because
    /// that is what makes an index answerable without measuring *at scroll
    /// time*: a window that has to measure every row to know which ones it
    /// holds is not a window onto a million rows. Whether the number is stated
    /// or measured is [`ItemHeight`]'s question, and a card list — items that
    /// are little blocks rather than lines — is why both answers exist.
    Items { count: u32, height: ItemHeight },
}

/// Who owns a viewport's offset.
///
/// **The same two facts a list's selection has** — see `Sel` in
/// `widgets/list.rs`: the element keeps its own, or the owner holds it and is
/// told when it should change. A window is always somewhere, so there is no
/// third state the way a selection can be empty; what there is instead is the
/// distinction between "the owner has no opinion" ([`Scroll::Own`], which
/// starts at zero) and "the owner says zero" ([`Scroll::At`]`(0)`), which
/// `(0, 0)` as a bare initial value could never make.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Scroll {
    /// The framework's. The window starts here and is thereafter wherever the
    /// wheel, the bar and the anchor commands put it; the description's value
    /// is read once, at the first layout. The default, at `(0, 0)`. `y` is
    /// an index for an index-scrolled window, which can be past a cell's
    /// reach.
    Own { x: u16, y: u32 },
    /// The owner's. The window is this far down — rows for a cell-scrolled
    /// window, items for an index-scrolled one — at *every* layout. The
    /// framework still moves its window for a wheel, a bar drag or an anchor
    /// command, so that a run of notches between frames composes, but it
    /// reports each move through [`Node::on_scroll`] and the owner's value
    /// replaces its own at the next layout: the same value, if the owner took
    /// the report, or wherever the owner clamped it to.
    ///
    /// **The owner's offset is never clamped.** Where the ceiling depends on
    /// something only the owner can evaluate — which rows are pinned at an
    /// offset the window is not at — the framework cannot know that an offset
    /// past its own ceiling is wrong, and pulling it back would hide the last
    /// rows of a tree whose pinned ancestors make room for them. So the
    /// ceiling the bar and the wheel read is never below where the owner put
    /// the window, and clamping is the owner's job.
    At(u32),
}

impl Default for Scroll {
    fn default() -> Self {
        Scroll::Own { x: 0, y: 0 }
    }
}

/// Which items a window pins at an offset — see [`Node::pinned_at`]. Compared
/// by identity: the same function is the same answer.
#[derive(Clone)]
pub struct PinnedAt(pub Rc<dyn Fn(u32) -> Rc<[u32]>>);

impl PinnedAt {
    pub fn at(&self, offset: u32) -> Rc<[u32]> {
        (self.0)(offset)
    }
}

impl PartialEq for PinnedAt {
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.0, &other.0)
    }
}

impl Eq for PinnedAt {}

impl std::fmt::Debug for PinnedAt {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("PinnedAt(..)")
    }
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct ViewportProps {
    /// Where the window is, and whose that fact is. See [`Scroll`].
    pub scroll: Scroll,
    /// Items drawn at the top of the window whatever the offset, in order —
    /// an index-scrolled window only. See [`Node::pinned`].
    pub pinned: Rc<[u32]>,
    /// The pinned items as a function of the offset, evaluated by the window
    /// at layout. Replaces `pinned` when set. See [`Node::pinned_at`].
    pub pinned_at: Option<PinnedAt>,
    /// Mark the region as text-selectable in the display list. The library
    /// never interprets it — a backend that supports selection reads it, the
    /// same way it reads a theme name.
    pub selectable: bool,
    /// An upper bound on the window's height, whatever the constraints allow.
    pub max_h: Option<u16>,
    /// Emit a scrollbar item when the content exceeds the window.
    pub scrollbar: bool,
    /// Keep the bar's gutter reserved even when no bar is drawn.
    pub stable_gutter: bool,
    /// Withhold the bar this frame. See [`Node::scrollbar_revealed`].
    pub bar_hidden: bool,
    /// The bar floats over the window's last column instead of taking a
    /// gutter of its own. See [`Node::scrollbar_revealed`].
    pub overlay: bool,
    /// Appearance of the bar itself, named apart from the window's.
    pub bar_theme: Option<Rc<str>>,
    /// Appearance of an overflow cap while the pointer is on it. See
    /// [`Node::bar_hover_theme`].
    pub bar_hover_theme: Option<Rc<str>>,
    pub mode: ScrollMode,
    /// Which way this window scrolls. See [`Node::scroll_axis`].
    pub axis: crate::event::Axis,
    /// How far a press on an overflow cap moves the window, in the offset's
    /// unit. `0` means one windowful. See [`Node::scroll_step`].
    pub step: u16,
    /// How wide one overflow cap is, in cells. `0` means one. See
    /// [`Node::scroll_cap_width`].
    pub cap: u16,
    /// How far one wheel notch moves the window, in the offset's unit,
    /// whatever the host says a notch is worth. `0` means the host's. See
    /// [`Node::wheel_notch`].
    pub notch: u16,
}

/// Whether a gesture region absorbs pointer hits that land on it.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum PointerMode {
    /// Hits stop here. The default: a region that draws is a region that hits.
    #[default]
    Opaque,
    /// This node's own area does not hit; its children still do, so a click
    /// that lands on the node itself falls through to whatever is behind.
    Transparent,
    /// Neither this node nor anything below it is hittable.
    Ignore,
}

pub struct GestureProps<M> {
    pub listeners: Vec<Listener<M>>,
}

impl<M> Default for GestureProps<M> {
    fn default() -> Self {
        GestureProps {
            listeners: Vec::new(),
        }
    }
}

pub struct FocusProps<M> {
    pub autofocus: bool,
    /// Opens a focus scope: traversal is confined inside while it is active.
    pub scope: bool,
    /// Explicit traversal position; `None` means reading order.
    pub ordinal: Option<i32>,
    /// Reachable by pointer but skipped by traversal.
    pub skip: bool,
    /// Raw key listeners, offered before intents are resolved.
    pub on_key: Vec<Handler<M>>,
    /// Key listeners offered on the way *down*, root to target, before the
    /// focused element sees the key. See [`Node::on_key_capture`].
    pub on_key_capture: Vec<Handler<M>>,
    /// Key chords this subtree reads differently from the global map.
    pub shortcuts: Vec<crate::focus::Shortcut>,
    /// How *this* part of the interface carries out an intent.
    pub actions: Vec<(crate::focus::Intent, Handler<M>)>,
    /// Called with `FocusGained` / `FocusLost`. A component that draws a focus
    /// indicator mirrors focus through this; focus itself is not component
    /// state.
    pub on_focus_change: Option<Handler<M>>,
    /// Rebuild this element when focus enters or leaves its subtree.
    pub focus_within: bool,
    /// Called with `FocusGained` when focus enters this subtree and
    /// `FocusLost` when it leaves. See [`Node::on_focus_within_change`].
    pub on_focus_within_change: Option<Handler<M>>,
    /// The stop traversal enters this subtree at. See [`Node::enters_at`].
    pub entry: Option<crate::key::Key>,
    /// How traversal moves inside this subtree. See [`Node::traversal`].
    pub traversal: Option<Rc<dyn crate::focus::TraversalPolicy>>,
}

impl<M> Default for FocusProps<M> {
    fn default() -> Self {
        FocusProps {
            autofocus: false,
            scope: false,
            ordinal: None,
            skip: false,
            on_key: Vec::new(),
            on_key_capture: Vec::new(),
            shortcuts: Vec::new(),
            actions: Vec::new(),
            on_focus_change: None,
            focus_within: false,
            on_focus_within_change: None,
            entry: None,
            traversal: None,
        }
    }
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub enum Anchor {
    #[default]
    Parent,
    Node(Key),
    /// A position with no extent. A click happened *at* a coordinate, and a
    /// menu placed `Over` it starts there.
    ///
    /// **In the coordinate space the layer is placed in**, which is the frame
    /// unless the layer names a region with [`crate::desc::LayerProps::within`]
    /// — then it is that region's, origin included. The bounds are "the whole
    /// coordinate space the placement works in, not just a right-hand limit",
    /// and a point is the one anchor that used to ignore it: a caller with
    /// panel-inner coordinates had to add the panel's origin by hand, which is
    /// the geometry duplication naming a region exists to remove. A layer that
    /// names no region is unaffected — the frame's origin is `(0, 0)`.
    Point(u16, u16),
    /// A single cell, which is what a caret or a hovered cell is.
    ///
    /// The distinction from [`Anchor::Point`] is the whole of it: a point
    /// resolves to a zero-size rect, so `Place::Below` a point is the point's
    /// own row. Below a *cell* is the row after it, and a flip clears the cell
    /// rather than landing on it. Both are correct for what they name — a
    /// click position has no extent, a caret occupies one — and a completion
    /// popup that opens on top of the character it is completing is the bug
    /// that comes of having only the first.
    ///
    /// Region-relative like [`Anchor::Point`], for the same reason.
    Cell(u16, u16),
    Screen(Align),
}

#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Place {
    Below,
    Above,
    RightOf,
    LeftOf,
    #[default]
    Over,
    Fill,
}

/// What to do when the placed rect does not fit the frame.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct Fit {
    /// Try the opposite side.
    pub flip: bool,
    /// Pull back inside the frame.
    pub clamp: bool,
    /// Slide along the cross axis.
    pub shift: bool,
    /// Measure against the room on the placed side of the anchor rather than
    /// the whole frame, so content that can give up rows (a scrolling list)
    /// does, instead of being moved over the anchor it was placed beside.
    pub shrink: bool,
}

impl Fit {
    pub const FLIP: Fit = Fit {
        flip: true,
        clamp: false,
        shift: false,
        shrink: false,
    };
    pub const CLAMP: Fit = Fit {
        flip: false,
        clamp: true,
        shift: false,
        shrink: false,
    };
    pub const SHIFT: Fit = Fit {
        flip: false,
        clamp: false,
        shift: true,
        shrink: false,
    };
    pub const SHRINK: Fit = Fit {
        flip: false,
        clamp: false,
        shift: false,
        shrink: true,
    };

    pub const fn or(self, o: Fit) -> Fit {
        Fit {
            flip: self.flip | o.flip,
            clamp: self.clamp | o.clamp,
            shift: self.shift | o.shift,
            shrink: self.shrink | o.shrink,
        }
    }
}

/// How much of the input a layer takes away from what is behind it.
///
/// **Three questions, not one**, and each variant answers them:
///
/// * does the pointer stop here (`blocks_pointer`),
/// * is focus traversal confined here, so this layer's own chain is offered
///   every key first (`owns_keyboard`),
/// * and does a key that chain declines stop here (`swallows_keys`)?
///
/// `None` answers no to all three and `Exclusive` yes to all three; the three
/// in between each say one channel without the other, which is what the
/// surfaces that have a *host-side* interior need. `Keyboard` and `Pointer`
/// are mirrors, and `Focus` is confinement without a swallow — see each one's
/// own note for the surface it exists for.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub enum Modality {
    /// Content underneath keeps pointer and keyboard.
    #[default]
    None,
    /// **The pointer only.** Nothing behind this layer is interactive to a
    /// press, and the keyboard is untouched — focus does not move here and a
    /// key is routed as if this layer were not up.
    ///
    /// The mirror of [`Modality::Keyboard`], and it exists for the same
    /// reason: a surface whose *interior* still owns its own keyboard, host
    /// side, while the tree owns the pointer for it. A plugin panel mounted
    /// over the frame is the shape — the box swallows every press that lands
    /// outside it, and its keys go to the widget runtime through the panel's
    /// own layer rather than to the claim.
    ///
    /// Without it such a surface had to say `Exclusive`, which also takes the
    /// keyboard: focus moved into a layer with nothing focusable inside it,
    /// and the surface's real keyboard layer stopped being the one
    /// containment found.
    Pointer,
    /// **Confinement without a swallow.** Focus traversal is confined here
    /// and this layer's chain is offered every key first, but a key nothing
    /// inside acted on carries on to whatever is behind the tree.
    ///
    /// A text prompt is the shape. While it is up it is unambiguously where
    /// the keyboard is — no other surface may claim a keystroke ahead of it,
    /// which is precisely what confinement says — and yet the keys it does
    /// not act on are still the *editor's*: that is how a minibuffer's
    /// `Ctrl+P` reaches the command palette and a file browser's `Alt+H`
    /// reaches its hidden-files toggle. `Keyboard` cannot say it: swallowing
    /// is what makes an open menu a dead end for a stray key, and a prompt is
    /// the opposite of a dead end.
    ///
    /// Not a migration-shaped variant: a surface described all the way down
    /// can still have keys that are the host's. A plugin panel's keys are
    /// bound by the plugin's own mode, outside anything its nodes declare,
    /// and the buffer behind a non-modal panel is the host's too — so
    /// "confined, and what is declined carries on" is a permanent need, not
    /// a property of a surface whose interior lives outside the tree.
    Focus,
    /// **The keyboard only.** Traversal cannot leave and an unhandled key
    /// stops here, while the pointer passes through untouched.
    ///
    /// An open menu is the shape: it owns the keyboard — a printable key must
    /// not reach the buffer underneath and type into the document — while the
    /// bar it hangs from stays clickable, because clicking another label is
    /// how a user switches menus and every platform does that in one press.
    /// Without this the two were a single knob, and the editor paid for it
    /// with a whole input handler whose only job was to swallow.
    Keyboard,
    /// The keyboard, and content underneath is visible but takes no input.
    Inert,
    /// The keyboard, no input underneath, and no leaf outside takes raw input.
    Exclusive,
}

impl Modality {
    /// Whether what is behind this layer still answers the pointer.
    ///
    /// The two channels are asked separately because they have different
    /// answers, which is the whole reason `Keyboard` exists: a layer can own
    /// every key while leaving the surface it hangs from clickable.
    pub fn blocks_pointer(self) -> bool {
        matches!(
            self,
            Modality::Pointer | Modality::Inert | Modality::Exclusive
        )
    }

    /// Whether this layer owns the keyboard: focus traversal is confined to
    /// it, so its own focus chain is offered every key before anything else.
    ///
    /// Says nothing about what happens to a key the chain declines — that is
    /// [`Modality::swallows_keys`], and the two differ for exactly one
    /// variant.
    pub fn owns_keyboard(self) -> bool {
        !matches!(self, Modality::None | Modality::Pointer)
    }

    /// Whether a key this layer's focus chain did not act on stops here.
    ///
    /// The second half of owning the keyboard, and a separate question for
    /// the same reason [`Modality::blocks_pointer`] is: a host with its own
    /// input pipeline behind this tree needs to know whether the key is still
    /// its to resolve. `Focus` is the variant that confines without
    /// swallowing, so this is the only place the two answers part.
    pub fn swallows_keys(self) -> bool {
        matches!(
            self,
            Modality::Keyboard | Modality::Inert | Modality::Exclusive
        )
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Scrim {
    Dim,
    Opaque,
}

/// What dismisses a layer, and whether closing it is the whole gesture.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub struct Dismiss {
    pub outside_pointer: bool,
    pub escape: bool,
    pub any_key: bool,
    pub any_input: bool,
    /// Whether the input that dismissed this layer goes on to whatever it was
    /// aimed at. `false` — the default, and what every layer did before this
    /// existed — spends it on the dismissal.
    ///
    /// A click outside a menu is spent closing the menu: that *is* the
    /// gesture, and the menu was in the way of it. A tooltip is not in the
    /// way of anything — clicking into the document while one is showing
    /// should hide it *and* put the caret where the user clicked, or the
    /// tooltip has charged them a click to get rid of it.
    ///
    /// The same rule the wheel follows: act, and claim only when the act was
    /// the whole of it.
    pub pass_through: bool,
}

impl Dismiss {
    pub const NONE: Dismiss = Dismiss {
        outside_pointer: false,
        escape: false,
        any_key: false,
        any_input: false,
        pass_through: false,
    };
    pub const OUTSIDE_POINTER: Dismiss = Dismiss {
        outside_pointer: true,
        ..Dismiss::NONE
    };
    pub const ESCAPE: Dismiss = Dismiss {
        escape: true,
        ..Dismiss::NONE
    };
    pub const ANY_KEY: Dismiss = Dismiss {
        any_key: true,
        ..Dismiss::NONE
    };
    pub const ANY_INPUT: Dismiss = Dismiss {
        any_input: true,
        ..Dismiss::NONE
    };

    pub const fn or(self, o: Dismiss) -> Dismiss {
        Dismiss {
            outside_pointer: self.outside_pointer | o.outside_pointer,
            escape: self.escape | o.escape,
            any_key: self.any_key | o.any_key,
            any_input: self.any_input | o.any_input,
            pass_through: self.pass_through | o.pass_through,
        }
    }

    /// Let the input that dismissed this layer go on to what it was aimed at.
    /// See [`Dismiss::pass_through`].
    pub const fn passing_through(self) -> Dismiss {
        Dismiss {
            pass_through: true,
            ..self
        }
    }
}

pub struct LayerProps<M> {
    pub anchor: Anchor,
    pub place: Place,
    pub fit: Fit,
    /// How this layer sits against its anchor on the axis the placement does
    /// not use.
    ///
    /// A dropdown is as wide as the button it hangs off; a notification hangs
    /// off the *right* edge of the row above it. Both are a relationship to
    /// the anchor rather than a number, and neither is expressible otherwise:
    /// a layer measures against the whole frame, so `flex` or `Sizing::Grow`
    /// inside it reach the frame's edge, and a cell count is the caller
    /// measuring the anchor itself — the arithmetic anchoring exists to
    /// remove.
    ///
    /// `Align::Stretch` takes the anchor's whole extent, which is what
    /// [`Node::stretch_to_anchor`] spells; the others place a
    /// naturally-sized layer within it. `None` leaves the layer where the
    /// placement put it, which is the default and what every layer did before
    /// this existed.
    ///
    /// `Place::Fill` is the all-axes form and ignores this. `Above` and
    /// `Below` free the width; `LeftOf` and `RightOf` the height; `Over` has
    /// no free axis and is unaffected.
    pub align: Option<Align>,
    pub modality: Modality,
    pub scrim: Option<Scrim>,
    pub dismiss: Dismiss,
    /// Fired when a declared dismissal condition is met. The layer is described
    /// by the application, so closing it is the application's move.
    pub on_dismiss: Option<Handler<M>>,
    /// The region this layer is placed *inside*. `None` is the frame, which is
    /// where every layer went before this existed.
    ///
    /// A layer is measured, aligned and fitted against the whole frame, and for
    /// a surface that floats over everything that is right. Some do not: a
    /// popup that hangs off the status bar must not put its right border on the
    /// editor's scrollbar, so the region it may occupy is the frame *less that
    /// column*. Clamping to the frame lands it exactly there.
    ///
    /// It is not something the caller can correct afterwards — the tree places
    /// the layer, and by the time the host can read the rectangle back the
    /// placement has happened. Nor is shrinking the layer the same thing: that
    /// changes how big the box is, when what is wanted is where it may go.
    ///
    /// Names a key, and resolves the way [`Anchor::Node`] does — an element
    /// carrying it, else a rectangle the host published for it, else the frame.
    /// So a region the tree does not contain yet can still be named.
    pub within: Option<crate::key::Key>,
    /// The element whose focusables this layer confines traversal to. `None`
    /// — the default, and what every layer did before this existed — is the
    /// layer's own subtree.
    ///
    /// **Keyboard precedence and paint order are already independent here**,
    /// and deliberately: a layer declared early owns the keyboard under one
    /// declared late, while a layer declared late paints over one declared
    /// early. A surface whose *content* must paint late and whose *keyboard*
    /// must rank early therefore cannot say what it means with a single node —
    /// its keyboard layer sits in one place in the order and its content in
    /// another, and confinement-by-containment then confines traversal to the
    /// keyboard layer, which holds no content. The scope names the content, so
    /// the two facts stop being welded to one node.
    ///
    /// Names a key and resolves the way [`Self::within`] does: an element
    /// carrying it, else nothing — a scope that names a key no element carries
    /// confines nothing, which is the same answer as not naming one.
    pub scope: Option<crate::key::Key>,
    /// Where the thing this layer hangs off actually is, relative to the
    /// anchor rectangle the tree can name.
    ///
    /// **For an anchor inside a leaf.** A dropdown hangs off the `[value ▼]`
    /// button inside a row a widget runtime laid out; a completion list hangs
    /// off a row of a sub-render that has no node of its own. Neither has an
    /// element to name, and both are known *relative* to something that does —
    /// which is the same fact [`crate::Ui::set_host_anchor`] publishes, for a
    /// caller that holds the offset rather than the absolute rectangle.
    ///
    /// The anchor rectangle is shifted by this before the placement runs, so
    /// `Place`, `align_to_anchor` and `Fit` all see the real anchor: a
    /// dropdown that flips above still clears the button it hangs off.
    ///
    /// It does not move [`Anchor::Screen`], which is placed against the
    /// bounds and has no anchor rectangle to shift.
    pub offset: (i16, i16),
}

impl<M> Default for LayerProps<M> {
    fn default() -> Self {
        LayerProps {
            anchor: Anchor::default(),
            place: Place::default(),
            fit: Fit::default(),
            align: None,
            within: None,
            scope: None,
            offset: (0, 0),
            modality: Modality::default(),
            scrim: None,
            dismiss: Dismiss::default(),
            on_dismiss: None,
        }
    }
}

impl<M> Clone for LayerProps<M> {
    fn clone(&self) -> Self {
        LayerProps {
            anchor: self.anchor.clone(),
            place: self.place,
            fit: self.fit,
            align: self.align,
            modality: self.modality,
            scrim: self.scrim,
            dismiss: self.dismiss,
            on_dismiss: self.on_dismiss.clone(),
            within: self.within.clone(),
            scope: self.scope.clone(),
            offset: self.offset,
        }
    }
}

impl<M> LayerProps<M> {
    /// Whether two layer descriptions place their content differently. Only
    /// these fields matter to layout; the handler does not.
    pub fn geom_eq(&self, o: &Self) -> bool {
        self.anchor == o.anchor
            && self.place == o.place
            && self.fit == o.fit
            && self.align == o.align
            && self.within == o.within
            && self.offset == o.offset
    }
}

/// A builder that receives the constraints its node was given.
pub struct LayoutReaderProps<M> {
    #[allow(clippy::type_complexity)]
    pub build: Rc<dyn Fn(crate::render::object::LayoutInfo) -> Node<M>>,
}

impl<M> Clone for LayoutReaderProps<M> {
    fn clone(&self) -> Self {
        LayoutReaderProps {
            build: self.build.clone(),
        }
    }
}

/// An opaque handle to host-owned content. The library never interprets it;
/// the embedding application maps it to a buffer, a terminal grid, or whatever
/// else it renders itself.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash, Default)]
pub struct HostId(pub u64);

impl From<u64> for HostId {
    fn from(v: u64) -> Self {
        HostId(v)
    }
}

/// What a `Host` description carries.
///
/// The escape hatch of design goal 6, and it is an ordinary render object: a
/// host leaf has exactly the capabilities a built-in primitive has and no
/// others. `Plain` is the convenience for a host that only needs a rectangle.
#[derive(Clone)]
pub enum HostSpec {
    Plain(HostId),
    #[allow(clippy::type_complexity)]
    Leaf(Rc<dyn Fn() -> Box<dyn crate::render::object::HostLeaf>>),
}

impl HostSpec {
    pub(crate) fn make(&self) -> Box<dyn crate::render::object::RenderObject> {
        match self {
            HostSpec::Plain(id) => Box::new(crate::render::object::PlainHost { id: *id }),
            HostSpec::Leaf(f) => f(),
        }
    }
}

impl PartialEq for HostSpec {
    fn eq(&self, o: &Self) -> bool {
        match (self, o) {
            (HostSpec::Plain(a), HostSpec::Plain(b)) => a == b,
            (HostSpec::Leaf(a), HostSpec::Leaf(b)) => Rc::ptr_eq(a, b),
            _ => false,
        }
    }
}

impl Eq for HostSpec {}

impl std::fmt::Debug for HostSpec {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            HostSpec::Plain(id) => write!(f, "Host({})", id.0),
            HostSpec::Leaf(_) => write!(f, "Host(leaf)"),
        }
    }
}

// ---------------------------------------------------------------------------
// Clone (manual: M is never required to be Clone)
// ---------------------------------------------------------------------------

impl<M> Clone for Node<M> {
    fn clone(&self) -> Self {
        Node {
            key: self.key.clone(),
            w: self.w,
            h: self.h,
            min_w: self.min_w,
            min_h: self.min_h,
            priority: self.priority,
            pointer: self.pointer,
            direction: self.direction,
            theme: self.theme.clone(),
            classes: self.classes.clone(),
            anchor: self.anchor.clone(),
            on_scroll: self.on_scroll.clone(),
            desc: self.desc.clone(),
            children: self.children.clone(),
        }
    }
}

impl<M> Clone for Desc<M> {
    fn clone(&self) -> Self {
        match self {
            Desc::Box(p) => Desc::Box(p.clone()),
            Desc::TextRun(p) => Desc::TextRun(p.clone()),
            Desc::Viewport(p) => Desc::Viewport(p.clone()),
            Desc::Gesture(p) => Desc::Gesture(p.clone()),
            Desc::Focusable(p) => Desc::Focusable(p.clone()),
            Desc::Layer(p) => Desc::Layer(p.clone()),
            Desc::Host(h) => Desc::Host(h.clone()),
            Desc::Provide(p) => Desc::Provide(p.clone()),
            Desc::LayoutReader(p) => Desc::LayoutReader(p.clone()),
            Desc::Shared(n) => Desc::Shared(n.clone()),
            Desc::Component(c) => Desc::Component(c.clone()),
        }
    }
}

impl<M> Clone for GestureProps<M> {
    fn clone(&self) -> Self {
        GestureProps {
            listeners: self.listeners.clone(),
        }
    }
}

impl<M> Clone for FocusProps<M> {
    fn clone(&self) -> Self {
        FocusProps {
            autofocus: self.autofocus,
            scope: self.scope,
            ordinal: self.ordinal,
            skip: self.skip,
            on_key: self.on_key.clone(),
            on_key_capture: self.on_key_capture.clone(),
            shortcuts: self.shortcuts.clone(),
            actions: self.actions.clone(),
            on_focus_change: self.on_focus_change.clone(),
            focus_within: self.focus_within,
            on_focus_within_change: self.on_focus_within_change.clone(),
            entry: self.entry.clone(),
            traversal: self.traversal.clone(),
        }
    }
}

// ---------------------------------------------------------------------------
// Inspection
// ---------------------------------------------------------------------------

/// Follow `Shared` wrappers to the node that actually describes the element.
pub fn resolve<M>(n: &Node<M>) -> &Node<M> {
    let mut cur = n;
    while let Desc::Shared(inner) = &cur.desc {
        cur = &**inner;
    }
    cur
}

/// The `(type, name)` pair the reconciler matches on. `Shared` is transparent.
pub fn node_type<M>(n: &Node<M>) -> (ElemType, &'static str) {
    match &resolve(n).desc {
        Desc::Box(_) => (ElemType::Box, "Box"),
        Desc::TextRun(_) => (ElemType::TextRun, "TextRun"),
        Desc::Viewport(_) => (ElemType::Viewport, "Viewport"),
        Desc::Gesture(_) => (ElemType::Gesture, "Gesture"),
        Desc::Focusable(_) => (ElemType::Focusable, "Focusable"),
        Desc::Layer(_) => (ElemType::Layer, "Layer"),
        Desc::Host(_) => (ElemType::Host, "Host"),
        Desc::Provide(p) => (ElemType::Provide(p.key), "Provide"),
        Desc::LayoutReader(_) => (ElemType::LayoutReader, "LayoutReader"),
        Desc::Component(c) => (ElemType::Component(c.comp_type_id()), c.comp_name()),
        Desc::Shared(_) => unreachable!("resolve() removes Shared"),
    }
}

/// The key this node reconciles under: its own, or the wrapped node's.
pub fn node_key<M>(n: &Node<M>) -> Option<Key> {
    n.key.clone().or_else(|| resolve(n).key.clone())
}

pub(crate) fn component_of<M>(n: &Node<M>) -> Option<Rc<dyn AnyComponent<M>>> {
    match &resolve(n).desc {
        Desc::Component(c) => Some(c.clone()),
        _ => None,
    }
}

// ---------------------------------------------------------------------------
// Constructors
// ---------------------------------------------------------------------------

impl<M> Node<M> {
    pub fn new(desc: Desc<M>) -> Node<M> {
        Node {
            key: None,
            w: Sizing::Auto,
            h: Sizing::Auto,
            min_w: 0,
            priority: 0,
            min_h: 0,
            pointer: None,
            direction: None,
            theme: None,
            classes: None,
            anchor: None,
            on_scroll: None,
            desc,
            children: Vec::new(),
        }
    }

    /// A node that occupies nothing. Used by `if_` when the condition is false.
    pub fn nil() -> Node<M> {
        Node {
            key: None,
            w: Sizing::Cells(0),
            h: Sizing::Cells(0),
            min_w: 0,
            priority: 0,
            min_h: 0,
            pointer: None,
            direction: None,
            theme: None,
            classes: None,
            anchor: None,
            on_scroll: None,
            desc: Desc::Box(BoxProps::default()),
            children: Vec::new(),
        }
    }

    pub fn component<C: Component<M>>(c: C) -> Node<M> {
        Node::new(Desc::Component(Rc::new(c)))
    }

    /// Wrap in `Shared` so the reconciler can skip the subtree while the same
    /// instance is handed back. Hold the `Rc` in a field and hand out
    /// [`shared_rc`] clones of it; a fresh `Rc` each frame skips nothing.
    pub fn shared(self) -> Node<M> {
        Node::new(Desc::Shared(Rc::new(self)))
    }
}

/// Re-use an existing shared subtree. The reconciler skips it while the
/// instance is unchanged; reference identity is the only skip rule.
pub fn shared_rc<M>(rc: Rc<Node<M>>) -> Node<M> {
    Node::new(Desc::Shared(rc))
}

/// A column: children placed top to bottom.
pub fn col<M>() -> Node<M> {
    Node::new(Desc::Box(BoxProps {
        dir: Dir::Col,
        ..BoxProps::default()
    }))
}

/// A row: children placed left to right.
pub fn row<M>() -> Node<M> {
    Node::new(Desc::Box(BoxProps {
        dir: Dir::Row,
        ..BoxProps::default()
    }))
}

/// A stack: every child gets the whole rect, painted in order.
pub fn stack<M>() -> Node<M> {
    Node::new(Desc::Box(BoxProps {
        stack: true,
        ..BoxProps::default()
    }))
}

pub fn text<M>(s: impl AsRef<str>) -> Node<M> {
    Node::new(Desc::TextRun(TextProps {
        runs: Rc::from(vec![Run::plain(s)]),
        wrap: Wrap::None,
        elide: Elide::None,
        cursor: None,
        cursor_drawn: false,
        selection: None,
        block_caret: None,
    }))
}

/// A text run whose pieces are styled independently.
///
/// One logical string: it wraps and measures as a whole, and a wrap point may
/// fall inside a piece. Use this when the styling is *inside* the text —
/// a match highlight, a mnemonic, inline code in a sentence. When the pieces
/// are independently positioned instead, they are separate nodes in a `row()`,
/// which is layout rather than styling.
///
/// ```ignore
/// text_runs([Run::plain("Op"), Run::themed("e", "mnemonic"), Run::plain("n")])
/// ```
pub fn text_runs<M>(runs: impl IntoIterator<Item = Run>) -> Node<M> {
    Node::new(Desc::TextRun(TextProps {
        runs: Rc::from(runs.into_iter().collect::<Vec<_>>()),
        wrap: Wrap::None,
        elide: Elide::None,
        cursor: None,
        cursor_drawn: false,
        selection: None,
        block_caret: None,
    }))
}

pub fn viewport<M>(child: Node<M>) -> Node<M> {
    let mut n = Node::new(Desc::Viewport(ViewportProps::default()));
    n.children.push(child);
    n
}

pub fn gesture<M>(child: Node<M>) -> Node<M> {
    let mut n = Node::new(Desc::Gesture(GestureProps::default()));
    n.children.push(child);
    n
}

pub fn focusable<M>(child: Node<M>) -> Node<M> {
    let mut n = Node::new(Desc::Focusable(FocusProps::default()));
    n.children.push(child);
    n
}

/// Build a subtree from the constraints this node is given.
///
/// The builder runs during layout, may run more than once per frame under
/// intrinsic sizing, and may not call `set_state`.
pub fn layout_reader<M: 'static>(
    f: impl Fn(crate::render::object::LayoutInfo) -> Node<M> + 'static,
) -> Node<M> {
    Node::new(Desc::LayoutReader(LayoutReaderProps { build: Rc::new(f) }))
}

pub fn layer<M>() -> Node<M> {
    Node::new(Desc::Layer(LayerProps::default()))
}

/// Content the backend draws, given a rectangle.
pub fn host<M>(id: impl Into<HostId>) -> Node<M> {
    Node::new(Desc::Host(HostSpec::Plain(id.into())))
}

/// Content the application measures, paints and hit-tests itself.
///
/// The factory runs once per mount, so the leaf may hold state for as long as
/// the element lives — the same terms every built-in primitive has.
pub fn host_leaf<M>(f: impl Fn() -> Box<dyn crate::render::object::HostLeaf> + 'static) -> Node<M> {
    Node::new(Desc::Host(HostSpec::Leaf(Rc::new(f))))
}

/// [`host_leaf`] from a factory the application keeps.
///
/// Two `Leaf` specs are equal when they hold the *same* factory
/// (`Rc::ptr_eq`), so a description rebuilt every frame around a factory
/// made every frame would relayout the leaf every frame. An application that
/// describes a long-lived leaf — an editor pane, a terminal grid — keeps one
/// factory per leaf for as long as the leaf exists and hands it in here; the
/// object it makes is then created once per mount and pushed nothing, like
/// any other retained state.
pub fn host_object<M>(f: crate::render::object::HostObject) -> Node<M> {
    Node::new(Desc::Host(HostSpec::Leaf(f)))
}

// ---------------------------------------------------------------------------
// Builder methods
// ---------------------------------------------------------------------------

impl<M> Node<M> {
    pub fn key(mut self, k: impl Into<Key>) -> Self {
        self.key = Some(k.into());
        self
    }

    pub fn child(mut self, c: impl Into<Node<M>>) -> Self {
        self.children.push(c.into());
        self
    }

    pub fn children<I, N>(mut self, it: I) -> Self
    where
        I: IntoIterator<Item = N>,
        N: Into<Node<M>>,
    {
        self.children.extend(it.into_iter().map(Into::into));
        self
    }

    pub fn child_if(self, cond: bool, f: impl FnOnce() -> Node<M>) -> Self {
        if cond {
            self.child(f())
        } else {
            self
        }
    }

    /// Keep this node when `cond`, otherwise collapse it to [`Node::nil`].
    pub fn if_(self, cond: bool) -> Self {
        if cond {
            self
        } else {
            Node::nil()
        }
    }

    /// Tag this node and its descendants with a provenance name, which appears
    /// on every display-list item they produce.
    pub fn theme(mut self, name: impl AsRef<str>) -> Self {
        self.theme = Some(Rc::from(name.as_ref()));
        self
    }

    /// Name what this node is, for a backend's stylesheet to match on.
    pub fn classes(mut self, names: impl AsRef<str>) -> Self {
        self.classes = Some(Rc::from(names.as_ref()));
        self
    }

    pub fn scrollbar(mut self) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.scrollbar = true,
            _ => panic!("scrollbar() applies to Viewport nodes only"),
        }
        self
    }

    /// Keep the bar's column whether or not the bar is there.
    ///
    /// By default the gutter appears with the bar and goes with it, so a list
    /// that grows past its window reflows its content by a cell. Two things
    /// want the column reserved regardless: content that must not move when a
    /// row is added, and a window whose gutter is part of the frame around it
    /// — there the frame keeps drawing in the column when the bar does not,
    /// and a gutter that came and went would leave the bar beside the frame
    /// rather than on it. CSS spells the same thing `scrollbar-gutter:
    /// stable`.
    ///
    /// Implies [`scrollbar`](Node::scrollbar): a gutter is the bar's column,
    /// so asking for one asks for the bar. It composes with
    /// [`scrollbar_revealed`](Node::scrollbar_revealed) — a reserved column
    /// the bar is only drawn in on attention, which is what a window whose
    /// content reaches its last column wants.
    pub fn scrollbar_gutter(mut self) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => {
                p.scrollbar = true;
                p.stable_gutter = true;
            }
            _ => panic!("scrollbar_gutter() applies to Viewport nodes only"),
        }
        self
    }

    /// A bar that is only drawn while the caller says to — an *overlay* bar.
    ///
    /// **The window does not decide when.** What reveals an overlay bar is
    /// attention: the pointer over the region it belongs to, a selection that
    /// just moved, a scroll still settling. Only the first of those is a fact
    /// about the tree, and even that one is often the app's — a panel whose
    /// rows come from a plugin knows its own hover zones before the tree
    /// does — while the others are a clock the app already ticks. So the
    /// caller says *whether*, once per frame, and the window says what that
    /// means.
    ///
    /// What it means is three things. The bar is not drawn. It is not
    /// *there*: [`scrollbar`](Node::scrollbar)'s pre-propagation grab is off,
    /// because a bar nobody can see is a bar nobody should be able to catch by
    /// pressing the column it would have been in. And it takes **no gutter** —
    /// it floats over the window's last column rather than carving one out,
    /// which is what makes it an overlay and what keeps a bar that comes and
    /// goes from reflowing the row being reached for.
    ///
    /// **Floating means covering.** A cell in that column is painted over
    /// while the bar is up — fine when the column holds the padding a row
    /// usually ends in, and not fine when it holds something the reader needs
    /// (a button at the row's edge, the `…` that says the row was cut). A
    /// window whose content reaches its last column asks for
    /// [`scrollbar_gutter`](Node::scrollbar_gutter) as well: the two compose,
    /// and the pair is the combination that neither covers nor reflows — the
    /// column is reserved on every frame, and the bar appears in it on
    /// attention. The cost is that column, whether or not there is ever a bar.
    pub fn scrollbar_revealed(mut self, shown: bool) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => {
                p.scrollbar = true;
                p.overlay = true;
                p.bar_hidden = !shown;
            }
            _ => panic!("scrollbar_revealed() applies to Viewport nodes only"),
        }
        self
    }

    /// The bar, on terms the caller carries: `None` — drawn whenever the
    /// content overflows; `Some(shown)` — an overlay bar, drawn while
    /// `shown` (see [`scrollbar_revealed`](Node::scrollbar_revealed)).
    ///
    /// The `Option` is the point. A window deep inside a description does not
    /// know which surface it ended up on, and "does this surface hide its
    /// bars, and is one showing" is one answer handed down from wherever that
    /// *is* known — one value to thread, rather than a branch at every window.
    pub fn scrollbar_when(self, reveal: Option<bool>) -> Self {
        match reveal {
            None => self.scrollbar(),
            Some(shown) => self.scrollbar_revealed(shown),
        }
    }

    /// Name the bar's appearance, apart from the window's.
    ///
    /// [`theme`](Node::theme) tags a node *and its descendants*, so a window
    /// that named its bar that way would name its content too — and, because a
    /// region that names its appearance is a region that paints, would fill
    /// itself in the bar's colours behind everything in it. The bar is one
    /// item among the window's; this names that item and nothing else.
    pub fn scrollbar_theme(mut self, name: impl AsRef<str>) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.bar_theme = Some(Rc::from(name.as_ref())),
            _ => panic!("scrollbar_theme() applies to Viewport nodes only"),
        }
        self
    }

    /// Mark the region as text-selectable in the display list. The library
    /// holds no selection model; a backend that supports one reads this.
    pub fn selectable(mut self) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.selectable = true,
            _ => panic!("selectable() applies to Viewport nodes only"),
        }
        self
    }

    /// Bound the window's height, whatever the constraints allow.
    pub fn max_h(mut self, cells: u16) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.max_h = Some(cells),
            _ => panic!("max_h() applies to Viewport nodes only"),
        }
        self
    }

    /// Where the window starts. The initial value only: from the first layout
    /// on, the offset is framework-owned. See [`Scroll::Own`].
    pub fn scroll_at(mut self, x: u16, y: u32) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.scroll = Scroll::Own { x, y },
            _ => panic!("scroll_at() applies to Viewport nodes only"),
        }
        self
    }

    /// Controlled offset: the owner holds it and is told, through
    /// [`Node::on_scroll`], when it should change. Omit this and the element
    /// keeps its own. The same pattern as a list's `selected` / `on_select`;
    /// see [`Scroll::At`] for what the framework does with a wheel meanwhile,
    /// and for why the owner's value is never clamped.
    ///
    /// `offset` is in the unit the window counts: rows for a cell-scrolled
    /// window, items for an index-scrolled one.
    pub fn scroll(mut self, offset: u32) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.scroll = Scroll::At(offset),
            _ => panic!("scroll() applies to Viewport nodes only"),
        }
        self
    }

    /// Be told where the framework put the window: after a wheel, a press or
    /// drag on the bar, or an anchor command, with the new offset in the
    /// window's unit. The reporting half of [`Node::scroll`], and useful
    /// without it — an owner that only wants to know may listen without
    /// holding the offset.
    ///
    /// The report is the move the framework made, before any clamp of the
    /// owner's. For a controlled window the owner clamps and passes the value
    /// back through [`Node::scroll`]; for a framework-owned one the offset is
    /// already inside the window's own ceiling.
    pub fn on_scroll(mut self, f: impl Fn(u32) -> M + 'static) -> Self {
        match &self.desc {
            Desc::Viewport(_) => self.on_scroll = Some(Rc::new(f)),
            _ => panic!("on_scroll() applies to Viewport nodes only"),
        }
        self
    }

    /// Items held at the top of the window whatever the offset — sticky
    /// group headers, a scrolled tree's expanded ancestors. An index-scrolled
    /// window only; a cell-scrolled one has no items to pin.
    ///
    /// **The owner names them; the window makes room.** Only the application
    /// knows what "the header of the group the first row is in" means, so the
    /// indices come from it, and they are a function of the offset — the
    /// owner recomputes them whenever it is told the window moved. What the
    /// window does with them is arithmetic it can own: the pinned rows come
    /// off the top of the window, the contiguous run starts under them, the
    /// window it publishes to a [`layout_reader`] inside it is that run alone,
    /// and the ceiling is the smallest offset that fills what is left —
    /// `count - (rows - pinned)`, not `count - rows`. A bar that assumed the
    /// naive ceiling parked its thumb at the end of the track while the tree
    /// still had rows below.
    ///
    /// The builder inside draws the pinned rows itself, above the run the
    /// window hands it, because it is the one that knows what they look like;
    /// [`List`](crate::List) does exactly that for its own `pinned`. A pinned
    /// row is an ordinary row for the pointer: it is where layout put it, and
    /// its own handlers answer.
    ///
    /// Never the whole window: at most `rows - 1` are honoured, so that one
    /// row of the run is always on screen and the offset still means
    /// something.
    pub fn pinned(mut self, indices: &[u32]) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.pinned = Rc::from(indices),
            _ => panic!("pinned() applies to Viewport nodes only"),
        }
        self
    }

    /// [`Node::pinned`] as a function of the offset, which the window
    /// evaluates at layout — **the pins are layout's answer**, not a list the
    /// owner recomputes after being told where the window went. A tree's
    /// sticky ancestors are the expanded ancestors of the first row of the
    /// run, so they are known exactly when the offset is: in the window.
    ///
    /// The ceiling is the smallest offset whose run, under the pins *that
    /// offset* has, reaches the last item — which the window can search for
    /// only because it can ask this at an offset it is not at.
    pub fn pinned_at(self, f: impl Fn(u32) -> Rc<[u32]> + 'static) -> Self {
        self.pinned_by(PinnedAt(Rc::new(f)))
    }

    /// [`Node::pinned_at`] with the function already made, for a builder
    /// that describes the window more than once and must hand it the same
    /// function each time: the window compares it by identity.
    pub fn pinned_by(mut self, f: PinnedAt) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.pinned_at = Some(f),
            _ => panic!("pinned_by() applies to Viewport nodes only"),
        }
        self
    }

    /// Scroll by item index rather than by cell, over `count` items one cell
    /// tall. See [`Node::item_rows`] for taller ones.
    pub fn items(mut self, count: u32) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => {
                p.mode = ScrollMode::Items {
                    count,
                    height: ItemHeight::Cells(1),
                }
            }
            _ => panic!("items() applies to Viewport nodes only"),
        }
        self
    }

    /// How many cells one item occupies. Applies after [`Node::items`], which
    /// sets the count; uniform, and at least one.
    pub fn item_rows(self, height: u16) -> Self {
        self.item_height(ItemHeight::Cells(height.max(1)))
    }

    /// The same, for items whose height only layout knows: every item is laid
    /// out at the current width and the tallest sets the band.
    ///
    /// **What it costs, and when.** The measurement is O(count): every item is
    /// described and laid out, including the ones off screen, because "the
    /// tallest" is not a question the visible ones can answer. It is paid on
    /// the frames where the answer could have changed — when the window's
    /// width changes, and when this viewport's description is reconciled,
    /// which is to say whenever whatever builds the items rebuilt. It is
    /// **not** paid to scroll: the offset is an index and the band is cached
    /// against the width, so a wheel, a key or a reveal moves the window
    /// without describing anything off screen. Nor is it paid on a frame that
    /// only paints.
    ///
    /// A caller that can state the number should: see [`Node::item_rows`],
    /// which measures nothing at all.
    pub fn item_rows_measured(self) -> Self {
        self.item_height(ItemHeight::Measured)
    }

    fn item_height(mut self, height: ItemHeight) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => match p.mode {
                ScrollMode::Items { count, .. } => p.mode = ScrollMode::Items { count, height },
                ScrollMode::Cells => panic!("an item height applies after items()"),
            },
            _ => panic!("an item height applies to Viewport nodes only"),
        }
        self
    }

    /// Let the owner address this element's window by handle.
    pub fn anchor_to(mut self, a: std::rc::Rc<crate::behavior::Anchor>) -> Self {
        self.anchor = Some(a);
        self
    }

    pub fn w(mut self, s: Sizing) -> Self {
        self.w = s;
        self
    }

    pub fn h(mut self, s: Sizing) -> Self {
        self.h = s;
        self
    }

    /// Take a share of the parent's remaining main-axis extent.
    pub fn flex(mut self, n: u16) -> Self {
        self.w = Sizing::Flex(n);
        self.h = Sizing::Flex(n);
        self
    }

    /// Never narrower than this, whatever the sizing resolves to.
    pub fn min_w(mut self, cells: u16) -> Self {
        self.min_w = cells;
        self
    }

    /// Who keeps its size when there is not enough room: **higher yields last.**
    ///
    /// A row resolves its non-flex children against the space that is left, in
    /// declaration order, so the first-declared child gets its full ask and the
    /// last one gets the remainder. That is *placement*, and placement is not
    /// precedence — there was no way to say "size the right-hand side first,
    /// and let the left take what remains" without doing the arithmetic outside
    /// layout and passing in the answer.
    ///
    /// Two surfaces had already done exactly that (the status bar's reserved
    /// right side, the suggestion row's four columns, where the name is sized
    /// before the description absorbs the squeeze), which is what says this is
    /// a missing concept rather than two special cases.
    ///
    /// Default `0`. Equal priorities keep declaration order, so a tree that
    /// never sets this lays out exactly as before.
    pub fn priority(mut self, p: u8) -> Self {
        self.priority = p;
        self
    }

    /// Never shorter than this.
    pub fn min_h(mut self, cells: u16) -> Self {
        self.min_h = cells;
        self
    }

    fn box_props(&mut self) -> &mut BoxProps {
        match &mut self.desc {
            Desc::Box(p) => p,
            _ => panic!("this property applies to Box nodes only"),
        }
    }

    pub fn pad(mut self, x: u16, y: u16) -> Self {
        self.box_props().pad = Pad { x, y };
        self
    }

    pub fn gap(mut self, g: u16) -> Self {
        self.box_props().gap = g;
        self
    }

    /// Draw a box outline just inside this node's rectangle, and bound what is
    /// inside it to the remaining content rect.
    ///
    /// The clip comes with the border on purpose. Content laid out in a
    /// bordered box can still be given a rectangle that reaches the ring — an
    /// unsatisfiable [`min_w`](Node::min_w) floor is the usual way — and
    /// without a bound it paints over the frame, turning a corner into a
    /// letter. Call [`clip(false)`](Node::clip) to keep the border and drop the
    /// bound.
    pub fn border(self) -> Self {
        self.border_style(crate::render::spec::BorderStyle::Plain)
    }

    /// The same, in a named corner style.
    ///
    /// A plugin panel's card and labelled section are rounded — they always
    /// have been, in the painter this replaces — and the editor's chrome is
    /// plain. Which one a box wears is the description's to say, not the
    /// backend's to assume.
    pub fn border_style(mut self, style: crate::render::spec::BorderStyle) -> Self {
        let p = self.box_props();
        p.border = Some(style);
        p.clip = true;
        self
    }

    /// Break onto a new line when the next child would not fit.
    ///
    /// CSS calls this `flex-wrap: wrap`, and the shape is the same: children
    /// are never split — a break happens at a child boundary — so a group that
    /// must stay together is a nested non-wrapping box. A child wider than the
    /// whole container gets a line to itself and overflows it, which is the
    /// honest answer; the alternative is silently shrinking something that
    /// said how wide it was.
    ///
    /// **`Flex` on the main axis is treated as `Auto` in a wrapping box.** A
    /// flexible child absorbs the remainder of its line, so one of them makes
    /// every line the full width and there is nothing left to wrap. The two
    /// features answer opposite questions — "fill the row" and "let the row
    /// become as many rows as it needs" — and a container honouring both would
    /// silently do neither.
    ///
    /// No effect on a [`stack`](crate::stack), whose children all get the
    /// whole rect.
    pub fn wrap_children(mut self) -> Self {
        self.box_props().wrap = true;
        self
    }

    /// Lay this row's children on `columns`: child *i* is as wide as column
    /// *i* comes out at the width this row is laid out at, whatever its own
    /// sizing says, with the box's [`gap`](Self::gap) between them. Children
    /// past the last column are sized as usual.
    ///
    /// Give every row of a table — and its header — the same `Rc`, and their
    /// cells line up. A cell that does not fit its column is cut the way its
    /// own text says ([`Elide`]).
    pub fn columns(mut self, columns: Rc<Columns>) -> Self {
        self.box_props().columns = Some(columns);
        self
    }

    /// Settle a wrapping box's lines against the end of the main axis.
    ///
    /// The answer to "flush right while they fit, wrapped from the left when
    /// they do not" — which is otherwise two layouts a caller has to choose
    /// between by measuring. Only read when the box wraps.
    pub fn justify_end(mut self) -> Self {
        self.box_props().justify = Justify::End;
        self
    }

    /// Bound what descendants may paint and hit to this box's content rect.
    ///
    /// Implied by [`border`](Node::border); set it explicitly for an unbordered
    /// box whose children must not escape — a pane in a split grid, a cell in a
    /// table.
    pub fn clip(mut self, on: bool) -> Self {
        self.box_props().clip = on;
        self
    }

    pub fn align(mut self, a: Align) -> Self {
        self.box_props().align = a;
        self
    }

    /// Paint this box's ground as a wash rather than a fill: its theme's
    /// background is laid over whatever was painted under it, and the text
    /// there stays. A fill is a region that paints; a wash is a region that
    /// *inherits* — the region form of a run that inherits its background.
    /// What a drop target's highlight over a pane's text is.
    pub fn wash(mut self) -> Self {
        self.box_props().wash = true;
        self
    }

    /// Paint this box's ground by **tiling `glyph` across its rectangle**,
    /// instead of filling it blank.
    ///
    /// A rule is as wide as the space it is given, and it must not be the
    /// thing that decides how wide that is. Stated as text of a computed
    /// length — `"─".repeat(n)` — it is both: it needs `n` from the caller,
    /// and once built it measures `n` wide, so under an [`Sizing::Auto`]
    /// parent it sets the very width it was asked about. That is what kept
    /// an anchored panel's box measuring to the frame rather than to its
    /// content.
    ///
    /// Stated as a ground, it is neither. Leave its extent along the rule
    /// [`Sizing::Auto`]: a box with no children measures nothing there, so it
    /// contributes nothing to its container's intrinsic measure, and the
    /// container's [`Align::Stretch`] then widens it to whatever the
    /// container settled on. (Not [`Sizing::Flex`] — on a container's cross
    /// axis a flexible child is measured at the whole extent whether or not
    /// that extent is definite, which is the loop again.) The backend decides
    /// what "tiled" means: the terminal repeats the cluster, and a DOM
    /// backend is free to draw a line and ignore the glyph entirely.
    ///
    /// Naming a rule makes the box paint, the way naming a theme or a class
    /// does.
    pub fn rule(mut self, glyph: impl Into<std::rc::Rc<str>>) -> Self {
        self.box_props().rule = Some(glyph.into());
        self
    }

    /// Place the text cursor at this byte of the run's logical string.
    ///
    /// The row and column it lands on are the wrap's to decide; see
    /// [`TextProps::cursor`].
    pub fn cursor_byte(mut self, byte: usize) -> Self {
        match &mut self.desc {
            Desc::TextRun(p) => p.cursor = Some(byte),
            _ => panic!("cursor_byte() applies to TextRun nodes only"),
        }
        self
    }

    /// Say that this run draws its own caret where its
    /// [`cursor_byte`](Node::cursor_byte) is: see [`TextProps::cursor_drawn`].
    pub fn cursor_drawn(mut self) -> Self {
        match &mut self.desc {
            Desc::TextRun(p) => p.cursor_drawn = true,
            _ => panic!("cursor_drawn() applies to TextRun nodes only"),
        }
        self
    }

    /// Select this byte range of the run's logical string, washing its ground
    /// in `theme` across every row the wrap put those bytes on.
    ///
    /// The companion of [`cursor_byte`](Node::cursor_byte), and stated the same
    /// way for the same reason: see [`TextProps::selection`]. An empty or
    /// reversed range selects nothing.
    ///
    /// The theme is named here rather than inherited because a wash in the
    /// run's own theme is a wash in the ground already under it, which is no
    /// selection at all.
    /// Draw the caret at this byte as a washed cell in `theme`, instead of as
    /// the terminal's cursor.
    ///
    /// See [`TextProps::block_caret`] for why this is not a one-byte
    /// selection.
    pub fn block_caret_byte(mut self, byte: usize, theme: impl AsRef<str>) -> Self {
        match &mut self.desc {
            Desc::TextRun(p) => {
                p.block_caret = Some((
                    byte,
                    crate::render::spec::ThemeKey(Some(Rc::from(theme.as_ref()))),
                ))
            }
            _ => panic!("block_caret_byte() applies to TextRun nodes only"),
        }
        self
    }

    pub fn selection_bytes(
        mut self,
        bytes: std::ops::Range<usize>,
        theme: impl AsRef<str>,
    ) -> Self {
        match &mut self.desc {
            Desc::TextRun(p) => {
                p.selection = Some((
                    bytes,
                    crate::render::spec::ThemeKey(Some(Rc::from(theme.as_ref()))),
                ))
            }
            _ => panic!("selection_bytes() applies to TextRun nodes only"),
        }
        self
    }

    /// Which end of this run survives a width it did not ask for.
    ///
    /// See `Elide`. A no-op on anything but a text run, and on a wrapped one.
    /// Which way this window scrolls: the axis its offset counts along, its
    /// affordance is drawn on, and its wheel and [`Anchor`](crate::behavior::Anchor)
    /// commands move it in. Default [`Axis::Vertical`](crate::event::Axis).
    ///
    /// **The axis is the window's, not the command's.** `Anchor::reveal_key`
    /// means "move the target's window so this is inside it", and which way
    /// that is has exactly one right answer — the one the window scrolls. A
    /// caller that had to say would be a caller that could say wrong, and
    /// every command would need a second spelling.
    ///
    /// A horizontal window's affordance is not a bar. Its content is on the
    /// rows a bar would need, so `scrollbar` emits [`Draw::Overflow`](crate::Draw)
    /// caps over its first and last cell instead.
    pub fn scroll_axis(mut self, a: crate::event::Axis) -> Self {
        if let Desc::Viewport(p) = &mut self.desc {
            p.axis = a;
        }
        self
    }

    /// What an overflow cap paints in while the pointer is on it. Falls back
    /// to [`Node::scrollbar_theme`] when unset.
    ///
    /// A cap is a button, so it lights like one; and because the library is
    /// what knows the pointer is on it (the cap is not a node — it exists
    /// because the *window* knows there is more that way), the library is what
    /// picks between the two names the surface gave it.
    pub fn scrollbar_hover_theme(mut self, name: impl AsRef<str>) -> Self {
        match &mut self.desc {
            Desc::Viewport(p) => p.bar_hover_theme = Some(Rc::from(name.as_ref())),
            _ => panic!("scrollbar_hover_theme() applies to Viewport nodes only"),
        }
        self
    }

    /// How far a press on an overflow cap moves the window, in the unit its
    /// offset counts. Default: one windowful.
    ///
    /// **A policy, not a measurement.** A windowful is what pressing a
    /// scrollbar's track means, and it is the right default for a window onto
    /// a document. It is the wrong one for a strip of tabs, where the cap is a
    /// nudge and a screenful skips past everything you were looking for — so
    /// the surface that has an opinion states it, in cells it chose rather
    /// than in cells it measured.
    pub fn scroll_step(mut self, cells: u16) -> Self {
        if let Desc::Viewport(p) = &mut self.desc {
            p.step = cells;
        }
        self
    }

    /// How far one wheel notch moves this window, in the unit its offset
    /// counts (an item for an index-scrolled window, a cell otherwise).
    /// Default: what the host says a notch is worth.
    ///
    /// **A notch, not a delta.** A host that walks a multi-line notch one
    /// line at a time hands the window several small deltas for one turn of
    /// the wheel; a window with this set moves `units` for the first and
    /// reports the notch taken whole ([`Dispatch::wheel_whole`]), so the host
    /// stops walking the rest. It is for a surface whose rows are the thing
    /// read — a board of cards, a table — where three rows a notch skips past
    /// what the reader was following.
    ///
    /// [`Dispatch::wheel_whole`]: crate::Dispatch::wheel_whole
    pub fn wheel_notch(mut self, units: u16) -> Self {
        if let Desc::Viewport(p) = &mut self.desc {
            p.notch = units;
        }
        self
    }

    /// How wide one overflow cap is, in cells. Default: one.
    ///
    /// **A cap is a button, and a button is as wide as the buttons beside
    /// it.** One cell is enough to say "there is more this way", and it is
    /// what a window whose neighbours are content wants. A window whose
    /// neighbours are *buttons* — the tab strip, whose `+` is a padded label —
    /// wants a cap the pointer meets at the same size, so it says so here and
    /// the measure reserves that many cells at each end instead of one.
    pub fn scroll_cap_width(mut self, cells: u16) -> Self {
        if let Desc::Viewport(p) = &mut self.desc {
            p.cap = cells;
        }
        self
    }

    pub fn elide(mut self, e: Elide) -> Self {
        if let Desc::TextRun(t) = &mut self.desc {
            t.elide = e;
        }
        self
    }

    /// Break lines too long for the width, at word boundaries.
    pub fn wrap(self) -> Self {
        self.wrapping(Wrap::Word)
    }

    /// Wrap, and start every continuation row at the line's own leading
    /// indent — see [`Wrap::Hanging`].
    pub fn wrap_hanging(self) -> Self {
        self.wrapping(Wrap::Hanging)
    }

    pub fn wrapping(mut self, w: Wrap) -> Self {
        match &mut self.desc {
            Desc::TextRun(p) => p.wrap = w,
            _ => panic!("wrap() applies to TextRun nodes only"),
        }
        self
    }

    fn gesture_props(&mut self) -> &mut GestureProps<M> {
        match &mut self.desc {
            Desc::Gesture(p) => p,
            _ => panic!("listeners apply to Gesture nodes only"),
        }
    }

    /// Listen on the way up: target first, then each ancestor.
    pub fn on(mut self, kind: GestureKind, h: Handler<M>) -> Self {
        self.gesture_props().listeners.push(Listener {
            kind,
            capture: false,
            handler: h,
        });
        self
    }

    /// Listen on the way down: each ancestor before the target.
    pub fn on_capture(mut self, kind: GestureKind, h: Handler<M>) -> Self {
        self.gesture_props().listeners.push(Listener {
            kind,
            capture: true,
            handler: h,
        });
        self
    }

    pub fn on_click(self, f: impl Fn(&Event) -> M + 'static) -> Self {
        self.on(GestureKind::Click, Rc::new(move |e| Some(f(e))))
    }

    /// The pointer entered this node. Fired on the node itself, not propagated —
    /// hover is a statement about one node. A component that draws a hover
    /// indicator mirrors this into its own state, the way a focus indicator
    /// mirrors `on_focus_change`.
    pub fn on_enter(self, h: Handler<M>) -> Self {
        self.on(GestureKind::Enter, h)
    }

    /// The pointer left this node. The partner of `on_enter`.
    pub fn on_leave(self, h: Handler<M>) -> Self {
        self.on(GestureKind::Leave, h)
    }

    /// Lay this node and its descendants out right to left (`true`) or left
    /// to right (`false`), whichever way the UI runs.
    ///
    /// In a right-to-left UI every box is mirrored and every row of text
    /// starts at the right. That is right for the UI's own words, and wrong
    /// for a row that is wholly in another script — an English command name
    /// in a Hebrew UI, its key binding and its description — which reads as
    /// a left-to-right line: starting at the left, its columns in their
    /// left-to-right order. This says so for one subtree: its boxes are
    /// placed, and its text starts and takes its neutral direction, as the
    /// node says. A descendant can say otherwise again.
    pub fn direction(mut self, rtl: bool) -> Self {
        self.direction = Some(rtl);
        self
    }

    /// Whether pointer hits stop here.
    ///
    /// Applies to any node, not only a `Gesture`: see [`Node::pointer`].
    pub fn pointer_mode(mut self, m: PointerMode) -> Self {
        self.pointer = Some(m);
        self
    }

    fn focus_props(&mut self) -> &mut FocusProps<M> {
        match &mut self.desc {
            Desc::Focusable(p) => p,
            _ => panic!("focus properties apply to Focusable nodes only"),
        }
    }

    pub fn autofocus(mut self) -> Self {
        self.focus_props().autofocus = true;
        self
    }

    pub fn focus_scope(mut self) -> Self {
        self.focus_props().scope = true;
        self
    }

    pub fn ordinal(mut self, n: i32) -> Self {
        self.focus_props().ordinal = Some(n);
        self
    }

    /// Reachable by pointer, skipped by traversal.
    pub fn skip_traversal(mut self) -> Self {
        self.focus_props().skip = true;
        self
    }

    /// Traversal *entering* this subtree from outside lands on the stop
    /// `key` names, rather than on the first stop in its direction of travel.
    ///
    /// A group with a cursor — a card list whose selected card is the one
    /// the arrows move, a radio group, a tab strip — is entered at the cursor
    /// from either side, and stepped through in reading order once inside.
    /// The key names an element inside the subtree that is on the ring; if
    /// it names nothing, or nothing on the ring, traversal enters where it
    /// would have.
    pub fn enters_at(mut self, key: crate::key::Key) -> Self {
        self.focus_props().entry = Some(key);
        self
    }

    /// Traversal inside this subtree follows `policy` — Tab, Shift+Tab and the
    /// arrows alike, from any element in it.
    ///
    /// Which stop a move reaches is a property of the surface, not of the
    /// application: a form reads in order, a grid of buttons or a two-column
    /// dialog moves by where things are. The nearest ancestor that declares a
    /// policy decides; with none declared, the one installed with
    /// [`crate::Ui::set_traversal_policy`] does.
    pub fn traversal(mut self, policy: impl crate::focus::TraversalPolicy + 'static) -> Self {
        self.focus_props().traversal = Some(Rc::new(policy));
        self
    }

    /// Rebuild when focus enters or leaves this subtree.
    pub fn focus_within(mut self) -> Self {
        self.focus_props().focus_within = true;
        self
    }

    /// Be told when focus enters this subtree (`FocusGained`) or leaves it
    /// (`FocusLost`) — a move *within* the subtree is neither. Implies
    /// [`Self::focus_within`].
    ///
    /// [`Self::on_focus_change`] answers for this element alone. A surface
    /// whose keyboard is a subtree — a panel, whose controls are its
    /// descendants — asks this instead: a layer opening over it takes focus
    /// out of the subtree without any control in it changing, and closing
    /// that layer brings focus back in the same way.
    pub fn on_focus_within_change(mut self, f: impl Fn(&Event) -> Option<M> + 'static) -> Self {
        let p = self.focus_props();
        p.focus_within = true;
        p.on_focus_within_change = Some(Rc::new(f));
        self
    }

    pub fn on_key(mut self, f: impl Fn(&Event) -> Option<M> + 'static) -> Self {
        self.focus_props().on_key.push(Rc::new(f));
        self
    }

    pub fn on_focus_change(mut self, f: impl Fn(&Event) -> Option<M> + 'static) -> Self {
        self.focus_props().on_focus_change = Some(Rc::new(f));
        self
    }

    /// Read a chord as an intent, for this subtree only.
    pub fn shortcut(mut self, key: crate::event::KeyPress, intent: crate::focus::Intent) -> Self {
        self.focus_props()
            .shortcuts
            .push(crate::focus::Shortcut::new(key, intent));
        self
    }

    /// How this part of the interface carries out an intent.
    pub fn action(
        mut self,
        intent: crate::focus::Intent,
        f: impl Fn(&Event) -> M + 'static,
    ) -> Self {
        self.focus_props()
            .actions
            .push((intent, Rc::new(move |e| Some(f(e)))));
        self
    }

    /// As `action`, for a handler that may decline to produce a message.
    pub fn action_handler(mut self, intent: crate::focus::Intent, h: Handler<M>) -> Self {
        self.focus_props().actions.push((intent, h));
        self
    }

    /// A key listener offered on the way *down*, root to target, before the
    /// focused element sees the key.
    ///
    /// **The pointer has had this since the hit path was written; keys did
    /// not, and the asymmetry is not principled.** A surface-level policy — a
    /// plugin's mode binding, a dialog's own chord — has to be able to pre-empt
    /// a focused control without swallowing every key that control would have
    /// handled, and a bubble listener can only do the second. Without it a
    /// surface that wants to reserve one key has to claim them all, which is
    /// exactly why the editor's plugin panels and settings dialog swallow
    /// everything today.
    ///
    /// Same `Ctl` and the same stop semantics as the bubble leg: calling
    /// `e.stop()` here ends propagation before the focused element runs.
    pub fn on_key_capture(mut self, f: impl Fn(&Event) -> Option<M> + 'static) -> Self {
        self.focus_props().on_key_capture.push(Rc::new(f));
        self
    }

    pub fn on_key_handler(mut self, h: Handler<M>) -> Self {
        self.focus_props().on_key.push(h);
        self
    }

    pub fn on_focus_handler(mut self, h: Handler<M>) -> Self {
        self.focus_props().on_focus_change = Some(h);
        self
    }

    fn layer_props(&mut self) -> &mut LayerProps<M> {
        match &mut self.desc {
            Desc::Layer(p) => p,
            _ => panic!("layer properties apply to Layer nodes only"),
        }
    }

    /// Match the anchor on the axis the placement leaves free.
    ///
    /// The `Align::Stretch` spelling of [`Node::align_to_anchor`], kept
    /// because "as wide as the thing it hangs off" reads better at the call
    /// site than an alignment does.
    pub fn stretch_to_anchor(self) -> Self {
        self.align_to_anchor(Align::Stretch)
    }

    /// How this layer sits against its anchor on the free axis. See
    /// [`LayerProps::align`].
    pub fn align_to_anchor(mut self, a: Align) -> Self {
        self.layer_props().align = Some(a);
        self
    }

    pub fn anchor(mut self, a: Anchor) -> Self {
        self.layer_props().anchor = a;
        self
    }

    pub fn place(mut self, p: Place) -> Self {
        self.layer_props().place = p;
        self
    }

    pub fn fit(mut self, f: Fit) -> Self {
        self.layer_props().fit = f;
        self
    }

    /// Confine this layer to the region carrying `key`, rather than the frame.
    /// See [`LayerProps::within`].
    pub fn within(mut self, key: crate::key::Key) -> Self {
        self.layer_props().within = Some(key);
        self
    }

    /// Confine this layer's focus traversal to the element carrying `key`,
    /// rather than to the layer's own subtree. See [`LayerProps::scope`].
    pub fn scope_at(mut self, key: crate::key::Key) -> Self {
        self.layer_props().scope = Some(key);
        self
    }

    /// Where this layer's real anchor is relative to the rectangle it named.
    /// See [`LayerProps::offset`].
    pub fn offset(mut self, dx: i16, dy: i16) -> Self {
        self.layer_props().offset = (dx, dy);
        self
    }

    pub fn modality(mut self, m: Modality) -> Self {
        self.layer_props().modality = m;
        self
    }

    pub fn scrim(mut self, s: Option<Scrim>) -> Self {
        self.layer_props().scrim = s;
        self
    }

    pub fn dismiss(mut self, d: Dismiss) -> Self {
        self.layer_props().dismiss = d;
        self
    }

    pub fn on_dismiss(mut self, f: impl Fn(&Event) -> M + 'static) -> Self {
        self.layer_props().on_dismiss = Some(Rc::new(move |e| Some(f(e))));
        self
    }

    /// As `on_dismiss`, for a handler that may decline to produce a message.
    pub fn on_dismiss_handler(mut self, h: Handler<M>) -> Self {
        self.layer_props().on_dismiss = Some(h);
        self
    }
}

/// A build context accepts any component as a node.
pub trait ComponentExt<M>: Component<M> + Sized {
    fn node(self) -> Node<M> {
        Node::component(self)
    }
}

impl<M, C: Component<M>> ComponentExt<M> for C {}

// ---------------------------------------------------------------------------
// Descriptions become render objects
// ---------------------------------------------------------------------------

/// Create if there is nothing there yet, otherwise push the changed props into
/// what is already there. Updating in place is what preserves retained state: a
/// viewport's scroll offset, a text run's wrapped rows, a host leaf's handle.
fn sync<T: crate::render::object::RenderObject + 'static>(
    obj: Option<&mut dyn crate::render::object::RenderObject>,
    make: impl FnOnce() -> T,
    update: impl FnOnce(&mut T),
) -> Option<Box<dyn crate::render::object::RenderObject>> {
    match obj {
        Some(o) => {
            if let Some(t) = o.as_any_mut().downcast_mut::<T>() {
                update(t);
            }
            None
        }
        None => Some(Box::new(make())),
    }
}

impl<M: 'static> Desc<M> {
    /// The one place in the library that knows which description produces which
    /// render object.
    ///
    /// Everything downstream — layout, paint, hit-testing, focus, input routing
    /// — asks the object rather than the description, so adding a primitive
    /// means adding a variant, a render object, and one arm here.
    pub(crate) fn sync_render(
        &self,
        obj: Option<&mut dyn crate::render::object::RenderObject>,
    ) -> Option<Box<dyn crate::render::object::RenderObject>> {
        use crate::render::object::FocusReg;
        use crate::render::prim::{
            BoxRender, FocusRender, GestureRender, LayerRender, ReaderRender, TextRender,
            ViewportRender,
        };
        match self {
            Desc::Box(p) => sync(
                obj,
                || BoxRender { props: p.clone() },
                |o| o.props = p.clone(),
            ),
            // Replacing the props leaves the shaped rows describing the old
            // ones, so the cache is marked stale unless the props are
            // unchanged. See `TextRender::stale`.
            Desc::TextRun(p) => sync(
                obj,
                || TextRender::new(p.clone()),
                |o: &mut TextRender| {
                    if o.props != *p {
                        o.props = p.clone();
                        o.stale = true;
                    }
                },
            ),
            // **A new description may describe new items, and a measured band
            // is a measurement of the items.** The band is cached against the
            // width, which catches a resize; nothing about the width catches a
            // card whose text grew a line. What does is this: a description
            // arriving at all means whatever builds the items ran again, so the
            // measurement it produced is no longer known to hold. Dropping it
            // here is conservative — a rebuild that changed only which row is
            // hovered pays for a measurement that returns the same number — and
            // it is the only signal at this level that never misses a change.
            // The `Cells` path has no band and reads none of this.
            Desc::Viewport(p) => sync(
                obj,
                || ViewportRender::new(p.clone()),
                |o| o.set_props(p.clone()),
            ),
            // A gesture is a pointer region and a listener list; whether it
            // absorbs a hit is `Node::pointer`, which any node carries.
            Desc::Gesture(_) => sync(obj, || GestureRender, |_| {}),
            Desc::Focusable(f) => {
                let reg = FocusReg {
                    ordinal: f.ordinal,
                    skip: f.skip,
                    scope: f.scope,
                    focus_within: f.focus_within,
                    autofocus: f.autofocus,
                    entry: f.entry.clone(),
                };
                sync(
                    obj,
                    || FocusRender { reg: reg.clone() },
                    |o| o.reg = reg.clone(),
                )
            }
            Desc::Layer(l) => sync(
                obj,
                || LayerRender::from_props(l),
                |o| *o = LayerRender::from_props(l),
            ),
            // A host leaf is opaque to the library: it owns its own state and
            // there are no props to push into it. A plain host's one prop is
            // its id, which is what the painter is asked to paint: a
            // description that names another host in the same place (a panel
            // whose picture or embedded window changed) must say so.
            Desc::Host(h) => match (obj, h) {
                (Some(o), HostSpec::Plain(id)) => {
                    if let Some(p) = o
                        .as_any_mut()
                        .downcast_mut::<crate::render::object::PlainHost>()
                    {
                        p.id = *id;
                    }
                    None
                }
                (Some(_), HostSpec::Leaf(_)) => None,
                (None, _) => Some(h.make()),
            },
            // The builder is a new closure over new state every build, so a
            // description change has to re-run it even when the constraints are
            // unchanged. Only the framework knows the description changed.
            Desc::LayoutReader(_) => sync(obj, ReaderRender::default, |o: &mut ReaderRender| {
                o.invalidate()
            }),
            // Identity or data, but no geometry: the render tree skips these.
            Desc::Provide(_) | Desc::Shared(_) | Desc::Component(_) => None,
        }
    }
}

/// A node's own size request, looking through a `Shared` wrapper.
pub(crate) fn node_sizing<M>(n: &Node<M>) -> (Sizing, Sizing) {
    let inner = resolve(n);
    (
        if n.w == Sizing::Auto { inner.w } else { n.w },
        if n.h == Sizing::Auto { inner.h } else { n.h },
    )
}

/// Whether a description change can move anything.
///
/// Not "did the description change": a pointer mode, a key listener or a
/// dismissal rule changes what a node *does* without changing where anything
/// sits. Those reach the render object regardless; this decides only whether
/// the layout pass has to run again.
pub(crate) fn layout_relevant_changed<M>(old: &Node<M>, new: &Node<M>) -> bool {
    if node_sizing(old) != node_sizing(new) {
        return true;
    }
    match (&resolve(old).desc, &resolve(new).desc) {
        (Desc::Box(a), Desc::Box(b)) => a != b,
        (Desc::TextRun(a), Desc::TextRun(b)) => a != b,
        (Desc::Viewport(a), Desc::Viewport(b)) => a != b,
        (Desc::Layer(a), Desc::Layer(b)) => !a.geom_eq(b),
        (Desc::Host(a), Desc::Host(b)) => a != b,
        // Gesture, Focusable, Provide, LayoutReader and Component have no
        // geometry of their own; theirs comes from their children.
        _ => false,
    }
}
