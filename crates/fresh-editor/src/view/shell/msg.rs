//! What a handler in the shell's tree returns.
//!
//! `fresh-ui` handlers produce a message; the application applies it. In the
//! editor that message cannot simply *be* an [`Action`]: `Action` is the
//! rebinding and serialization currency, so it deliberately carries no
//! positional variants — no click-at-byte, no drag-to-offset, no
//! select-tab-(leaf, index). Those are UI facts, meaningful only to this
//! frame, and putting them in `Action` would pollute the keybinding namespace
//! with things nobody can bind.
//!
//! So the tree's message type wraps it. Everything a user could bind stays an
//! `Action` and goes through the existing pipeline untouched; everything
//! positional is a `Ui` variant that `update` consumes and never serializes.
//! The library's own demo makes the same split for the same reason.

use crate::input::keybindings::Action;
use crate::model::event::LeafId;

/// A message from the shell's widget tree.
impl UiMsg {
    /// Whether applying this message can change nothing the *routing* of the
    /// next input reads. See [`UiFact::is_pointer_transient`].
    pub fn is_pointer_transient(&self) -> bool {
        match self {
            UiMsg::Action(_) => false,
            UiMsg::Ui(f) => f.is_pointer_transient(),
        }
    }
}

impl UiFact {
    /// **The facts a pointer produces on its way somewhere.** A hover moves a
    /// highlight, a wheel moves a window the tree already owns, a grip's
    /// press and drag move a divider while the grip holds the pointer — none
    /// of them changes which surface the *next* input is routed to, so none
    /// leaves the description stale for routing. Everything else does: a
    /// press that focuses a pane, a fact that opens or closes a layer, an
    /// action.
    ///
    /// The line is drawn here rather than at the event, because a motion
    /// event's facts can open a submenu (`Hover`'s menu reaction, which marks
    /// the description stale itself when it does) and a press's can move
    /// nothing but a thumb.
    pub fn is_pointer_transient(&self) -> bool {
        matches!(
            self,
            UiFact::Hover(_)
                | UiFact::PaneContentDrag { .. }
                | UiFact::PaneTabDrag { .. }
                | UiFact::PaneTabsWheel { .. }
                | UiFact::PaneTabsPan { .. }
                | UiFact::PaneScrollbarPress { .. }
                | UiFact::PaneScrollbarHover(_)
                | UiFact::PaneScrollbarDrag { .. }
                | UiFact::PaneScrollbarRelease { .. }
                | UiFact::PaneWheel { .. }
                | UiFact::PanePan { .. }
                | UiFact::CardPreviewScroll(_)
                | UiFact::ExplorerResizeBegin { .. }
                | UiFact::SectionResizeBegin { .. }
                | UiFact::ExplorerWheel { .. }
                | UiFact::ExplorerScrollTo(_)
                | UiFact::DockHover(_)
                | UiFact::DockResizeBegin
                | UiFact::GripDrag { .. }
                | UiFact::ThemeInfoButtonHover(_)
                | UiFact::SeparatorPress { .. }
                | UiFact::SeparatorHover(..)
                | UiFact::SettingsDialogHover(_)
                | UiFact::SettingsButtonHover(_)
                | UiFact::WidgetPopupHover { .. }
                | UiFact::WidgetHover { .. }
                | UiFact::WidgetWheel { .. }
                | UiFact::WidgetProseDrag { .. }
                | UiFact::WidgetProseRelease { .. }
                | UiFact::SettingsItemHover(_)
                | UiFact::SettingsInheritHover(_)
                | UiFact::SettingsResetHover(_)
                | UiFact::SettingsEntryItemHover(_)
                | UiFact::SettingsEntryButtonHover(_)
        )
    }
}

#[derive(Clone, Debug)]
pub enum UiMsg {
    /// Something the user could have bound a key to. Applied through the
    /// existing `handle_action` pipeline, which is unchanged by this
    /// migration.
    Action(Action),
    /// A UI fact with no meaning outside this frame. Consumed where messages
    /// are applied and never serialized.
    ///
    Ui(UiFact),
}

/// The positional half: facts about *where*, which never become keybindings.
///
/// `PartialEq` but not `Eq`: `HoverTarget` carries paths and is only partially
/// comparable, and tests compare facts.
#[derive(Clone, Debug, PartialEq)]
pub enum UiFact {
    /// Part of a chord a panel's mode binds; see `panel::Keymap::chord`.
    ChordPending {
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    },
    /// A key continued none of the pending prefix.
    ChordAbandoned,
    /// A press on a markdown document's prose, carrying the **byte of the
    /// document** under the pointer — `Event::text_byte`, answered by the
    /// wrapped run from the rows layout shaped. What replaces
    /// `position_markdown_text_cursor_from_click`'s (reflowed line, byte in
    /// line) pair and the arena it resolved them against.
    WidgetProsePress {
        slot: super::widgets::Slot,
        widget: String,
        byte: usize,
        mods: fresh_ui::Mods,
    },
    /// The pointer moved with the prose's press still held: the run captured
    /// it, so this arrives wherever the pointer went, and the byte is the
    /// document's — or `None` off the run, where `above` says which of its two
    /// ends the drag reaches. Transient: it moves a selection, never the
    /// routing.
    WidgetProseDrag {
        slot: super::widgets::Slot,
        widget: String,
        byte: Option<usize>,
        /// The pointer is above the run's first row rather than past its last.
        /// Off the run is one of its ends and only the description knows
        /// which: the applier has the document, not where the pointer went.
        above: bool,
    },
    /// The prose's press was released. The run held the pointer through the
    /// drag; this is where the host stops treating moves as a selection.
    WidgetProseRelease {
        slot: super::widgets::Slot,
        widget: String,
    },
    /// A press picked up a `draggable` tree row (`WidgetEvent::drag_source`).
    /// The row took the pointer as a drag (`fresh_ui::Event::start_drag`);
    /// `event`, `byte` and `clicks` are the press whole — what a release
    /// back on the row delivers as its click.
    WidgetDragStart {
        slot: super::widgets::Slot,
        event: crate::widgets::WidgetEvent,
        byte: Option<usize>,
        clicks: u8,
    },
    /// A drag came onto a row that takes drops: the row's hover, and the
    /// drag has now been somewhere other than where it started if `event`
    /// names another row — from then on the plugin hears where it is.
    WidgetDragOver {
        slot: super::widgets::Slot,
        event: crate::widgets::WidgetEvent,
    },
    /// A drag went off a row that takes drops.
    WidgetDragLeave {
        slot: super::widgets::Slot,
        event: crate::widgets::WidgetEvent,
    },
    /// A drag was released on a row that takes drops; `event` is that row's
    /// `select`. The drag itself ends when the tree's does
    /// (`fresh_ui::Ui::dragging`), after this is applied.
    WidgetDrop {
        slot: super::widgets::Slot,
        event: crate::widgets::WidgetEvent,
    },
    /// A press landed on a plugin widget, carrying what that press means.
    ///
    /// **What replaces the byte-range scan.** The runtime recorded a
    /// `HitArea` per interactive range and resolved a click by walking those
    /// ranges against a row and a byte offset; the tree hit-tests a rectangle
    /// it laid out and the node hands over the event it was built with. The
    /// dispatch behind it — `deliver_widget_hit`, which all three frontends
    /// share — is unchanged.
    ///
    /// **A [`WidgetEvent`](crate::widgets::WidgetEvent), not a `HitArea`.**
    /// The row and byte range a `HitArea` also carries belong to the text
    /// projection's rows, and this surface has none: its widgets are nodes
    /// and layout answered where they are. While the fact carried them the
    /// applier used them — it added `byte_start` to the pressed byte and the
    /// dispatch subtracted it again — a round trip through a coordinate space
    /// nothing here is in.
    WidgetHit {
        slot: super::widgets::Slot,
        event: crate::widgets::WidgetEvent,
        /// The byte the press landed on, measured from the start of the
        /// **widget's own rendered row** — the space its `focus` payload's
        /// `valueInnerStart` and the rest of its layout breadcrumbs are in.
        ///
        /// The library reports a byte within the *piece* the pointer is on,
        /// and one widget can be drawn as several: `row_pieces` cuts a row at
        /// the caret so a zero-width marker can sit between the halves. So the
        /// piece adds its own origin back on before the fact is raised
        /// (`hit_node`'s `piece_at`). Without that, every press into an
        /// already-focused field resolved to the value's first byte.
        ///
        /// **A byte, not a column, and the difference is a bug this carried.**
        /// A press on a text field means "put the caret here", and the runtime
        /// answered it by comparing the screen column against geometry the
        /// painter had stamped. The piece the gesture sits on *is* that
        /// geometry — but the offset inside it was reported in cells and then
        /// added to a byte offset, which agrees only while every character is
        /// one byte and one cell. `fresh_ui::Event::text_byte` reports the byte
        /// instead, from the shaping that actually drew the row.
        ///
        /// `None` for an event with no pointer behind it, and for a press on
        /// a piece that is not text.
        byte: Option<usize>,
        /// How many presses in the run this one was — `Event::clicks`.
        ///
        /// **A row's index is not the whole of what activated it.** A settings
        /// map field's `[+] Add new` row opens on one press and a committed row
        /// on two (#604), so the surface has to know which it got. The applier
        /// used to reach back for it through `Editor::shell_pointer_event`,
        /// which is B.4's side channel; it rides on the fact now, exactly as
        /// `PaneContentPress` carries the press's modifiers.
        ///
        /// `0` for an event no mouse made — a keyboard activation, or the
        /// web's own route.
        clicks: u8,
    },
    /// The floating plugin panel's `[×]` was pressed.
    ///
    /// It dismisses exactly as Esc and Cancel do, firing the panel's `cancel`
    /// widget event. This replaces `close_button_rect` — a rectangle the
    /// painter computed, filed on the panel, and a mouse arm compared against
    /// before the general panel hit-test so the press could not also focus a
    /// widget underneath. The node stops the event, which says the same thing
    /// without the ordering.
    PanelClosed,
    /// Dismiss the open context menu.
    CloseContextMenu,
    /// Move the open context menu's highlight to a row (hover).
    HighlightContextMenuItem(usize),
    /// Activate a row — the same path a keyboard Enter takes.
    ActivateContextMenuItem(usize),
    /// Move the highlight one row up or down.
    StepContextMenu(MenuStep),

    // -- pointer position ----------------------------------------------------
    /// The pointer entered or left something a migrated surface reacts to.
    ///
    /// Carries a `HoverTarget` because the *reactions* are the existing ones:
    /// the menu's auto-switch and submenu machine, the search row's restyle.
    /// Migrating *where the pointer is* does not require rewriting *what each
    /// surface does about it*, and those machines hold the subtle cases (a
    /// submenu's parent must not blink when the pointer rests on it).
    ///
    /// One fact for every surface, because only one thing is under the pointer
    /// at a time — the tree's answer, kept apart from the legacy walk's in
    /// `Editor::shell_hover`.
    Hover(Option<crate::app::types::HoverTarget>),
    // -- a pane's tab strip ---------------------------------------------------
    /// A left press on a tab's name: activate it, and take the pointer for
    /// the drag that may follow. The tab's node names the tab; `x, y` is
    /// where the press was, which the drag's threshold measures from.
    PaneTabPress {
        pane: LeafId,
        target: crate::view::split::TabTarget,
        x: u16,
        y: u16,
    },
    /// The `×` beside a tab's name.
    PaneTabClose {
        pane: LeafId,
        target: crate::view::split::TabTarget,
    },
    /// A right press on a tab: its context menu, just below the cell pressed.
    /// Dismissing it from elsewhere is still the base surface's, which this
    /// claim simply keeps out of the way of.
    PaneTabMenu {
        pane: LeafId,
        target: crate::view::split::TabTarget,
        x: u16,
        y: u16,
    },
    /// The pointer moved while a tab's name holds it: the drag, whose drop
    /// zone the applier computes from where the tabs and panes are.
    PaneTabDrag {
        x: u16,
        y: u16,
    },
    /// The pointer was released while a tab's name held it: the drop, if the
    /// drag ever passed its threshold.
    PaneTabDrop,
    /// The `+` after the last tab: the new-tab menu, just below it.
    PaneNewTab {
        pane: LeafId,
        x: u16,
        y: u16,
    },
    /// The `□` / `⧉` button on a pane's strip. No coordinates: the button is
    /// a node and it knows its pane.
    PaneMaximize(LeafId),
    /// The `×` beside it. Pops a confirmation rather than closing outright.
    PaneClose(LeafId),
    /// A vertical wheel over a pane's tab strip pans it: up walks toward the
    /// first tab, down toward the last.
    PaneTabsWheel {
        pane: LeafId,
        x: u16,
        y: u16,
        delta: i32,
    },
    /// A sideways wheel over the strip pans it the same way, without the
    /// popup dismissal and plugin hook the vertical one carries.
    PaneTabsPan {
        pane: LeafId,
        delta: i32,
    },

    /// A left press on a pane's content, and which press of a run it is: one
    /// places the caret, two selects the word, three the line — or toggles a
    /// fold, when the cell is a folded line's gutter indicator.
    ///
    /// The pane is the node's, and so is the byte: the pane's content is a
    /// leaf that answers `text_byte_at` from the rows its last text pass
    /// drew, and the press carries its answer. The cell rides along for what
    /// is not the buffer's — a live terminal grid's forwarding, the plugin
    /// hook, the gutter's fold toggle.
    PaneContentPress {
        pane: LeafId,
        /// Where the caret goes: the byte under the cell, as the leaf
        /// answered it. `None` for a pane whose leaf has no rows to answer
        /// from, which places nothing.
        byte: Option<usize>,
        x: u16,
        y: u16,
        clicks: u8,
        /// Which modifiers were down. A Ctrl+click adds a cursor and an
        /// Alt+click starts a column selection, and the press carries that
        /// the way it carries `clicks` — rather than the applier reading it
        /// off the crossterm event parked on the editor.
        mods: fresh_ui::Mods,
    },
    /// A right or middle press on a pane's content. The pane does nothing
    /// with it — the press is not claimed, so the frame's own right-click
    /// readers still see it — but a plugin listening on `mouse_click` hears
    /// it, with the button and the modifiers held (#3932).
    PaneContentAuxPress {
        pane: LeafId,
        /// The byte under the cell, as the leaf answered it.
        byte: Option<usize>,
        x: u16,
        y: u16,
        button: fresh_ui::MouseButton,
        mods: fresh_ui::Mods,
    },
    /// A left press on the prompt row's query: the caret goes to the byte
    /// under the pointer, which the input run answered (`Event::text_byte`).
    PromptInputPress {
        byte: usize,
    },
    /// The pane's content holds the pointer its press captured, and this is
    /// a move of it: a selection drag if the press armed one, a live
    /// terminal's own drag if it forwards the mouse. Every move while the
    /// leaf holds the pointer, wherever the pointer is — the editor decides
    /// which drag, if any, from what the press set up.
    PaneContentDrag {
        pane: LeafId,
        x: u16,
        y: u16,
    },
    /// The pane's content let go of the pointer: the drag its press armed
    /// is over.
    PaneContentRelease {
        pane: LeafId,
    },

    // -- a pane's scrollbars, and its wheel -----------------------------------
    /// A left press on one of a pane's scrollbars.
    ///
    /// The pane is the node's; where the thumb is, and how wide the content
    /// is, are reads of the scroll state at paint time and stay recorded.
    PaneScrollbarPress {
        pane: LeafId,
        axis: fresh_ui::Axis,
        x: u16,
        y: u16,
    },
    /// The pointer is on a pane's vertical scrollbar at a row, or has left it.
    /// Thumb or track is decided from the recorded thumb extent.
    PaneScrollbarHover(Option<(LeafId, u16)>),
    /// The pointer moved while a pane's scrollbar holds it.
    ///
    /// **The bar captured the pointer on its press**, so this arrives wherever
    /// the pointer has travelled — which is the whole of what
    /// `chrome::PointerGrab::{VScrollbar, HScrollbar}` and the ladder that
    /// ranked them were arranging by hand. A thumb drag leaves the bar's
    /// column on its first step, and that is why the ranking existed.
    ///
    /// It fires on a bare hover over the bar too, so whether a drag is in
    /// progress is state the applier holds and the applier that decides —
    /// exactly as `UiFact::GripDrag` does for the three grips that left.
    PaneScrollbarDrag {
        pane: LeafId,
        axis: fresh_ui::Axis,
        x: u16,
        y: u16,
    },
    /// The press that started a pane scrollbar's drag has been released.
    PaneScrollbarRelease {
        pane: LeafId,
        axis: fresh_ui::Axis,
    },
    /// A wheel notch over a pane — its content, either of its bars, whichever
    /// part reported it. They all mean the same thing: move this pane's
    /// surface. Carries the pointer's cell for the plugin `mouse_wheel` hook.
    PaneWheel {
        pane: LeafId,
        x: u16,
        y: u16,
        delta: i32,
    },
    /// A sideways wheel over a pane pans its surface. No popup dismissal and
    /// no terminal live/scrollback transition — panning is not reading.
    PanePan {
        pane: LeafId,
        delta: i32,
    },

    /// A right-click landed somewhere — anywhere — so the three transient tab
    /// menus close: the "+" new-tab menu, the close-split confirmation, and a
    /// tab's context menu.
    ///
    /// An observation, not a claim: the click goes on to whatever it was aimed
    /// at, which is how the same press that clears a tab's context menu can go
    /// on to open the next one. See `shell::splits::tab_menu_guard`.
    ClearTabMenus,
    /// A click on a status-bar element that answers one.
    ///
    /// The id, not an `Action`: the dispatch behind it is not a pure mapping —
    /// most segments dismiss any open menu-style popup first, and the LSP,
    /// remote and read-only menus deliberately do not, because each owns a
    /// toggle that dismissing would defeat. That table stays where it is; this
    /// only says which element was pressed.
    StatusBarClicked(crate::view::ui::status_bar::StatusBarClickable),
    /// A click on a plugin-registered status-bar token, by its registry key
    /// (`"<plugin>:<token>"`). Fires the `status_bar_token_clicked` hook, so a
    /// plugin's chip is as clickable as a built-in indicator.
    StatusBarTokenClicked(String),

    /// One step of menu-bar navigation, named by what it means rather than by
    /// the key that produced it.
    ///
    /// The key → meaning half is the keymap's, declared on the chain as
    /// `.shortcut(key, intent)`; the meaning → effect half is the applier's.
    /// That split is the whole point: a user who binds `C-n` to `menu_down`
    /// gets a shortcut for `Intent::Down`, and nothing has to consult the
    /// keymap from inside a key handler to find out.
    MenuNav(MenuNav),

    /// A **press** on a bar label. Toggles that menu.
    ///
    /// Press, not click, and that is what makes the toggle work. The layer's
    /// outside-pointer dismissal fires on the press too, so both land in one
    /// dispatch and the applier can look at what was open *before* either of
    /// them ran. On the release it could not: the menu is closed by then, and
    /// the frame in between has already rebuilt the tree — so a label that
    /// carried its own open-ness would carry a stale answer and reopen the
    /// menu it was meant to shut.
    ///
    /// It is also what the pre-migration code did: menu-bar routing ran off
    /// `MouseEventKind::Down`. Pressing the bar and releasing over an item —
    /// the way a menu bar is used — needs exactly this split, the bar acting
    /// on the press and the row on the release.
    MenuBarPress {
        index: usize,
    },
    /// A click on a dropdown row, named by its level and position.
    MenuItemClick {
        depth: usize,
        index: usize,
    },
    /// Close the open menu (an outside click, or a click on an inert cell of
    /// the dropdown's own box).
    CloseMenu,

    // -- file explorer -------------------------------------------------------
    /// A left press on a tree row, named by its index in the tree's display
    /// order — the same number `FileTreeView::get_node_at_index` takes, and
    /// the one the row's window counts in. A pinned ancestor names its own.
    ///
    /// One fact for what used to be two routes (single click and double
    /// click). `clicks` is which press of a run this is, straight off
    /// `Event::clicks` — the editor counts the run, the library carries it,
    /// and the handler reads it, so the two routes cannot disagree about which
    /// row they mean.
    ///
    /// `segment` is the folded directory of a compact row's label the press
    /// landed on, `None` for the row's own name. Either button names it: a
    /// click on `dir1` of a `dir1/dir2/dir3` row is about `dir1`.
    ExplorerRowPress {
        index: usize,
        segment: Option<std::path::PathBuf>,
        clicks: u8,
    },
    /// A held drag came onto this row, or left it. The row it is over decides
    /// where a drop would land, so the row says which one it is.
    ExplorerRowDragOver {
        index: usize,
        segment: Option<std::path::PathBuf>,
    },
    ExplorerRowDragLeave,
    /// A drag was released over this row.
    ExplorerRowDrop {
        index: usize,
        segment: Option<std::path::PathBuf>,
    },
    /// A right click on a tree row: select it and open its context menu at the
    /// pointer. `segment` as on `ExplorerRowPress`.
    ExplorerRowContext {
        index: usize,
        segment: Option<std::path::PathBuf>,
        x: u16,
        y: u16,
    },
    /// A right-press on the panel that did not land on a row. It names the
    /// project root: see
    /// [`Editor::explorer_body_context`](crate::app::Editor::explorer_body_context).
    ///
    /// The old component bound its right-press to the *whole* explorer — its
    /// comment said "the union box spans the whole explorer" — so a click
    /// past the last entry still opened the menu, in its root mode. Binding
    /// only to rows dropped that: empty space below the files answered
    /// nothing.
    ExplorerBodyContext {
        x: u16,
        y: u16,
    },
    /// A left-press on the panel that did not land on a row.
    ///
    /// The same union-box rule as `ExplorerBodyContext`, for the other button:
    /// `handle_file_explorer_click` called `take_focus_for_file_explorer()`
    /// for *any* left click inside the panel and only then looked for a row,
    /// so clicking the empty space below the tree focused the explorer.
    /// Binding the left press to rows alone dropped that — and with it the
    /// only way a test (or a user) can click back into a panel whose files do
    /// not fill it.
    ExplorerBodyPress,
    /// A popup list row was chosen. By index, because the row knows which one
    /// it is — the coordinate hit-test in `chrome::Popups` recovered an index
    /// the row already had.
    PopupSelect(usize),
    /// One step the open popup's keyboard takes.
    ///
    /// **What the step is, not which key made it.** Every arm of
    /// `view/popup/input/` was a key match: `KeyCode::Down` beside
    /// `select_next`, `KeyCode::PageUp` beside `page_up`, four files' worth,
    /// with `try_handle_shared` in front of each to say the ones they had in
    /// common. Which key means which step is the keymap's answer, declared on
    /// the open popup as shortcuts and resolved by the tree; this says only
    /// what each step does.
    PopupKey(PopupKey),
    /// A pointer landed outside a transient popup, which is what dismisses one.
    /// The layer declares the condition; hiding the popup is the app's move.
    PopupDismissTransient,
    /// A press inside a text or markdown popup, in the content's own
    /// coordinates. What it means is the host's: a link if one is there, and
    /// the start of a text selection otherwise. The rectangle it used to be
    /// hit-tested against is the tree's now, so only the cell is reported.
    PopupTextPress {
        line: usize,
        col: usize,
    },
    /// The pointer moving while that press is still held. Extends the
    /// selection the press began.
    PopupTextDrag {
        line: usize,
        col: usize,
    },
    /// The overlay card's query input took the keyboard back — the ring
    /// wrapped from the toolbar's last control, or a press landed on the
    /// input row. The toolbar's controls report their own landings
    /// (`WidgetFocus` on `Slot::PromptToolbar`); this is the other holder in
    /// the card's ring saying it is the one now, so the toolbar's focus fact
    /// can be cleared and its highlight with it.
    CardInputFocus,
    /// A wheel over the overlay card's preview pane. The pane is a painter's
    /// still, so it has no window for the wheel to chain into.
    CardPreviewScroll(i32),
    /// A pointer moved the suggestion selection to this row.
    SuggestionSelect(usize),
    /// A double-click confirmed this suggestion — the same path Enter takes.
    SuggestionConfirm(usize),
    /// The `×` on the panel's title line.
    ExplorerClose,
    /// The `⟳` on the panel's title line: re-read the tree from disk.
    ExplorerRefresh,
    /// A press on the panel's right-edge grip: start a width drag from here.
    ExplorerResizeBegin {
        x: u16,
        y: u16,
    },
    /// A press on a sidebar section's header row: the start of a divider
    /// drag, or — released where it was pressed — a click that toggles the
    /// section. The applier tells the two apart on the release.
    SectionResizeBegin {
        index: usize,
        y: u16,
    },
    /// Collapse an open sidebar section or open a collapsed one: Enter or
    /// Space while its header has the keyboard.
    SectionToggle {
        index: usize,
    },
    /// The `×` on a sidebar section's header row.
    SectionClose {
        index: usize,
    },
    /// A left press landed on a plugin section's body and nothing in it
    /// answered: focus that section's panel. The dock's `DockFocus`, per
    /// section.
    SectionFocus {
        index: usize,
    },
    /// A left press landed outside the sidebar column. Blurs a focused
    /// plugin section and does nothing otherwise; either way the press goes
    /// on. The dock's `DockBlur`, for the column.
    SidebarBlur,
    /// The wheel turned over the panel. Positive is down, matching
    /// `Input::Wheel`; carries the pointer so the plugin `mouse_scroll` hook
    /// still gets a position. **It does not move the tree** — the window is
    /// the library's to move, and `ExplorerScrollTo` is how it says where
    /// to. What this carries is the hook and the transient-popup dismissal,
    /// which are the panel's reactions to the wheel rather than the window's.
    ExplorerWheel {
        delta: i32,
        x: u16,
        y: u16,
    },
    /// The library moved the tree's window — a wheel, a press or drag on the
    /// bar — and this is the offset it moved to, in tree rows. The window is
    /// controlled: the model clamps it to its own ceiling and stores it, and
    /// the next frame declares it back.
    ExplorerScrollTo(usize),
    /// A left press landed on the dock's column and nothing in it answered.
    ///
    /// **A press on the column carries no cell, and there is nothing left to
    /// carry one for.** `DockPress { x, y }` stood beside this until S7: a
    /// column whose interior was a painter reported *where*, so the runtime
    /// could hit-test its own boxes. `panel_interior` answers `None` only for
    /// a column with no panel mounted, which has no boxes to hit-test, and
    /// the probe that read them is deleted — so both sides of that seam mean
    /// the same thing and say it with one fact. A mounted panel's widgets are
    /// nodes and answer their own presses; what reaches the column is dead
    /// space, and focusing the dock is the whole of it.
    DockFocus,
    /// A right press inside the dock column: the plugin raises a per-session
    /// context menu from it.
    DockContext {
        x: u16,
        y: u16,
    },
    /// The pointer entered or left the dock column.
    ///
    /// **What an overlay scrollbar waits for.** The dock's bar is drawn while
    /// the pointer is over the column and hidden otherwise — see
    /// `view::shell::widgets::Ctx::scrollbar_reveal` — and this is the tree
    /// saying which.
    ///
    /// It replaced `chrome::Dock::on_pointer_moved`'s cell test against
    /// `scrollbar_hover_zones` — rectangles the painter's scrollbar pass
    /// recorded on its way past, which a mouse arm then compared every motion
    /// event against — and both are now deleted, along with the
    /// `ChromeComponent` method that existed for this one reaction. That is
    /// the whole shape of the defect this migration removes, in its smallest
    /// form: geometry recorded by a painter and hit-tested later, which stops
    /// working the moment the painter does.
    ///
    /// The zone became the column rather than each list's own region, which is
    /// a strictly better answer to "is the pointer here" — the bar tells you
    /// the column scrolls as soon as you are in it — and it works for a
    /// *painted* interior too, because the gesture wraps the `Host` leaf and
    /// the description alike.
    DockHover(bool),
    /// A press on the dock's right-edge grip: start a width drag.
    DockResizeBegin,
    /// The pointer moved while a grip holds it.
    ///
    /// **The grip captured the pointer on its press**, so this arrives
    /// wherever the pointer has travelled to — which is the whole of what
    /// `chrome::PointerGrab` and its ladder were arranging by hand. Only a
    /// captured move is reported — a bare hover over the grip is not a
    /// drag — and the applier reads the gesture's own state for where it
    /// started.
    GripDrag {
        which: Grip,
        x: u16,
        y: u16,
    },
    /// The press that started a grip's drag has been released.
    GripRelease {
        which: Grip,
    },
    /// A left press landed outside the dock column, at this cell. Blurs a
    /// focused dock and does nothing to one already blurred; either way the
    /// press goes on.
    DockBlur {
        x: u16,
        y: u16,
    },
    /// The tree's focus entered (`held`) or left a panel's interior. While the
    /// panel keeps its keyboard layer that is a layer above it opening or
    /// closing — see `Editor::panel_keyboard_changed`.
    PanelKeyboard {
        slot: super::widgets::Slot,
        held: bool,
    },
    /// A press that a mouse binding is bound to: run that binding's action.
    ///
    /// The frame's observer claims only the chords the host told it are
    /// bound (`Frame::mouse_chords`), so this is always a press something is
    /// waiting for; which action it is, is the input layer's to say.
    MousePress {
        button: fresh_ui::MouseButton,
        mods: fresh_ui::Mods,
        x: u16,
        y: u16,
    },
    /// A press outside the theme inspector, or any key while it is up. Both
    /// dismiss it and both go on to what they were aimed at.
    ThemeInfoDismiss,
    /// The inspector's action row was clicked: open the theme editor on the
    /// key it is showing.
    ThemeInfoOpenEditor,
    /// The pointer entered or left that row.
    ThemeInfoButtonHover(bool),
    /// A checkbox in the file-open dialog was pressed.
    BrowserToggle(crate::app::file_open::Toggle),
    /// One of its navigation shortcuts was pressed: go there.
    BrowserShortcut(usize),
    /// A press on its navigation band that landed on no shortcut: the
    /// keyboard's section is the navigation row now.
    BrowserNavigation,
    /// A column header was pressed: sort by it, or flip the direction when it
    /// is already the key.
    BrowserSort(crate::app::file_open::SortMode),
    /// An entry row was clicked: select it and put its name in the prompt.
    BrowserSelect(usize),
    /// An entry row was double-clicked: open it — or, in the folder picker,
    /// descend into a directory.
    BrowserActivate(usize),
    /// A radio row in the workspace-trust prompt was clicked. **Selection is
    /// not consent**: this moves the selection and leaves the prompt up, the
    /// same two-step the keyboard has.
    TrustSelect(usize),
    /// `[ OK ]`: commit the current selection.
    TrustConfirm,
    /// The secondary button — Cancel when the prompt was opened voluntarily,
    /// Quit for the mandatory gate at startup.
    TrustSecondary,
    /// A button on the confirmation modal was clicked.
    ///
    /// **A button IS the consent**, unlike the trust prompt's radios: these
    /// are already the outcome spelled out in full ("Discard and Quit"), not
    /// a selection to be committed afterwards, and requiring a second click
    /// on an `[ OK ]` would put two presses between the user and "Cancel".
    ConfirmChoose(usize),
    /// The pointer entered a button on the confirmation modal, or left the
    /// one it was over. Lights the button; does not arm it.
    ConfirmHover(Option<usize>),
    /// A press on a split divider: start the width drag on *this* container.
    ///
    /// The node knows which container it is, so nothing hit-tests a recorded
    /// list of separator rectangles to find out — which is what
    /// `handle_click_split_separator` did, comparing the click against each in
    /// turn.
    SeparatorPress {
        container: crate::model::event::ContainerId,
        direction: crate::model::event::SplitDirection,
        x: u16,
        y: u16,
    },
    /// The pointer entered or left a divider. Drives the hover highlight the
    /// split renderer paints.
    SeparatorHover(
        Option<(
            crate::model::event::ContainerId,
            crate::model::event::SplitDirection,
        )>,
    ),
    /// A key belongs to this surface, whose interior owns what it means.
    ///
    /// **The keyboard's seam.** Each of these had a
    /// `ChromeComponent::on_layer_key` that the ranked overlay walk offered
    /// every key to while its layer was up — a capture-all with a bespoke
    /// dispatcher apiece, ordered by `layer_rank`. Which surface a key
    /// belongs to is containment now: the layer owns the keyboard, focus is
    /// inside it, and no rank decides anything. What the key *means* is
    /// still the interior's. (The pointer's half of this seam,
    /// `ModalPointer`, is gone: every modal's pointer is answered by its own
    /// nodes.)
    ///
    /// The event does not travel with the fact: the editor already has the
    /// crossterm event, and the tree's own `KeyPress` is a smaller
    /// vocabulary than the one the interiors read.
    ModalKey(super::modal::KeySlot),
    /// A key belongs to the prompt, whose interior owns what it means — and
    /// which may hand it back.
    ///
    /// **`ModalKey` for a surface that hands keys on.** A modal swallows what
    /// its interior ignores; the prompt hands an unbound key on to the
    /// editor's own keyboard instead (`Editor::hand_key_to_editor`, in this
    /// fact's applier). Either way the tree claimed the key when it routed
    /// it here — the surface answers what it means — and the prompt's layer
    /// is `Modality::Focus`, which confines the keyboard without swallowing.
    PromptKey,
    /// A key reached the active pane's content — the buffer host, holding the
    /// keyboard as the base's own focus holder — and is the editor's to
    /// resolve: the popup keys, the mode's bindings, a composite's routing,
    /// chords and the keybinding resolver for the context the focus chain
    /// says (`chrome::base::dispatch_base_key`). **The base key dispatcher
    /// is reached only through this** (design §3.7.5): a key the tree
    /// declines everywhere is nobody's, not the editor's by default.
    PaneKey {
        pane: LeafId,
    },
    /// A key reached the file explorer while it holds the keyboard: its
    /// header is the focus holder, and the key is the editor's to resolve in
    /// the explorer's context, which the chain names.
    SidebarKey,
    /// A key belongs to a focused plugin panel, whose interior is the widget
    /// runtime's.
    ///
    /// The same declining seam as [`UiFact::PromptKey`], for the two surfaces
    /// that reach `dispatch_floating_widget_key`: a shortcut the panel does
    /// not bind blurs the dock and falls through to the editor's own
    /// resolution, so the layer confines the keyboard (`Modality::Focus`)
    /// without swallowing what it declines, and the applier completes the
    /// claim.
    PanelKey(super::widgets::Slot),
    /// A plugin panel's dialog-wide shortcut (or the end of a chord its mode
    /// began), taken on the interior's capture leg ahead of the focused
    /// control. The control settles first (`WidgetImpl::settle`: a number's
    /// draft committed), then the action runs, on the value it showed.
    PanelShortcut {
        slot: super::widgets::Slot,
        action: Action,
    },
    /// A press on one of the keybinding editor's dialogs.
    ///
    /// **The dialogs answer for themselves.** Five of the ten rectangles
    /// that modal's painter recorded belong to these three boxes, and the
    /// mouse arm behind them was a chain of `point_in_rect` against each.
    /// They are nodes now, as are the table and the search bar.
    KeybindingDialog(super::keybinding::Target),
    /// A press on a row of the keybinding editor's table, by display index.
    ///
    /// The arm behind it was `(row - table_first_row_y) + scroll.offset`,
    /// against two rectangles the painter recorded — the second of which
    /// existed only because the window belonged to the painter. The row knows
    /// its own index.
    KeybindingRow(usize),
    /// A press on the keybinding editor's search row, which starts a search.
    /// The last of that modal's ten recorded rectangles.
    KeybindingSearch,
    /// A press on one of the settings dialogs' buttons.
    ///
    /// **These were laid out twice**: the painter placed them, and
    /// `get_confirm_dialog_button_at` placed them again to find which one a
    /// cell was on — with the comment "must match `render_confirm_dialog`"
    /// beside the copy. The button is the node now.
    SettingsDialog(super::settings::Target),
    /// The pointer entered or left one of them.
    SettingsDialogHover(Option<super::settings::Target>),
    /// A press on one of the settings modal's footer buttons.
    SettingsButton(super::settings::Button),
    /// The pointer entered or left one of them.
    SettingsButtonHover(Option<super::settings::Button>),
    /// A press on a row of the settings modal's category tree.
    ///
    /// **The row's own index, not a cell compared against a rectangle.** The
    /// painter filed one rectangle per visible row in `layout.categories` and
    /// `layout.sections`, and the arm behind them walked both lists.
    SettingsCategory(usize),
    /// A press on a category in the narrow layout's strip, which has no tree
    /// to open or shut: it only selects the page (and takes it to the top).
    SettingsStripCategory(usize),
    /// A press on a section row under a category, by `(category, section)`.
    SettingsCategorySection(usize, usize),
    /// **A key the category tree answered for itself.** The first of the
    /// settings dialog's keys to arrive as what it *means* rather than as
    /// `ModalKey` — "here is your key back, work out whose it was". The node
    /// holding focus resolved that, and it only claims while the description
    /// says the tree is the panel with the keyboard, which is the same gate
    /// `dispatch_settings_key` applies one layer down.
    SettingsTree(super::settings::TreeKey),
    /// The same, for the two keys that walk a running search's results.
    /// `true` is Down.
    SettingsSearchStep(bool),
    /// **The tree's ring landed on one of the settings dialog's stops** — the
    /// category tree, a card, a footer button — by a Tab or a press. One of
    /// the deciders of the dialog's focus fact, written through
    /// `SettingsState::focus_on` like every other; a landing the fact already
    /// names is the echo of the tree following it, and is a no-op.
    SettingsFocus(super::settings::Focus),
    /// A press on the settings panel header's `[Clear …]`. It was
    /// `layout.clear_category_button` — a rectangle the painter filed as it
    /// drew the button, for a chain of `point_in_rect` to find again.
    SettingsClearCategory,
    /// A press on a settings card — anywhere on it that a control did not
    /// answer for. It selects the item, which is what `SettingsHit::Item` did.
    SettingsItem(usize),
    /// The pointer entered a card, or left the one it was on. The painter
    /// learned this by hit-testing the pointer's cell against every item's
    /// rectangle on every move; entering and leaving are the two things that
    /// actually happen.
    /// The pointer entered (or left) one option of an open widget dropdown's
    /// pop-over.
    ///
    /// **A pop-over's rows are not panel rows.** `update_widget_hover` probes
    /// the runtime's own entries, and a pop-over floats beside them
    /// (`out.popups`), so no hover ever reached one and the option list was
    /// the one list in the editor whose rows did not light under the pointer.
    /// The tree knows, because the row is a node; this is it saying so.
    WidgetPopupHover {
        slot: super::widgets::Slot,
        index: Option<usize>,
    },
    /// The pointer entered or left a widget's own rectangle.
    ///
    /// **The hover the runtime probed for.** `update_widget_hover` laid the
    /// panel's spec out a second time on every motion event, hit-tested the
    /// cell against the boxes that produced, and then asked the *plugin* to
    /// re-render so the painter could draw the highlight — a round trip into
    /// another language per mouse move, to answer a question the tree had
    /// already answered by laying the row out. A described panel draws its own
    /// highlight from `widgets::Ctx::hovered_key`, so all that is left is
    /// saying which widget it is.
    ///
    /// `widget` is the widget's key and `item` the row's, because every row of
    /// one tree shares the tree's key — without the second the highlight could
    /// only light the whole list. A leave carries the same pair rather than
    /// clearing blindly: enter and leave are per-node, two pieces of one row
    /// hand the hover between them, and a leave that did not name what it was
    /// leaving could undo the enter that had just replaced it.
    WidgetHover {
        slot: super::widgets::Slot,
        widget: String,
        item: String,
        entered: bool,
    },
    /// A wheel notch over a described widget whose window the *runtime* owns.
    ///
    /// **The one window in a described panel that is not the tree's.** Every
    /// other scrolling surface a panel puts on screen is a `viewport`, so its
    /// offset is the element's and a notch is answered by the library's own
    /// scroll chain with nothing to say here — which is why the runtime's
    /// wheel-by-rectangle path is deleted. A `Text`'s completion list is the exception: its
    /// rows arrive already windowed (`tx::completion_popup` slices them from
    /// `completion_scroll`), scrolling it also *steps into* it — the flag that
    /// makes Enter accept the highlighted row — and both halves are state the
    /// runtime holds and the plugin's `SetCompletions` writes. There is no
    /// frame boundary that could settle that as a description.
    ///
    /// So the tree does the half it can: it hit-tested the float and **names
    /// the widget the notch landed on**. `delta` is in lines, the editor's own
    /// wheel step, and the host hands both to the kind's `on_wheel` — the same
    /// entry point the box arena used to reach through a row and a column that
    /// a described panel does not have.
    WidgetWheel {
        slot: super::widgets::Slot,
        widget: String,
        delta: i32,
    },
    /// **A sideways notch on a rows widget** — Shift+wheel, or a trackpad's
    /// horizontal scroll, over a `List` or `Tree`.
    ///
    /// Separate from [`UiFact::WidgetWheel`] because it moves a different
    /// window: vertical scroll is the library's, resolved by the viewport the
    /// description gave the element, while sideways is the runtime's — the
    /// rows arrive fitted to the panel's width, so there is no wide content
    /// for a `scroll.x` to move and the pan has to reach the runtime that
    /// fits them. `delta` is in display columns, positive to reveal text on
    /// the right. Every slot is handled here, the pane's included: a pane is
    /// one buffer and a buffer names its panel.
    WidgetPan {
        slot: super::widgets::Slot,
        widget: String,
        delta: i32,
    },
    /// **Focus moved onto a plugin widget, and the runtime is being told.**
    /// **The tree's ring landed on a plugin widget, and the runtime is being
    /// told.**
    ///
    /// A panel's focused widget is one string in the widget registry
    /// (`WidgetPanelState::focus_key`), with one writer function
    /// (`WidgetRegistry::decide_focus`) and many deciders: the host's own
    /// moves, the plugin's `setFocusKey`, click-to-focus, and this — the
    /// tree's traversal landing somewhere by a Tab or a press. The
    /// description marks the widget the fact names, so the tree follows every
    /// other decider's write; this fact is how the fact follows the tree's.
    ///
    /// Only a *gain* is reported. Focus is never nowhere while a panel is up —
    /// it moves from one control to the next — so a loss paired with a gain
    /// would race, and the gain is the one that names the new holder.
    WidgetFocus {
        slot: super::widgets::Slot,
        widget: String,
    },
    /// A right press on a widget that raises a context menu for itself.
    ///
    /// **The last thing a described panel asked the probe.** Deciding *which*
    /// widget a right press belongs to is geometry, and the node has it;
    /// deciding what a right press on one means is not, and that half stays
    /// where it was (`Editor::fire_widget_context`). The probe answered the
    /// first from a second layout of the same spec — one that reads the
    /// runtime's own `scroll_offset`, which the description does not — so a
    /// scrolled list raised the menu for a different row from the one clicked.
    ///
    /// `x`/`y` are the screen cell, not the widget's: the plugin anchors its
    /// popup at the click, and the payload it gets from a list carries only
    /// the row index.
    WidgetContext {
        slot: super::widgets::Slot,
        event: crate::widgets::WidgetEvent,
        x: u16,
        y: u16,
    },
    /// An open widget pop-over was dismissed — a press outside it, or Escape.
    ///
    /// **The layer says when, so nobody writes the rule twice.** The settings
    /// dialog carried its own "if a dropdown is open and the click is outside
    /// it, cancel and stop" in `dispatch_settings_hit`, and the panel runtime
    /// had no equivalent at all — so a press inside the dock but outside its
    /// open dropdown left the list up. `Dismiss::OUTSIDE_POINTER | ESCAPE` on
    /// the pop-over's own layer is that rule, stated once, for both, and for
    /// the keyboard as well as the pointer.
    WidgetPopupDismiss {
        slot: super::widgets::Slot,
    },
    /// A press outside a keyed `Overlay`. The plugin is told which one and
    /// decides what closing means. The press still reaches what it was
    /// aimed at, so a click on a row with the dock's `⋯` menu up both
    /// closes the menu and selects the row.
    WidgetOverlayDismiss {
        slot: super::widgets::Slot,
        key: String,
    },
    SettingsItemHover(Option<usize>),
    /// A press on a nullable setting's `[Inherit]`, which unsets it.
    SettingsInherit(usize),
    /// The pointer is on that button.
    SettingsInheritHover(usize),
    /// A press on a setting's `[Reset]`, which puts it back to its default.
    SettingsReset(usize),
    /// The pointer is on that button.
    SettingsResetHover(usize),
    /// A press on a field of the settings entry-edit dialog — anywhere on it
    /// a control did not answer for. It focuses the field.
    SettingsEntryItem(usize),
    /// The pointer entered a field, or left the one it was on. The painter
    /// re-walked every item's rows on every move to learn this, and its walk
    /// omitted the section headers the renderer had drawn.
    SettingsEntryItemHover(Option<usize>),
    /// A press on one of the dialog's own buttons: Save, Cancel, Delete.
    SettingsEntryButton(usize),
    SettingsEntryButtonHover(Option<usize>),
    /// A press on a field's `[Reset]` / `[Inherit]`: `(field, action)`.
    SettingsEntryFieldAction(usize, usize),
    /// A press on one of the search's results, by its absolute index.
    ///
    /// **Absolute, and it always was** — the painter filed a rectangle per
    /// *visible* card, so the position in that list was a viewport slot and,
    /// once the list had scrolled, not the result's index (#2860). A list row
    /// knows its own index whether it is on screen or not.
    SettingsSearchResult(usize),
}

/// One step the open popup's keyboard takes.
///
/// The union of what the four `view/popup/input/` handlers did, minus the key
/// matching. A step a given popup has no use for is simply not declared on it:
/// a hover pane scrolls where a list selects, and a completion list filters
/// where an action list picks.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum PopupKey {
    /// Move the selection.
    Prev,
    Next,
    First,
    Last,
    PageUp,
    PageDown,
    /// Move a read-only pane's window instead of a selection.
    ScrollUp,
    ScrollDown,
    /// Take the selected row.
    Confirm,
    /// Take row `i` and confirm it in one step — the number keys.
    Pick(usize),
    /// Close, without taking anything.
    Close,
    /// Close, and the key that closed it is the editor's: a completion list
    /// was never in the way of the keystroke, so Enter closes it *and*
    /// inserts the newline. The one step, because the tree is the whole
    /// keyboard — a key it declines is nobody's — so "let it through" is a
    /// hand-on, not a decline.
    Through,
    /// Copy the selection to the clipboard.
    Copy,
    /// A completion list's filter.
    TypeChar(char),
    Backspace,
}

/// Which grip a drag belongs to.
///
/// The node knows which it is, so nothing has to rank a set of app-side flags
/// to find out — which is what `chrome::pointer_grab` did, in an order its own
/// doc had to justify.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Grip {
    /// The dock column's right edge.
    DockWidth,
    /// A divider between two split panes.
    Separator,
    /// The file explorer's right edge.
    ExplorerWidth,
    /// The header row of sidebar section `index`, which divides it from the
    /// section above.
    SectionDivider(usize),
}

/// What a menu-bar navigation step does to the open chain.
///
/// `Back` and `Forward` are one step each rather than four, because at the top
/// level they move between menus and inside a submenu they close or open one —
/// which is what Left and Right have always meant here, and stating it as two
/// facts rather than four keeps the applier from re-deciding which case it is.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MenuNav {
    PrevItem,
    NextItem,
    /// Close a submenu, or step to the previous menu at the top level.
    Back,
    /// Open a submenu, or step to the next menu at the top level.
    Forward,
    First,
    Last,
    /// Open the highlighted submenu, or run the highlighted action and close.
    Activate,
}

/// Which way a menu's highlight moves.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum MenuStep {
    Prev,
    Next,
}

impl From<Action> for UiMsg {
    fn from(a: Action) -> UiMsg {
        UiMsg::Action(a)
    }
}
