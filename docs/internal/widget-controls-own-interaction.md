# Widget controls own their interaction

> _AI-generated: describes Fresh's architecture and design rationale, not implementation details; where it disagrees with the source, the source is authoritative._

**Status:** IMPLEMENTED in steps (see the checklist at the end); each step
names what shipped and what the plugins stopped doing because of it.

## The problem

Plugin dialogs built from the shared widget kinds (`Text`, `Dropdown`,
`List`, `Tree`, `Button`, …) misbehaved in ways that looked unrelated — Enter
after closing a menu with Esc, Enter on a field with suggestions saving the
dialog, Tab stuck on a suggestion list, a dropdown changing value on ↑/↓ while
closed, a pasted prompt not scrolling to its end, paths cut at both ends — and
each plugin carried its own workaround. They share one cause: **the controls
did not own their interaction.** Keys reached the plugin before the focused
control, the plugin kept copies of state the host already owned, and sizes were
guessed by plugins from the screen width. The fix is made once, in the host's
shared controls, and the plugin workarounds are deleted as each rule lands.

## The rules

### R1 — the focused control handles a key first

A panel's keys used to be captured by its plugin mode (`defineMode`) on the
tree's capture leg, *ahead* of the widget holding focus. A plugin that bound
Enter, Esc, Tab or an arrow therefore had to guess what the focused control
would have done and forward the key back by hand (`panel.command(key(...))`);
the New Workspace form bound Tab, Enter, Esc, Home, End and all four arrows,
over its multi-line prompt too, and forwarded about twenty of them.

The order is now, for every described panel (dock, floating, pane-mounted):

1. **The focused control**, with every key exactly as typed: the kind's
   `on_text` for a character, `on_key` for anything else — Esc (an open pop-up
   closes before the dialog does) and chords (a read-only document copies on
   Ctrl+C) included. A key is never handed over with a modifier masked off:
   Ctrl+Enter is not Enter to a text area.
   `Consumed` ends the key. `Pass` and `PassAfter` (the control acted, e.g.
   closed a suggestion list it had not been stepped into, and the key should
   still act beneath) go on.
2. **The panel's mode** — the plugin's commands, chords included.
3. **The panel's defaults** — Tab walks the tree's ring, Esc cancels a modal /
   blurs the dock, the single-line field's Enter, an unbound chord's fate.

The exception is declared, not guessed: a binding whose third element is
`"shortcut"` (`["C-Enter", "submit", "shortcut"]`) is a **dialog-wide
shortcut**. The resolver keeps a per-mode set of them, and those — plus the next
key of a chord the mode has already started — are the only keys the panel's
interior still takes on the capture leg. Tab reaches the runtime like every
other key; the ring moves only after the control passes it, which is what lets
a stepped-into suggestion list accept on Tab.

The kinds were tightened so their answers mean something now that they are
asked first: a read-only or markdown `Text` passes Space, Backspace, Delete,
undo/redo and (plain read-only) Enter instead of swallowing them as no-ops; a
non-checkable `Tree`'s Space still activates, but its `activate` carries
`via: "space"` so a plugin whose Enter "opens" a row can leave Space inert.

Plugins migrated: the New Workspace form (only Ctrl+Enter / Alt+Enter as
shortcuts; Enter on a single-line field is the host's — it moves on; Esc and
the history arrows stay bound), the dock (Enter on the tree is the tree's `activate`; Space no longer
bound), Add Machine and New Folder (Enter is just "save" / "create" — buttons,
lists and a highlighted suggestion answer their own), Repositories, Machines,
code-tour, search/replace and the review filter (forwarders deleted). Where a
plugin's stepping is genuinely its own — pkg's ↑/↓ skip section headers, the
review comments panel steps a whole wrapped comment, the picker's Space bulk
select and `/` focus the filter from anywhere, the tour's Space/Backspace step
the tour — the binding is declared a shortcut, keeping its old precedence
explicitly rather than by accident.

### R2 — plugins hold no interaction state

Focus, open/closed, highlight, scroll and caret are the host's. Plugins had
been keeping copies — the form's focus ring mirror, the dock's
`pickerFocusKey` and `dockFocus`, the Add Machine, New Folder, Repositories
and Machines dialogs' focus keys, the form's open-dropdown mirror — each
maintained from `focus` events and patched by hand wherever the plugin moved
focus itself, and each able to drift.

- **Every `widget_event` carries `focus_key`**: the panel's focused widget
  after the event, read from the registry at the moment the event fires.
- **`editor.getPanelFocusKey(panelId)` / `panel.focusKey()`** read the same
  fact from the plugins' state snapshot. It is published ahead of every
  `widget_event` and every plugin action (`Editor::publish_panel_focus`), so a
  mode binding's handler reads the focus as of its key; a plugin's own
  `setFocusKey` writes through, so a read right after it agrees.
- **Focus returns to what opened a panel — by the tree's own rule.** A
  focused dock stays focused under a centred or anchored panel: the panel's
  keyboard layer is declared above the dock's, so it holds the keyboard while
  it is up, and the dock's layer is only covered. The tree's focus leaves the
  dock's interior and comes back when the panel closes, landing on the widget
  the dock's description marks `autofocus` — the one that had focus, which
  opened the panel. Nothing on the editor remembers an opener.

  The dock's plugin hears the cover and the uncover as it always heard the
  dock losing and regaining the keyboard, a `blur` and a `focus` marked
  `previous: "(re-focus)"`. They come from the tree: fresh-ui's
  `Node::on_focus_within_change` on the panel interior raises
  `UiFact::PanelKeyboard`, applied by `Editor::panel_keyboard_changed`, and
  a frame's settled facts are applied at the end of that frame so the plugin
  is told on the frame that covered or uncovered it, not on the next key.
  `Editor::is_dock_focused` asks the tree whether focus is inside the dock;
  the `focused` flag now means only that the dock has a keyboard layer.

  A first cut remembered the opener on the editor (`floating_opener` /
  `floating_slot_closed`) and blurred the dock as the panel mounted, which is
  exactly the case fresh-ui's own restore voids; it is deleted. The plugin's
  `closeMainMenu` / `closeCreateFolderDialog` / `restoreDockAfterDialog` /
  `restoreDockAfterForm` refocus code and the `yieldDock` / `restoreDock`
  discovery hooks are gone. A dialog opened while the editor had the keyboard
  closes back to the editor, not to a dock the user was not in.
- "`change` means a value was accepted" is a dropdown contract, and lands
  with R3.

### R3 — every control behaves the same everywhere

Each control's keyboard behaviour is defined once, in its kind file, with its
contract tests beside it (`kinds::dropdown::contract_tests`,
`kinds::text::key_contract_tests`).

**The shared pop-up list** (`kinds::popup_list`). A dropdown's option list and
a field's suggestion list were two implementations of one thing — one wrapped
its highlight, one clamped; one followed its window both ways at render time,
the other forward at render time and backward only on a key. There is now one
copy of each rule: which keys move a highlight (↑/↓, PgUp/PgDn a window with a
row of overlap, Home/End), the clamp, type-to-jump, the scrollbar, and the
window that keeps the highlight in view — computed from the highlight on every
layout, so nothing that moves it (a key, a list that shrank) can leave it off
screen. Both lists drop below their control and flip above it when the frame
has no room, and both close on a press outside them as well as on Esc.

**Dropdown.** Closed, ↑/↓ are not its keys — they pass, and move focus on;
←/→ step the value in place; Enter, Space and Alt+↓ open. Open, the keys move
a *highlight* (`WidgetInstanceState::Dropdown::highlight`) and fire nothing;
typing jumps to a match. Enter, Space, Alt+↑ or a click commit — one `change`,
and only if the value differs; Tab commits and moves on; Esc, a press outside
or focus leaving closes with no event. `change` means a value was accepted.
The Menu's project dropdown no longer needs `mainMenuProjectOpen` /
`mainMenuProjectPick` to hold back the filter until the list closed, and the
form's `Manage repositories…` no longer needs to be "armed".

**Text with suggestions (combo box).** A closed one opens on ↓ or Alt+↓, and an
empty one on Enter too, as a dropdown does (both are drawn with `▼`; with text
typed, Enter acts on the form, so a value the list lacks is still taken). ↓ enters the list; Enter or Tab on the
highlighted row accepts it — the host writes the value (caret at its end),
closes the list and fires `change` then `completion_accept`; with nothing
highlighted, Enter and Tab close the list and go on. Esc closes the list
first. Plugins stopped copying the accepted value back into the field
(`applyAcceptedCompletion`, the Add Machine Host field's accept) and stopped
mirroring whether a list is up (`machineHostSuggesting`).

**What stays two renderers.** The two lists still draw their own chrome: the
option list is a bordered box, and the suggestion list paints over its
section's bottom border so field and list read as one frame. Their model,
window, scrollbar, placement and dismissal are shared; the anchored context
menus and the Menu panel are panels, not lists, and get their placement from
the anchored layer and their focus return from R2.

### R3 — the text area keeps its caret in view

A multi-line `Text` is a `fresh_ui::List` of its wrapped rows whose selection
is the caret's row. `List` revealed a selection through a memo that fired only
when the selected row *changed*, once, on the build that carried it. Anything
that left the row index alone but changed the geometry — content re-wrapping
under an unmoved caret row, the box changing height a round trip later (the
prompt grew itself from the plugin's `promptTextRows`), focus arriving by
mouse with the row already "revealed" — left that one-shot answer stale, and
the plugin's dialog-level ↑/↓ bindings (gone with R1) meant the arrow keys that
would have re-triggered it never reached the box.

- `Anchor::follow` (fresh-ui) is a **standing** reveal: it is re-applied on
  every layout against the window's real height, and a wheel over the window
  clears it — the reader chose where to look.
- `List::follow_selection(token)` arms it whenever the selection or the
  owner's token changes. The text area passes the caret's byte and the
  document's length, so a key, typing or a paste re-arms it and a wheel wins
  until then.
- The text area is built in a `layout_reader` and wraps at the width layout
  actually gives it, not the width the description arithmetic handed down.
- `minRows` / `maxRows`: a box that grows with its text is as tall as its value
  wraps to at that width, between the two, and scrolls past `maxRows`
  (`kinds::text::text_area_height`). The New Workspace prompt uses it; the
  plugin's `promptRows` / `promptTextRows` width guess is gone.

### R4 — unconsumed arrows move focus by screen position

An arrow the focused control passed and the panel's mode did not bind now goes
to the nearest focusable in its direction, measured from the rectangles layout
gave them: only controls wholly past this one's edge that way, those in its
"beam" (overlapping across the arrow's axis) first, then the smallest gap, then
the nearest centre. Tab stays reading order.

This is fresh-ui's own traversal, not a rule of the editor's: the rule is
`fresh_ui::Directional`, and a surface declares the policy its subtree moves by
(`Node::traversal`; the nearest declaring ancestor wins, else the `Ui`'s
installed policy). The panel interior declares `Directional`, and the panel's
arrow default is the same walk as its Tab (`Editor::move_panel_focus`: the
tree's `move_focus` when it holds the panel's focus, `next_in` when it does
not). A first cut kept the rule in a separate `focus::spatial` module beside
`Directional`; it is folded in. ←/→ join ↑/↓ —
a button row's neighbours are to its sides. The typed-filter panel keeps its
one special case: ↑/↓ from its single-line filter field reach the picker (a
List moves its selection, a Tree takes focus). The `arrows_advance_focus`
capability (Button/Toggle/Radio walking the Tab ring on ↑/↓) is gone.

**A tree's ←/→ are the tree's only while they do something.** Right on a
collapsed node expands it, Left on an open node folds it and Left on a child
climbs to its parent; an arrow with none of those to do — Right on a leaf or
an open node, Left on a top-level node — passes (`kinds::tree::lateral`
reports whether it acted), and the spatial move above answers it. A row of
trees side by side (the Workboard's Board columns) is walked with ←/→ that
way. Shift+←/→ already passed when there was nothing to pan.

**Into the tree beside, level with the row left.** The move above picks the
next tree by the trees' rectangles, but the cursor it lands on is the new
tree's row nearest the height of the row the cursor left, among the rows on
screen (`Editor::land_tree_level`), announced to the plugin as a `select`.
Seeding the first visible row instead — what `on_focus_change` does for a
tree entered any other way — made ←/→ across a board's columns jump to the
top of each column. An empty tree is a stop that can show no cursor, so a
board draws an empty column without one.

**Bindings scoped to a control.** A binding whose third element is
`"on:a,b"` applies only while one of the named widgets has focus; on any
other control the key is unbound, so the panel's defaults — the spatial move —
answer it. The New Workspace form's history arrows are bound
`on:project_path,branch,name,cmd`, and its "walk the form" fallback (forwarding
↑/↓ back to the host on every other control) is deleted; search/replace's
history arrows are bound `on:searchField`, and its `lastFocusedWidget` guess
at where focus was is gone.

### R5 — sizes come from layout

A plugin cannot see the width layout gives a control, so every size it worked
out itself was a guess from the terminal's width and the panel's share of it —
right until a frame, a gutter or a sibling changed.

**A `Text` that fills the rest of its row.** `fullWidth: true` on a single-line
field inside a `row` now makes it `Sizing::Flex(1)` and builds the field in a
`layout_reader` at the width it actually got (`fills_row` / `make_field` in
`view/shell/widgets.rs`). The Machine dialog's identity field uses it;
the orchestrator's `machineFieldWidth` (the terminal width less the label and
the frame, guessed) is deleted.

**A table.** `tree({ columns })` with `treeNode(…, { cells })` is a table, and
its cells are nodes of the tree. A cell row is its prefix (indent, fold glyph,
checkbox — the tree row rendered without a body), its cells, and a button column
as wide as the widest row's button. The cells are `text` nodes, each cut by
fresh-ui's own `Elide` at the end its column names (`"head"` keeps a path's
tail, `"tail"` a name's head), laid on fresh-ui's `Columns`
(`Node::columns`): every row and the header give the same natural widths to the
same room, and layout fits them — the widest column gives first, never below a
floor — so the columns line up without anything measuring a width. The natural
widths are the one thing measured outside layout (`kinds::table::natural_widths`,
over every row): the rows are a windowed list, and widths taken from the rows on
screen would change as it scrolled. The list keeps its scrollbar's column
(`scrollbar_gutter`), which is what lets the header, above the list, reserve
the same room. A node without cells (a group heading, a problem line) spans the
row. Tree was extended rather than a new kind added so Import sessions keeps
its folding, selection and row buttons.

A first cut built each cell row as one pre-fitted, padded string inside a
`layout_reader` — measured at the real width, but still a picture of a table.
Its fitting, eliding and padding (`kinds::table::{fit, elide, row_entry,
header_entry}`) are deleted.

Import sessions now passes cells and column titles; `discoverRowRoom`,
`discoverLayout`, `discoverRowEntry`, `discoverHeaderEntry`, `discoverElide`,
`DISCOVER_COL_GAP` and `DISCOVER_TREE_GLYPH_COLS` — the plugin's own copy of
column measuring, fitting, eliding and padding — are deleted.

### R6 — shared composites live in `plugins/lib`

`lib/pickers.ts` holds the two composites dialogs kept building by hand:

- **`PathPicker`**: a text field, `Browse…` beside it, and a browser of one
  machine's folders under them. It owns the browser's state, its rows, its list
  events (walk, go in, pick), Backspace up, Esc to close (focus back on
  `Browse…`), and the pick's write-back (the field shows the pick and takes
  focus). The dialog keeps the field's value and says where the browser starts
  and what it may pick. `Browse…` pressed again closes the browser everywhere
  (before, only the Machine dialog's did). The orchestrator's three copies — a
  project's Path, a machine row's Folder, an ssh identity file — use it; their
  `FolderBrowser` / `browserRows` / `browserGo` / `browserActivate`,
  `browseIdentityFile`, `browseTo` / `openBrowse` / `pickBrowsed` /
  `browseActivate` and the per-dialog list and Esc handling are deleted.
- **`machinePicker`**: the Machine dropdown with `+ Add machine…` beside it,
  one gap and one label in the New Workspace form and the Projects dialog
  (they had used different gaps and translation keys).

Found trying it in tmux: the browser's hint promised `⌫ up · Esc close`, but
only the Projects dialog wired them — in Add Machine, Esc closed the whole
dialog. Every dialog now binds them to the picker's list (`on:<listKey>`).
And going up or into a folder dropped the keyboard focus onto the dialog's
first control, because the list was swapped for a "Loading…" label while the
folder was read; the list now stays mounted (keeping its `..` row) and the
loading line or the error goes under it.

Tests: `plugins/tests/pickers.test.ts` (run with `plugins/tests/run.sh`).

## Checklist

- [x] R1 — controls get keys first; declared dialog-wide shortcuts.
- [x] R2 — the focus key in every `widget_event`, a getter, focus returns to
      the opener; plugin state copies deleted.
- [x] R3 — one shared pop-up; the dropdown and combo-box contracts.
- [x] R3 — the text area keeps its caret in view on every layout; `minRows` /
      `maxRows`.
- [x] R4 — unconsumed arrows move focus by screen position.
- [x] R5 — sizes from layout: fill-the-row `Text`, the table widget.
- [x] R6 — shared composites (path picker, Machine picker) in `plugins/lib`.
