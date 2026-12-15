# Right-to-left and bidirectional text: research and design

> _AI-generated research. Everything below is **PLANNED** unless a section says
> otherwise; where it describes today's code, the source is authoritative._

Purpose: what it takes to give Fresh real right-to-left support: Hebrew first,
then Arabic. That covers displaying and editing RTL and mixed-direction text in
buffers, typing it, a mirrored UI when the UI language is RTL, and every output
backend (terminal, GUI, web). The document records what the code does today,
what each layer has to change, the decisions to take, and a phased plan.

---

## The short version

- **Today Fresh has no bidi support at all, and each backend fails in its own
  way.**
  - **Terminal:** text goes out in logical order. The terminal then either
    shows it reversed (most terminals) or reorders whole screen rows itself
    (VTE, Konsole, mlterm), mixing the gutter, panes and chrome into one
    paragraph.
  - **GUI:** the backend already runs the bidi algorithm on whole screen rows,
    with the same mixing. It moves glyphs but leaves backgrounds, selection and
    the cursor at the logical cells.
  - **Web client:** every non-ASCII cluster is an inline-block, so text stays
    in logical order and Arabic cannot join.
- **The editor must do bidi itself, and every output must stop doing it.**
  Fresh is the only party that knows where a paragraph starts and ends, where
  the cursor is, and which cells belong to which pane. The terminal-WG bidi
  recommendation has an *explicit mode* for exactly this case. In explicit mode
  the application also owns Arabic shaping, which in a cell grid means
  presentation-form characters.
- **One shared "visual line" primitive** does all of it: paragraph levels,
  per-row reordering, mirroring, Arabic joining, and logical↔visual maps. The
  buffer pipeline, `fresh-ui` text, the prompt, the diff view and the web
  client (through WASM) all call it.
- **The buffer pipeline is in good shape for this.** Wrapping, row counts, the
  wrap cache, the visual-row index, scrolling, search, LSP positions and undo
  all stay logical and unchanged. The changes are confined to:
  - where cells land within a row;
  - the per-cell sweeps that assume byte order rises left to right;
  - caret placement and arrow-key semantics.
- **The chrome is in good shape too.** Nearly all of it is `row()` children
  plus flex spacers in `fresh-ui`. A per-node horizontal flip in layout mirrors
  most of it. The rest needs individual work: layer placement, scrollbars,
  directional glyphs, hand-computed x arithmetic, and the Left/Right key
  meanings.
- **Hebrew is mostly a bidi problem; Arabic adds shaping.** Shaping means
  contextual joining forms, lam-alef ligatures, harakat, and fonts that
  actually carry the glyphs. So the plan ships Hebrew first.

---

## 1. Where things stand

### 1.1 Buffer text

- The token → `ViewLine` pipeline assumes visual order is logical order.
  `ViewLine`'s per-char visual-column map and its inverse per-visual-column map
  are monotonic by construction.
- The line renderer walks `ViewLine` chars left to right, merges same-style
  chars into ratatui `Span`s, and hands them to a `Paragraph`.
- Several per-cell sweeps rely on byte offsets rising as x rises:
  - the overlay active-set;
  - the selection active-set;
  - the highlight/semantic span cursors;
  - the composite view's span cursor.

  Reordering cells at draw time breaks all of them.
- The screen→byte map used by mouse hit-testing and wrap-aware Up/Down is built
  from the cells actually drawn, one entry per screen cell. This is good news:
  if reordering happens before that map is built, hit-testing follows for free.
- Cursor movement is logical: Left = previous grapheme, Right = next. Up/Down
  keep a sticky column computed as the width of the logical prefix, which is
  wrong once a row is reordered.
- **Bidi control characters** (LRM/RLM/ALM, the embeddings and overrides
  U+202A–202E, the isolates U+2066–2069):
  - `unicode-width` gives them width 0, so they get no column.
  - ratatui's `Paragraph` then drops them, so they never reach the screen.
  - The caret still stops on each one, invisibly.
  - Fresh shows no marker for them. Hidden reordering controls are a known
    source-code attack (CVE-2021-42574, "Trojan Source"), so this needs fixing
    whatever else happens.
- **Combining marks** (niqqud U+05B0–05C7, harakat U+064B–065F) ride in their
  base letter's cell, which is correct. However, if a style boundary falls
  between base and mark, the span flushes and the mark is dropped as a lone
  zero-width cluster. Examples: a selection edge, an overlay, the cursor.
  `fresh-ui`'s glyph module notes the same limitation.
- **Existing tests** contain Hebrew or Arabic only as width and wrap fuzz
  input. No test asserts visual order.

### 1.2 Chrome (`fresh-ui` and the shell)

- **Layout is physical.**
  - `Dir::{Row, Col}` with no reverse.
  - `Align`/`Justify` Start/End mean left/right on the main axis.
  - `Place::{RightOf, LeftOf, Below, Above, Over}` for layers.
  - `Anchor::Screen(Start)` is top-left.
  - The vertical scrollbar gutter is always the last column.
  - Horizontal overflow caps put `Before` on the left.
- **Exactly one place turns child offsets into absolute rects** (`arrange` in
  the layout module). That is the natural seam for a mirror.
- **Text runs have no alignment.** They always start at `rect.x`. Byte↔cell
  mapping (caret, selection, press-to-caret) assumes column = width of the
  logical prefix. Elision (Tail/Head) cuts logical fragments.
- **Keys:**
  - Focus `ReadingOrder` treats Right as forward.
  - The menu bar binds Left→back and Right→forward.
  - The explorer binds Left→collapse and Right→expand.
  - The `TextField` widget moves by char, has no selection, and maps a click
    column straight to a char index. That is already wrong for CJK.
- **Surfaces with hard-coded sides:**
  - the dock (always left);
  - the status bar `Side::{Left, Right}`, with directional powerline glyphs;
  - menu dropdowns and submenus (`RightOf` with flip, a `>` arrow);
  - tabs (close `×` on the right, title-bar insets);
  - popups (grow rightward from the caret, `[×]` on the right);
  - the context menu (opens down-right of the pointer);
  - explorer indentation, written as leading **spaces**;
  - the settings category tree (left).
- **One precedent exists.** `FileExplorerSide` already flips the sidebar, its
  grip, and the sign of the resize delta.
- **i18n:**
  - Locales: bg cs de en es fr it ja ko pt-BR ru th uk vi zh-CN. There is no
    `he` or `ar`.
  - The locale is a string with no direction attached. Catalog keys starting
    with `_` are skipped as metadata.
  - Plural rules have no `he` (one/two/other) or `ar`
    (zero/one/two/few/many/other).
- **Chrome memoisation.** The status bar and menu bar are memoised on their
  data, so a direction switch has to be part of that data.

### 1.3 Output backends

**Terminal: direct mode and the daemon's capture backend**
- Both write changed cells in logical order, positioning the cursor only on
  discontinuities.
- Both wrap each frame in synchronized output (`?2026`).
- No bidi mode is set. `TerminalModes::enable`/`undo`/`emergency_cleanup` and
  the capture backend's setup/teardown sequences are where it would go.

**GUI (`fresh-gui` on `ratatui-wgpu` 0.5)**
- The backend concatenates every cell of a **whole screen row**, runs
  `unicode_bidi::ParagraphBidiInfo` on it (auto direction), and shapes each
  visual run with rustybuzz.
- It places glyphs at an x accumulated in visual order. Backgrounds and
  `REVERSED` (the cursor, the selection) stay at the logical cell index.
- Results today:
  - RTL glyphs move but their highlights don't.
  - A row whose first strong character is Hebrew becomes an RTL paragraph that
    can swap gutters and panes.
  - If Fresh reordered cells itself, they would be reversed a second time.
- **Fonts.** The main font has no Hebrew or Arabic glyphs. The fallback
  (FreeMono subset) has the glyphs, including presentation forms, but its
  subsetting script drops all OpenType layout features. So the font cannot
  join Arabic or position marks: only presentation-form characters would
  render joined.
- **No IME handling.** `KeyEvent.text` and dead keys are ignored.

**Web client**
- It is a separate DOM client and does not consume the `fresh-ui` display
  list.
- Buffer rows wrap each non-ASCII cluster in a fixed-width `inline-block`.
  These are neutral to browser bidi, so rows stay logical and Arabic cannot
  join.
- Compose/document mode writes real text runs and uses DOM ranges, so the
  browser's own bidi applies there.
- The chrome CSS uses physical properties. Two rules abuse `direction: rtl` as
  an ellipsis trick.

**Integrated terminal (`alacritty_terminal`)**
- No bidi.
- `TerminalCell` holds one `char`, so combining marks are dropped on screen
  and in scrollback.

### 1.4 Input

- **Typing** Hebrew/Arabic letters works: they are plain text input.
- **Shortcuts are broken on a Hebrew or Arabic layout for kitty-protocol
  terminals, the GUI and the web client.** Fresh enables the kitty keyboard
  protocol by default, so Ctrl+ש arrives as `Char('ש')`+Ctrl. The parser never
  reads the protocol's base-layout-key sub-parameter. The GUI uses
  `logical_key` and the web client uses `e.key`, so Ctrl+ש resolves to nothing
  there too. Only legacy encodings (C0 bytes) and Windows win32-input-mode
  happen to work.
- The calibration wizard can map a few Ctrl chords by hand.

---

## 2. External constraints

### 2.1 The Unicode Bidirectional Algorithm (UAX #9)

- **Resolution order.** Levels are resolved per *paragraph* (rules P/X/W/N/I).
  Line breaking happens on the logical text. Then each *line* gets L1 (trailing
  whitespace back to the paragraph level) and L2 (reverse runs by level). This
  matches Fresh's pipeline: wrap logically, as today, then reorder each visual
  row.
- **L3 and L4 are the caller's job.** L3 keeps combining marks after their base
  and L4 mirrors glyphs such as `(`→`)` in RTL runs. `unicode-bidi` does not
  apply either.
- **Crate choice: `unicode-bidi` 0.3.18.** It is already in the lockfile via
  `ratatui-wgpu` and implements bracket pairing (N0). Its API provides
  paragraph-level info, `reordered_levels_per_char`, `reorder_visual` and
  `visual_runs`, which covers both steps above.
- **Mirroring data** comes from `unicode-bidi-mirroring`, already in the
  lockfile via rustybuzz.
- **Alternatives.** ICU4X's bidi is heavier. A hand-rolled UBA is not worth it.
- **Conformance** should be pinned by running `BidiCharacterTest.txt` in our
  own tests (§9).

### 2.2 Terminals: the terminal-WG BiDi recommendation

The recommendation is by Egmont Koblinger at terminal-wg.pages.freedesktop.org/bidi
and is still a draft.

- **Implicit mode** (`CSI 8 h`, BDSM set, the default): the terminal runs bidi
  and shapes Arabic.
- **Explicit mode** (`CSI 8 l`): the terminal lays cells out left to right and
  does nothing else. Bidi *and* shaping are the application's job, and the spec
  says shaping is done with presentation-form characters. No "explicit with
  shaping" mode exists.
- **Paragraph direction** is set with SCP: `CSI 1 SP k` (LTR), `CSI 2 SP k`
  (RTL), `CSI 0 SP k` (terminal default). Apps set it on start and reset it on
  exit.
- **Private modes** (numbers not final):
  - `?2500`: mirror box drawing in RTL.
  - `?2501`: autodetect paragraph direction.
  - `?1243`: swap the arrow keys in RTL paragraphs, default on. An app that
    does bidi itself should turn it off and restore it.
- **Combining marks.** Nonspacing marks (Mn/Me) stay in their base's cell in
  every mode.
- **Implementations.**
  - VTE (GNOME Terminal and the many VTE-based terminals) is the only
    implementation listed, since 0.58.
  - Konsole, mlterm, PuTTY and macOS Terminal do their own non-standard bidi.
    Whether they honour BDSM is unverified and must be tested.
  - Konsole reorders by default through a profile option.
  - xterm, Windows Terminal, kitty, WezTerm, Alacritty and foot do no bidi.
    They show whatever order the application writes, which is the same thing
    explicit mode guarantees.

**Consequence:** if Fresh writes visual order and sends `CSI 8 l`, every
terminal in the "no bidi" group plus VTE is correct. The terminals that
reorder on their own are the risk (§7.2).

### 2.3 Arabic in a cell grid

- **Joining.** Joining forms (isolated, initial, medial, final) come from
  Joining_Type/Joining_Group. In a grid, the realistic way to get them is to
  substitute presentation forms (U+FB50–FDFF, U+FE70–FEFC). VTE, mlterm and
  Emacs on a tty all do this.
- **Known gaps.** Some letters have no presentation form; examples are several
  Persian/Urdu extension letters and a KehEh variant. Nastaliq is out of reach.
  That is acceptable at "terminal quality".
- **Lam-alef** must become one ligature glyph (U+FEF5–FEFC). `unicode-width`
  0.2.2 *already* gives a Lam+Alef sequence total width 1, so wrapping,
  measurement and the ligature agree with no width change.
- **Harakat** are Mn: they stay in the base cell.
- **Spacing.** Kashida and justification are out of scope.

---

## 3. Core decision: Fresh does bidi; outputs only paint cells

Every output is told, or patched, not to reorder:

| Output | What we do |
|---|---|
| Terminal | Write visual order. On start, emit `CSI 8 l` (explicit), `CSI 1 SP k` (LTR screen paragraph; Fresh positions everything itself) and `CSI ? 1243 l` (no arrow swap; save with XTSAVE first where supported). Restore on `undo` and `emergency_cleanup`, and in the capture backend's teardown. Gate on a `terminal.bidi` config (`auto` / `explicit` / `off`). |
| GUI | `ratatui-wgpu` must stop running its whole-row bidi. Either upstream a builder option (e.g. `with_bidi(false)`: place each glyph at its cell's x and shape runs LTR) or vendor-patch the backend. Its row concatenation + rustybuzz path can stay for Latin. |
| Web | Buffer rows are laid out from the same Rust primitive compiled to WASM (next to the existing `uc_clusters`), so the DOM gets visual-order cells. Chrome is DOM-native, so it uses `dir="rtl"` and CSS logical properties instead (§6.5). |

**Why the outputs cannot be trusted to reorder:**
- A terminal or font backend sees one screen row. Fresh's row holds gutter,
  separators, several panes and chrome. One paragraph per row is wrong.
- A wrapped line is one paragraph spread over several rows. Reordering each row
  as its own paragraph gives wrong levels across the break.
- Caret, selection, hit-testing and arrow keys need the logical↔visual map, and
  only the party that did the reordering has it.
- Explicit mode is what the terminal spec recommends for "sophisticated
  BiDi-aware apps".

---

## 4. The shared primitive: a visual line

There should be one module, used everywhere text meets a cell row. It lives in
`fresh-core` because `fresh-editor-core`, the editor and `fresh-highlight-wasm`
already depend on it. `fresh-ui` would take a dependency on it or on
`unicode-bidi` directly (§6.1).

**Input:**
- the logical text of one paragraph;
- a base direction: `Ltr`, `Rtl` or `Auto` (P2/P3, first strong character);
- line ranges, taken from the existing wrap;
- optional **isolated spans**: ranges that resolve as their own isolate (FSI…PDI
  semantics) without control characters being present in the text. Inline
  virtual text, conceal replacements, interpolated i18n values and file names
  in labels use these.

**Output, per line:**
- the resolved levels;
- a visual→logical char permutation, with grapheme clusters kept intact (L3);
- the per-cell display string after L4 mirroring and Arabic joining
  substitution;
- logical↔visual column maps;
- run boundaries for caret affinity.

**Fast path.** A paragraph with no character of class R, AL or AN and no
explicit bidi controls skips everything, and the permutation is identity. An
all-ASCII line never even looks. This keeps pure-LTR files at today's cost; the
renderer already has ASCII fast paths to hang this on.

**Arabic joining** runs on the *logical* paragraph before reordering, because
joining is defined on logical neighbours across the whole paragraph, including
across a wrap break. It produces a per-char display substitute:
- presentation form, or unchanged where none exists;
- lam+alef becomes one ligature in the lam's cell, with the alef as a zero-width
  continuation that maps to the same cell.

The joining table is generated from `UnicodeData.txt` compatibility
decompositions (`<initial>`/`<medial>`/`<final>`/`<isolated>`) and
`ArabicShaping.txt`, checked in like other Unicode tables. Hebrew skips this
step.

---

## 5. Buffer text

### 5.1 Where bidi runs in the pipeline

The order is unchanged up to `ViewLine`s:

```
base tokens → soft breaks → conceal → inline virtual text → wrap → ViewLineIterator
                                                            ↓
                         NEW: per logical line, resolve levels once (shared primitive);
                         per ViewLine (= visual row), apply L1/L2, mirroring, joining
                                                            ↓
                                     virtual lines → folding → render
```

- **`ViewLine` gains an optional bidi layer**, `None` in the fast path:
  - the visual→char permutation;
  - per-char levels;
  - the per-char display substitute.
- **`char_visual_cols` and `visual_to_char` become *screen* maps.** They stop
  being monotonic, and `source_byte_at_visual_col` keeps working unchanged.
  This is the property that makes hit-testing, wrap-aware Up/Down and the
  composite views follow.
- **Wrapping is untouched.** Widths do not depend on direction, so the row
  count and break points of every line stay the same. The tier-1 line-wrap
  cache (keyed on pipeline inputs plus geometry; add the paragraph-direction
  setting to the key) and the tier-2 visual-row index need no change. Neither
  do scrollbar math, page up/down, scroll-sync or fold accounting.
- **Paragraph levels are cached on the logical line.** Every row of a wrapped
  line shares them. The tier-1 entry holds exactly the rows of one logical
  line, so it is the natural home.
- **Inline virtual text and conceal replacements** go in as isolated spans. An
  LTR inlay hint in an RTL sentence then stays one unit and does not scramble
  its neighbours. Line-above/below virtual lines are their own paragraphs.

### 5.2 Rendering: split style resolution from cell emission

- **The renderer gets two passes over a row.**
  1. **Style pass, in logical order, as today.** Overlays, selection, syntax,
     semantic and cursor styling resolve per char with the existing forward
     sweeps. The sweeps keep their monotonic contract.
  2. **Emit pass, in visual order.** Walk `visual_to_char`, take the char's
     resolved style and display substitute, push spans and the screen→byte
     map.

  The style result is per char either way, so this costs one small vector per
  RTL row and nothing in the fast path.
- **Style must be decided per grapheme cluster, not per char.** This removes
  the "mark dropped at a style boundary" bug: a selection edge inside a base
  letter with niqqud would otherwise lose the mark. It is a fix worth doing
  first regardless (Phase 0).
- **Things that are per-row and order-neutral are unaffected:** current-line
  fill, tail fill, rulers and column guides (which are screen columns).
- **The inline diagnostic** ("right-aligned after the text") goes after the
  visual end of the row: left of it in an RTL-aligned row.
- **Whitespace indicators** stay per cell. Tab expansion is resolved before
  reordering, and a tab is a segment separator (class S) in UBA, which needs
  no special handling.

### 5.3 Paragraph direction and alignment (decision)

**Per-line paragraphs.** UAX #9's paragraph separator is the newline, and the
terminal spec agrees. Emacs uses blank-line paragraphs; per-line is simpler and
matches every other component here.

**Base direction is a per-language setting**, like Emacs's
`bidi-paragraph-direction`:
- `ltr`: the default for programming languages. A code line that starts with a
  Hebrew string literal must not become an RTL paragraph.
- `auto`: the default for plain text, Markdown, commit messages and other prose
  types. Each line's first strong character decides.
- `rtl`: forced.

A buffer-level toggle command overrides it, and a status-bar indicator shows it
when non-LTR.

**Alignment:**
- **Recommended: RTL paragraphs right-align** within the content area when wrap
  is on. This is what "true RTL" means to a Hebrew writer. Emacs and word
  processors do it; VS Code does not.
- **With wrap off**, align to the *document's* start so one horizontal scroll
  origin still makes sense.
- **A document whose base direction is RTL** (forced, or `auto` on a file whose
  first strong character is RTL) mirrors the whole text area:
  - the gutter moves to the right edge;
  - `left_column` counts from the right;
  - the scrollbar sits on the left.

  The gutter-on-left assumption is spread through about a dozen places:
  - margin rendering;
  - cell screen-x;
  - line-end and EOF caret;
  - rulers and guides;
  - the screen→byte map slicing;
  - click geometry;
  - compose-mode centering.

  They should all go through one "content x from text column" helper instead
  of adding `gutter_width`.

### 5.4 Caret

- **The cursor stays a logical byte.** Undo, multi-cursor, LSP, search and
  plugins are unaffected.
- **Drawing it is a visual question.** At a byte between two chars of
  different levels the position is ambiguous. Two rules resolve it:
  - draw at the char *following* the position (logical next);
  - at end of a run, use **affinity**: the side the caret arrived from, stored
    on the cursor as a transient hint and not serialised.
- **A terminal block cursor** covers a whole cell, so the ambiguity only shows
  at run boundaries.
- **A bar cursor** can only sit at a cell's left edge. In an RTL char the
  "leading" edge is the right side, so a bar is drawn on the next cell to the
  right. Software-caret mode can do better.
- **Optional, later:** a secondary "split caret" mark at the other candidate
  position, as editors traditionally do.
- **Popups anchor to the drawn caret cell.** `Viewport::cursor_screen_position`
  has its own byte→column math and must use the row's maps.

### 5.5 Movement keys (decision)

**v1, recommended: "logical, swapped by paragraph direction" (Emacs's default
`right-char`/`left-char`).**
- In an RTL paragraph, Left = next grapheme and Right = previous.
- Ctrl+Left/Right do the same for words.
- Home/End stay logical start/end, which is visually right/left in an RTL
  paragraph and is correct.

Why this first:
- it is cheap: no visual map is needed to move;
- it is predictable: it is what the terminal spec's `?1243` arrow swap
  emulates;
- every edit stays a contiguous logical step.

**v2, an option: visual movement** (browsers, Word). Left always moves one cell
left on screen, using the row's maps. It jumps logically at run boundaries,
which some users prefer and others find disorienting.

**Up/Down.** The sticky column must become a *screen* column read from the
row's maps, not the width of the logical prefix. Two functions change: the
column computation in the vertical handlers, and the wrap-aware row scan that
walks cells in byte order.

**Selection** stays a logical range. It renders as up to several visual spans
per row with no extra work once §5.2 is in. Shift+arrows follow whichever
movement mode is active. Mouse drag already works on logical anchor/head
bytes.

**Diff/composite views.** Their navigation is column-based (Left = column−1)
and their row painter walks chars left to right. Both move to the shared maps.
Composite pane rows also use per-codepoint widths, which disagree with the
cluster widths used everywhere else; that is worth fixing at the same time.

### 5.6 Bidi control characters (security and editing)

- **Render them visibly by default.** Each gets a one-cell marker glyph (e.g. a
  dim `⁧`-style symbol or a short `‹RLO›` label) with a theme key. This mirrors
  VS Code's `renderControlCharacters` and its Trojan Source warnings.
- **They still take part in UBA.** The marker is a display substitute, like a
  conceal.
- **Config: `editor.show_bidi_controls`:**
  - `always`;
  - `code` (default: programming languages only);
  - `never`.

  An unbalanced override or embedding in code (e.g. one crossing a string
  literal) can additionally get a diagnostic-style overlay.
- **New commands:** insert LRM / RLM / ALM; wrap the selection in an isolate.

### 5.7 Large files and performance

- **Large files.** The windowed large-file path (wrap off, byte-window tokens)
  resolves levels only on the window it materialises. A paragraph truncated by
  the window can resolve differently at the window edge. That is acceptable for
  multi-GB files and should be documented.
- **Cost.** It sits in the fast-path check, a per-byte class scan only for
  non-ASCII lines, plus UBA for lines that actually contain RTL. Benchmark with
  the existing scroll/render profiling (`docs/internal/profiling.md`).

---

## 6. Chrome: a mirrored UI when the UI language is RTL

### 6.1 `fresh-ui` gets a horizontal direction

**Direction is a render-node property, inherited.** Set it on `BoxProps`, with
a frame-level default from the UI direction. `Ambient`/`provide` is build-time
only and layout cannot see it, so it must live on the render data. It goes into
the memo and constraint-cache keys, and the status-bar and menu-bar memo
inputs.

**Mirror in `arrange`.** For an RTL node, place each in-flow child at
`parent.w − off.x − child.w` instead of `off.x`. Do it per node rather than as
one global flip, so subtrees can opt out. Things that must stay physical opt
out:
- **`Host` leaves** (buffer panes, the terminal grid, embeds). They get a
  mirrored *position* but paint their own content.
- **Title-bar insets.** macOS window controls do not move.

**What else changes:**
- `Align`/`Justify` Start/End become logical.
- **Scroll origin.** For an RTL viewport, `Scroll::Own.x` counts from the right
  edge.
- **The vertical scrollbar gutter moves to the first column.** This touches
  measure, paint and hit-test. Windows and macOS RTL UIs put it on the left.
- Overflow caps' `Before`/`After` become logical.
- **Layers** need the change separately, because `resolve_layers` runs *after*
  `arrange` against physical anchor rects:
  - `Place::{RightOf, LeftOf}` become logical `After`/`Before`;
  - `Over`/`Below` grow from `anchor.right() − w`;
  - `align_to_anchor` Start/End swap;
  - `Anchor::Screen(Start)` is the right edge;
  - the clamp and flip rules apply mirrored.

**Text runs** get bidi through the shared primitive:
- A run's base direction is the node's direction.
- Runs marked as *user content* (file names, buffer names, LSP and plugin
  messages, keybinding labels such as `Ctrl+S`) are isolated spans with `Auto`
  (or forced `Ltr` for paths and key chords), the `<bdi>` behaviour.
- `cell_of`, `byte_of` and `selected_spans` use the maps.
- Text gets start alignment (right edge in RTL).
- Elision cuts the logical end (Tail) or start (Head) and places `…` at the
  matching *visual* end.

**Directional focus** (`Directional`) reads final rects, so it follows the
mirror for free. `ReadingOrder`'s "Right = forward" must use the node's
direction.

**`TextField`** moves to grapheme steps, `TextEdit`-style selection, and the
shared maps for caret and click. It is currently char-indexed and maps click
column to char index.

**Dependency.** `fresh-ui` advertises "one runtime dependency". It already has
`unicode-segmentation` and `unicode-linebreak` beside `unicode-width`, so
adding `unicode-bidi` (or `fresh-core`'s primitive behind a small trait) is a
policy decision to record in its README.

### 6.2 Editor shell surfaces

Most surfaces are `row()` children with `flex(1)` spacers and mirror
automatically. Individual work:

| Surface | Change |
|---|---|
| Frame | The dock and sidebar sides become logical. `FileExplorerSide` gains `start`/`end` (default `start`) and keeps `left`/`right` as physical choices. The hand-computed sidebar x and the resize-delta sign go through the same direction helper the existing side flip uses. |
| Split dividers | The drag delta sign flips under RTL (the first child is on the right). |
| Status bar | `Side::{Left, Right}` → Start/End. Powerline section glyphs (U+E0B0/U+E0B2 and caps) swap. |
| Menus | The bar mirrors. Dropdowns align to the label's right edge. Submenus open `Before` (left), flipping right when out of room. The `>` submenu arrow becomes `<`. Left/Right meanings swap (§6.3). |
| Tabs | The strip mirrors, with `×` on the tab's start side, `+` at the end and the overflow caps logical. Title-bar insets stay physical. |
| Popups and hover/completion | Below-caret popups grow leftward from the caret cell in RTL buffers. `[×]` and scrollbars mirror. Popup anchoring keys off the *buffer's* text direction at the caret, not only the UI direction. |
| Context menu | Opens down-left of the pointer in RTL. |
| File explorer | Indentation becomes layout padding instead of leading spaces, which UBA treats as neutrals. The `▶`/`▼` indicator mirrors to `◀`. Left/Right collapse/expand swap. |
| Settings, keybinding editor | Category tree on the right, card indicator gutter on the right. Both come free once the boxes mirror. |
| Prompt and palette | The input is user text: base direction `Auto` per input (`dir="auto"` semantics), laid out with the shared primitive and scrolled with its maps. Suggestion rows mirror. File-path truncation (`[...]`) must count cells, not bytes. |

**Directional glyph table.** Add a small table with logical names
(`chevron_forward`, `tree_collapsed`, `powerline_forward`, …) resolved by
direction. That replaces literal glyphs scattered through the shell, so themes
and plugins stay direction-correct.

### 6.3 Keyboard under an RTL UI

- **Horizontal chrome navigation swaps** (menu bar, submenu open/close,
  explorer expand/collapse, tab and focus traversal, list columns). Map
  `Intent::Left`/`Right` to logical Backward/Forward by the focused node's
  direction, in one place in the intent layer. Do not duplicate keymap entries.
  Keymaps that name actions such as `file_explorer_expand` keep working: the
  swap happens before action lookup in contexts tagged as "horizontal chrome".
- **Text editing contexts (buffer, prompt) do not take the UI direction.** They
  follow their own paragraph direction (§5.5). An English line in a Hebrew UI
  still moves as English.

### 6.4 i18n and configuration

- **Locales.** Add `he.json` and `ar.json`, with plural rules for `he` (one,
  two, other) and `ar` (zero, one, two, few, many, other).
- **Direction.** Derive it from the language subtag (ar, he, fa, ur, yi, ps,
  sd, ug, dv, ckb) with a `locale_direction()` in `fresh-i18n`. This is more
  robust than a `_direction` catalog key, which the store currently skips.
- **Override.** Add `ui_direction: auto | ltr | rtl` to config, for testing and
  for users who want Hebrew strings with an LTR layout or the reverse. A
  runtime locale or direction change dirties the shell description and the
  chrome memo caches.
- **Interpolated values** (`%{file}`, `%{count}`, key chords) are isolated
  spans when rendered, so `"נשמר %{file}"` with a Latin path reads correctly.
  Translators should not need to insert control characters.
- **Plugins** get `editor.getUiDirection()`. Their `fresh-ui` panels mirror
  automatically. The plugin `.i18n.json` mechanism needs nothing new beyond the
  new locale codes.

### 6.5 Web client chrome

The web chrome is DOM:
- Set `<html dir>` and `lang` from the editor's locale.
- Convert physical CSS (`border-right`, `margin-left: auto`, …) to logical
  properties (`border-inline-end`, `margin-inline-start`, …).
- Replace the two `direction: rtl` ellipsis tricks with proper start-elision,
  since they misbehave with real RTL content.
- Use `<bdi>` / `dir="auto"` for user-content labels.
- Document (compose) mode already uses browser bidi on real text runs; set
  `dir="auto"` per paragraph there.

---

## 7. Backend-specific work

### 7.1 Terminal (direct and daemon capture)

- Add the mode sequences from §3 to the terminal-modes sequence set, the
  enable/undo/emergency paths, and the capture backend's setup/teardown.
- Nothing else in the writer changes. It already writes whatever cells the
  buffer holds, and presentation forms are ordinary characters.

### 7.2 Terminals that reorder on their own (risk)

Konsole (by default), mlterm and macOS Terminal may reorder regardless of BDSM.
That would reverse Fresh's visual-order rows a second time. To do:
1. Test each against `CSI 8 l` and record the results in a compatibility table
   in user docs.
2. Detect the ones known not to honour it from environment variables (e.g.
   `KONSOLE_VERSION`). Show a one-time notice with the setting to turn off,
   e.g. Konsole's profile "Bi-Directional text rendering".
3. Offer `terminal.bidi = off`, where Fresh writes logical order and lets the
   terminal reorder. This mode is honestly degraded: caret, selection and
   multi-pane rows will be wrong. It is still better than double reversal for
   read-mostly use.

### 7.3 GUI

1. **Turn off `ratatui-wgpu`'s row bidi**, either through an upstream option or
   a vendored patch (§3).
2. **Arabic, Phase 4:**
   - **(a) Start with presentation forms.** Use the same cell stream as the
     terminal, which needs only glyph coverage. The fallback font already has
     the presentation-form blocks.
   - **(b) Later, real font shaping.** Shaping uses the font's own joining and
     mark positioning and gives better results than presentation forms. It
     needs:
     - a fallback font subset that *keeps* the GSUB/GPOS features for Arabic
       and Hebrew (the subsetting script strips them today);
     - a way for the backend to shape a run of visual-order RTL cells as one
       RTL run while keeping each glyph inside its cell.

     It is optional polish.
3. **Ship or point at a font with Hebrew and Arabic coverage.** The main font
   has none, and FreeMono's Hebrew and Arabic are serviceable but plain.
4. **Read `KeyEvent.text`** and turn on IME events. Dead keys and
   compose-style niqqud entry need these; Hebrew and Arabic keyboards are
   otherwise direct.

### 7.4 Web client buffer rows

- Expose the shared primitive from `fresh-highlight-wasm` (beside
  `uc_clusters`) as a visual-row call, and build `rowHtml` from its
  visual-order cells.
- The DOM receives already-ordered, already-joined cells, so its fixed-width
  inline-block layout, caret and hit-testing stay column-based and identical to
  the TUI.
- Letting the browser do bidi on real text instead would break column-based
  hit-testing and diverge from every other frontend.

### 7.5 Integrated terminal

- **Fix dropped combining marks first.** Read `zerowidth()` into the cell
  symbol. This is a Phase 0 bug fix independent of bidi.
- **Optionally, later:** implement the spec's *implicit* mode in the panel. Run
  UBA per terminal line at display time (VTE's approach) and honour BDSM/SCP
  from inner programs. That makes `cat hebrew.txt` readable inside Fresh's
  terminal on any host terminal.

---

## 8. Input

- **Shortcuts on Hebrew/Arabic layouts** (this is the highest-value cheap fix):
  - **Kitty protocol:** parse the base-layout-key sub-parameter. Fresh already
    requests "report alternate keys". Carry it on `KeyPress` beside
    `layout_char`. In `router::layout_reading`, fall back to the base key when
    the layout character is unbound.
  - **GUI:** fall back from `logical_key` to `key_without_modifiers` /
    `physical_key` for Ctrl and Alt chords. A physical-key map already exists
    for macOS Right-Alt.
  - **Web:** fall back to `e.code` for modified letter keys.
  - Today the GUI and web paths, and kitty-protocol terminals, cannot use any
    Ctrl-letter binding on these layouts.
- **Typing.** Nothing new beyond §7.3 point 4 for the GUI.
- **Clipboard.** It passes text through unchanged, bidi controls included,
  which is correct. Copy stays in logical order, which is also correct.

---

## 9. Testing

- **UBA conformance.** Run `BidiCharacterTest.txt` (and `BidiTest.txt`) through
  the shared primitive as a unit test. This pins the `unicode-bidi` version's
  behaviour, including N0 bracket pairs and our own L3/L4.
- **Visual-order goldens through the existing vt100 harness.** vt100 does no
  bidi, so a screen capture is exactly what Fresh wrote. Cases to assert:
  - Hebrew, Arabic and mixed lines;
  - numbers in RTL (`AN`/`EN`);
  - brackets;
  - wrapped RTL paragraphs, where levels cross the break;
  - inline virtual text inside RTL;
  - selection spans and caret cells;
  - bidi-control markers.
- **e2e behaviour:**
  - arrow, word and Home/End movement in RTL and mixed paragraphs;
  - Up/Down sticky column across reordered rows;
  - click-to-caret and drag selection;
  - multi-cursor;
  - undo is untouched.
- **Arabic shaping goldens:**
  - joining forms at word edges and across style boundaries;
  - lam-alef;
  - harakat staying in cell under selection edges.
- **Chrome:**
  - `fresh-ui` golden tests with the demo app under RTL;
  - layer placement (submenu flip, popups near the left edge);
  - scrollbar hit-testing on the left;
  - elision position.
- **GUI:** extend `ratatui-wgpu`'s own `arabic()` golden to the no-bidi path.
- **Terminal compatibility matrix**, run manually: VTE, Konsole, mlterm,
  xterm, kitty, WezTerm, Windows Terminal, macOS Terminal and iTerm2. Record
  whether each honours BDSM/SCP and its arrow-swap behaviour.

---

## 10. Phased plan

| Phase | Scope | Notes |
|---|---|---|
| **0: groundwork, independently useful** | Ctrl/Alt shortcuts via base-layout key (kitty, GUI, web). Visible bidi control characters (Trojan Source). Per-grapheme styling so marks never drop at style edges. Integrated terminal keeps combining marks. `he` plural rules. | Small, no design risk; fixes real bugs today. |
| **1: shared primitive and outputs** | The visual-line module (UBA, L1–L4, maps, fast path) with conformance tests. Terminal explicit-mode sequences plus config. `ratatui-wgpu` row bidi off. | Ships nothing visible alone. |
| **2: Hebrew in buffers** | `ViewLine` bidi layer; style/emit split; caret drawing and affinity; paragraph-direction-swapped arrows; screen-column sticky column; per-language base direction; RTL alignment; RTL document mirroring (gutter right). Composite views. Web buffer rows via WASM. | The core of "editing Hebrew". |
| **3: RTL chrome (Hebrew UI)** | `fresh-ui` direction (arrange flip, layers, scrollbars, text runs, elision, `TextField`); shell surfaces table §6.2; directional glyph table; key swaps; `he.json`; `ui_direction`; web chrome logical CSS. | Large but mechanical once `fresh-ui` has direction. |
| **4: Arabic** | Joining and presentation forms, lam-alef, harakat. `ar.json` and plural rules. GUI glyph coverage. Persian/Urdu letters where presentation forms exist. | Builds on Phases 1–3 with no new architecture. |
| **5: polish** | Visual cursor-movement option; split caret; GUI real font shaping (feature-preserving font subset); implicit bidi in the integrated terminal; reorder-happy-terminal detection and notices; bidi-aware Markdown compose mode tuning. | Optional, driven by feedback. |

---

## 11. Decisions to take before implementing

1. **RTL paragraph alignment in code buffers.** Right-align (Emacs, word
   processors) or keep left-aligned and only reorder (VS Code)?
   *Recommendation:* right-align only where base direction is `auto`/`rtl`
   (prose), which code never is by default.
2. **Arrow keys.** Paragraph-swapped logical (recommended v1) or visual?
3. **`ratatui-wgpu`.** Upstream an option or vendor a patch? *Decided:*
   neither. fresh-gui has its own renderer with a visual-order mode, which
   the editor uses.
4. **`fresh-ui` dependency policy.** Accept `unicode-bidi` directly, or reach
   the primitive through a trait the host supplies?
5. **Reorder-happy terminals.** How hard to try. *Decided:* send a
   terminal's own switch where it has one (mlterm, Konsole), document the
   user setting where it has none (kitty), find the terminal by its
   environment and by XTVERSION (which crosses SSH), and let the user say
   who reorders (`editor.bidi_reordering`: `auto`, `editor`, `terminal`;
   View > Bidirectional Text). See "Terminal support matrix" in the
   appendix.
6. **`FileExplorerSide`.** Add logical `start`/`end` and make `start` the
   default, so existing `left` configs keep meaning physical left.

## Appendix: proof of concept status

A proof of concept of phases 1–3 is on this branch. It skips tests on
purpose. Screenshots are in [`rtl-bidi-poc/`](rtl-bidi-poc/).

**Done**

- **Shared primitive (`fresh_core::bidi`).**
  - Reorders grapheme units through `unicode-bidi` (`reorder_units`).
  - Resolves paragraph direction from first strong (`paragraph_is_rtl`).
  - Mirrors characters (`unicode-bidi-mirroring`).
  - Keeps the switches in globals: bidi enabled, UI direction.
  - `ParagraphMode` (`auto`, `auto-rtl`, `rtl`, `ltr`) is per document:
    `BufferSettings::paragraph_direction`, kept in the per-file store only
    (not the workspace, so two stores cannot disagree) and written as soon
    as it changes. Every reader (rendering, the arrow swap, a diff pane)
    takes it from the buffer it is showing; in a diff the menu sets every
    side. `auto-rtl` gives lines without a strong
    letter (empty, digits, `- `) a right-to-left direction, so the caret of
    an empty line in a Hebrew document stays on the right.
- **Buffer.** Each row is reordered after the logical cell pass, by
  `render_line/bidi_row.rs`:
  - Spans and the view map are permuted together, so hit testing,
    selection and Up/Down work unchanged.
  - The paragraph direction comes from the first strong character of the
    paragraph, across soft-wrap rows.
  - RTL paragraphs are right-aligned, and the padding cell next to the text
    carries the EOL byte.
  - The caret at EOL sits at the visual end.
  - `ViewLineMapping` and `byte_to_visual_column` no longer assume the view
    map is in increasing order.
- **Arrows (Emacs style).**
  - In an RTL paragraph, Left and Right step forward and back in logical
    order, swapped (`bidi_swap_horizontal` in `action_dispatch.rs`).
  - The same applies to word moves and selection.
  - The prompt and menus swap the same way.
- **Commands.**
  - `Bidi: Cycle Paragraph Direction` (the current file): auto → auto-rtl →
    rtl → ltr. View > Bidirectional Text has one checked item per value.
  - `Bidi: Toggle UI Direction`.
  - `Bidi: Enable/Disable`.
- **Terminal.**
  - Entering the alternate screen sends `CSI 8 l` (explicit mode), `CSI 1 SP k`
    and `CSI ?1243 l`, so a VTE-family terminal does not reorder Fresh's
    visual-order output a second time.
  - Teardown and emergency cleanup restore all three.
  - mlterm and Konsole get their own switch as well (`BidiTerminal` in
    `terminal_modes.rs`), see the matrix below.

**Terminal support matrix**

Measured under Xvfb with the same document and keys in every terminal
(Hebrew typed in compose mode, and loaded in compose and source mode: the mode
made no difference), then by reading glyph order off screenshots (lamed's
ascender against final kaf's descender).

| Terminal | Own bidi | Without a switch | Fresh's handling | Result |
| --- | --- | --- | --- | --- |
| xterm, Alacritty 0.13.2, urxvt | none | correct | none needed | correct |
| xfce4-terminal (VTE) | implicit, honours BDSM | correct | `CSI 8 l` | correct |
| mlterm 3.9.3 | implicit, ignores BDSM | row reversed again (right-aligned, logical order) | `OSC 5379 ; use_ctl=false` while running, `use_ctl=true` on exit (mlterm's default) | correct |
| Konsole 23.08.5 | implicit (profile option), ignores BDSM | row reversed again (left-aligned, logical order) | `OSC 50 ; BidiRenderingEnabled=false` while running, `=true` on exit (Konsole's default) | correct |
| kitty 0.32.2 | none, but shapes each run right to left | every word's letters mirrored, words in order | none possible; log note; user sets `force_ltr yes` | correct with `force_ltr` |

- **Detection** is first from the environment (`MLTERM`, `KONSOLE_VERSION`,
  `KITTY_WINDOW_ID`/`TERM=xterm-kitty`), and none inside tmux, screen or
  Zellij. In daemon mode it is each client's environment, which the client
  sends (`HOST_ENV_VARS`). Then from XTVERSION: the setup asks `CSI > q`
  next to the color query, and all three answer (`DCS >| kitty(0.32.2) ST`,
  `mlterm(3.9.3)`, `Konsole 23.08.5`). fresh-input-parser reads the DCS as
  `Event::TerminalVersion`, and `BidiTerminal::from_version` names it.
  The answer crosses SSH and wins over the environment (a terminal launched
  from another inherits its variables). A multiplexer answers with its own
  name, which maps to `Plain`. Terminals that do not know the query ignore
  it.
- **Switching.** What a terminal is told is a `BidiSetup` (the setting plus
  the terminal). A change of either leaves the old setup and enters the new
  one (`switch_to`), so an answer that arrives after the first frame, or a
  change from the View menu, reaches the terminal at once. Direct mode keeps
  the applied setup in a process global (`sync_bidi`); the daemon keeps one
  per client and sends the switch with that client's next frame.
- **The setting.** `editor.bidi_reordering`: `auto` (default; Fresh reorders
  and sends the terminal's own switch), `editor` (Fresh reorders, only the
  standard BDSM/SCP request), `terminal` (Fresh does not reorder and sends
  nothing, for a terminal whose own bidi is wanted; in the GUI, bidi off).
  `Bidi: Toggle` flips between `terminal` and the setting for the session
  without saving.
- **Konsole's OSC 50** is xterm's font-change request, so it goes to Konsole
  only. mlterm's OSC 5379 has no other owner.
- **What restoring costs.** Neither terminal answers a query for the setting,
  so exit sets the default. A user who had turned it off in mlterm's config or
  Konsole's profile gets it back on for that window. `use_ctl=false` also
  stops mlterm's Indic shaping while Fresh runs.
- **kitty.** It does no bidi by default, but `hb_buffer_guess_segment_properties`
  makes every run of a right-to-left script shape right to left. A run ends at
  a blank cell or a font change, so each word is mirrored back. Colour
  changes do not split a run (tried: alternating two near-identical colours,
  and bold, per letter). There is no escape for `force_ltr`, and kitty 0.32
  answers `CSI 8 $ p` with 0 with or without it, so Fresh cannot tell whether
  it is set. kitty's next release adds implicit bidi (`CSI 8 h`, FriBidi)
  and reports `force_ltr` as BDSM "permanently reset" (4), but its default
  mode keeps the per-run shaping. Pre-reversing each word for kitty was
  rejected: run boundaries depend on which font covers which character, and
  it would break for users who set `force_ltr`.
- kitty also logs "Unknown CSI code: 'k'" (SCP) and "Unsupported screen
  mode: 1243" for the explicit-mode sequence. Both are harmless.
- **GUI.** fresh-gui's own renderer runs in `BidiMode::VisualOrder`
  (`run_gui` sets it in `GuiConfig`): it draws each row's cells left to right
  as written and shapes every run left to right. The editor reorders rows and
  shapes Arabic itself, exactly as it does for a terminal in explicit mode, so
  highlights, the caret and the selection sit on the cells that show them.
  - `Bidi: Enable/Disable` works as in a terminal; the GUI writes no terminal
    escapes (`Editor::outer_terminal` is false).
  - The Windows screenshot job draws both RTL cases (scenes 6 and 7 of
    `scripts/gui-screenshots`: RTL text, and the mirrored UI).
  - History: the GUI first ran on stock `ratatui-wgpu` 0.5, which runs its
    own bidi pass over each whole screen row (gutter and panes in one
    paragraph), so the editor's reordering had to stay off there. A vendored,
    patched copy was tried and dropped in favour of the new renderer.
- **Chrome (`fresh-ui`).**
  - `render::bidi` lays out each text row in visual order; caret, selection
    and hit-test use it.
  - `arrange` mirrors each child's x inside its parent when the UI is RTL.
  - `place` mirrors left/right placement and alignment.
  - The menu bar, dropdowns, tabs, status bar, palette and scrollbars come
    out mirrored from this.
- **Locale.**
  - `he` and `ar` locales: complete, editor and plugin strings, translated
    against researched glossaries (Microsoft terminology, the language
    academies, GNOME/KDE/LibreOffice). Commands use the verbal noun; Arabic
    count messages carry all six plural forms. Prompt answer letters
    (`prompt.key.*`) stay Latin: they are compared with what is typed.
  - Hebrew and Arabic plural rules.
  - An RTL locale (or `FRESH_UI_DIRECTION=rtl|ltr`) sets the UI direction.

**Done in the second pass**

The second pass started with an interactive audit of the shell and ended
with the same audit again (screenshots `12-` to `16-`).

- **Chrome text direction.** `fresh-ui` text is `dir=auto`: the first
  strong character decides, and otherwise the UI direction does. In an RTL
  UI, text is start-aligned on the right. This covers:
  - the palette, prompts and the file browser (size "78 B" stays in order);
  - confirmation dialogs, menus and submenus.
- **Menus.**
  - In an RTL UI a menu row is an RTL paragraph (a leading RLM), so an
    English label still has its checkbox on the right.
  - Submenus open to the left, with Left.
- **Dialogs and the orchestrator dock** are mirrored.
- **Terminal pane.**
  - Rows are reordered as an LTR paragraph, emulating a terminal's implicit
    mode.
  - Arabic is shaped and combining marks (niqqud) are kept.
  - The cursor maps to its visual column.
- **Hebrew niqqud and cantillation.** Marks ride on their base letter's
  cluster everywhere, and Backspace removes one code point at a time.
- **Arabic shaping** (`fresh_core::arabic_shaping`).
  - Presentation forms are applied by joining type, generated from the
    Unicode decompositions.
  - Applied in the buffer, the terminal pane and `fresh-ui` text.
  - Not done: the lam-alef ligature.
- **Trojan Source markers.**
  - Bidi controls are drawn as `<RLO>`, `<LRI>` and so on, in the warning
    colour, through a new `Marker` view token.
  - Only the embeddings, overrides and isolates are marked. The marks
    (LRM, RLM, ALM) are not, because they only steer neutrals and are common
    in localisation files.
  - `Bidi: Toggle Control Markers` turns them off.
- **Keyboard layout fallback.** A Ctrl/Alt chord on a non-Latin letter
  resolves to its US key:
  - from the kitty protocol's base-layout field when the terminal sends it;
  - otherwise from built-in Hebrew SI-1452 and Arabic layout tables, so
    Ctrl+ש selects all.
- **RTL horizontal scroll.** Units are cut to the window before reordering,
  so a long RTL line scrolls from its right edge.
- **Gutter on the right in an RTL UI.** The gutter is moved after rendering
  and its digit runs are kept in order. The caret and clicks map through
  the move.
- **Drag deltas.** The file-explorer, vertical-split and dock borders follow
  the mouse in an RTL UI.
- **Composite (side-by-side diff) panes** reorder each bidi row.
- **Markdown compose.**
  - RTL headings, lists and quotes are right-aligned.
  - A table in an RTL paragraph is framed right to left: RLM-fenced
    dividers and mirrored corners.
- **Web client.**
  - `js/bidi.js` covers the UAX #9 rules that plain text rows need
    (W1–W7, N0 bracket pairs, N1/N2, L2), plus mirroring and Arabic
    presentation forms.
  - Buffer rows are reordered and RTL paragraphs are right-aligned.
  - The caret, clicks and Left/Right follow the paragraph direction.
  - Non-ASCII glyphs are centred in their cells, so narrow fallback Hebrew
    glyphs are spaced evenly.
  - Chrome text uses the browser's own `unicode-bidi: plaintext`.
  - Each cluster is drawn in its own fixed-width box, so the grid can't
    leave reordering to the browser. That box keeps the grid exact, and
    caret, hit-test and wrap all work in columns. Leaving bidi to the
    browser would mean DOM-range geometry, as the document mode uses.

**Done in the third pass**

- **Side-by-side diff in an RTL UI.**
  - Panes run right to left, so OLD is on the right.
  - Each pane's line numbers stand on its right, and the pane headers are
    right-aligned.
  - Clicks map back through both moves.
- **Tree rows (orchestrator dock)** are an RTL paragraph with each part
  isolated:
  - the name is on the right;
  - the status group is on the left, with the state glyph on the outer
    edge;
  - each item (`+2`, `−1`) keeps its order.
- **File explorer.** The cell that holds a name off its git-status marker
  goes on the marker's side as drawn, so marked rows line up with their
  siblings.
- **Lam-alef ligature.** The ligature takes the lam's cell and the alef's
  cell is left blank. Done in the terminal editor, fresh-ui text and the
  web client.
- **LSP hover** maps through the right-side gutter.
- **Web client page direction.**
  - `i18n.strings` now says whether the UI is RTL, and the page sets
    `dir="rtl"`. Its flex layout mirrors: menu bar, explorer, tabs and
    status bar.
  - The stylesheet uses logical properties (`*-inline-start/end`,
    `text-align: start`).
  - A pane's gutter stands right of its text, with the scrollbar on the
    left.
  - Split sashes follow the mouse.
  - Menu labels and keys are paragraphs of their own, so "Open File..."
    keeps its dots.
- **Terminal pane.** A long wrapped command line with mixed Hebrew and
  English matches the UBA order row by row. The readline artifact seen
  earlier did not reproduce.

**Known gaps**

- The web client's command titles are not localized, so a Hebrew palette
  query finds nothing.
- Tests.
