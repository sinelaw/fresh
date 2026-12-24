/**
 * Plugin widget library — declarative UI for Fresh plugins.
 *
 * Plugins describe panel content as a `WidgetSpec` tree. The host owns
 * rendering, theming, and (in later phases) hit-testing, focus, and
 * keymaps. This module provides:
 *
 *   - Type re-exports from the generated `fresh.d.ts` so plugins import
 *     `WidgetSpec` / `HintEntry` from one place.
 *   - Builder helpers (`row`, `col`, `hintBar`, `raw`) that produce the
 *     correct discriminated-union shape.
 *   - A `WidgetPanel` class that wraps the
 *     `mountWidgetPanel` / `updateWidgetPanel` / `unmountWidgetPanel`
 *     IPC trio with mount-once-then-update semantics.
 *   - `parseHintString(s)` — parses the legacy `Tab:section  Esc:close`
 *     string format used by today's plugin i18n bundles into
 *     `HintEntry[]`.
 *
 * Composites built from these — the path picker (a field, `Browse…` and a
 * folder browser) and the Machine picker — are in `./pickers.ts`; use them
 * rather than assembling the pieces in a dialog.
 *
 * See `docs/internal/plugin-widget-library-design.md`.
 *
 * @example
 *   import { WidgetPanel, hintBar, col, raw, parseHintString } from "./lib/widgets.ts";
 *
 *   const panel = new WidgetPanel(bufferId);
 *   panel.set(col(
 *     raw(myExistingEntries),
 *     hintBar(parseHintString(editor.t("panel.help"))),
 *   ));
 *   // …later, on every state change:
 *   panel.set(col(raw(newEntries), hintBar(myHints)));
 *   // …on close:
 *   panel.unmount();
 */

/// <reference path="./fresh.d.ts" />

// `fresh.d.ts` declares HintEntry / WidgetSpec / TextPropertyEntry as
// ambient globals (it is not an ES module). Re-export the relevant
// type names locally so plugin code can write
// `import type { WidgetSpec } from "./lib/widgets.ts"` without dipping
// into the ambient namespace directly.
export type WidgetSpec = globalThis.WidgetSpec;
export type HintEntry = globalThis.HintEntry;
export type ButtonKind = globalThis.ButtonKind;
export type WidgetAction = globalThis.WidgetAction;
export type WidgetMutation = globalThis.WidgetMutation;
export type TreeNode = globalThis.TreeNode;
export type BoardColumn = globalThis.BoardColumn;
export type BoardCard = globalThis.BoardCard;
export type StyledSegment = globalThis.StyledSegment;
export type TextPropertyEntry = globalThis.TextPropertyEntry;
type InlineOverlay = globalThis.InlineOverlay;
type OverlayOptions = globalThis.OverlayOptions;

// =============================================================================
// Builder helpers — preferred over hand-writing `{ kind: "row", ... }`.
// =============================================================================

/** Horizontal layout. Children laid out left-to-right; inline-sized
 * children collapse into a single line. See §3 of the design doc. */
export function row(...children: WidgetSpec[]): WidgetSpec {
  return { kind: "row", children, wrap: false, justifyEnd: false };
}

/** Horizontal layout that **wraps**: children that don't fit on one line
 * reflow onto additional lines (growing the row's height) instead of being
 * truncated. Children are never split, so wrap a logical group (e.g. a
 * toggle + its accelerator) in a nested `row(...)` to keep it intact. */
export function wrappingRow(...children: WidgetSpec[]): WidgetSpec {
  return { kind: "row", children, wrap: true, justifyEnd: false };
}

/** A wrapping row whose lines settle against its **right edge**: buttons
 * flush right while they fit, wrapping from the left when they do not.
 *
 * Which of those two a given terminal gets is the host's to decide — it lays
 * the row out at a width the plugin cannot see, so a plugin that measured to
 * choose between them would be guessing about a frame that has not happened
 * yet, and would keep the guess across a resize. */
export function endRow(...children: WidgetSpec[]): WidgetSpec {
  return { kind: "row", children, wrap: true, justifyEnd: true };
}

/** Vertical layout. Children stacked top-to-bottom. */
export function col(...children: WidgetSpec[]): WidgetSpec {
  return { kind: "col", children };
}

/** A column that scrolls: its children stacked top-to-bottom in a window
 * that takes the rows its container leaves, with a scrollbar when they are
 * taller. The wheel scrolls it, and a control in it that Tab focuses is
 * brought into view.
 *
 * It needs rows to take: a floating panel as tall as its `heightPct`
 * (`editor.floatingPanelControl(panel.id(), "fill", 1)`). In a panel
 * as tall as its rows it is as tall as its children and never scrolls.
 * Give it a `key` when a panel has more than one, so each keeps its own
 * place. */
export function scroll(children: WidgetSpec[], options?: { key?: string }): WidgetSpec {
  return { kind: "scroll", children, ...(options?.key ? { key: options.key } : {}) };
}

/** Keyboard-hint footer. Renders `<keys> <label>` per entry, with the
 * keys portion styled by the `ui.help_key_fg` theme key.
 *
 * Replaces the per-plugin hand-rolled help row. */
export function hintBar(entries: HintEntry[]): WidgetSpec {
  return { kind: "hintBar", entries };
}

/** A row of tabs: one chosen among several views. Each client draws them
 * as it draws its own tabs (the terminal as its tab strip, the browser as
 * native tabs). A tab's `hint` is the key that chooses it, shown on it.
 *
 * A click on tab `i` fires `widget_event` `eventType: "select"` with
 * `payload: { index: i }`; the choice is the plugin's, so send the spec
 * again with `selectedIndex` moved. Not in the focus ring: the keys that
 * switch tabs are the plugin's own. */
export function tabs(
  entries: Array<{ label: string; hint?: string }>,
  options: { key: string; selectedIndex: number },
): WidgetSpec {
  return {
    kind: "tabs",
    tabs: entries.map((t) => (t.hint ? { label: t.label, hint: t.hint } : { label: t.label })),
    selectedIndex: Math.max(0, options.selectedIndex),
    key: options.key,
  };
}

/** One row of static text — the hint under a field, a status line, a
 * read-only summary. Never focusable, never clickable. `style` colours
 * it (a dim `fg`, `italic`); `labelWidth` indents it into the field
 * column of a form whose controls share that label width, so a hint
 * sits under the value it describes. Omit unset keys rather than
 * passing `undefined` (see `styledRow`).
 *
 * Pass `StyledSegment[]` instead of a string for a row that carries
 * more than one ink — a state glyph in the state's colour followed by
 * the name it belongs to. The segments are the ones `styledRow` takes;
 * `style` still covers the whole row.
 *
 * `wrap` breaks the text across rows at the width layout settles on,
 * rather than clipping it: prose, a long hint, a reason that quotes a
 * pattern. Continuation rows start at the line's own leading indent —
 * `labelWidth` counts — so a wrapped hint stays inside its field
 * column. Leave it off for content that is already line-shaped (a
 * terminal line, a path), which reflowing misrepresents.
 *
 * `elide` is how an unwrapped row that does not fit marks the cut:
 * `"tail"` keeps the head (a message, a line of output), `"head"` keeps
 * the tail (a path). The default clips silently, which is right when the
 * enclosing border already says the row ran out of room. Ask for it here
 * rather than appending your own `…`: only measurement knows whether the
 * text fit, so doing it yourself means being told a width first.
 *
 * `role` says what the row is for — a `title`, a group's `heading`, a
 * `note`, a `count`, a `key`, a `warning`, an `error` — so each client
 * draws it its own way: the terminal in the theme's colours, the browser
 * as a class a skin styles. Prefer it to a `style` that spells out the
 * same inks; keep `style` for an ink that is the row's own.
 *
 * With a `labelWidth`, the label sits in a form's field column; a
 * `caption` then fills the label column beside it, as a control's label
 * does (`Remote: origin`): a value shown on the form's grid, not edited. */
export function label(
  content: string | StyledSegment[],
  options?: {
    style?: Partial<OverlayOptions>;
    labelWidth?: number;
    caption?: string;
    wrap?: boolean;
    elide?: Elide;
    role?: LabelRole;
  },
): WidgetSpec {
  const spec: WidgetSpec = {
    kind: "label",
    text: typeof content === "string" ? content : "",
    labelWidth: options?.labelWidth ?? 0,
    wrap: options?.wrap ?? false,
    elide: options?.elide ?? "none",
    role: options?.role ?? "plain",
  };
  if (typeof content !== "string") spec.segments = content;
  if (options?.style !== undefined) spec.style = options.style;
  if (options?.caption !== undefined) spec.caption = options.caption;
  return spec;
}

/** Imperative-virtual-buffer escape hatch. Wraps an existing
 * `TextPropertyEntry[]` (the same shape `setVirtualBufferContent`
 * already accepts) so a plugin can migrate its panel one widget at a
 * time. */
export function raw(entries: TextPropertyEntry[], key?: string): WidgetSpec {
  return { kind: "raw", entries, key };
}

/** Build a `TextPropertyEntry` from a sequence of styled segments.
 *
 * The plugin describes row content structurally — each segment is a
 * piece of text plus optional `style` and optional nested
 * `overlays`. The host concatenates the segments and emits one
 * inline overlay per styled segment plus the segment's nested
 * overlays shifted by the segment's start position; both happen in
 * Rust against the final text, so the plugin never names byte or
 * codepoint offsets between segments.
 *
 * Use `padToChars` / `truncateToChars` to constrain the entry's
 * total width — both are applied AFTER segment concatenation (so
 * `padToChars: 80` pads the full row to 80 display columns, regardless
 * of how the segments split it).
 *
 * `trailing` is the row's end group: segments drawn flush against the
 * row's end whatever its width (a status, a count). The row's own
 * segments take the room left and are what gives way — cut, or faded
 * with the `fadeTail` property. Each client places the gap; the plugin
 * pads nothing.
 *
 * For freeform overlays inside a single segment (e.g. highlighting
 * pattern matches inside a context string), pass them via the
 * segment's `overlays` field with `unit: "char"`. */
export function styledRow(
  segments: StyledSegment[],
  options?: {
    padToChars?: number;
    truncateToChars?: number;
    properties?: Record<string, unknown>;
    style?: Partial<OverlayOptions>;
    inlineOverlays?: InlineOverlay[];
    trailing?: StyledSegment[];
  },
): TextPropertyEntry {
  // Build the entry by spreading only set fields. The plugin
  // bridge converts JS `undefined` to JSON `null` when an object
  // key is present, which then fails to deserialize as the
  // matching `Option<…>` / `Vec<…>` field on the host. Omitting
  // the key entirely lets serde fall back to `#[serde(default)]`.
  const entry: TextPropertyEntry = { text: "", segments };
  if (options?.padToChars !== undefined) entry.padToChars = options.padToChars;
  if (options?.truncateToChars !== undefined) entry.truncateToChars = options.truncateToChars;
  if (options?.properties !== undefined) entry.properties = options.properties;
  if (options?.style !== undefined) entry.style = options.style;
  if (options?.inlineOverlays !== undefined) entry.inlineOverlays = options.inlineOverlays;
  if (options?.trailing !== undefined && options.trailing.length > 0) entry.trailing = options.trailing;
  return entry;
}

/** Boolean toggle, rendered as `[v] label` / `[ ] label`.
 * Pass `focused: true` to highlight (the host will own focus once
 * the keymap layer is wired).
 *
 * `labelFirst: true` renders the form layout `label: [v]` instead
 * (chip after the label, and only the chip is clickable);
 * `labelWidth` pads the label so a column of controls aligns.
 * `indeterminate: true` renders a neutral `[-]` chip for an
 * unset/inherited value. `mnemonic` names the accelerator letter
 * (`"l"` for `Alt+L`) to underline where it first appears in the
 * label; a letter the label lacks underlines nothing. `disabled: true`
 * shows the toggle dimmed and inert, for a choice the form cannot offer
 * right now. */
export function toggle(
  checked: boolean,
  label: string,
  options?: {
    focused?: boolean;
    indeterminate?: boolean;
    labelFirst?: boolean;
    labelWidth?: number;
    mnemonic?: string;
    disabled?: boolean;
    key?: string;
  },
): WidgetSpec {
  const spec: WidgetSpec = {
    kind: "toggle",
    checked,
    label,
    focused: options?.focused ?? false,
    indeterminate: options?.indeterminate ?? false,
    labelFirst: options?.labelFirst ?? false,
    labelWidth: options?.labelWidth ?? 0,
    key: options?.key,
  };
  // Omit rather than pass `undefined` (the bridge would send `null`).
  if (options?.mnemonic !== undefined) spec.mnemonic = options.mnemonic;
  if (options?.disabled) spec.disabled = true;
  return spec;
}

/** Numeric field, rendered as `label: [ 42 ]`. Press Left/Down
 * (decrement) / Right/Up (increment) to step the value by `step`,
 * clamped to `[min, max]` when set. The value is host-owned instance
 * state after first render (the spec `value` is initial-only); each
 * adjustment fires `widget_event { event_type: "change", payload:
 * { value } }`. Push a new value with `WidgetPanel.setNumber(key, v)`.
 *
 * `integer: true` renders without a decimal point; `percent: true`
 * shows `value * 100` with a `%` suffix (store `0.25`, display `25%`).
 * `labelWidth` pads the label so a column of controls aligns. */
export function number(
  value: number,
  options?: {
    min?: number;
    max?: number;
    step?: number;
    integer?: boolean;
    percent?: boolean;
    label?: string;
    focused?: boolean;
    labelWidth?: number;
    key?: string;
  },
): WidgetSpec {
  return {
    kind: "number",
    value,
    min: options?.min,
    max: options?.max,
    step: options?.step ?? 1,
    integer: options?.integer ?? false,
    percent: options?.percent ?? false,
    label: options?.label ?? "",
    focused: options?.focused ?? false,
    labelWidth: options?.labelWidth ?? 0,
    key: options?.key,
  };
}

/** Single-select dropdown, rendered as `label: [option ▼]`.
 *
 * Closed: ↑/↓ are not the dropdown's — they move focus on; ←/→ step the
 * value in place; Enter, Space, Alt+↓ or a click open the list.
 * Open: ↑/↓, PgUp/PgDn and Home/End move a highlight, and typing jumps
 * to a matching option — none of that is a value change, and nothing
 * fires. Enter, Space or a click commits the highlighted option; Tab
 * commits and moves on; Esc or a press outside closes the list with no
 * event.
 *
 * `change` (`payload: { index, value }`) therefore means a value was
 * accepted, once per commit and only when it differs. `dropdown_open`
 * (`payload: { open }`) reports the list opening and closing. The
 * selected index is host-owned instance state after first render (the
 * spec `selectedIndex` is a seed). Push a new selection with
 * `WidgetPanel.setDropdown(key, index)`.
 *
 * `labelWidth` pads the label so a column of controls aligns.
 *
 * `placeholder` is what the closed dropdown shows while nothing is chosen
 * (`selectedIndex: -1`), e.g. `Choose an agent…`. It is not an option: the
 * open list shows only `options`, and once a value is chosen the dropdown
 * cannot step back to it. */
export function dropdown(
  options: string[],
  options_?: {
    selectedIndex?: number;
    label?: string;
    focused?: boolean;
    labelWidth?: number;
    placeholder?: string;
    key?: string;
  },
): WidgetSpec {
  return {
    kind: "dropdown",
    options,
    selectedIndex: options_?.selectedIndex ?? 0,
    label: options_?.label ?? "",
    focused: options_?.focused ?? false,
    labelWidth: options_?.labelWidth ?? 0,
    open: false,
    scrollOffset: 0,
    // Sent only when set: the host reads an absent placeholder as none, and
    // an `undefined` would arrive as `null`, which is not a string.
    ...(options_?.placeholder ? { placeholder: options_.placeholder } : {}),
    key: options_?.key,
  };
}

/** Inline single-select option group, rendered as
 * `label: (•) A   ( ) B   ( ) C` — every option visible, the selected
 * one filled. Use it for a short, fixed choice a form asks about (a
 * backend, a scope); a longer set is a `dropdown`. Left/Right cycle the
 * selection (wrapping at the ends), Home/End jump it, a click on an option selects it; Up/Down
 * walk the form like Tab. The selected index is host-owned instance
 * state after first render (the spec `selectedIndex` is a seed); each
 * change fires `widget_event { event_type: "change", payload: { index,
 * value } }`.
 *
 * `labelWidth` pads the label so a column of controls aligns. */
export function radio(
  options: string[],
  options_?: {
    selectedIndex?: number;
    label?: string;
    focused?: boolean;
    labelWidth?: number;
    key?: string;
  },
): WidgetSpec {
  return {
    kind: "radio",
    options,
    selectedIndex: options_?.selectedIndex ?? 0,
    label: options_?.label ?? "",
    focused: options_?.focused ?? false,
    labelWidth: options_?.labelWidth ?? 0,
    key: options_?.key,
  };
}

/** Two-column ordered-subset picker: an `Available` column (options
 * not yet chosen) and an ordered `Included` column. Left/Right switch
 * the active column, Up/Down move the cursor, Space moves the focused
 * item across, PageUp/PageDown reorder the Included column. The
 * ordered included set is host-owned instance state after first
 * render; changes fire `widget_event { event_type: "change", payload:
 * { included: [values] } }`. Set it directly with
 * `WidgetPanel.setDualIncluded(key, values)`.
 *
 * `excluded` names option values owned by a sibling list, kept out of
 * this list's Available column (cross-exclusion).
 *
 * The focused column's cursor row is marked `▸`, the other column's
 * parked cursor `▹`, and the active column's header `▾`, so the state
 * reads without relying on color. `activeIncluded` / `availableCursor`
 * / `includedCursor` seed that cursor (host instance state takes over
 * after the first render); `hint` adds a one-line key legend under the
 * columns. */
export function dualList(
  options: { value: string; label: string }[],
  opts?: {
    included?: string[];
    excluded?: string[];
    label?: string;
    focused?: boolean;
    activeIncluded?: boolean;
    availableCursor?: number;
    includedCursor?: number;
    hint?: string;
    visibleRows?: number;
    key?: string;
  },
): WidgetSpec {
  return {
    kind: "dualList",
    options,
    included: opts?.included ?? [],
    excluded: opts?.excluded ?? [],
    label: opts?.label ?? "",
    focused: opts?.focused ?? false,
    activeIncluded: opts?.activeIncluded ?? false,
    availableCursor: opts?.availableCursor ?? 0,
    includedCursor: opts?.includedCursor ?? 0,
    hint: opts?.hint ?? "",
    visibleRows: opts?.visibleRows ?? 6,
    key: opts?.key,
  };
}

/** Action button, rendered as `[ Label ]`. `intent` controls visual
 * emphasis: `"normal"` (default) → no override, `"primary"` → bold,
 * `"danger"` → error theme key.
 *
 * `disabled: true` paints the button with `ui.menu_disabled_fg`,
 * drops it from the Tab cycle, and makes clicks no-ops — for actions
 * that aren't currently available against the surrounding state.
 * The button still occupies its layout cell, so flipping `disabled`
 * doesn't reshuffle the surrounding row. */
export function button(
  label: string,
  options?: {
    focused?: boolean;
    intent?: ButtonKind;
    key?: string;
    disabled?: boolean;
    /** When false, the button renders and stays clickable but is
     * dropped from the Tab cycle. Use for radio-style groups so Tab
     * advances one stop per group (the active option) and ←/→ moves
     * the selection within the group. Defaults to true. */
    focusable?: boolean;
    /** Render the label alone — no `[ ]` frame, no focus-marker
     * gutter — turning the button into an *icon affordance* (a `×`
     * close glyph, a `▾` chevron) rather than a framed action. Use
     * where the glyph itself is the control; keep the default for
     * anything with a word on it. Layout only — `hoverStyle` decides
     * how it looks under the pointer. */
    bare?: boolean;
    /** Stretch the button across the full width it is laid out in (the
     * panel's content width, or its share of an enclosing `row`),
     * padding the label out — and `…`-truncating it when the width
     * can't hold it.
     *
     * Focus and hover paint the button's *own* cells, so a
     * natural-width button leaves the rest of its row unhighlighted
     * even where the container pads the row out around it (a
     * `labeledSection` pads every child to its inner width). Menu
     * entries are rows of a menu rather than free-standing actions, so
     * set this on them and the highlight spans the row — at the width
     * the host actually rendered, with no plugin-side width guess to
     * drift on a resize or a dock drag.
     *
     * Leave it off inside an anchored popup that sizes itself to its
     * content: filling there stretches the popup to the panel width. */
    fullWidth?: boolean;
    /** How the button looks while the pointer is over it. Omit to
     * leave it looking the same hovered as not.
     *
     * The host applies this as the mouse moves, with no round-trip to
     * the plugin, so hover costs a panel re-render and nothing more.
     * It outranks focus styling while both apply.
     *
     * For a close glyph, `{ fg: "ui.tab_close_hover_fg" }` is the
     * editor's shared "close affordance under the pointer" look — the
     * tab `×` and the file explorer's `×` both use it. */
    hoverStyle?: Partial<OverlayOptions>;
    /** How the button looks at rest — not focused, not hovered, not
     * disabled. Omit to keep the look its `intent` gives it.
     *
     * The sibling of `hoverStyle`, one state earlier: `hoverStyle` can
     * say what a control looks like under the pointer, but only this
     * can say that a word IS a control. `{ underline: true }` is the
     * conventional mark. */
    style?: Partial<OverlayOptions>;
    /** The key that does what the button does, as the editor names it
     * (`editor.getKeybindingLabel`), shown on the button the way each
     * client shows a key. Keep `label` the action's name alone: no
     * spaces around it for room, which is the layout's. */
    hint?: string;
  },
): WidgetSpec {
  const spec: WidgetSpec = {
    kind: "button",
    label,
    focused: options?.focused ?? false,
    intent: options?.intent ?? "normal",
    key: options?.key,
    disabled: options?.disabled ?? false,
    focusable: options?.focusable ?? true,
    bare: options?.bare ?? false,
    fullWidth: options?.fullWidth ?? false,
  };
  // Omit rather than pass `undefined`: the plugin bridge turns a
  // present `undefined` into JSON `null`, which fails to deserialize
  // as the host's `Option<OverlayOptions>`.
  if (options?.hoverStyle !== undefined) spec.hoverStyle = options.hoverStyle;
  if (options?.style !== undefined) spec.style = options.style;
  if (options?.hint) spec.hint = options.hint;
  return spec;
}

/** Horizontal spacer of fixed column count. In a `Row` it produces
 * `cols` spaces; at the top level or in a `Col` it produces a
 * short blank line. */
export function spacer(cols: number, key?: string): WidgetSpec {
  return { kind: "spacer", cols, flex: false, key };
}

/** Flex horizontal spacer — fills remaining row width
 * (`panel_width - sum(non-flex children)`). Use to right-align a
 * trailing widget: `row(label, flexSpacer(), button)`. Inside a
 * `col` on a height-budgeted panel it absorbs leftover ROWS instead —
 * `col(content, flexSpacer(), hintBar)` pins the hints to the panel
 * bottom without counting chrome rows. With
 * multiple flex spacers in one row the leftover splits evenly. */
export function flexSpacer(key?: string): WidgetSpec {
  return { kind: "spacer", cols: 0, flex: true, key };
}

/** Full-width horizontal rule. The host draws `ch` (default `─`)
 * across the panel's inner content width, so the separator always
 * matches the rendered width — including a user-dragged dock —
 * without the plugin computing the width itself. This is the
 * declarative analogue of `flexSpacer()`: express "a rule here",
 * let the host (which owns the width) size it. Optional `style`
 * picks the colour (e.g. a dim `fg` for a quiet separator). With a
 * `title` it heads a section: the title at its start, as a heading
 * (`NAME ───` in a terminal; a browser draws its own heading and line). */
export function divider(
  options?: { ch?: string; style?: Partial<OverlayOptions>; key?: string; title?: string },
): WidgetSpec {
  // Omit unset keys rather than passing `undefined`: the plugin bridge
  // turns a present `undefined` into JSON `null`, which fails to
  // deserialize as the host's `Option<…>` fields (see `styledRow`).
  const spec: WidgetSpec = { kind: "divider", ch: options?.ch ?? "─" };
  if (options?.style !== undefined) spec.style = options.style;
  if (options?.key !== undefined) spec.key = options.key;
  if (options?.title !== undefined) spec.title = options.title;
  return spec;
}

/** Vertical list of pre-rendered rows with host-managed selection
 * styling, click routing, and **virtual scrolling**. Plugin passes
 * the full dataset of items; the widget owns scroll offset as
 * instance state (keyed by `key`) and auto-clamps it to keep
 * `selectedIndex` in view. Plugins never compute scroll math.
 *
 * Omit `visibleRows` to auto-size: the host windows the list to the
 * panel height it already knows, minus the rows the list's Col
 * siblings occupy — so a panel with a header and footer never needs
 * `getViewportHeight()` arithmetic. Pass an explicit count only to
 * pin the window (at most one auto-sized list/tree per Col).
 *
 * Click on a row fires `widget_event` with `eventType: "select"` and
 * `payload: { index, key }` where `index` is the *absolute* index
 * into `items` (not the visible-window index).
 *
 * `key` is required for any List that should preserve scroll across
 * re-renders. Lists without a key reset to scroll=0 each render. */
export function list(options: {
  items: TextPropertyEntry[];
  /** Optional per-item widget specs. When provided (non-empty) they
   * override `items`: each renders as a multi-row "card" (e.g. a
   * `labeledSection` for a rounded pill) and the list selects,
   * scrolls, and routes clicks in item units — one card per item.
   * Pass `items: []` alongside. All cards share a uniform height; a
   * click anywhere on a card fires the same `select` event a classic
   * row would. Interactive widgets nested in a card aren't routed. */
  itemSpecs?: WidgetSpec[];
  /** One stable identifier per item, parallel to the item list: one
   * per item, no two alike (e.g. `"file:5/match:23"`). The host keeps
   * each row's state — selection, hover, a card's widgets, a tree
   * node's expansion — by these strings, so a key is what an item is,
   * never where it is. A spec whose keys don't match its items one to
   * one is rejected. */
  itemKeys: string[];
  selectedIndex?: number;
  /** Rows this widget windows to. Omit to auto-size from the
   * host-known panel height (recommended); an explicit value pins
   * the window. */
  visibleRows?: number;
  /** Whether Tab / Shift+Tab lands focus on this list. Default
   * true (matches other tabbable widgets). Set to false in
   * picker-style layouts where the filter input stays focused
   * and Up/Down forward to the list via host smart-keys —
   * skipping the list in the Tab cycle keeps focus jumping
   * straight between filter and action buttons. */
  focusable?: boolean;
  /** Typing jumps to the next item starting with what was typed (the
   * listbox pattern). Off by default — leave it off for a list whose mode
   * binds single letters (`q` to quit), since the focused list is asked
   * first. Turn it on for a list of names to find, such as a file
   * browser. */
  typeAhead?: boolean;
  key?: string;
}): WidgetSpec {
  return {
    kind: "list",
    items: options.items,
    itemSpecs: options.itemSpecs ?? [],
    itemKeys: options.itemKeys,
    selectedIndex: options.selectedIndex ?? -1,
    visibleRows: options.visibleRows,
    focusable: options.focusable ?? true,
    typeAhead: options.typeAhead ?? false,
    key: options.key,
  };
}

/** Construct one node in a `Tree` widget's flat-list spec. The
 * plugin emits a depth-first traversal of its hierarchy, one
 * `treeNode(...)` per node, plus a parallel `itemKeys` array for
 * stable per-row identifiers. `depth` controls indent (`depth * 2`
 * spaces); `hasChildren: true` renders a disclosure glyph (`▶`/`▼`)
 * with a click-to-expand hit area in the indent column. The host
 * filters out descendants of collapsed nodes when rendering. */
export function treeNode(
  text: TextPropertyEntry,
  options?: {
    depth?: number;
    hasChildren?: boolean;
    /** A leaf drawn with no disclosure gutter, flush with its indent (a
     * top-level row beside folders that should start at the panel's
     * edge). Ignored when `hasChildren`. */
    flush?: boolean;
    /** The row can be dragged with the mouse onto another row of the same
     * tree. The plugin hears `widget_event`s on the tree:
     * - `drag`, `payload: { key, target }` — the row lifted and the row under
     *   the pointer (`null` off every row), each time that changes, from the
     *   first row the drag leaves its own for. Draw what a drop there would
     *   do from it.
     * - `drop`, `payload: { key, target, index }` — released on another row.
     * - `dragend`, `payload: { key }` — the drag is over, dropped or not.
     * A plain click hears none of them. A click on a draggable row selects
     * it on the release rather than the press. */
    draggable?: boolean;
    checked?: boolean;
    /** Continuation lines rendered below `text` when the parent
     * `tree` has `itemHeight > 1`. Each entry is one screen row,
     * auto-indented to align under the primary line's body. The host
     * renders at most `itemHeight - 1` of them and blank-pads shorter
     * nodes so every card is the same height. Ignored when the tree
     * is single-line (`itemHeight === 1`). */
    extraLines?: TextPropertyEntry[];
    /** The char range of `text` this row exists to show.
     *
     * A row wider than the panel is windowed by the host; without this
     * the window can only start at the head of the line, which is where
     * a search result's match usually is not. Name the span and the host
     * rests the window on it — and the reader pans away from there with
     * Shift+Left/Right or Shift+wheel.
     *
     * `pinned` keeps that many leading chars in place while the rest of the
     * row slides under them — a row's leading pieces are usually its identity
     * (`path:line`) rather than its content.
     *
     * Chars, not display columns: a plugin has the string, not the
     * terminal's width table. Out-of-range values resolve to the end. */
    windowAnchor?: { pinned?: number; start: number; len: number };
    /** A button drawn at the row's tail, `[ label ]`, held against the
     * panel's right edge: what this row is *for*, said on the row rather
     * than only in a footer. A click on it fires `widget_event`
     * `eventType: "action"` with `payload: { index, key }` and moves the
     * selection to that row; the keyboard reaches the same thing through
     * `activate`. The body is fitted to the columns the button leaves, so
     * a row too wide for the panel slides under its button rather than
     * pushing it off. Ignored on a bordered card. */
    action?: string;
    /** A table row: one cell per column of a `tree({ columns })`. The host
     * fits the columns to the width the tree is laid out at and elides each
     * cell at its column's end; the row is drawn from these instead of
     * `text`. A node without cells in a table (a group heading) is drawn
     * from `text` across the whole row. */
    cells?: Array<string | { text: string; style?: Partial<OverlayOptions> }>;
  },
): TreeNode {
  // `checked` is intentionally Optional<bool>, not a default-false
  // boolean: omitting it (== undefined here) maps to host-side
  // `None`, which means "no checkbox glyph". Per-node opt-in keeps
  // checkable trees mixing checkbox-bearing rows with rows that
  // shouldn't render one (e.g. a header that doesn't itself have
  // a meaningful checked state).
  const node: TreeNode = {
    text,
    depth: options?.depth ?? 0,
    hasChildren: options?.hasChildren ?? false,
    ...(options?.flush ? { flush: true } : {}),
    ...(options?.draggable ? { draggable: true } : {}),
  };
  if (options?.checked !== undefined) {
    node.checked = options.checked;
  }
  if (options?.windowAnchor) {
    // `pinned` is defaulted here rather than left absent: the host's
    // `TextWindowAnchor` takes it as `#[serde(default)]`, so a missing
    // field and a zero mean the same thing on the wire — but the
    // generated type says `pinned: number`, and filling it in is what
    // keeps the two spellings from being a type error for every caller
    // that has no pinned head.
    const { pinned, start, len } = options.windowAnchor;
    node.windowAnchor = { pinned: pinned ?? 0, start, len };
  }
  if (options?.extraLines && options.extraLines.length > 0) {
    node.extraLines = options.extraLines;
  }
  if (options?.action !== undefined) {
    node.action = options.action;
  }
  if (options?.cells && options.cells.length > 0) {
    node.cells = options.cells.map((c) => (typeof c === "string" ? { text: c } : c));
  }
  return node;
}

/** Hierarchical tree with host-managed expand/collapse, selection,
 * scrolling, and click routing.
 *
 * The plugin emits its hierarchy as a flat list of `TreeNode`s
 * (depth-first); the host filters out descendants of collapsed
 * nodes at render time. **Toggling expansion is host-owned** —
 * `Right`/`Left` arrow keys and disclosure clicks update host
 * instance state without the plugin re-emitting. An arrow with
 * nothing to expand, fold or climb to (Right on a leaf, Left on a
 * top-level node) is not the tree's: it passes, and the panel moves
 * focus to the control beside the tree that way. Plugins that
 * need to react to expansion changes listen for
 * `widget_event` `eventType: "expand"`.
 *
 * Click on the disclosure column → `expand` event. Click on the
 * row body → `select` event. Enter/Space on the focused tree →
 * `activate` event with the currently-selected node. Up/Down move
 * selection through the visible (un-collapsed) flat list.
 *
 * `key` is required for any Tree that should preserve scroll +
 * selection + expansion across re-renders. */
export function tree(options: {
  nodes: TreeNode[];
  /** One stable identifier per item, parallel to the item list: one
   * per item, no two alike (e.g. `"file:5/match:23"`). The host keeps
   * each row's state — selection, hover, a card's widgets, a tree
   * node's expansion — by these strings, so a key is what an item is,
   * never where it is. A spec whose keys don't match its items one to
   * one is rejected. */
  itemKeys: string[];
  selectedIndex?: number;
  /** Rows this widget windows to. Omit to auto-size from the
   * host-known panel height (recommended); an explicit value pins
   * the window. */
  visibleRows?: number;
  /** Initial expanded keys; subsequent expansion changes are
   * host-owned and don't read this field. Use
   * `panel.setExpandedKeys(...)` to override host state after
   * mount. */
  expandedKeys?: string[];
  /** When true, every node with `checked: true | false` renders
   * a `[v]` / `[ ]` glyph and emits a `toggle` hit area. Click on
   * the glyph fires `widget_event` `eventType: "toggle"` with
   * `payload: { key, index, checked: <new> }`; the plugin updates
   * its model and pushes the new state back via
   * `panel.setCheckedKeys(...)`. */
  checkable?: boolean;
  /** Fixed number of screen rows per node. `1` (default) is the
   * classic single-line tree. A larger value renders every node as a
   * card that tall — the node's primary `text` plus its `extraLines`,
   * blank-padded to this height. Scroll/selection stay node-based, so
   * single-line trees are unaffected. */
  itemHeight?: number;
  /** When true (and `itemHeight > 1`), card nodes — leaves carrying
   * `extraLines` — render inside a rounded `╭─…─╮` border spanning the
   * panel width (`itemHeight + 2` rows), while non-card nodes (folder
   * headers) render as plain single rows instead of being blank-padded
   * to the card height. */
  cardBorders?: boolean;
  /** Columns of indent per depth level. `2` (default) is the classic
   * tree step. Narrow panels that nest several levels deep can drop to
   * `1` to spend those columns on the node text instead; the disclosure
   * glyph (or the blank standing in for one) still marks each level. */
  indentCols?: number;
  /** When true, a click anywhere on a node with children toggles its
   * expansion (and selects it), not only a click on the `▶`/`▼` glyph.
   * The toggle fires `expand` with `payload: { index, key, expanded }`. */
  toggleOnClick?: boolean;
  /** How far one mouse-wheel notch scrolls the tree: rows of a
   * one-row-per-node tree, screen rows of a bordered-card tree. Omitted:
   * the editor's `mouse_wheel_scroll_lines`. `1` suits a surface read row
   * by row — a board of cards, a table. */
  wheelStep?: number;
  /** **A table**: the columns of the rows that carry `cells`. The host
   * measures the cells, fits the columns to the width layout gives the
   * tree (the widest column gives first), elides each cell at its
   * column's end — `elide: "head"` keeps a path's tail, the default keeps
   * a name's head — and draws a header row of the titles above the rows.
   * Nothing about widths is the plugin's to compute. */
  columns?: Array<{ title: string; elide?: "none" | "head" | "tail"; maxWidth?: number }>;
  key?: string;
}): WidgetSpec {
  return {
    kind: "tree",
    nodes: options.nodes,
    itemKeys: options.itemKeys,
    selectedIndex: options.selectedIndex ?? -1,
    visibleRows: options.visibleRows,
    expandedKeys: options.expandedKeys ?? [],
    checkable: options.checkable ?? false,
    itemHeight: options.itemHeight ?? 1,
    cardBorders: options.cardBorders ?? false,
    indentCols: options.indentCols ?? 2,
    toggleOnClick: options.toggleOnClick ?? false,
    ...(options.wheelStep !== undefined ? { wheelStep: options.wheelStep } : {}),
    columns: (options.columns ?? []).map((c) => ({
      title: c.title,
      elide: c.elide ?? "tail",
      maxWidth: c.maxWidth ?? 0,
    })),
    key: options.key,
  };
}

/** **A kanban board**: columns of bordered cards, side by side, each
 * column scrolling on its own (a wheel notch is one row).
 *
 * The host owns everything interactive. One card is selected across the
 * whole board: `↑` `↓` move within a column, `←` `→` to the nearest card of
 * the next column that has cards, Home / End to a column's ends; a click
 * selects, a double click or Enter opens. A card marked `draggable` moves
 * with `Shift`+arrows, or by dragging it with the mouse: it leaves a gap
 * where it was, the column under the pointer opens one where it would land,
 * pushing its cards down, and on the drop the card shows in its new place
 * while the gap it left closes — all of it animated.
 *
 * Events: `select` `{ key, column }` as the selection moves; `activate`
 * `{ key, column }`; `move` `{ key, from, to, index }` — make the move
 * (card `key` from column `from` to column `to`, at `index` among `to`'s
 * cards once it is taken out) and send the board again. The selection
 * stays on the card wherever it goes. */
export function board(options: {
  columns: BoardColumn[];
  /** The card selected until the user moves the selection. */
  selected?: string;
  key: string;
}): WidgetSpec {
  return {
    kind: "board",
    columns: options.columns,
    ...(options.selected !== undefined ? { selected: options.selected } : {}),
    key: options.key,
  };
}

/** Text input — single-line (`rows: 1`, default) or multi-line
 * (`rows >= 2`). The host owns `value` and `cursorByte` as instance
 * state once the widget renders for the first time; multi-line
 * widgets also own a vertical scroll offset.
 *
 * Single-line (`rows: 1`) renders as `[value]` (or `Label: [value]`
 * if `label` is provided), with `fieldWidth` giving a constant
 * visible width — short values pad with trailing spaces, long
 * values head-truncate with `…` so the tail (where the cursor
 * usually is) stays visible. Smart-key dispatch: `Enter` advances
 * focus; `Up`/`Down` are no-ops; `Home`/`End` jump to the start /
 * end of the whole value.
 *
 * Multi-line (`rows >= 2`) renders as a `rows`-tall block, padded
 * with blanks when `value` is shorter. Smart-key dispatch differs:
 * `Enter` inserts a newline; `Up`/`Down` move between lines;
 * `Home`/`End` are line-relative; long lines tail-truncate with `…`
 * per-line. Plugins that want `Enter` to submit can intercept the
 * key in their own mode binding and call
 * `panel.command(focusAdvance(1))` instead.
 *
 * `key` is required for any text widget that should preserve its
 * value, cursor, and scroll across re-renders.
 *
 * Prefer the `textInput()` / `textArea()` helpers below when the
 * intent is unambiguous — they call this with the right `rows`. */
export function text(
  options: {
    value?: string;
    cursorByte?: number;
    focused?: boolean;
    label?: string;
    placeholder?: string;
    /** Number of visible rows of editing region. `1` (default) =
     * single-line behaviour; `>= 2` = multi-line behaviour. */
    rows?: number;
    /** A multi-line box that **grows with its text**: when set, the box is
     * as tall as its value wraps to — at the width layout gives it, so no
     * plugin guesses a width — between `minRows` (default `rows`) and this,
     * and scrolls past it. The caret is always kept in view. */
    maxRows?: number;
    /** The fewest rows a growing box (`maxRows`) shows. Default `rows`. */
    minRows?: number;
    /** Visible column width. `0` (default) = auto-fit (single-line)
     * or panel width (multi-line). */
    fieldWidth?: number;
    /** Single-line soft cap on visible chars after the
     * `fieldWidth` pad. `0` = no cap. Ignored when `rows >= 2`. */
    maxVisibleChars?: number;
    /** Stretch the visible field to fill the enclosing
     * container's width. Overrides `fieldWidth` when set:
     * the renderer sizes the bracketed region to
     * `panelWidth - label_overhead - bracket_overhead`. Pair
     * with `labeledSection(...)` to get a uniformly full-width
     * fieldset look. */
    fullWidth?: boolean;
    /** Initial completion candidates. Use the
     * `setCompletions(widgetKey, items)` mutation for live
     * updates — the spec field seeds the host's instance state
     * on first render only. Empty = no popup. See
     * `WidgetSpec::Text.completions` (Rust) for the rendering
     * + keyboard semantics. */
    completions?: string[];
    /** Paint the caret as a REVERSED block cell (modal surfaces
     * without a hardware cursor). Default false. */
    blockCaret?: boolean;
    /** Seed selection byte range within `value` (shown with the
     * selection bg while focused). `-1` = none. Seed-only, like
     * `cursorByte`. */
    selStart?: number;
    selEnd?: number;
    /** Form label-column width. When `> 0` (and `label` is set) the
     * single-line field pads the label to this column and separates it
     * from the value with `: `, so a column of controls aligns their
     * value cells. `0` (default) keeps the compact `label [value]`. */
    labelWidth?: number;
    /** Reject every mutating operation (typing, Backspace/Delete, Cut,
     * Paste) while keeping caret motion, selection, and Copy. Implied
     * by `markdown`. */
    readOnly?: boolean;
    /** Render `value` as a markdown document (multi-line only): the
     * host renders it through the same engine as LSP hover docs and
     * word-wraps to the widget's width. Forcibly read-only; the caret,
     * selection, and Copy operate on the rendered plain text. */
    markdown?: boolean;
    /** A single-line field that offers a list (its `completions`) as
     * well as free text — a combo box. Drawn with a `▼` inside its `]`
     * (`▲` while the list is open), so the field says it has a list
     * before it is focused. With the list closed, ↓ / Alt+↓, Enter in an
     * empty field or a click on the arrow fires `completion_request`:
     * answer it with
     * `setCompletions`. Don't open the list on focus. */
    combo?: boolean;
    /** Which end of a value too long for its field an unfocused field
     * shows: `"head"` keeps the end and marks the cut at the start
     * (`…/doc/notes.html`), for a path. Default: the value's start. */
    elide?: "none" | "tail" | "head";
    key?: string;
  } = {},
): WidgetSpec {
  return {
    kind: "text",
    value: options.value ?? "",
    cursorByte: options.cursorByte ?? -1,
    focused: options.focused ?? false,
    label: options.label ?? "",
    placeholder: options.placeholder,
    rows: options.rows ?? 1,
    minRows: options.minRows ?? 0,
    maxRows: options.maxRows ?? 0,
    fieldWidth: options.fieldWidth ?? 0,
    maxVisibleChars: options.maxVisibleChars ?? 0,
    fullWidth: options.fullWidth ?? false,
    completions: options.completions ?? [],
    completionsVisibleRows: 0,
    blockCaret: options.blockCaret ?? false,
    selStart: options.selStart ?? -1,
    selEnd: options.selEnd ?? -1,
    labelWidth: options.labelWidth ?? 0,
    readOnly: options.readOnly ?? false,
    markdown: options.markdown ?? false,
    combo: options.combo ?? false,
    elide: options.elide ?? "none",
    key: options.key,
  };
}

/** Multi-line text widget. Thin wrapper over `text({ rows, ... })`
 * for ergonomic intent — renders as a `rows`-tall block with
 * Enter-inserts-newline / Up-Down-line-nav semantics. Default `rows`
 * is 5; pass `rows: N` to override. */
export function textArea(
  options: {
    value?: string;
    cursorByte?: number;
    focused?: boolean;
    label?: string;
    placeholder?: string;
    /** Visible rows of editing area; default 5. With `maxRows`, the
     * fewest rows the box shows. */
    rows?: number;
    /** Grow with the text up to this many rows, then scroll. */
    maxRows?: number;
    /** Visible column width; `0` = use panel width. */
    fieldWidth?: number;
    fullWidth?: boolean;
    key?: string;
  } = {},
): WidgetSpec {
  return text({
    ...options,
    rows: options.rows ?? 5,
  });
}

/** Single-line text widget. Thin wrapper over `text({ rows: 1,
 * ... })` matching the historical `textInput(value, opts)`
 * signature. Renders as `[value]` (or `Label: [value]` if `label`
 * is provided), with Enter-advances-focus semantics. */
export function textInput(
  value: string,
  options?: {
    cursorByte?: number;
    focused?: boolean;
    label?: string;
    placeholder?: string;
    /** Soft truncation cap (legacy). Prefer `fieldWidth`. */
    maxVisibleChars?: number;
    /** Constant visible width inside the brackets. */
    fieldWidth?: number;
    /** See `text({ fullWidth })`. */
    fullWidth?: boolean;
    /** See `text({ combo })`. */
    combo?: boolean;
    key?: string;
  },
): WidgetSpec {
  return text({
    value,
    cursorByte: options?.cursorByte,
    focused: options?.focused,
    label: options?.label,
    placeholder: options?.placeholder,
    rows: 1,
    fieldWidth: options?.fieldWidth,
    maxVisibleChars: options?.maxVisibleChars,
    fullWidth: options?.fullWidth,
    combo: options?.combo,
    key: options?.key,
  });
}

/** Reserve a rectangle in the layout for the host to natively
 * render the editor window identified by `windowId`. The widget
 * itself emits `rows` blank lines so layout reserves the space;
 * the host's paint path then overlays the live window UI (split
 * tree, terminals, syntax highlighting, decorations) into the
 * reserved rectangle.
 *
 * A `windowId` that names no window (a workspace with no window
 * yet) renders the placeholder blanks without dispatching the
 * per-window paint.
 */
export function windowEmbed(options: {
  windowId: WindowId;
  rows: number;
  key?: string;
}): WidgetSpec {
  return {
    kind: "windowEmbed",
    windowId: options.windowId,
    rows: options.rows,
    key: options.key,
  };
}

/** A picture, by the handle `editor.loadImageFile` (or
 * `captureProgramImage`) gave for it, drawn by the means the terminal has —
 * kitty graphics, sixel, or half blocks anywhere — as pictures in buffers
 * are. It takes `rows` rows; the picture is drawn from their top, centred
 * across the width the parent gives it, and cropped to them. A handle that
 * names no picture (released, or `0` while one is made) leaves them blank,
 * so the space can be laid out before the picture is ready. Load the
 * picture at most as large as the room it gets.
 *
 * With a `key` and `focusable`, Tab stops on it and a bar beside it marks
 * it focused; in a `scroll` window the arrows, Page Up/Down and Home/End
 * then scroll the window over it (a picture taller than its window).
 */
export function image(
  handle: number, rows: number, options: { key?: string; focusable?: boolean } = {},
): WidgetSpec {
  return { kind: "image", handle, rows, key: options.key, ...(options.focusable ? { focusable: true } : {}) };
}

/** Group a single child widget inside a rounded, thin border
 * with `label` printed as a top-left legend (HTML
 * `<fieldset>` semantics). The host renders three rows:
 *
 *     ╭─ Label ──────────────────╮
 *     │ <child rendered content> │
 *     ╰──────────────────────────╯
 *
 * The section always spans the parent's available width. The
 * child is rendered with the inner width (parent width minus
 * 4 columns of border + padding), so child widgets that honour
 * `fullWidth: true` size themselves to fill the inner area.
 * Focus, hit areas and cursor positions bubble up from the
 * child unchanged, shifted by the border offset. */
export function labeledSection(options: {
  label?: string;
  child: WidgetSpec;
  /** How the section's own chrome — border and legend — looks while
   * `key` is the hovered widget. A section emits no hit of its own, so
   * give it the key of a control inside it and the frame answers with
   * that control: a card whose rows share one key lights as a card. */
  hoverStyle?: Partial<OverlayOptions>;
  /** When this section is a Block child of a Row, request a
   * specific share of the row's width as a percentage (1..=100).
   * Out-of-range values fall back to the equal-split default.
   * Useful for picker-style layouts: a narrow list pane next to
   * a wide preview pane. */
  widthPct?: number;
  /** When this section is a Block child of a Row, request exactly this
   * many columns. Takes precedence over `widthPct`, and is what you
   * want whenever you have a measure in mind: a percent is an integer,
   * so "a third of the row" does not divide — three equal siblings
   * either overflow the panel, and the host wraps the last onto its own
   * line, or leave a remainder that all lands on one side. */
  widthCols?: number;
  key?: string;
}): WidgetSpec {
  const spec: WidgetSpec = {
    kind: "labeledSection",
    label: options.label ?? "",
    child: options.child,
    widthPct: options.widthPct,
    key: options.key,
  };
  if (options.widthCols !== undefined) spec.widthCols = options.widthCols;
  if (options.hoverStyle !== undefined) spec.hoverStyle = options.hoverStyle;
  return spec;
}

/** Float `child` over the rest of the layout instead of consuming
 * vertical space. Place inside a `Col` at the position where you
 * want the overlay to anchor — at paint time the child renders
 * at that row but DOES NOT push the rows below it down. Used for
 * dropdown completions, tooltips, hover popups — anything that
 * should appear next to a focused widget without reflowing the
 * panel each time it shows or hides.
 *
 * Hit-testing: overlays paint on top, so clicks inside the
 * overlay's region go to the overlay (not what's underneath).
 * Tab cycle: the child IS walked for tabbable keys — give it a
 * `key` if you want focus to reach it, or leave it keyless to
 * keep it out of the cycle (the typical popup case). */
export function overlay(
  child: WidgetSpec,
  options?: { key?: string },
): WidgetSpec {
  return {
    kind: "overlay",
    child,
    key: options?.key,
  };
}

/** A popup layer: the child paints OVER the panel's rows (like
 * `overlay`) as a first-class tree node — part of the layout-box
 * tree, pointer-opaque, and slated to grow screen-space anchoring
 * so a popup near a panel edge is not clipped. Prefer this over
 * `overlay` for new popup UI. */
export function popup(
  child: WidgetSpec,
  options?: {
    key?: string;
    /** Anchor [row, col] in panel-inner coordinates the popup drops
     * from (host resolves the final rect: below the anchor, flipping
     * above near the frame edge, clamped on screen). */
    anchor?: [number, number];
    /** Escape the panel's clipping and paint at screen level (what
     * the dropdown pop-over does). Default: panel-clipped. */
    screenSpace?: boolean;
  },
): WidgetSpec {
  return {
    kind: "popup",
    child,
    key: options?.key,
    anchor: options?.anchor,
    screenSpace: options?.screenSpace ?? false,
  };
}

/** A focus and event scope around a subtree — the unit for composing
 * reusable pieces. Renders its child transparently (no chrome of its
 * own); Tab / Shift+Tab cycle among the focusable widgets INSIDE the
 * component instead of the whole panel, so a picker or dialog subtree
 * keeps its own ring without hand-written focus code. Give it a `key`
 * for stable identity (keyed reconciliation, targeted swaps). */
export function component(
  child: WidgetSpec,
  options?: { key?: string },
): WidgetSpec {
  return {
    kind: "component",
    child,
    key: options?.key,
  };
}

// =============================================================================
// HintEntry parsing — for the legacy `Tab:section  Esc:close` format
// shipped in existing plugin i18n bundles.
// =============================================================================

/** Parse a hint string of the form `<keys>:<label>  <keys>:<label> ...`.
 *
 * The separator between entries defaults to two-or-more spaces (matching
 * what existing i18n bundles use). The separator between keys and label
 * within an entry is a colon.
 *
 * Empty input yields an empty array. Entries without a colon are
 * preserved with empty label. */
export function parseHintString(
  s: string,
  options?: { entrySep?: RegExp; keyLabelSep?: string },
): HintEntry[] {
  if (!s) return [];
  const entrySep = options?.entrySep ?? /\s{2,}/;
  const keyLabelSep = options?.keyLabelSep ?? ":";
  const parts = s.split(entrySep).filter((p) => p.length > 0);
  return parts.map((part) => {
    const idx = part.indexOf(keyLabelSep);
    if (idx < 0) {
      return { keys: part, label: "" };
    }
    return {
      keys: part.slice(0, idx).trim(),
      label: part.slice(idx + keyLabelSep.length).trim(),
    };
  });
}

// =============================================================================
// WidgetPanel — mount-once-update-many wrapper around the IPC trio.
// =============================================================================

/** A handle to a mounted widget panel. Construct one per virtual
 * buffer that should host widget-rendered content; call `set(spec)`
 * on every render; call `unmount()` when the buffer is closed.
 *
 * The first `set()` issues `mountWidgetPanel`; subsequent calls
 * issue `updateWidgetPanel`. Idempotent re-mount is guaranteed by the
 * host (see `WidgetRegistry::mount`). */
export class WidgetPanel {
  private mounted = false;
  private readonly panelId: number;
  private readonly bufferId: number;
  private readonly options: WidgetPanelOptions | undefined;

  /** `options` are host behaviours the spec does not describe, applied
   *  at mount and kept for the panel's life — see `WidgetPanelOptions`.
   *  Pass `{ autoFocusFirst: false }` when "nothing focused" is a real
   *  resting state for the panel, or clearing focus will not clear it:
   *  the next repaint re-seeds it onto whichever widget happens to be
   *  first in the tab order. Pass `{ focusFollowsCursor: true }` for a
   *  panel mounted into a buffer the reader moves a caret through, so
   *  focus and that caret stay on the same thing in both directions —
   *  which makes "nothing focused" the common case, so the two options
   *  are nearly always set together. */
  constructor(
    bufferId: number,
    panelId?: number,
    options?: WidgetPanelOptions,
  ) {
    this.bufferId = bufferId;
    this.panelId = panelId ?? allocatePanelId();
    this.options = options;
  }

  /** Returns the plugin-allocated panel id, useful for routing
   * widget events back through `editor.on("widget_event", ...)`. */
  id(): number {
    return this.panelId;
  }

  /** Render or re-render the panel against the given spec.
   * Cheap to call on every state change; the host reconciles. */
  set(spec: WidgetSpec): boolean {
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    if (!this.mounted) {
      this.mounted = true;
      return editor.mountWidgetPanel(
        this.panelId,
        this.bufferId,
        spec,
        this.options,
      );
    }
    return editor.updateWidgetPanel(this.panelId, spec);
  }

  /** Tear down the panel. The plugin retains ownership of the
   * underlying virtual buffer. Subsequent `set()` calls re-mount. */
  unmount(): boolean {
    if (!this.mounted) return true;
    this.mounted = false;
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.unmountWidgetPanel(this.panelId);
  }

  /** Route a key/nav action to the focused widget in this panel.
   * The host computes the result on the focused widget's kind and
   * fires `widget_event` as appropriate. See `WidgetAction` for
   * the action shapes. */
  command(action: WidgetAction): boolean {
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.widgetCommand(this.panelId, action);
  }

  /** Apply a targeted mutation in place — the IPC fast path.
   * Use instead of `set(spec)` when only one widget changes;
   * the host applies the mutation directly and re-renders
   * without re-transmitting the full spec. See `WidgetMutation`
   * for the shapes. The typed wrappers below cover the common
   * cases. */
  mutate(mutation: WidgetMutation): boolean {
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.widgetMutate(this.panelId, mutation);
  }

  /** Set a `TextInput`'s value (and optionally cursor byte).
   * Mutates host instance state; doesn't re-transmit the full
   * spec. */
  setValue(widgetKey: string, value: string, cursorByte?: number): boolean {
    return this.mutate({ kind: "setValue", widgetKey, value, cursorByte });
  }

  /** Set a `Toggle`'s checked state. */
  setChecked(widgetKey: string, checked: boolean): boolean {
    return this.mutate({ kind: "setChecked", widgetKey, checked });
  }

  /** Set a `List`'s selected index. */
  setSelectedIndex(widgetKey: string, index: number): boolean {
    return this.mutate({ kind: "setSelectedIndex", widgetKey, index });
  }

  /** Set a `Number` widget's value. Clamped to the widget's
   * `[min, max]` on the next render. Does not fire a `change`
   * event (a plugin-driven set is not a user edit). */
  setNumber(widgetKey: string, value: number): boolean {
    return this.mutate({ kind: "setNumber", widgetKey, value });
  }

  /** Set a `Dropdown` widget's selected index. Clamped to the option
   * set on the next render; does not fire a `change` event. */
  setDropdown(widgetKey: string, index: number): boolean {
    return this.mutate({ kind: "setDropdown", widgetKey, index });
  }

  /** Replace a `DualList` widget's ordered included set. Unknown
   * values are dropped on the next render; does not fire a `change`
   * event. */
  setDualIncluded(widgetKey: string, included: string[]): boolean {
    return this.mutate({ kind: "setDualIncluded", widgetKey, included });
  }

  /** Update a Text widget's suggestion list (a combo box). Empty
   * `items` closes it; non-empty opens it with nothing highlighted.
   *
   * The field owns the list's keys: ↓ steps into it, ↑/↓ and PgUp/PgDn
   * move the highlight, Enter or Tab on a highlighted row accepts it,
   * and Esc (or a press outside) closes it before a second Esc reaches
   * the dialog. On accept the host puts the value in the field, closes
   * the list and fires `change` (the new value) then `completion_accept`
   * — push new items from the `change` if the list should come back.
   * Enter or Tab with nothing highlighted closes the list and goes on to
   * the dialog / the next control. */
  setCompletions(
    widgetKey: string,
    items: Array<string | { value: string; kind?: string }>,
  ): boolean {
    return this.mutate({ kind: "setCompletions", widgetKey, items });
  }

  /** Replace a `List`'s items + parallel `itemKeys` (one per item, no
   * two alike). */
  setItems(
    widgetKey: string,
    items: TextPropertyEntry[],
    itemKeys: string[],
  ): boolean {
    return this.mutate({ kind: "setItems", widgetKey, items, itemKeys });
  }

  /** Replace a `Tree`'s expanded-keys instance state. The host
   * normally owns expansion (Right/Left arrows + disclosure
   * clicks); use this when a non-user action drives expansion
   * (e.g. "expand all", reveal-on-search). */
  setExpandedKeys(widgetKey: string, keys: string[]): boolean {
    return this.mutate({ kind: "setExpandedKeys", widgetKey, keys });
  }

  /** Stamp `checked` onto every node in the named `Tree` whose
   * `itemKey` appears in `keys`. Used by the `toggle` event
   * handler to push the post-click state back without a full spec
   * re-emit. Nodes whose existing `checked` is `undefined` (no
   * checkbox glyph) are unchanged. */
  setCheckedKeys(widgetKey: string, checked: boolean, keys: string[]): boolean {
    return this.mutate({ kind: "setCheckedKeys", widgetKey, checked, keys });
  }

  /** Show a move in the named `Tree` before it happens — the file
   * explorer's drag preview: an empty row opens directly under `afterKey`
   * (the folder the row would land in; `null` for the top of the tree), and
   * `label` is typed into it a character at a time while the same
   * characters ghost out of `sourceKey`'s row. It stays until
   * `endTreeMovePreview`; calling this again replaces it (the same move
   * keeps playing rather than starting over). */
  previewTreeMove(
    widgetKey: string,
    sourceKey: string,
    afterKey: string | null,
    label: string,
  ): boolean {
    return this.mutate({ kind: "previewTreeMove", widgetKey, sourceKey, afterKey, label });
  }

  /** End the named `Tree`'s move preview: `commit: false` drops it;
   * `commit: true` lets it finish and then fires `movepreviewend`
   * (`{ key: sourceKey }`) on the tree — make the move there. */
  endTreeMovePreview(widgetKey: string, commit: boolean): boolean {
    return this.mutate({ kind: "endTreeMovePreview", widgetKey, commit });
  }

  /** Append `newNodes` (and parallel `newItemKeys`) to an existing
   * `Tree`'s node list — the streaming-friendly counterpart to
   * `setItems`. Existing selection, scroll, and expansion state are
   * preserved; the renderer simply has more tail to paint on the next
   * cycle. Cheap relative to a full spec re-emit for plugins that
   * stream large result sets (e.g. a project-wide grep). */
  appendTreeNodes(
    widgetKey: string,
    newNodes: TreeNode[],
    newItemKeys: string[],
  ): boolean {
    return this.mutate({
      kind: "appendTreeNodes",
      widgetKey,
      newNodes,
      newItemKeys,
    });
  }

  /** Replace the entries of a `Raw` widget identified by `widgetKey`.
   *
   * Use this when a small piece of panel chrome (a label, a header,
   * a status line) needs to change but the rest of the spec is
   * unchanged — calling `set(...)` to push the whole spec just to
   * flip a few characters would force a `js_to_json` walk of every
   * other widget (and every `Tree` node) in the panel, which can
   * block the JS thread for hundreds of ms on large panels. */
  setRawEntries(widgetKey: string, entries: TextPropertyEntry[]): boolean {
    return this.mutate({ kind: "setRawEntries", widgetKey, entries });
  }

  /** Set the title of a `divider` identified by `widgetKey` (`""` for a
   * plain rule): a heading whose count changes, kept current without
   * sending the whole spec again (see `setRawEntries`). */
  setTitle(widgetKey: string, title: string): boolean {
    return this.mutate({ kind: "setTitle", widgetKey, title });
  }

  /** Set the panel's focused widget by key. Passing a key that isn't
   * a current tabbable (a disabled control, or none) is harmless —
   * focus is clamped to the first tabbable (to none, on a panel that
   * doesn't focus its first control on mount), whatever had it before.
   * No `focus` event is sent: the plugin asked for the move. */
  setFocusKey(widgetKey: string): boolean {
    return this.mutate({ kind: "setFocusKey", widgetKey });
  }

  /** The key of the widget that holds this panel's focus, `""` for none.
   * The host owns focus — Tab, a click, a control's own move and
   * `setFocusKey` all write the one fact this reads — so read it here
   * rather than keeping a copy in step from `focus` events. Every
   * `widget_event` carries the same answer as `focus_key`. */
  focusKey(): string {
    // deno-lint-ignore no-explicit-any
    return (globalThis as any).editor.getPanelFocusKey(this.panelId);
  }
}

// =============================================================================
// FloatingWidgetPanel — mount-once-update-many wrapper for centered
// floating overlays (no virtual buffer required).
// =============================================================================

/** A handle to a floating widget panel — a modal-ish overlay
 * rendered in a centered frame on top of the editor, dimming the
 * background. Unlike `WidgetPanel`, no virtual buffer is needed;
 * the host owns the rect and paints the spec inside it.
 *
 * `mount({ widthPct, heightPct })` mounts the panel and renders
 * the spec; `update(spec)` re-renders against the previous instance
 * state; `unmount()` tears it down. The host routes keys to the
 * focused widget automatically while a floating panel is up: Esc
 * unmounts and fires a `widget_event` "cancel"; Tab / Enter /
 * arrows / Backspace / printable chars route through the same
 * smart-key dispatch as `WidgetPanel.command(key(...))`. */
export class FloatingWidgetPanel {
  private mounted = false;
  private readonly panelId: number;

  constructor(panelId?: number) {
    this.panelId = panelId ?? allocatePanelId();
  }

  /** Returns the plugin-allocated panel id, useful for routing
   * widget events back through `editor.on("widget_event", ...)`. */
  id(): number {
    return this.panelId;
  }

  /** Mount the panel as a centered overlay sized by `widthPct` /
   * `heightPct` (percent of terminal, clamped 1..=100). Cheap to
   * call repeatedly with a new spec — re-mounting replaces the
   * existing panel. */
  mount(
    spec: WidgetSpec,
    options: {
      widthPct?: number;
      heightPct?: number;
      asDock?: boolean;
      /** When true, the host reserves a two-column gutter on every
       * focusable control for the `▸ ` focus marker, so the focused
       * control is legible from a plain terminal capture and the
       * layout stays constant as focus moves. Default false. */
      focusMarker?: boolean;
      /** Native modal-frame title. When set, the host draws a title bar
       * into the centered panel's top border (the dialog's *shell* —
       * you no longer fake a title with a `labeledSection` border inside
       * the spec). Ignored for `asDock`. Omitted → untitled frame. */
      title?: string;
      /** Native modal-frame close button. When true, the host draws a
       * `[×]` at the centered panel's top-right; clicking it dismisses
       * the panel exactly like Esc / Cancel (fires the panel's `cancel`
       * `widget_event`). Ignored for `asDock`. Default false. */
      closable?: boolean;
      /** Mount without taking keyboard focus — the editor keeps the
       * keys. Use this instead of mount-then-`blur` for a panel that
       * must never own the keyboard (command dispatch is budgeted
       * across frames, so a follow-up blur can land a tick late).
       * Default false: mounting focuses the panel. */
      startBlurred?: boolean;
      /** The plugin mode (`defineMode`) whose bindings are this panel's
       * keymap. **The focused control answers a key first** — a field
       * types and moves its caret, an open list takes the arrows and Enter,
       * a button takes Enter/Space, Esc closes a pop-up — and the mode's
       * bindings get only what it leaves; then the panel's own defaults
       * (Tab walks the controls). A binding declared `"shortcut"`
       * (`["C-Enter", "submit", "shortcut"]`) is dialog-wide and runs
       * ahead of any control; one declared `"on:a,b"` applies only while
       * one of the named widgets has focus. An arrow nothing uses moves
       * focus to the nearest control on screen that way. A dock declares
       * its chords here rather than through the window's editor mode. */
      mode?: string;
      /** How the panel's form controls (`text` / `dropdown` / `toggle` /
       * `number` / `radio` with a `labelWidth`) align their labels in the shared
       * column. `"right"` lines the colons up into one edge — the form
       * grid; `"left"` (default) is the compact settings-style column.
       * Panel-wide, because a column aligns as one. */
      labelAlign?: LabelAlign;
    } = {},
  ): boolean {
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    const wp = options.widthPct ?? 60;
    const hp = options.heightPct ?? 40;
    this.mounted = true;
    return editor.mountFloatingWidget(
      this.panelId,
      spec,
      wp,
      hp,
      options.asDock ?? false,
      options.focusMarker ?? false,
      options.title ?? "",
      options.closable ?? false,
      options.startBlurred ?? false,
      options.mode ?? "",
      options.labelAlign ?? "left",
    );
  }

  /** Re-render the panel against the given spec; instance state on
   * keyed widgets is preserved. No-op when not mounted. */
  update(spec: WidgetSpec): boolean {
    if (!this.mounted) return false;
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.updateFloatingWidget(this.panelId, spec);
  }

  /** Tear down the panel and let the editor return to its normal
   * key/click routing. */
  unmount(): boolean {
    if (!this.mounted) return true;
    this.mounted = false;
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.unmountFloatingWidget(this.panelId);
  }

  /** Route a key/nav action to the focused widget. The host
   * automatically routes keystrokes while a floating panel is up,
   * so plugins rarely need to call this directly — it's exposed
   * for symmetry with `WidgetPanel`. */
  command(action: WidgetAction): boolean {
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.widgetCommand(this.panelId, action);
  }

  /** Apply a targeted mutation in place — the IPC fast path. */
  mutate(mutation: WidgetMutation): boolean {
    // deno-lint-ignore no-explicit-any
    const editor = (globalThis as any).editor;
    return editor.widgetMutate(this.panelId, mutation);
  }

  setValue(widgetKey: string, value: string, cursorByte?: number): boolean {
    return this.mutate({ kind: "setValue", widgetKey, value, cursorByte });
  }

  setChecked(widgetKey: string, checked: boolean): boolean {
    return this.mutate({ kind: "setChecked", widgetKey, checked });
  }

  setSelectedIndex(widgetKey: string, index: number): boolean {
    return this.mutate({ kind: "setSelectedIndex", widgetKey, index });
  }

  /** Set a `Number` widget's value. Clamped to `[min, max]` on the
   * next render; does not fire a `change` event. */
  setNumber(widgetKey: string, value: number): boolean {
    return this.mutate({ kind: "setNumber", widgetKey, value });
  }

  /** Set a `Dropdown` widget's selected index. Clamped on the next
   * render; does not fire a `change` event. */
  setDropdown(widgetKey: string, index: number): boolean {
    return this.mutate({ kind: "setDropdown", widgetKey, index });
  }

  /** Replace a `DualList` widget's ordered included set. Unknown
   * values dropped on the next render; does not fire `change`. */
  setDualIncluded(widgetKey: string, included: string[]): boolean {
    return this.mutate({ kind: "setDualIncluded", widgetKey, included });
  }

  /** Update a Text widget's suggestion list (a combo box). Empty
   * `items` closes it; non-empty opens it with nothing highlighted.
   *
   * The field owns the list's keys: ↓ steps into it, ↑/↓ and PgUp/PgDn
   * move the highlight, Enter or Tab on a highlighted row accepts it,
   * and Esc (or a press outside) closes it before a second Esc reaches
   * the dialog. On accept the host puts the value in the field, closes
   * the list and fires `change` (the new value) then `completion_accept`
   * — push new items from the `change` if the list should come back.
   * Enter or Tab with nothing highlighted closes the list and goes on to
   * the dialog / the next control. */
  setCompletions(
    widgetKey: string,
    items: Array<string | { value: string; kind?: string }>,
  ): boolean {
    return this.mutate({ kind: "setCompletions", widgetKey, items });
  }

  setItems(
    widgetKey: string,
    items: TextPropertyEntry[],
    itemKeys: string[],
  ): boolean {
    return this.mutate({ kind: "setItems", widgetKey, items, itemKeys });
  }

  setExpandedKeys(widgetKey: string, keys: string[]): boolean {
    return this.mutate({ kind: "setExpandedKeys", widgetKey, keys });
  }

  setCheckedKeys(widgetKey: string, checked: boolean, keys: string[]): boolean {
    return this.mutate({ kind: "setCheckedKeys", widgetKey, checked, keys });
  }

  /** See `WidgetPanel.previewTreeMove`. */
  previewTreeMove(
    widgetKey: string,
    sourceKey: string,
    afterKey: string | null,
    label: string,
  ): boolean {
    return this.mutate({ kind: "previewTreeMove", widgetKey, sourceKey, afterKey, label });
  }

  /** End the named `Tree`'s move preview: `commit: false` drops it;
   * `commit: true` lets it finish and then fires `movepreviewend`
   * (`{ key: sourceKey }`) on the tree — make the move there. */
  endTreeMovePreview(widgetKey: string, commit: boolean): boolean {
    return this.mutate({ kind: "endTreeMovePreview", widgetKey, commit });
  }

  /** Set the panel's focused widget by key. Passing a key that isn't
   * a current tabbable (a disabled control, or none) is harmless —
   * focus is clamped to the first tabbable (to none, on a panel that
   * doesn't focus its first control on mount), whatever had it before.
   * No `focus` event is sent: the plugin asked for the move. */
  setFocusKey(widgetKey: string): boolean {
    return this.mutate({ kind: "setFocusKey", widgetKey });
  }

  /** The key of the widget that holds this panel's focus, `""` for none.
   * The host owns focus — Tab, a click, a control's own move and
   * `setFocusKey` all write the one fact this reads — so read it here
   * rather than keeping a copy in step from `focus` events. Every
   * `widget_event` carries the same answer as `focus_key`. */
  focusKey(): string {
    // deno-lint-ignore no-explicit-any
    return (globalThis as any).editor.getPanelFocusKey(this.panelId);
  }
}

// =============================================================================
// WidgetAction builders — convenience wrappers around `panel.command(...)`.
// Plugin's mode bindings call these for keys handled by the widget layer.
// =============================================================================

/** Cycle focus through the panel's tabbable widgets. `delta=+1`
 * for Tab, `-1` for Shift+Tab. Wraps at the ends. */
export function focusAdvance(delta: number): WidgetAction {
  return { kind: "focusAdvance", delta };
}

/** Activate the focused widget (Enter on Button → "activate"
 * event; Enter on Toggle → "toggle" event). No-op for other
 * widget kinds. */
export function activate(): WidgetAction {
  return { kind: "activate" };
}

/** Move the focused List's selection by `delta`. Plugin listens
 * for `widget_event` "select" to mirror back into its model. */
export function selectMove(delta: number): WidgetAction {
  return { kind: "selectMove", delta };
}

/** Apply a non-printable editing key to the focused TextInput:
 * `"Backspace"`, `"Delete"`, `"Left"`, `"Right"`, `"Home"`,
 * `"End"`. Fires `widget_event` "change" with the new value +
 * cursorByte. */
export function textInputKey(key: string): WidgetAction {
  return { kind: "textInputKey", key };
}

/** Append printable text at the focused TextInput's cursor.
 * Fires `widget_event` "change" with the new value + cursorByte.
 * Used for the `mode_text_input` fall-through path. */
export function textInputChar(text: string): WidgetAction {
  return { kind: "textInputChar", text };
}

/** Smart-key dispatch — hands the keystroke to the focused widget and
 * then the panel's own defaults, as if it had been typed.
 *
 * A panel's keys already reach its focused control before the mode's
 * bindings, so a binding never needs to forward a control's own key
 * (Tab, Enter, the arrows, editing keys) back to it — leave those
 * unbound. This is for a key the plugin synthesises for its own reasons.
 *
 * `name` is either form: `"Shift+Tab"`, `"Ctrl+z"`, `"Alt+x"`, or the
 * editor's `"S-Tab"`, `"C-z"`, `"M-x"`; both clients read both.
 *
 * See `WidgetAction::Key` (Rust) for the full dispatch table. */
export function key(name: string): WidgetAction {
  return { kind: "key", key: name };
}

// =============================================================================
// Panel-id allocation.
// =============================================================================

// Panel ids are plugin-local: the host keys panels by (plugin, id) and
// delivers widget_events only to the owning plugin, so a plain per-context
// counter is all the uniqueness a panel id ever needs.
let nextPanelId = 1;
function allocatePanelId(): number {
  return nextPanelId++;
}

/** A `widget_event` as a panel-owning plugin receives it. */
export interface WidgetEvt {
  panel_id?: number;
  event_type: string;
  widget_key?: string;
  payload?: unknown;
  /** The widget that holds the panel's focus now, after the event (`""`
   * for none). The host's fact — read it (or `panel.focusKey()`) instead of
   * keeping a copy of focus in step with `focus` events. */
  focus_key?: string;
}
