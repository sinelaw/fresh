/// <reference path="./lib/fresh.d.ts" />
import { isWebUrl } from "./lib/open_outside.ts";
const editor = getEditor();

// ═════════════════════════════════════════════════════════════════════
//   DASHBOARD PLUGIN
//
//   Shows a TUI dashboard with weather, git, GitHub PRs, and disk
//   stats when there's no real work open — either at startup or
//   after the user closes the last file buffer (instead of the
//   default untitled scratch).
//
//   Controlled via the standard plugin config flag
//   (`plugins.dashboard.enabled` in config.json / Settings UI).
//   When the plugin is enabled and loaded, it subscribes to the
//   editor hooks that drive the dashboard's lifecycle; when disabled
//   it is never loaded, so no buffers are created, no timers run,
//   and no network fetches fire.
//
//   A second flag `plugins.dashboard.settings.auto_open` (default false) gates
//   only the ambient open paths (startup + last-buffer-closed). When
//   false the plugin still loads and the "Show Dashboard" command is
//   still available — it just won't appear on its own.
//
//   - Auto-centers both horizontally and vertically. Repaints when the
//     viewport changes (terminal resize, file-explorer toggle, split
//     reshape).
//   - Auto-refreshes every 5 seconds while visible.
//   - All colors are theme keys → repaints for free on theme switch.
//   - Clickable rows (repo URL, branch name, PR numbers, branch-log
//     action) route clicks through the mouse_click hook, so they work
//     in terminals that swallow OSC-8 hyperlinks. The OSC-8 `url` span
//     is still set as a fallback for terminals that do honor it.
//   - Content is pushed to the buffer via `setVirtualBufferContent`, a
//     single atomic command. Going through clearNamespace / deleteRange /
//     insertText / addOverlay would let a render frame slip in between
//     the delete and the insert — the plugin thread pushes each call as
//     an independent message onto an MPSC channel that the editor drains
//     non-blocking every tick, so a partial-batch render is possible and
//     observably flickery. `setVirtualBufferContent` ships text + all
//     inline overlays in one message, so the editor applies the whole
//     replacement before the next frame.
// ═════════════════════════════════════════════════════════════════════

type Span = {
    start: number;
    end: number;
    fg?: string;
    bg?: string;
    bold?: boolean;
    underline?: boolean;
    url?: string;
};
// Click action attached to whole rows — dispatched by the mouse_click
// handler, which looks up the clicked buffer row in Draw.rowActions.
// Since terminals that swallow OSC-8 hyperlinks are common, we can't
// rely on the `url` span alone; routing clicks through the editor
// guarantees that PR numbers / repo / custom section rows are always
// actionable. The `callback` variant lets third-party sections wire
// up arbitrary click handlers via the public `DashboardContext` API.
type ClickAction =
    | { kind: "open-url"; url: string }
    | { kind: "callback"; fn: () => void };
type Draw = {
    text: string;
    spans: Span[];
    // currentRow / currentCol are maintained by `emit()` + `newline()` so
    // click-action ranges land on the same cells the underlined text
    // actually occupies. A click at (buffer_row, buffer_col) only fires
    // if it falls inside one of the row's registered ranges — padding
    // spaces, kv labels, and the frame border inside an inner row are
    // not clickable, matching the visual affordance.
    currentRow: number;
    currentCol: number;
    rowActions: Map<number, ClickActionRange[]>;
};

/** Column range within a row that carries a click target. */
type ClickActionRange = { colStart: number; colEnd: number; action: ClickAction };

// Panel sizing. The frame targets ~90% of the viewport on both axes, clamped
// so it stays readable in a narrow terminal without sprawling on a wide one.
// `inner` is also hard-bounded by the viewport, so the frame can never be
// wider than the panel it lives in — a wrapped border row is a broken box.
const INNER_MIN = 24;
const INNER_MAX = 110;
const SIZE_FRACTION = 0.9;

const C = {
    frame: "ui.popup_border_fg",
    title: "syntax.keyword",
    accent: "syntax.function",
    value: "syntax.string",
    number: "syntax.constant",
    muted: "syntax.comment",
    branch: "syntax.variable",
    ok: "ui.file_status_added_fg",
    warn: "syntax.constant",
    err: "diagnostic.error_fg",
    barFill: "syntax.function",
};

// ── Public section API ─────────────────────────────────────────────────
//
// Third-party plugins (and user init.ts) can add their own dashboard
// rows via the exported plugin API. See `editor.exportPluginApi` at
// the bottom of this file and the usage example in the init.ts
// starter template (`init_script.rs::STARTER_TEMPLATE`).

// Named palette colors exposed to section callbacks. Each maps to a
// theme key under the hood so sections follow the active theme
// without hard-coding RGB values.
export type DashboardColor =
    | "muted"
    | "accent"
    | "value"
    | "number"
    | "ok"
    | "warn"
    | "err"
    | "branch";

const COLOR_KEYS: Record<DashboardColor, string> = {
    muted: C.muted,
    accent: C.accent,
    value: C.value,
    number: C.number,
    ok: C.ok,
    warn: C.warn,
    err: C.err,
    branch: C.branch,
};

export type DashboardTextOpts = {
    color?: DashboardColor;
    bold?: boolean;
    /** OSC-8 hyperlink target; terminals that honor it render the span as a
     *  clickable link. When only `onClick` is set (no `url`), the span is
     *  still routed through Fresh's own mouse-click dispatch. */
    url?: string;
    /** Invoked when the user clicks anywhere on the row carrying this text
     *  span, regardless of whether the terminal honors OSC-8. Multiple text
     *  spans on the same row share a single row-level click target; the
     *  first `onClick` emitted wins. */
    onClick?: () => void;
};

/** One cell in a [`DashboardContext.columns`] row. Cells are clipped to
 *  `width` (or their natural width when omitted) so a long value can never
 *  push the columns to its right out of alignment. */
export type DashboardCell = DashboardTextOpts & {
    text: string;
    /** Column width in cells. Omit for "as wide as the text". */
    width?: number;
    /** Right-align inside `width`. Default left. */
    align?: "left" | "right";
};

export type DashboardContext = {
    /** Inner panel width in columns. Sections should lay out to this — rows
     *  wider than it are clipped by the frame renderer, so anything past it
     *  is not merely ugly, it is invisible. */
    readonly width: number;
    /** Emit a label/value row like "    label     value". The label
     *  column is padded to 10 cols so multi-row sections align, and the
     *  value is clipped to the remaining panel width. */
    kv(label: string, value: string, color?: DashboardColor): void;
    /** Emit a styled text segment on the current row. No newline is
     *  added — call `newline()` when the row is finished. */
    text(s: string, opts?: DashboardTextOpts): void;
    /** Emit a whole row of fixed-width cells and end it. Each cell is
     *  clipped to its own width, and the row as a whole is clipped to
     *  `width`, so a column layout stays aligned at any panel size. */
    columns(cells: DashboardCell[]): void;
    /** End the current row. */
    newline(): void;
    /** Shortcut for a single-row error message: "    status    why". */
    error(message: string): void;
};

export type SectionRefresh = (ctx: DashboardContext) => Promise<void>;

/** Per-section refresh policy. Defaults keep an idle dashboard cheap: a
 *  section is re-run only once its data is older than `ttlMs`, and a refresh
 *  that overruns `timeoutMs` is abandoned rather than blocking the section
 *  (or the panel) indefinitely. */
export type SectionOptions = {
    /** Minimum age before a refresh is re-run. Default 30s, floor 1s. */
    ttlMs?: number;
    /** Abandon a refresh that takes longer than this. Default 8s. */
    timeoutMs?: number;
};

const DEFAULT_TTL_MS = 30_000;
const MIN_TTL_MS = 1_000;
const DEFAULT_TIMEOUT_MS = 8_000;

/**
 * Public surface of the bundled `dashboard` plugin, reachable through
 * `editor.getPluginApi("dashboard")`. Third-party plugins and user
 * init.ts can contribute their own rows via `registerSection`, and can
 * tear them down again via `removeSection` / `clearAllSections`.
 */
export type DashboardApi = {
    registerSection(
        name: string,
        refresh: SectionRefresh,
        options?: SectionOptions,
    ): () => void;
    /** Remove every registered section whose name matches `name`.
     *  Returns true if at least one section was removed. */
    removeSection(name: string): boolean;
    /** Remove every registered section, including the bundled
     *  built-ins (git, disk). */
    clearAllSections(): void;
    /** Toggle the ambient auto-open behaviour for this session.
     *  Equivalent to setting `plugins.dashboard.settings.auto_open` in the
     *  user config, but scoped to the current process. */
    setAutoOpen(enabled: boolean): void;
    /** Refresh handlers for the built-in widgets that aren't
     *  registered by default (both hit the network). Pass one to
     *  `registerSection` from init.ts to enable it. */
    builtinHandlers: {
        weather: SectionRefresh;
        github: SectionRefresh;
    };
};

declare global {
    interface FreshPluginRegistry {
        dashboard: DashboardApi;
    }
}

type RegisteredSection = {
    id: number;
    name: string;
    refresh: SectionRefresh;
    /** Rendered output from the most recent refresh. Re-used until the
     *  next refresh lands so the dashboard doesn't flash back to a
     *  "loading…" placeholder on every tick. */
    draw: Draw;
    ttlMs: number;
    timeoutMs: number;
    /** Panel width `draw` was produced for. A resize invalidates the cached
     *  output without needing a data refresh. */
    drawWidth: number;
    /** Wall clock at the last refresh start. The TTL scheduler compares
     *  against this, so a slow section cannot be re-entered on every tick. */
    startedAt: number;
    /** A refresh is in flight — the TTL scheduler must not start a second. */
    inFlight: boolean;
    /** The last refresh failed or timed out while `draw` still holds good
     *  data: keep showing it, but say so in the section heading. */
    stale: boolean;
    /** Nothing has ever landed, so `draw` is still the placeholder. */
    everLanded: boolean;
    /** `draw` is an error/timeout row rather than section data. Such a draw
     *  carries nothing worth preserving, so a later failure re-renders it at
     *  the current width instead of keeping a row sized for an old panel. */
    drawIsError: boolean;
    /** Translated heading for built-in sections. Resolved at paint time so a
     *  locale switch is picked up; third-party sections fall back to their
     *  upper-cased `name`, which also stays the `removeSection` identifier. */
    title?: () => string;
};

/** Heading suffix describing a section's data freshness. */
function sectionNote(entry: RegisteredSection): string | null {
    if (!entry.everLanded) return entry.inFlight ? editor.t("note.loading") : null;
    if (entry.stale) {
        return entry.inFlight ? editor.t("note.stale_refreshing") : editor.t("note.stale");
    }
    return null;
}

// ── Internal state ─────────────────────────────────────────────────────

// State survives across open/close cycles so we don't pile up dashboards.
let dashboardBufferId: number | null = null;
let fetchToken = 0; // bumped each open; late fetches from a prior open no-op.

// Hash of all entries at the last paint (post-focus-highlight too —
// it's what ultimately lands in the virtual buffer). Used to decide
// whether setVirtualBufferContent needs to run at all: identical
// full hash AND identical focus → nothing changed, skip the VB
// round-trip entirely.
let lastPaintedFullKey: string | null = null;

// focusedIndex the last successful setVirtualBufferContent ran with.
// Paired with the key above so we can tell "focus moved but content
// is the same" and still update VB for the highlight.
let lastPaintedFocusedIndex = -1;

// Registered sections, in render order. Built-ins are registered at
// plugin load (see the bottom of this file); third-party plugins
// append via the exported `registerSection` API.
let nextSectionId = 1;
const registeredSections: RegisteredSection[] = [];

// Ordered list of focusable clickable targets on the currently-painted
// frame. Rebuilt every paint() from `currentRowActions`. One entry per
// row that carries at least one action — when a row holds multiple
// ranges (e.g. PR rows with both #num and title clickable), the highlight
// spans the union and the activation dispatches the first range's action
// so Enter matches the leftmost click target on that row.
type ClickTarget = {
    bufferRow: number; // absolute buffer row (after topPad)
    colStart: number; // visual col (inclusive)
    colEnd: number; // visual col (exclusive)
    action: ClickAction;
};
let clickableTargets: ClickTarget[] = [];
let focusedIndex = 0;

// ── Drawing primitives ─────────────────────────────────────────────────

function utf8Len(s: string): number {
    return editor.utf8ByteLength(s);
}

function visualWidth(s: string): number {
    // Approximation: wide (E. Asian / most emoji) = 2 cols, everything else = 1.
    let w = 0;
    for (const ch of s) {
        const cp = ch.codePointAt(0) ?? 0;
        if (cp === 0) continue;
        if (cp < 0x80) { w += 1; continue; }
        // Zero-width combining marks and bidi controls (coarse): Thai vowel
        // and tone marks, Hebrew points, Arabic harakat, LRM/RLM. Translated
        // panel text uses these, and counting them as a column would pull
        // the right border in.
        if (
            (cp >= 0x0300 && cp <= 0x036f) ||
            (cp >= 0x0591 && cp <= 0x05bd) ||
            cp === 0x05bf || cp === 0x05c1 || cp === 0x05c2 ||
            cp === 0x05c4 || cp === 0x05c5 || cp === 0x05c7 ||
            (cp >= 0x0610 && cp <= 0x061a) ||
            (cp >= 0x064b && cp <= 0x065f) ||
            cp === 0x0670 ||
            (cp >= 0x06d6 && cp <= 0x06dc) ||
            (cp >= 0x06df && cp <= 0x06e4) ||
            cp === 0x06e7 || cp === 0x06e8 ||
            (cp >= 0x06ea && cp <= 0x06ed) ||
            cp === 0x0e31 ||
            (cp >= 0x0e34 && cp <= 0x0e3a) ||
            (cp >= 0x0e47 && cp <= 0x0e4e) ||
            (cp >= 0x200b && cp <= 0x200f) ||
            (cp >= 0xfe00 && cp <= 0xfe0f)
        ) continue;
        // CJK / wide ranges (coarse).
        if (
            (cp >= 0x1100 && cp <= 0x115f) ||
            (cp >= 0x2e80 && cp <= 0x303e) ||
            (cp >= 0x3041 && cp <= 0x33ff) ||
            (cp >= 0x3400 && cp <= 0x4dbf) ||
            (cp >= 0x4e00 && cp <= 0x9fff) ||
            (cp >= 0xa000 && cp <= 0xa4cf) ||
            (cp >= 0xac00 && cp <= 0xd7a3) ||
            (cp >= 0xf900 && cp <= 0xfaff) ||
            (cp >= 0xfe30 && cp <= 0xfe4f) ||
            (cp >= 0xff00 && cp <= 0xff60) ||
            (cp >= 0xffe0 && cp <= 0xffe6) ||
            (cp >= 0x1f300 && cp <= 0x1f64f) ||
            (cp >= 0x1f900 && cp <= 0x1f9ff)
        ) { w += 2; continue; }
        w += 1;
    }
    return w;
}

function pad(s: string, width: number): string {
    const missing = Math.max(0, width - visualWidth(s));
    return s + " ".repeat(missing);
}

// Indent + label cell of a "    label     value" row. Labels are translated
// and may be wider than the English ones, so clip before padding: an
// overlong label must never shift the value column.
const KV_INDENT = 4;
const KV_LABEL = 10;
function labelCell(label: string): string {
    return " ".repeat(KV_INDENT) + pad(truncate(label, KV_LABEL), KV_LABEL);
}

function emit(
    d: Draw,
    s: string,
    opts?: { fg?: string; bold?: boolean; url?: string; action?: ClickAction },
) {
    if (!s) return;
    const start = utf8Len(d.text);
    d.text += s;
    const width = visualWidth(s);
    const startCol = d.currentCol;
    d.currentCol += width;
    // Anything the user can click gets underlined so it reads as a link
    // even in terminals that don't render OSC-8 hyperlinks.
    const clickable = !!(opts?.url || opts?.action);
    if (opts?.fg || opts?.bold || opts?.url || clickable) {
        d.spans.push({
            start,
            end: start + utf8Len(s),
            fg: opts?.fg,
            bold: opts?.bold,
            underline: clickable || undefined,
            url: opts?.url,
        });
    }
    if (opts?.action) {
        // Record a column-scoped range so the click handler can match
        // clicks only on the text cells the underline actually covers,
        // not on padding or kv labels sharing the row.
        const ranges = d.rowActions.get(d.currentRow) ?? [];
        ranges.push({ colStart: startCol, colEnd: startCol + width, action: opts.action });
        d.rowActions.set(d.currentRow, ranges);
    }
}

function newline(d: Draw) {
    d.text += "\n";
    d.currentRow++;
    d.currentCol = 0;
}

function emptyDraw(): Draw {
    return { text: "", spans: [], currentRow: 0, currentCol: 0, rowActions: new Map() };
}

// ── Sections (sentinel / placeholder factories) ────────────────────────

// Produce a one-line status row: "    status    text". Used for the
// initial "loading…" placeholder and for top-level error messages
// that replace a whole section's body.
function statusRowDraw(text: string, fg: string): Draw {
    const d = emptyDraw();
    emit(d, labelCell(editor.t("label.status")), { fg: C.muted });
    emit(d, text, { fg });
    newline(d);
    return d;
}

function loadingDraw(): Draw {
    return statusRowDraw(editor.t("status.loading"), C.muted);
}

// ── Section registry + DashboardContext factory ────────────────────────

// Build a DashboardContext that accumulates drawing operations into a
// fresh Draw. After the caller's refresh callback resolves, the Draw
// is stashed on the section entry and the dashboard repaints with it.
//
// `width` is the inner panel width, handed to the section so it can lay out
// against the space it actually has instead of padding to a width it cannot
// see. The frame renderer still clips — this is cooperation, not trust.
function makeContext(width: number): { ctx: DashboardContext; draw: Draw } {
    const d = emptyDraw();
    const actionFor = (opts?: DashboardTextOpts): ClickAction | undefined =>
        opts?.onClick
            ? { kind: "callback", fn: opts.onClick }
            : opts?.url
                ? { kind: "open-url", url: opts.url }
                : undefined;
    const ctx: DashboardContext = {
        width,
        kv(label, value, color) {
            const fg = color ? COLOR_KEYS[color] : C.value;
            emit(d, labelCell(label), { fg: C.muted });
            emit(d, truncate(value, Math.max(1, width - KV_INDENT - KV_LABEL)), { fg });
            newline(d);
        },
        text(s, opts) {
            emit(d, s, {
                fg: opts?.color ? COLOR_KEYS[opts.color] : undefined,
                bold: opts?.bold,
                url: opts?.url,
                action: actionFor(opts),
            });
        },
        columns(cells) {
            let remaining = width;
            for (const cell of cells) {
                if (remaining <= 0) break;
                const cellWidth = Math.min(
                    remaining,
                    cell.width ?? visualWidth(cell.text),
                );
                const clipped = truncate(cell.text, cellWidth);
                const slack = Math.max(0, cellWidth - visualWidth(clipped));
                const before = cell.align === "right" ? " ".repeat(slack) : "";
                const after = cell.align === "right" ? "" : " ".repeat(slack);
                if (before) emit(d, before, undefined);
                emit(d, clipped, {
                    fg: cell.color ? COLOR_KEYS[cell.color] : undefined,
                    bold: cell.bold,
                    url: cell.url,
                    action: actionFor(cell),
                });
                if (after) emit(d, after, undefined);
                remaining -= cellWidth;
            }
            newline(d);
        },
        newline() {
            newline(d);
        },
        error(message) {
            emit(d, labelCell(editor.t("label.status")), { fg: C.muted });
            emit(d, truncate(message, Math.max(1, width - KV_INDENT - KV_LABEL)), {
                fg: C.err,
            });
            newline(d);
        },
    };
    return { ctx, draw: d };
}

// Register a dashboard section. `refresh` runs on open and thereafter
// whenever its data is older than `options.ttlMs` (default 30s) — not on a
// fixed global tick, so adding sections does not multiply the ambient
// subprocess rate. Returns a function that unregisters the section.
function registerSection(
    name: string,
    refresh: SectionRefresh,
    options?: SectionOptions,
    title?: () => string,
): () => void {
    const id = nextSectionId++;
    const entry: RegisteredSection = {
        id,
        name,
        refresh,
        draw: loadingDraw(),
        ttlMs: Math.max(MIN_TTL_MS, options?.ttlMs ?? DEFAULT_TTL_MS),
        timeoutMs: Math.max(500, options?.timeoutMs ?? DEFAULT_TIMEOUT_MS),
        drawWidth: -1,
        startedAt: 0,
        inFlight: false,
        stale: false,
        everLanded: false,
        drawIsError: false,
        title,
    };
    registeredSections.push(entry);
    // Kick an immediate refresh so the initial frame isn't "loading…"
    // for any longer than the callback actually takes.
    void refreshSection(entry, fetchToken);
    paint();
    return () => {
        const idx = registeredSections.findIndex((s) => s.id === id);
        if (idx >= 0) {
            registeredSections.splice(idx, 1);
            paint();
        }
    };
}

// Remove every registered section whose name matches `name`. Returns
// true if at least one section was removed. Names are compared verbatim
// — no case folding or trimming — matching the name passed to
// `registerSection`. In-flight refreshes for removed sections resolve
// onto detached entry objects and no longer influence what's rendered.
function removeSection(name: string): boolean {
    let removed = false;
    for (let i = registeredSections.length - 1; i >= 0; i--) {
        if (registeredSections[i].name === name) {
            registeredSections.splice(i, 1);
            removed = true;
        }
    }
    if (removed) paint();
    return removed;
}

// Clear every registered section, including the bundled built-ins.
// The dashboard frame is still drawn — only the section body between
// header and footer is empty until something registers a new section.
function clearAllSections(): void {
    if (registeredSections.length === 0) return;
    registeredSections.length = 0;
    paint();
}

// Panel width the next paint will use. Sections need it before the paint
// happens, and a refresh may resolve between two paints, so it is tracked
// here rather than threaded through every call.
let currentInnerWidth = INNER_MIN;

// Run one section's refresh under a timeout, replacing its draw only when it
// produces something. Failure and timeout are stale-while-revalidate: the
// previous good output stays on screen with a "stale" note in the heading,
// so a flaky or hostile section degrades to old data instead of blanking the
// panel or stalling its neighbours (each section is refreshed independently,
// so none of this blocks another).
async function refreshSection(entry: RegisteredSection, myToken: number) {
    if (entry.inFlight) return;
    entry.inFlight = true;
    entry.startedAt = Date.now();
    const width = currentInnerWidth;
    const { ctx, draw } = makeContext(width);
    const land = (next: Draw, ok: boolean) => {
        if (myToken !== fetchToken) return;
        entry.draw = next;
        entry.drawWidth = width;
        entry.everLanded = true;
        entry.stale = !ok;
        entry.drawIsError = !ok;
        paint();
    };
    // Stale-while-revalidate only makes sense when there is good data to keep.
    // A section that has only ever failed has nothing to preserve, so its row
    // is re-rendered — otherwise the first failure's row is frozen at whatever
    // panel width happened to be current then, and a resize never reaches it.
    const hasGoodData = entry.everLanded && !entry.drawIsError;
    try {
        const timedOut = Symbol("timeout");
        // Keep a handle on the section's own promise. A timeout can stop
        // *waiting* on it, but nothing here can stop it running — so the
        // handle is what tells us when the section is free again.
        const own = entry.refresh(ctx).then(() => "ok" as const);
        const race = await Promise.race([
            own,
            editor.delay(entry.timeoutMs).then(() => timedOut),
        ]);
        if (race === timedOut) {
            // `inFlight` deliberately stays set. Clearing it here would let the
            // TTL scheduler start another refresh every `ttlMs` while the first
            // one is still running — a section that hangs for good would then
            // accumulate one pending promise, context and draw closure per
            // tick, forever. Releasing it when (and only when) the original
            // settles bounds a hung section to the single refresh it is stuck
            // in, and lets a merely-slow one be retried once it finishes. The
            // `.then` also swallows a late rejection, which would otherwise
            // surface as an unhandled promise rejection long after the row
            // already said "timed out".
            const release = () => {
                entry.inFlight = false;
            };
            own.then(release, release);
            if (hasGoodData) {
                // Keep the last good body; the heading carries the reason.
                entry.stale = true;
                if (myToken === fetchToken) paint();
            } else {
                const fallback = makeContext(width);
                fallback.ctx.error(editor.t("error.timed_out", { ms: String(entry.timeoutMs) }));
                land(fallback.draw, false);
            }
            return;
        }
        entry.inFlight = false;
        land(draw, true);
    } catch (e) {
        entry.inFlight = false;
        // A thrown error becomes a one-line error row so a buggy
        // third-party section can't blank the whole dashboard.
        if (hasGoodData) {
            entry.stale = true;
            if (myToken === fetchToken) paint();
            return;
        }
        const fallback = makeContext(width);
        fallback.ctx.error(editor.t("error.failed", { error: truncate(String(e), 60) }));
        land(fallback.draw, false);
    }
}

// ── Frame + section renderer ───────────────────────────────────────────

// Minute resolution on purpose: a seconds clock would force a full repaint
// every second for the lifetime of the panel, which is real ambient cost for
// no information a developer needs from a home screen.
function clockNow(): string {
    const d = new Date();
    const hh = String(d.getHours()).padStart(2, "0");
    const mm = String(d.getMinutes()).padStart(2, "0");
    return `${hh}:${mm}`;
}

// Inner content width (between the two border glyphs) and the centering pad.
// The `viewportW - 2` term is what guarantees the box always fits: below
// ~26 cols the frame simply shrinks instead of overflowing and wrapping.
function frameWidth(viewportW: number): { inner: number; leftPad: number } {
    const avail = Math.max(1, viewportW - 2);
    const target = Math.floor(viewportW * SIZE_FRACTION) - 2;
    const inner = Math.max(1, Math.min(INNER_MAX, avail, Math.max(INNER_MIN, target)));
    const leftPad = Math.max(0, Math.floor((viewportW - (inner + 2)) / 2));
    return { inner, leftPad };
}

// Rows the frame may occupy. Vertical counterpart of `frameWidth`: on a short
// terminal the body is clipped with a "more rows" marker rather than running
// off the bottom of the panel.
function frameRowBudget(viewportH: number): number {
    const target = Math.floor(viewportH * SIZE_FRACTION);
    return Math.max(5, Math.min(viewportH, target));
}

function renderFrame(
    inner: number,
    leftPad: number,
    rowBudget: number,
): Draw {
    const d: Draw = emptyDraw();
    const lp = " ".repeat(leftPad);

    // Top border: ╭── FRESH ────…──── HH:MM ──╮
    //
    // Composed against an explicit budget and degraded (stamp first, then
    // title) when `inner` is too small, so the row is always exactly `inner`
    // columns between the corners no matter how narrow the terminal is.
    emit(d, lp, undefined);
    emit(d, "╭", { fg: C.frame });
    {
        const titleSegment = " FRESH ";
        const stampSegment = ` ${clockNow()} `;
        const lead = 2;
        const tail = 2;
        const titleW = visualWidth(titleSegment);
        const stampW = visualWidth(stampSegment);
        const showTitle = inner >= lead + titleW + 1 + tail;
        const showStamp = showTitle && inner >= lead + titleW + 1 + stampW + tail;
        if (!showTitle) {
            emit(d, "─".repeat(inner), { fg: C.frame });
        } else {
            const fill =
                inner - lead - tail - titleW - (showStamp ? stampW : 0);
            emit(d, "─".repeat(lead), { fg: C.frame });
            emit(d, titleSegment, { fg: C.title, bold: true });
            emit(d, "─".repeat(Math.max(0, fill)), { fg: C.frame });
            if (showStamp) emit(d, stampSegment, { fg: C.muted });
            emit(d, "─".repeat(tail), { fg: C.frame });
        }
    }
    emit(d, "╮", { fg: C.frame });
    newline(d);

    // Rows still available for body content, reserving the top border, the
    // blank row below it, and the bottom border.
    let rowsLeft = Math.max(0, rowBudget - 3);
    let clippedRows = 0;

    const blankInner = () => {
        emit(d, lp, undefined);
        emit(d, "│", { fg: C.frame });
        emit(d, " ".repeat(inner), undefined);
        emit(d, "│", { fg: C.frame });
        newline(d);
    };

    if (rowsLeft > 0) {
        blankInner();
        rowsLeft--;
    }

    // Every body row goes through here, so clipping is central: a section
    // emitting a 200-column line cannot push the right border out, and its
    // click targets are clamped to the cells that survived the clip.
    const row = (
        body: { text: string; spans: Span[] },
        ranges?: ClickActionRange[],
    ) => {
        if (rowsLeft <= 0) {
            clippedRows++;
            return;
        }
        rowsLeft--;
        emit(d, lp, undefined);
        emit(d, "│", { fg: C.frame });
        // body is already one line (no embedded newlines) — renderSection
        // slices multi-line section output before calling row().
        const line = truncate(body.text, inner);
        const lineBytes = utf8Len(line);
        const used = visualWidth(line);
        const startInDoc = utf8Len(d.text);
        // Content starts in the outer draw at this visual column —
        // section-body ranges are offset by it below so clicks hit
        // the same cells the text actually lives in.
        const contentStartCol = d.currentCol;
        d.text += line;
        d.currentCol += used;
        for (const sp of body.spans) {
            if (sp.start < lineBytes) {
                d.spans.push({
                    start: startInDoc + sp.start,
                    end: startInDoc + Math.min(sp.end, lineBytes),
                    fg: sp.fg,
                    bold: sp.bold,
                    underline: sp.underline,
                    url: sp.url,
                });
            }
        }
        if (ranges && ranges.length > 0) {
            // Clamp to the clipped text: a target hanging off the right edge
            // would highlight (and accept clicks on) the border cell.
            const shifted: ClickActionRange[] = [];
            for (const r of ranges) {
                const colStart = Math.min(r.colStart, used);
                const colEnd = Math.min(r.colEnd, used);
                if (colEnd <= colStart) continue;
                shifted.push({
                    colStart: colStart + contentStartCol,
                    colEnd: colEnd + contentStartCol,
                    action: r.action,
                });
            }
            if (shifted.length > 0) {
                const existing = d.rowActions.get(d.currentRow) ?? [];
                d.rowActions.set(d.currentRow, existing.concat(shifted));
            }
        }
        emit(d, " ".repeat(Math.max(0, inner - used)), undefined);
        emit(d, "│", { fg: C.frame });
        newline(d);
    };

    const plainRow = (text: string, fg: string) => {
        row({ text, spans: [{ start: 0, end: utf8Len(text), fg }] });
    };

    // Section heading: name in caps followed by a dim rule out to the right
    // edge. A rule reads as hierarchy without relying on a badge glyph whose
    // width the terminal and the layout might disagree about.
    const sectionHeader = (name: string, note: string | null) => {
        if (rowsLeft <= 0) {
            clippedRows++;
            return;
        }
        rowsLeft--;
        const label = truncate(name, Math.max(1, inner - 4));
        const suffix = note ? ` ${note}` : "";
        emit(d, lp, undefined);
        emit(d, "│", { fg: C.frame });
        emit(d, "  ", undefined);
        emit(d, label, { fg: C.title, bold: true });
        const noteText = truncate(
            suffix,
            Math.max(0, inner - 2 - visualWidth(label)),
        );
        emit(d, noteText, { fg: C.muted });
        const consumed = 2 + visualWidth(label) + visualWidth(noteText);
        let painted = consumed;
        if (inner - consumed >= 3) {
            emit(d, " ", undefined);
            emit(d, "─".repeat(inner - consumed - 2), { fg: C.frame });
            emit(d, " ", undefined);
            painted = inner;
        }
        emit(d, " ".repeat(Math.max(0, inner - painted)), undefined);
        emit(d, "│", { fg: C.frame });
        newline(d);
    };

    const renderSection = (name: string, note: string | null, body: Draw) => {
        sectionHeader(name, note);
        const bodyLines = body.text.split("\n");
        let cursor = 0;
        for (let lineIdx = 0; lineIdx < bodyLines.length; lineIdx++) {
            const ln = bodyLines[lineIdx];
            if (ln.length === 0 && cursor + ln.length + 1 >= body.text.length) break;
            // Slice the body's spans that fall inside this line's byte range.
            const lineStart = cursor;
            const lineEnd = cursor + utf8Len(ln);
            const sliced: Span[] = body.spans
                .filter((sp) => sp.start >= lineStart && sp.end <= lineEnd + 1)
                .map((sp) => ({
                    start: sp.start - lineStart,
                    end: sp.end - lineStart,
                    fg: sp.fg,
                    bold: sp.bold,
                    underline: sp.underline,
                    url: sp.url,
                }));
            // Propagate the section-level row action (keyed by section-body
            // line index) onto the outer frame row we're about to write.
            row({ text: ln, spans: sliced }, body.rowActions.get(lineIdx));
            cursor = lineEnd + 1;
        }
        if (rowsLeft > 0) {
            blankInner();
            rowsLeft--;
        }
    };

    for (const entry of registeredSections) {
        const heading = entry.title ? entry.title() : entry.name.toUpperCase();
        renderSection(heading, sectionNote(entry), entry.draw);
    }

    // Tell the user what the row budget swallowed rather than silently
    // truncating. Costs one of the reserved rows.
    if (clippedRows > 0) {
        rowsLeft = 1;
        const key = clippedRows === 1 ? "frame.more_rows_one" : "frame.more_rows_other";
        plainRow("  " + editor.t(key, { count: String(clippedRows) }), C.muted);
    }

    // bottom
    emit(d, lp, undefined);
    emit(d, "╰" + "─".repeat(inner) + "╯", { fg: C.frame });
    newline(d);

    return d;
}

// ── Paint the buffer ───────────────────────────────────────────────────

// Convert the byte-indexed Draw model produced by renderFrame into per-line
// TextPropertyEntry[] with inlineOverlays. Spans are expected to stay within
// a single line (the renderer never emits a newline inside a styled span)
// but we clip defensively so a stray cross-line span doesn't misindex.
function drawToEntries(d: Draw): TextPropertyEntry[] {
    const entries: TextPropertyEntry[] = [];
    const lines = d.text.split("\n");
    let lineByteStart = 0;
    for (let i = 0; i < lines.length; i++) {
        const line = lines[i];
        const isLast = i === lines.length - 1;
        if (isLast && line.length === 0) break; // trailing empty after final \n
        const lineBytes = utf8Len(line);
        const lineByteEnd = lineByteStart + lineBytes;
        const ios: InlineOverlay[] = [];
        for (const sp of d.spans) {
            if (sp.end <= lineByteStart) continue;
            if (sp.start >= lineByteEnd) continue;
            const s = Math.max(sp.start, lineByteStart) - lineByteStart;
            const e = Math.min(sp.end, lineByteEnd) - lineByteStart;
            if (e <= s) continue;
            const style: Partial<OverlayOptions> = {};
            if (sp.fg) style.fg = sp.fg;
            if (sp.bold) style.bold = true;
            if (sp.underline) style.underline = true;
            if (sp.url) style.url = sp.url;
            ios.push({ start: s, end: e, style });
        }
        entries.push({
            text: line + (isLast ? "" : "\n"),
            inlineOverlays: ios.length > 0 ? ios : undefined,
        });
        lineByteStart = lineByteEnd + 1; // account for the \n byte we split on
    }
    return entries;
}

// Track the last viewport dims we painted for, so repeat viewport_changed
// events (e.g. scroll fires one every time) don't trigger redundant paints.
let lastPaintedW = -1;
let lastPaintedH = -1;

// Row-index → click-action ranges map, keyed by absolute buffer row
// (after adding topPad). Each range is a `[colStart, colEnd)` pair so
// the click handler can gate on buffer_col too. Rebuilt every paint.
let currentRowActions: Map<number, ClickActionRange[]> = new Map();

// Map a visual column (counted from the start of the line) to a UTF-8
// byte offset inside `text`. Used to translate the visual col ranges
// stored in ClickTarget into the byte-offset range an InlineOverlay
// needs. Walks chars with visualWidth/utf8Len so frame glyphs like
// `│` (3 bytes, 1 col) and future wide chars stay aligned.
function visualColToByteOffset(text: string, visualCol: number): number {
    if (visualCol <= 0) return 0;
    let col = 0;
    let bytes = 0;
    for (const ch of text) {
        if (col >= visualCol) return bytes;
        col += visualWidth(ch);
        bytes += utf8Len(ch);
    }
    return bytes;
}

function paint(dims?: { width: number; height: number }) {
    if (dashboardBufferId === null) return;
    const bufferId = dashboardBufferId;
    // Prefer explicit dims (from a viewport_changed event, which ships
    // the just-resized width/height before the state snapshot catches
    // up) and fall back to the snapshot. Without this, toggling the
    // file explorer repaints against the stale pre-toggle width, so
    // the frame stays anchored at the old position for one tick.
    const vp = dims ?? editor.getViewport();
    const width = vp?.width ?? 100;
    const height = vp?.height ?? 24;
    const { inner, leftPad } = frameWidth(width);
    // Sections lay out against this on their next refresh. A resize also
    // makes every cached draw stale for layout purposes, so the sections
    // re-run promptly instead of waiting out their TTL with the old width.
    if (inner !== currentInnerWidth) {
        currentInnerWidth = inner;
        for (const entry of registeredSections) {
            if (entry.drawWidth !== inner) entry.startedAt = 0;
        }
    }
    const drawn = renderFrame(inner, leftPad, frameRowBudget(height));

    // Count newlines in the rendered frame to vertically center it. Pad
    // above with blank lines; there's no need to pad below since the
    // virtual buffer's empty trailing rows already render as blank.
    let frameHeight = 0;
    for (let i = 0; i < drawn.text.length; i++) {
        if (drawn.text.charCodeAt(i) === 10) frameHeight++;
    }
    const topPad = Math.max(0, Math.floor((height - frameHeight) / 2));

    const entries: TextPropertyEntry[] = [];
    for (let i = 0; i < topPad; i++) entries.push({ text: "\n" });
    for (const e of drawToEntries(drawn)) entries.push(e);
    // Pad below the frame so the buffer covers the full viewport height.
    // Without this, rows past the last frame line render with
    // `editor.after_eof_bg`, which follows `editor.bg` by default but is a
    // separate color a theme may shade — that would show up as a
    // different-colored strip at the bottom of the dashboard.
    const bottomPad = Math.max(0, height - topPad - frameHeight);
    for (let i = 0; i < bottomPad; i++) entries.push({ text: "\n" });

    // Translate frame-relative row actions to absolute buffer rows by
    // shifting by the vertical padding we just prepended. Columns are
    // absolute already (the frame renderer placed them via currentCol).
    const abs: Map<number, ClickActionRange[]> = new Map();
    for (const [row, ranges] of drawn.rowActions) {
        abs.set(row + topPad, ranges);
    }
    currentRowActions = abs;

    // Rebuild the ordered focus targets in visual row order. A row with
    // multiple ranges collapses into a single target whose highlight
    // spans the union of its ranges; Enter dispatches the first range's
    // action, matching the leftmost click target on that row.
    const targets: ClickTarget[] = [];
    const sortedRows = [...abs.keys()].sort((a, b) => a - b);
    for (const row of sortedRows) {
        const ranges = abs.get(row)!;
        if (ranges.length === 0) continue;
        let minCol = ranges[0].colStart;
        let maxCol = ranges[0].colEnd;
        for (const r of ranges) {
            if (r.colStart < minCol) minCol = r.colStart;
            if (r.colEnd > maxCol) maxCol = r.colEnd;
        }
        targets.push({
            bufferRow: row,
            colStart: minCol,
            colEnd: maxCol,
            action: ranges[0].action,
        });
    }
    clickableTargets = targets;
    if (targets.length === 0) {
        focusedIndex = 0;
    } else if (focusedIndex < 0 || focusedIndex >= targets.length) {
        focusedIndex =
            ((focusedIndex % targets.length) + targets.length) % targets.length;
    }

    // Taken BEFORE the focus highlight goes on top — fullKey captures
    // everything (including the clock) that ultimately lands in the
    // virtual buffer. Drives the setVirtualBufferContent skip check,
    // so the clock still redraws in place every second.
    const fullKey = JSON.stringify(entries);
    const fullChanged = fullKey !== lastPaintedFullKey;
    const focusChanged = focusedIndex !== lastPaintedFocusedIndex;

    // Identical render → short-circuit. Nothing to push to the buffer.
    if (!fullChanged && !focusChanged) {
        return;
    }

    // Paint the focus highlight by mutating the entry for the focused
    // row: translate its visual col range into a byte range and push an
    // inline overlay on top of whatever foreground/underline spans the
    // frame renderer already added. Using `editor.selection_bg` keeps
    // the highlight theme-aware — it follows theme switches for free
    // and matches other selection-style highlights elsewhere in the UI.
    if (targets.length > 0) {
        const focus = targets[focusedIndex];
        const entry = entries[focus.bufferRow];
        if (entry) {
            const lineText = entry.text.endsWith("\n")
                ? entry.text.slice(0, -1)
                : entry.text;
            const byteStart = visualColToByteOffset(lineText, focus.colStart);
            const byteEnd = visualColToByteOffset(lineText, focus.colEnd);
            if (byteEnd > byteStart) {
                const overlays: InlineOverlay[] = entry.inlineOverlays
                    ? [...entry.inlineOverlays]
                    : [];
                overlays.push({
                    start: byteStart,
                    end: byteEnd,
                    style: { bg: "editor.selection_bg" },
                });
                entry.inlineOverlays = overlays;
            }
        }
    }

    editor.setVirtualBufferContent(bufferId, entries);
    lastPaintedW = width;
    lastPaintedH = height;
    lastPaintedFullKey = fullKey;
    lastPaintedFocusedIndex = focusedIndex;
}

// Open a URL in the user's browser via the platform's "open" helper.
// Fires both xdg-open (Linux) and open (macOS) — only one exists per
// platform; the other exits immediately with ENOENT and causes no
// user-visible effect. Fire-and-forget: we don't await.
//
// Only a web page (`isWebUrl`): a URL comes from the repo's own `git remote`
// (its `.git/config`), and the opener runs whatever it is given.
function openUrl(url: string) {
    if (!isWebUrl(url)) return;
    // runOnTarget returns a ProcessHandle; we intentionally discard it.
    // The process runs to completion on its own; failures are silent.
    editor.runOnTarget("xdg-open", [url]);
    editor.runOnTarget("open", [url]);
}

function dispatchClickAction(action: ClickAction) {
    switch (action.kind) {
        case "open-url":
            openUrl(action.url);
            return;
        case "callback":
            try {
                action.fn();
            } catch (e) {
                editor.debug(`dashboard click handler threw: ${String(e)}`);
            }
            return;
    }
}

// ── Data fetchers ──────────────────────────────────────────────────────

async function run(
    cmd: string,
    args: string[],
    cwd: string,
    timeoutMs: number,
): Promise<{ stdout: string; stderr: string; ok: boolean }> {
    const handle = editor.runOnTarget(cmd, args, cwd);
    const timeout = editor.delay(timeoutMs).then(() => "__timeout__");
    const res = await Promise.race([(async () => await handle)(), timeout]);
    if (res === "__timeout__") {
        await handle.kill();
        return { stdout: "", stderr: "timed out", ok: false };
    }
    const r = res as CommandResult;
    return { stdout: r.stdout ?? "", stderr: r.stderr ?? "", ok: r.code === 0 };
}

const trim = (s: string) => s.replace(/\s+$/, "");

// Truncate to at most `maxCols` visual columns. Adds an ellipsis when
// the string is shortened. Uses the same visualWidth estimator as the
// frame renderer so the result fits exactly.
function truncate(s: string, maxCols: number): string {
    if (maxCols <= 0) return "";
    if (visualWidth(s) <= maxCols) return s;
    let out = "";
    let w = 0;
    for (const ch of s) {
        const cw = visualWidth(ch);
        if (w + cw > Math.max(0, maxCols - 1)) break;
        out += ch;
        w += cw;
    }
    return out + "…";
}

// Room a `kv` value cell has inside a standard row at the current panel
// width: the 4-space indent plus the 10-col padded key consume 14 cols.
// Derived per call rather than from a fixed constant so it tracks resizes.
function valueMax(): number {
    return Math.max(8, currentInnerWidth - 14);
}

// ASCII on purpose: block/line-drawing meter glyphs are East-Asian-ambiguous,
// so a terminal rendering them double-width would break the row alignment the
// frame depends on.
function bar(pct: number, width: number): string {
    const inner = Math.max(0, width - 2);
    const filled = Math.max(0, Math.min(inner, Math.round((pct / 100) * inner)));
    return "[" + "#".repeat(filled) + "-".repeat(inner - filled) + "]";
}

// wttr.in's j1 response shape — only the fields we consume.
type WttrHour = {
    time?: string; // "0", "300", …, "2100"
    tempC?: string;
    tempF?: string;
    FeelsLikeC?: string;
    FeelsLikeF?: string;
    windspeedKmph?: string;
    windspeedMiles?: string;
    humidity?: string;
    weatherDesc?: { value?: string }[];
};
type WttrDay = {
    date?: string;
    maxtempC?: string;
    maxtempF?: string;
    mintempC?: string;
    mintempF?: string;
    hourly?: WttrHour[];
};
type WttrCurrent = {
    temp_C?: string;
    temp_F?: string;
    FeelsLikeC?: string;
    FeelsLikeF?: string;
    windspeedKmph?: string;
    windspeedMiles?: string;
    humidity?: string;
    weatherDesc?: { value?: string }[];
};
type WttrJ1 = {
    current_condition?: WttrCurrent[];
    weather?: WttrDay[];
};

// Find the hourly entry whose `time` is closest to `targetHour` (0–23).
// wttr.in returns 3-hour samples encoded as "0", "300", "600", …, so a
// requested 17 (5pm) snaps to the 1800 sample. We round to the nearest
// (rather than floor) to avoid showing "morning" weather for 17:00 just
// because 1500 is numerically smaller.
function hourlyAt(hours: WttrHour[], targetHour: number): WttrHour | null {
    let best: WttrHour | null = null;
    let bestDelta = Infinity;
    for (const h of hours) {
        const raw = h.time ?? "";
        const hh = Math.round((Number(raw) || 0) / 100);
        const delta = Math.abs(hh - targetHour);
        if (delta < bestDelta) {
            best = h;
            bestDelta = delta;
        }
    }
    return best;
}

function formatCurrent(c: WttrCurrent | undefined): string | null {
    const units = weatherUnits();

    if (!c) return null;
    const cond = c.weatherDesc?.[0]?.value ?? "";

    let temp: string;
    let feels: string;
    let wind: string;

    if (units === "Metric") {
        temp = c.temp_C ? `${c.temp_C}°C` : "";
        feels = c.FeelsLikeC && c.FeelsLikeC !== c.temp_C
            ? editor.t("weather.feels", { temp: `${c.FeelsLikeC}°C` }) : "";
        wind = c.windspeedKmph ? `${c.windspeedKmph} km/h` : "";
    } else {
        temp = c.temp_F ? `${c.temp_F}°F` : "";
        feels = c.FeelsLikeF && c.FeelsLikeF !== c.temp_F
            ? editor.t("weather.feels", { temp: `${c.FeelsLikeF}°F` }) : "";
        wind = c.windspeedMiles ? `${c.windspeedMiles} mph` : "";
    }

    const hum = c.humidity ? `${c.humidity}%` : "";
    const s = [cond, temp, feels, wind, hum]
        .filter((x) => x.length > 0)
        .join(" · ");
    return s ? truncate(s, valueMax()) : null;
}

function formatHour(h: WttrHour | null): string | null {
    const units = weatherUnits();

    if (!h) return null;
    const cond = h.weatherDesc?.[0]?.value ?? "";

    let temp: string;
    let feels: string;

    if (units === "Metric") {
        temp = h.tempC ? `${h.tempC}°C` : "";
        feels = h.FeelsLikeC && h.FeelsLikeC !== h.tempC
            ? editor.t("weather.feels", { temp: `${h.FeelsLikeC}°C` }) : "";
    } else {
        temp = h.tempF ? `${h.tempF}°F` : "";
        feels = h.FeelsLikeF && h.FeelsLikeF !== h.tempF
            ? editor.t("weather.feels", { temp: `${h.FeelsLikeF}°F` }) : "";
    }

    const s = [cond, temp, feels]
        .filter((x) => x.length > 0)
        .join(" · ");
    return s ? truncate(s, valueMax()) : null;
}

function formatDaySummary(day: WttrDay | undefined): string | null {
    const units = weatherUnits();

    if (!day) return null;
    const midday = hourlyAt(day.hourly ?? [], 12);
    const cond = midday?.weatherDesc?.[0]?.value ?? "";

    let range: string;

    if (units === "Metric") {
        range = day.mintempC && day.maxtempC
            ? `${day.mintempC}°..${day.maxtempC}°C`
            : "";
    } else {
        range = day.mintempF && day.maxtempF
            ? `${day.mintempF}°..${day.maxtempF}°F`
            : "";
    }

    const s = [range, cond].filter((x) => x.length > 0).join(" · ");
    return s ? truncate(s, valueMax()) : null;
}

editor.defineConfigString("weather_location", {
    default: "",
    description: "Location wttr.in should use for the weather section, instead of its IP-based geolocation. Leave blank to auto-detect.",
});

function weatherLocation(): string {
    const cfg = (editor.getPluginConfig() ?? {}) as { weather_location?: string };
    return (cfg.weather_location ?? "").trim();
}

editor.defineConfigEnum("weather_units", {
    values: ["Metric", "Imperial"] as const,
    default: "Metric",
    description: "Units for the weather section: Metric (°C, km/h) or Imperial (°F, mph).",
});

// Anything other than an explicit "Imperial" (including an unset config)
// is Metric, matching the declared default.
function weatherUnits(): "Metric" | "Imperial" {
    const cfg = (editor.getPluginConfig() ?? {}) as { weather_units?: string };
    return cfg.weather_units === "Imperial" ? "Imperial" : "Metric";
}

const weatherRefresh: SectionRefresh = async (ctx) => {
    let stdout: string;
    let ok: boolean;
    try {
        // j1 = full JSON payload (current + 3-day forecast, 3-hour samples).
        // Larger than the old %-format but gets us everything in one call.
        // A configured location takes wttr.in's IP-geolocation lookup out of
        // the loop entirely — the path segment pins the location.
        const location = weatherLocation();
        const path = location ? `/${encodeURIComponent(location)}` : "";
        const res = await run(
            "curl",
            ["-fsS", "--max-time", "5", `https://wttr.in${path}?format=j1`],
            "",
            6000,
        );
        stdout = res.stdout;
        ok = res.ok;
    } catch {
        ctx.error(editor.t("weather.fetch_failed"));
        return;
    }
    if (!ok || !stdout.trim()) {
        ctx.error(editor.t("weather.offline"));
        return;
    }
    let parsed: WttrJ1;
    try {
        parsed = JSON.parse(stdout) as WttrJ1;
    } catch {
        ctx.error(editor.t("error.malformed"));
        return;
    }
    const now = formatCurrent(parsed.current_condition?.[0]);
    // "5pm": nearest 3-hour sample in today's forecast. wttr.in
    // buckets at 0/3/6/…/21, so 17:00 picks the 18:00 bucket.
    const todayHours = parsed.weather?.[0]?.hourly ?? [];
    const evening = formatHour(hourlyAt(todayHours, 17));
    const tomorrow = formatDaySummary(parsed.weather?.[1]);
    ctx.kv(editor.t("weather.now"), now ?? "–", now ? "accent" : "muted");
    if (evening) ctx.kv(editor.t("weather.evening"), evening, "value");
    if (tomorrow) ctx.kv(editor.t("weather.tomorrow"), tomorrow, "value");
};

function normalizeRepoUrl(raw: string): string | null {
    const s = trim(raw);
    if (!s) return null;
    // git@github.com:owner/repo(.git)? -> https://github.com/owner/repo
    const sshMatch = s.match(/^git@([^:]+):(.+?)(\.git)?$/);
    if (sshMatch) return `https://${sshMatch[1]}/${sshMatch[2]}`;
    // https://github.com/owner/repo(.git)? -> stripped
    const httpsMatch = s.match(/^(https?:\/\/[^/]+\/.+?)(\.git)?$/);
    if (httpsMatch) return httpsMatch[1];
    return s;
}

// Extract "owner/repo" (GitHub "nwo" — name-with-owner) from a git
// remote URL. Returns null for non-GitHub hosts or unparseable URLs so
// fetchGithub can surface a clear reason instead of firing off a query
// against the wrong repo.
function parseGithubNwo(raw: string): string | null {
    const s = trim(raw);
    if (!s) return null;
    // git@github.com:owner/repo(.git)?
    const ssh = s.match(/^git@github\.com:([^/]+)\/([^/]+?)(\.git)?$/i);
    if (ssh) return `${ssh[1]}/${ssh[2]}`;
    // https://github.com/owner/repo(.git)? (allow optional user:token@ prefix)
    const https = s.match(
        /^https?:\/\/(?:[^@/]*@)?github\.com\/([^/]+)\/([^/]+?)(\.git)?\/?$/i,
    );
    if (https) return `${https[1]}/${https[2]}`;
    return null;
}

// Parse the two numbers produced by `git rev-list --left-right --count`
// ("<ahead> <behind>"). Returns null on malformed output.
function parseLeftRight(stdout: string): { ahead: number; behind: number } | null {
    const parts = trim(stdout).split(/\s+/);
    const a = Number(parts[0]);
    const b = Number(parts[1]);
    if (isNaN(a) || isNaN(b)) return null;
    return { ahead: a, behind: b };
}

const gitRefresh: SectionRefresh = async (ctx) => {
    const cwd = editor.getCwd();
    let branch;
    let status;
    let ahead;
    let remote;
    try {
        [branch, status, ahead, remote] = await Promise.all([
            run("git", ["rev-parse", "--abbrev-ref", "HEAD"], cwd, 3000),
            run("git", ["status", "--porcelain"], cwd, 3000),
            run("git", ["rev-list", "--left-right", "--count", "HEAD...@{u}"], cwd, 3000),
            run("git", ["remote", "get-url", "origin"], cwd, 3000),
        ]);
    } catch {
        ctx.error(editor.t("git.failed"));
        return;
    }
    if (!branch.ok) {
        ctx.error(editor.t("git.not_repo"));
        return;
    }
    const modified = status.stdout
        .split("\n")
        .filter((l) => l.trim().length > 0).length;
    let trackStr = editor.t("git.no_upstream");
    let trackColor: DashboardColor = "muted";
    if (ahead.ok) {
        const ab = parseLeftRight(ahead.stdout);
        if (ab) {
            trackStr = editor.t("git.ahead_behind", {
                ahead: String(ab.ahead),
                behind: String(ab.behind),
            });
            trackColor = ab.ahead > 0 || ab.behind > 0 ? "accent" : "ok";
        }
    }
    const repoUrl = remote.ok ? normalizeRepoUrl(remote.stdout) : null;
    const branchName = trim(branch.stdout);

    // "vs master" row: commits ahead/behind of master, or main as a
    // fallback for repos that use it as the default branch. Skipped
    // when the current branch IS master/main (self-comparison is 0/0
    // and not interesting), or when neither ref exists.
    let vsBase: { base: string; ahead: number; behind: number } | null = null;
    if (branchName !== "master" && branchName !== "main") {
        for (const base of ["origin/master", "origin/main", "master", "main"]) {
            const r = await run(
                "git",
                ["rev-list", "--left-right", "--count", `HEAD...${base}`],
                cwd,
                3000,
            );
            if (r.ok) {
                const ab = parseLeftRight(r.stdout);
                if (ab) {
                    vsBase = { base: base.replace(/^origin\//, ""), ...ab };
                    break;
                }
            }
        }
    }

    // branch — whole row routes clicks to the branch page.
    // A remote that is no web page (a path, `file:`, `ext::`…) is shown
    // but not linked: see `isWebUrl`.
    const repoWebUrl = repoUrl && isWebUrl(repoUrl) ? repoUrl : null;
    const branchBranchUrl = repoWebUrl
        ? `${repoWebUrl}/tree/${encodeURIComponent(branchName)}`
        : undefined;
    ctx.text(labelCell(editor.t("label.branch")), { color: "muted" });
    ctx.text(branchName, {
        color: "branch",
        url: branchBranchUrl,
        onClick: branchBranchUrl
            ? () => openUrl(branchBranchUrl)
            : undefined,
    });
    ctx.newline();

    // remote URL — displayed in full with scheme so that terminals
    // that auto-detect URLs (but ignore OSC-8) still recognize it.
    // The whole row is also click-routable via the mouse_click hook.
    if (repoUrl) {
        ctx.text(labelCell(editor.t("label.repo")), { color: "muted" });
        ctx.text(repoUrl, repoWebUrl
            ? { color: "accent", url: repoWebUrl, onClick: () => openUrl(repoWebUrl) }
            : { color: "value" });
        ctx.newline();
    }

    ctx.kv(editor.t("label.tracking"), trackStr, trackColor);
    if (vsBase) {
        const label = editor.t("label.vs", { base: vsBase.base });
        const str = editor.t("git.ahead_behind", {
            ahead: String(vsBase.ahead),
            behind: String(vsBase.behind),
        });
        const color: DashboardColor =
            vsBase.ahead > 0 || vsBase.behind > 0 ? "accent" : "ok";
        ctx.kv(label, str, color);
    }
    ctx.kv(
        editor.t("label.changes"),
        editor.t(modified === 1 ? "git.files_one" : "git.files_other", {
            count: String(modified),
        }),
        modified > 0 ? "warn" : "muted",
    );

    // Clickable "branch log" action. Triggers the audit_mode
    // plugin's `start_branch_log` handler via the plugin-action
    // bridge — executeAction falls through to Action::PluginAction
    // for any name that's not a built-in, and the plugin manager
    // dispatches that to the registered handler by name.
    ctx.text(labelCell(editor.t("label.log")), { color: "muted" });
    ctx.text(editor.t("git.branch_log"), {
        color: "accent",
        bold: true,
        onClick: () => editor.executeAction("start_branch_log"),
    });
    ctx.newline();
};

// PR row types — module-level so the last-good state can reference them.
type GhRollup = { state?: string } | null;
type GhCommit = { statusCheckRollup?: GhRollup };
type GhCommitNode = { commit?: GhCommit };
type GhThread = { isResolved?: boolean; comments?: { totalCount?: number } };
type GhPR = {
    number?: number;
    title?: string;
    state?: string;
    repository?: { nameWithOwner?: string };
    commits?: { nodes?: GhCommitNode[] };
    reviewThreads?: { nodes?: GhThread[] };
};

// Last-known-good GitHub state, preserved across refresh failures so
// the panel doesn't jump between "data" and "error". `prs === null`
// means we've never successfully fetched — in that case an error
// replaces the section wholesale. Once we have PRs, a later failure
// only adds a one-line banner at the top.
let githubLastPrs: GhPR[] | null = null;
let githubLastError: string | null = null;

// Column widths for PR rows. `num` covers `#` + up to 7 digits so PR
// numbers in large repos (e.g. the node/k8s ranges) don't overflow and
// push the state column out of alignment. The tag columns are minimums:
// `renderPrRows` widens them to fit the translated tags.
const PR_COL_NUM = 8;
const PR_COL_STATE = 5;
const PR_COL_CHECK = 5;
const PR_COL_CMTS = 6;

function renderPrRows(ctx: DashboardContext, prs: GhPR[]) {
    if (prs.length === 0) {
        ctx.kv(editor.t("gh.prs"), editor.t("gh.no_open"), "muted");
        return;
    }
    ctx.kv(editor.t("gh.prs"), editor.t("gh.open_count", { count: String(prs.length) }), "number");
    // Translated tags can be wider than the 4-col English ones. Size the tag
    // columns to the widest tag (plus a gap) so they never get clipped or
    // run into the next column; the title column gives up the difference.
    const tagOpen = editor.t("gh.state_open");
    const tagMerged = editor.t("gh.state_merged");
    const tagClosed = editor.t("gh.state_closed");
    const tagPass = editor.t("gh.check_pass");
    const tagFail = editor.t("gh.check_fail");
    const tagRun = editor.t("gh.check_run");
    const colState = Math.max(
        PR_COL_STATE,
        1 + Math.max(visualWidth(tagOpen), visualWidth(tagMerged), visualWidth(tagClosed)),
    );
    const colCheck = Math.max(
        PR_COL_CHECK,
        1 + Math.max(visualWidth(tagPass), visualWidth(tagFail), visualWidth(tagRun)),
    );
    const colCmts = Math.max(
        PR_COL_CMTS,
        visualWidth(editor.t("gh.comments", { count: "99" })),
    );
    for (const pr of prs) {
        const state = (pr.state ?? "").toUpperCase();
        const stateTag =
            state === "OPEN"
                ? tagOpen
                : state === "MERGED"
                    ? tagMerged
                    : state === "CLOSED"
                        ? tagClosed
                        : "???";
        const stateColor: DashboardColor =
            state === "OPEN"
                ? "ok"
                : state === "MERGED"
                    ? "accent"
                    : "muted";

        const rollup = pr.commits?.nodes?.[0]?.commit?.statusCheckRollup?.state ?? null;
        const checkTag =
            rollup === "SUCCESS"
                ? tagPass
                : rollup === "FAILURE" || rollup === "ERROR"
                    ? tagFail
                    : rollup === "PENDING" || rollup === "EXPECTED"
                        ? tagRun
                        : "-";
        const checkColor: DashboardColor =
            rollup === "SUCCESS"
                ? "ok"
                : rollup === "FAILURE" || rollup === "ERROR"
                    ? "err"
                    : rollup === "PENDING" || rollup === "EXPECTED"
                        ? "warn"
                        : "muted";

        const threads = pr.reviewThreads?.nodes ?? [];
        const openCmts = threads
            .filter((t) => t.isResolved === false)
            .reduce((acc, t) => acc + (t.comments?.totalCount ?? 0), 0);

        const num = `#${pr.number ?? "?"}`;
        const title = pr.title ?? "";
        const repoName = pr.repository?.nameWithOwner ?? "";
        const prUrl =
            repoName && pr.number
                ? `https://github.com/${repoName}/pull/${pr.number}`
                : undefined;

        // Whole PR row routes clicks to prUrl (set once on the first
        // action-bearing emit — subsequent emits on the same row would
        // overwrite with the same value). Emit the number text and
        // its padding in two separate spans so the underline (added
        // to clickable spans by `emit`) lands on the "#1234" text
        // only — trailing padding spaces stay plain.
        const onClickPr = prUrl ? () => openUrl(prUrl) : undefined;
        // Fixed cells first, then the title takes whatever is left — so the
        // status columns stay aligned and only the title gives ground.
        const fixed = 4 + PR_COL_NUM + colState + 1 + colCheck + colCmts + 1;
        ctx.columns([
            { text: "", width: 4 },
            {
                text: num,
                width: PR_COL_NUM,
                color: "number",
                url: prUrl,
                onClick: onClickPr,
            },
            { text: stateTag, width: colState, color: stateColor, bold: true },
            { text: "", width: 1 },
            { text: checkTag, width: colCheck, color: checkColor, bold: true },
            {
                text: openCmts > 0
                    ? editor.t("gh.comments", { count: String(openCmts) })
                    : "",
                width: colCmts,
                color: openCmts > 0 ? "warn" : "muted",
            },
            { text: "", width: 1 },
            {
                text: title,
                width: Math.max(4, ctx.width - fixed),
                color: "value",
                url: prUrl,
                onClick: onClickPr,
            },
        ]);
    }
}

function drawGithubState(ctx: DashboardContext) {
    // Stale-data banner: when we have previously-good PRs AND the
    // latest refresh failed, show both. Keeps the rest of the
    // section anchored — no row-count jumps between ticks.
    if (githubLastError && githubLastPrs !== null) {
        ctx.text(labelCell(editor.t("label.update")), { color: "muted" });
        ctx.text(editor.t("error.failed", { error: githubLastError }), { color: "err" });
        ctx.newline();
        renderPrRows(ctx, githubLastPrs);
        return;
    }
    if (githubLastPrs !== null) {
        renderPrRows(ctx, githubLastPrs);
        return;
    }
    if (githubLastError) {
        ctx.error(githubLastError);
        return;
    }
    ctx.kv(editor.t("label.status"), editor.t("status.loading"), "muted");
}

// Detect the GitHub owner/repo for the working directory. Returns
// either the nwo ("owner/repo") or a human-readable reason we couldn't
// determine one — fetchGithub renders that reason in the UI instead of
// fetching PRs against the wrong repo.
async function detectGithubNwo(
    cwd: string,
): Promise<{ nwo: string } | { err: string }> {
    const inside = await run(
        "git",
        ["rev-parse", "--is-inside-work-tree"],
        cwd,
        3000,
    );
    if (!inside.ok) return { err: editor.t("git.not_repo") };
    const remote = await run("git", ["remote", "get-url", "origin"], cwd, 3000);
    if (!remote.ok) return { err: editor.t("gh.no_remote") };
    const nwo = parseGithubNwo(remote.stdout);
    if (!nwo) return { err: editor.t("gh.not_github") };
    return { nwo };
}

const githubRefresh: SectionRefresh = async (ctx) => {
    const cwd = editor.getCwd();
    const detected = await detectGithubNwo(cwd);
    if ("err" in detected) {
        githubLastPrs = null;
        githubLastError = detected.err;
        drawGithubState(ctx);
        return;
    }
    const nwo = detected.nwo;
    // Recent PRs in THIS repo. One GraphQL round-trip fetches state
    // (OPEN / MERGED / CLOSED), combined check status from the tip
    // commit's rollup, and the list of review threads so we can count
    // *unresolved* comment threads per PR. `$owner`/`$name` are passed
    // as variables so the nwo is not interpolated into the query
    // string.
    const [owner, name] = nwo.split("/");
    const query = `
        query($owner: String!, $name: String!) {
            repository(owner: $owner, name: $name) {
                pullRequests(first: 6, states: [OPEN], orderBy: {field: UPDATED_AT, direction: DESC}) {
                    nodes {
                        number
                        title
                        state
                        repository { nameWithOwner }
                        commits(last: 1) {
                            nodes {
                                commit {
                                    statusCheckRollup { state }
                                }
                            }
                        }
                        reviewThreads(first: 50) {
                            nodes {
                                isResolved
                                comments { totalCount }
                            }
                        }
                    }
                }
            }
        }
    `;
    let failure: string | null = null;
    try {
        const res = await run(
            "gh",
            [
                "api",
                "graphql",
                "-f",
                `query=${query}`,
                "-F",
                `owner=${owner}`,
                "-F",
                `name=${name}`,
            ],
            "",
            7000,
        );
        if (!res.ok) {
            const stderr = res.stderr.toLowerCase();
            failure =
                stderr.includes("not found") || stderr.includes("no such file")
                    ? editor.t("gh.not_installed")
                    : stderr.includes("auth")
                        ? editor.t("gh.not_authenticated")
                        : trim(res.stderr).split("\n")[0]?.slice(0, 40) || editor.t("gh.failed");
        } else {
            try {
                const parsed = JSON.parse(res.stdout);
                const prs: GhPR[] =
                    (
                        parsed as {
                            data?: {
                                repository?: { pullRequests?: { nodes?: GhPR[] } };
                            };
                        }
                    )?.data?.repository?.pullRequests?.nodes ?? [];
                githubLastPrs = prs;
                githubLastError = null;
            } catch {
                failure = editor.t("error.malformed");
            }
        }
    } catch {
        failure = editor.t("gh.failed");
    }
    if (failure !== null) githubLastError = failure;
    drawGithubState(ctx);
};

const diskRefresh: SectionRefresh = async (ctx) => {
    const mounts = ["/", editor.getEnv("HOME") ?? "/home"];
    const seen = new Set<string>();
    const rows: { mount: string; pct: number; used: string; size: string }[] = [];
    try {
        for (const m of mounts) {
            const { stdout, ok } = await run("df", ["-hP", m], "", 3000);
            if (!ok) continue;
            const lns = stdout.split("\n").filter((l) => l.length > 0);
            if (lns.length < 2) continue;
            const cols = lns[1].split(/\s+/);
            if (cols.length < 6) continue;
            const mount = cols[5];
            if (seen.has(mount)) continue;
            seen.add(mount);
            rows.push({
                mount,
                pct: Number(cols[4].replace("%", "")) || 0,
                used: cols[2],
                size: cols[1],
            });
        }
    } catch {
        ctx.error(editor.t("disk.failed"));
        return;
    }
    if (rows.length === 0) {
        ctx.error(editor.t("disk.failed"));
        return;
    }
    // Meter width scales with the panel: it is the elastic column, and the
    // fixed cells around it must keep their room at any size.
    const meter = Math.max(6, Math.min(24, ctx.width - 34));
    for (const row of rows) {
        const color: DashboardColor =
            row.pct >= 90 ? "err" : row.pct >= 75 ? "warn" : "ok";
        ctx.columns([
            { text: "", width: 4 },
            { text: row.mount, width: 10, color: "muted" },
            { text: bar(row.pct, meter), width: meter, color, bold: true },
            { text: `${row.pct}%`, width: 6, align: "right", color },
            { text: `  ${row.used} / ${row.size}`, color: "muted" },
        ]);
    }
};

// ── Lifecycle ──────────────────────────────────────────────────────────

// Scheduler for the open dashboard. Ticks on a fixed short interval but does
// almost nothing on most ticks: a section is only re-run once its data is
// older than its own TTL and no refresh is already in flight for it. Ambient
// cost is therefore bounded by the *sum of the sections' rates*, not by the
// tick rate times the section count — adding sections no longer multiplies
// the subprocess storm. The clock repaints only when the displayed minute
// changes, so an idle dashboard is idle.
//
// Loop exits when the dashboard buffer is closed (dashboardBufferId becomes
// null).
const TICK_MS = 1000;

async function refreshLoop(myBufferId: number) {
    let lastClock = clockNow();
    while (dashboardBufferId === myBufferId) {
        await editor.delay(TICK_MS);
        if (dashboardBufferId !== myBufferId) return;
        const now = Date.now();
        const tok = fetchToken;
        let started = 0;
        for (const entry of registeredSections) {
            if (entry.inFlight) continue;
            if (now - entry.startedAt < entry.ttlMs) continue;
            started++;
            void refreshSection(entry, tok);
        }
        // Repaint on a clock change; a landing refresh paints itself.
        const clock = clockNow();
        if (clock !== lastClock) {
            lastClock = clock;
            if (started === 0) paint();
        }
    }
}

// Set for the duration of an in-flight openDashboard call. The
// createVirtualBuffer round-trip is async, so a second openDashboard
// invocation (e.g. from the `ready` hook firing while enable()'s own
// call is still awaiting) would otherwise see dashboardBufferId === null
// and create a second Dashboard tab.
let dashboardOpening = false;

// Kick section refreshes and start the periodic refresh loop. Used
// both by the ambient auto-open path and by the command-palette
// "Show Dashboard" handler — the parts that differ (whether to bail
// on real files, whether to sweep untitled scratch) live in the
// callers.
function bootstrapDashboard(bufferId: number) {
    // Kick a refresh for each registered section. Token guards against late
    // resolvers from a prior open clobbering the new one.
    //
    // Stale-while-revalidate on reopen: a section that has data keeps showing
    // it (marked stale) rather than reverting to "loading…", so a re-opened
    // dashboard draws real content on its first frame. Only sections that
    // never landed start from the placeholder.
    //
    // GitHub's section callback reuses the last-good PR snapshot (if
    // any) on its first call post-open so a re-opened dashboard can
    // draw real data on the first frame while the refresh round-trip
    // is still in flight.
    fetchToken++;
    const myToken = fetchToken;
    // Paint once first so `currentInnerWidth` reflects the real panel before
    // any section lays itself out against it.
    paint();
    for (const entry of registeredSections) {
        if (!entry.everLanded) entry.draw = loadingDraw();
        entry.startedAt = 0;
        void refreshSection(entry, myToken);
    }
    paint();

    // Kick off the TTL scheduler. It stops itself when the dashboard is
    // closed.
    refreshLoop(bufferId);
}

async function openDashboard() {
    if (dashboardBufferId !== null) return; // already open
    if (dashboardOpening) return; // another openDashboard is mid-await
    dashboardOpening = true;

    const res = await editor.createVirtualBuffer({
        name: editor.t("panel.title"),
        mode: "dashboard",
        readOnly: true,
        showLineNumbers: false,
        showCursors: false,
        editingDisabled: true,
    });
    dashboardBufferId = res.bufferId;
    dashboardOpening = false;
    focusedIndex = 0;

    // Re-check: while we were awaiting createVirtualBuffer, a real
    // file may have landed — e.g. a CLI file from `fresh my_file`
    // that was queued before our `ready` handler ran, or a file the
    // user opened from the explorer. If so, quietly close the buffer
    // we just created instead of showing it and stealing focus.
    const realFilesNow = editor.listBuffers().filter(
        (b) =>
            !b.is_virtual &&
            b.path &&
            b.path.length > 0 &&
            b.id !== dashboardBufferId,
    );
    if (realFilesNow.length > 0) {
        editor.closeBuffer(dashboardBufferId);
        dashboardBufferId = null;
        return;
    }
    editor.showBuffer(dashboardBufferId);

    // Close any untitled scratch left over from the last-tab-closed event
    // or the initial launch — the dashboard should own the split.
    for (const b of editor.listBuffers()) {
        if (
            !b.is_virtual &&
            (!b.path || b.path.length === 0) &&
            b.id !== dashboardBufferId
        ) {
            editor.closeBuffer(b.id);
        }
    }

    // Clear the content/focus keys and dims so the first paint after
    // open is treated as a content change.
    lastPaintedFullKey = null;
    lastPaintedFocusedIndex = -1;
    lastPaintedW = -1;
    lastPaintedH = -1;

    bootstrapDashboard(dashboardBufferId);
}

// Command-palette handler: show the dashboard if it isn't open, or
// bring it to the front of the current split if it is. Unlike the
// ambient open path, this never closes real files or untitled scratch
// — if the user has a file open and types "Show Dashboard", the
// dashboard opens alongside it rather than replacing it.
async function dashboardShowOrFocus() {
    if (dashboardBufferId !== null) {
        editor.showBuffer(dashboardBufferId);
        return;
    }
    if (dashboardOpening) return;
    dashboardOpening = true;
    const res = await editor.createVirtualBuffer({
        name: editor.t("panel.title"),
        mode: "dashboard",
        readOnly: true,
        showLineNumbers: false,
        showCursors: false,
        editingDisabled: true,
    });
    dashboardBufferId = res.bufferId;
    dashboardOpening = false;
    focusedIndex = 0;
    editor.showBuffer(dashboardBufferId);
    bootstrapDashboard(dashboardBufferId);
}
registerHandler("dashboardShowOrFocus", dashboardShowOrFocus);

// Auto-open resolution: the session override (set via the exported
// plugin API from init.ts) wins over the user-configured value, which
// comes from the typed plugin-config field declared below. The field
// shows up in the Settings UI under "Plugin Settings → dashboard".
editor.defineConfigBoolean("auto_open", {
    default: false,
    description: "Show the dashboard automatically when Fresh starts with no real files open.",
});

let autoOpenOverride: boolean | null = null;

function autoOpenEnabled(): boolean {
    if (autoOpenOverride !== null) return autoOpenOverride;
    const cfg = (editor.getPluginConfig() ?? {}) as { auto_open?: boolean };
    return cfg.auto_open === true;
}

function shouldShowDashboard(): boolean {
    if (dashboardBufferId !== null) return false;
    if (!autoOpenEnabled()) return false;
    const all = editor.listBuffers();
    const realFiles = all.filter(
        (b) => !b.is_virtual && b.path && b.path.length > 0,
    );
    return realFiles.length === 0;
}

// ── Editor event handlers ─────────────────────────────────────────────

// Named handlers are registered up-front — the plugin runtime requires
// handlers to exist before `editor.on(...)` subscribes to them. The
// subscription itself happens at the bottom of the file, once all the
// handlers below exist.
registerHandler("dashboardOnReady", async () => {
    if (shouldShowDashboard()) await openDashboard();
});
registerHandler(
    "dashboardOnBufferClosed",
    async (e: { buffer_id: number }) => {
        // If the dashboard itself was closed, clear our handle so we'll
        // re-open on the next "last tab closed" event.
        if (dashboardBufferId !== null && e.buffer_id === dashboardBufferId) {
            dashboardBufferId = null;
            return;
        }
        if (shouldShowDashboard()) await openDashboard();
    },
);
// Step aside when a real file opens. This covers two flows:
//   1. `fresh my_file` at the command line: the file is queued before
//      the event loop starts, so the dashboard's `ready` handler can
//      race ahead and open on top of the pending file. When the file
//      eventually lands here, we close the dashboard so the user's
//      file is the visible tab.
//   2. Opening a file from the explorer / command palette while the
//      dashboard is the current tab. Same reasoning: the user asked
//      for a real buffer, so the dashboard shouldn't linger in front.
registerHandler(
    "dashboardOnAfterFileOpen",
    (_e: { buffer_id: number; path: string }) => {
        if (dashboardBufferId === null) return;
        editor.closeBuffer(dashboardBufferId);
        dashboardBufferId = null;
    },
);
// viewport_changed fires whenever a split's dimensions change, which
// covers terminal resize *and* file-explorer toggle (opening the explorer
// shrinks the dashboard split's width; closing it grows it back). We
// dedupe against the last-painted dims so scroll-only events (which also
// fire this hook) don't cause gratuitous repaints.
registerHandler(
    "dashboardOnViewportChanged",
    (data: { buffer_id: number; width: number; height: number }) => {
        if (dashboardBufferId === null) return;
        if (data.buffer_id !== dashboardBufferId) return;
        if (data.width === lastPaintedW && data.height === lastPaintedH) return;
        // Pass the fresh dims through so we center against the new
        // split width on this very tick — the getViewport() snapshot
        // is only updated on the next render pass.
        paint({ width: data.width, height: data.height });
    },
);
// Keyboard navigation. The dashboard buffer is `showCursors: false` +
// `editingDisabled: true`, so there's no native cursor to drive
// selection — we track focus ourselves via `focusedIndex` and repaint
// to move the highlight. Wraparound in both directions so the user
// can't walk off either end of the clickable list.
function moveFocus(delta: number) {
    if (clickableTargets.length === 0) return;
    focusedIndex =
        (focusedIndex + delta + clickableTargets.length) %
        clickableTargets.length;
    paint();
}
registerHandler("dashboardFocusNext", () => moveFocus(1));
registerHandler("dashboardFocusPrev", () => moveFocus(-1));
registerHandler("dashboardActivate", () => {
    if (clickableTargets.length === 0) return;
    const target = clickableTargets[focusedIndex];
    if (!target) return;
    dispatchClickAction(target.action);
});

// Mode bindings mirror the standard "list with selectable rows"
// idiom: Tab / Down / j step forward, BackTab / Up / k step back,
// Return activates. `inheritNormalBindings: false` because every
// useful key on a read-only, no-cursor buffer is either bound above
// or intentionally inert (we don't want j/k falling through to cursor
// movement commands that would silently do nothing here).
editor.defineMode(
    "dashboard",
    [
        ["Tab", "dashboardFocusNext"],
        ["Down", "dashboardFocusNext"],
        ["j", "dashboardFocusNext"],
        ["BackTab", "dashboardFocusPrev"],
        ["Up", "dashboardFocusPrev"],
        ["k", "dashboardFocusPrev"],
        ["Return", "dashboardActivate"],
    ],
    true, // read-only
    false, // allow_text_input
    false, // don't inherit Normal bindings — no cursor to move
);

// Dispatch clicks on rows that carry an action. We don't trust the
// terminal to honor OSC-8 hyperlinks on the `url` span — many strip
// them silently — so every clickable element also registers a
// row-based ClickAction and we route the click ourselves.
registerHandler(
    "dashboardOnMouseClick",
    (data: {
        column: number;
        row: number;
        button: string;
        modifiers: string;
        content_x: number;
        content_y: number;
        buffer_id: number | null;
        buffer_row: number | null;
        buffer_col: number | null;
    }) => {
        if (data.button !== "left") return;
        if (dashboardBufferId === null) return;
        if (data.buffer_id !== dashboardBufferId) return;
        if (data.buffer_row === null) return;
        const ranges = currentRowActions.get(data.buffer_row);
        if (!ranges) return;
        // Gate on the visual column within the buffer's content area.
        // `buffer_col` is in UTF-8 bytes and doesn't line up with the
        // frame's multi-byte characters (`│`, `╭` etc.), so we derive
        // the visual column from `column - content_x` — the screen
        // column relative to the buffer panel's left edge. Our
        // registered ranges are stored in visual cells and reset to 0
        // at each newline, so the two units match. A click outside
        // every registered range is a no-op: whitespace, kv labels,
        // and the frame border inside an inner row stay unclickable,
        // matching the underline-as-affordance contract.
        const visualCol = data.column - data.content_x;
        const match = ranges.find(
            (r) => visualCol >= r.colStart && visualCol < r.colEnd,
        );
        if (!match) return;
        dispatchClickAction(match.action);
    },
);

// Register the built-in sections. They use the same public
// `DashboardContext` API that third-party plugins consume, so any
// change to the context contract surfaces here first.
//
// `weather` and `github` are opt-in — they hit the network on every
// refresh, so we only register `git` and `disk` by default. Users
// wire the others up from init.ts via the exported plugin API; see
// the init.ts starter template for a ready-to-paste example.
registerSection("git", gitRefresh, { ttlMs: 15_000, timeoutMs: 6_000 });
registerSection("disk", diskRefresh, { ttlMs: 60_000, timeoutMs: 5_000 }, () =>
    editor.t("section.disk"),
);

// Expose the section-management entry points to other plugins and to
// user init.ts. `registerSection(name, refresh)` adds a section and
// returns an unregister callback; `removeSection(name)` tears sections
// down by name; `clearAllSections()` removes every section, built-ins
// included. The refresh callback receives a `DashboardContext` with
// `kv`, `text`, `newline`, and `error` primitives — see the init.ts
// starter template for an end-to-end example.
editor.exportPluginApi("dashboard", {
    registerSection(
        name: string,
        refresh: SectionRefresh,
        options?: SectionOptions,
    ): () => void {
        if (typeof name !== "string" || name.length === 0) {
            throw new Error("dashboard.registerSection: name must be a non-empty string");
        }
        if (typeof refresh !== "function") {
            throw new Error("dashboard.registerSection: refresh must be a function");
        }
        return registerSection(name, refresh, options);
    },
    removeSection(name: string): boolean {
        if (typeof name !== "string" || name.length === 0) {
            throw new Error("dashboard.removeSection: name must be a non-empty string");
        }
        return removeSection(name);
    },
    clearAllSections(): void {
        clearAllSections();
    },
    setAutoOpen(enabled: boolean): void {
        autoOpenOverride = !!enabled;
    },
    builtinHandlers: {
        weather: weatherRefresh,
        github: githubRefresh,
    },
});

// Subscribe to the hooks that drive the dashboard. Reaching this code
// means the plugin has been loaded, which only happens when
// `plugins.dashboard.enabled` is true in the resolved config — so the
// standard settings UI is the single enable/disable surface.
//
// Auto-open is driven exclusively by the `ready` hook (and the
// `buffer_closed` handler for the last-tab-closed case). We
// deliberately do NOT auto-open at module load: dashboard.ts loads
// during the startup plugin batch, *before* the user's init.ts has
// been evaluated, so an immediate auto-open would race
// `setAutoOpen(false)` and dismiss the user's preference. Users who
// hot-load the plugin mid-session (toggle on in Settings) get the
// dashboard via the "Show Dashboard" command in the palette.
editor.on("ready", "dashboardOnReady");
editor.on("buffer_closed", "dashboardOnBufferClosed");
editor.on("viewport_changed", "dashboardOnViewportChanged");
editor.on("mouse_click", "dashboardOnMouseClick");
editor.on("after_file_open", "dashboardOnAfterFileOpen");

// Command-palette entry. No-op when the dashboard is already the
// focused tab (showBuffer on a visible buffer is a cheap re-focus).
editor.registerCommand(
    "%cmd.show",
    "%cmd.show_desc",
    "dashboardShowOrFocus",
);
