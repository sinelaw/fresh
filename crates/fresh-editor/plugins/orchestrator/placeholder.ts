/// <reference path="../lib/fresh.d.ts" />

// The page a workspace shows while it is being created: its name, what the
// create is doing, and Retry / Dismiss once it stops. Also the workspace's
// label, which that page shows.

import { WidgetPanel, type WidgetSpec, button, col, endRow, label, row, spacer } from "../lib/widgets.ts";
import { type DockStore, hasLiveCoTenant, loadNames, saveNames, stableIdKey, workspaceDisplayName } from "./dock_store.ts";
import { ownsWindow, workspaceIdOf } from "./sessions.ts";
import { type AgentSession, type DockView, type PendingCreate } from "./types.ts";
import { normRoot } from "./util.ts";

const editor = getEditor();

// The placeholder pages on screen, by workspace and by panel. Make one
// with `createPlaceholderPages`; only this module reads or changes its
// fields.
export interface PlaceholderPages {
  dock: DockView;
  dockStore: DockStore;
  /** The panel each placeholder page is drawn by, keyed by window id. */
  placeholderPanels: Map<WindowId, WidgetPanel>;
  /** Reverse lookup for `widget_event`: which window a panel id belongs to. */
  placeholderWindows: Map<number, WindowId>;
  /** The panel id the next placeholder page gets. */
  nextPanelId: number;
}

export function createPlaceholderPages(dock: DockView, dockStore: DockStore): PlaceholderPages {
  return {
    dock,
    dockStore,
    placeholderPanels: new Map<WindowId, WidgetPanel>(),
    placeholderWindows: new Map<number, WindowId>(),
    nextPanelId: PLACEHOLDER_PANEL_BASE,
  };
}

// =============================================================================
// Workspace labels, and the page a workspace shows while it is created.
// (Folders and the other per-workspace records are orchestrator/dock_store.ts.)
// =============================================================================

// Recompute and store `s.label` from the current sources. Called whenever an
// input changes: reconcile (host label), terminal output (title), or a
// manual rename.
export function applyResolvedLabel(ph: PlaceholderPages, s: AgentSession): void {
  s.label = workspaceDisplayName(ph.dockStore, s);
  // A workspace still being built shows this name on its own page too, so
  // renaming it while it runs renames what the user is looking at — not
  // just the dock row.
  syncPreparingPage(ph, s);
}

// Push a still-building workspace's name + status onto the placeholder page
// inside its window. A no-op for a finished workspace, and for a windowless
// (remote) placeholder, which has no page to write to.
export function syncPreparingPage(ph: PlaceholderPages, s: AgentSession): void {
  if (!s.pending || !ownsWindow(s.id)) return;
  // Keep the host's record of "this window is a placeholder" current: it is
  // what makes the window adoptable when the create lands, and it carries the
  // fallback page for anyone who is not us.
  editor.setWindowPreparing(
    s.id,
    s.pending.message,
    s.label,
    // Both "failed" and "paused" (interrupted by a restart) are stalled
    // states waiting on the same retry, and the page says so.
    pendingActionable(s.pending),
    false,
  );
  renderPlaceholderPage(ph, s);
}

// ── The placeholder page ─────────────────────────────────────────────
//
// A workspace being built is a window the user is standing in, and its page
// is ours to write: we are the only thing that knows what it is waiting on,
// what failed, and that "retry" means re-running *this* recipe against
// *this* host. The host draws a generic page for a window nobody has
// claimed; mounting a panel on the placeholder's seed buffer replaces it.
//
// This is why the failure is not also a panel at the bottom of the dock any
// more. It was in both places because the page could not carry buttons and
// the dock could; now that it can, the dock row is back to being a summary —
// *which* workspace is unhappy — and everything else is here.

/** The mark the page carries, matching the host's own placeholder page so
 *  the two read as one surface. */
export const PREPARING_GLYPH = "⛭";

/** Panel ids for placeholder pages. Per-plugin, so any range we do not
 *  otherwise use will do; offsetting by the window id keeps one page per
 *  workspace. */
export const PLACEHOLDER_PANEL_BASE = 900_000;

/** The page's measure and its left margin, in columns.
 *
 *  Set here rather than left to `wrap: true`, which breaks at whatever width
 *  layout settles on — the whole pane, so on a wide terminal the error ran
 *  the width of the screen. A paragraph that wide is a worse read than a
 *  clipped one; this holds it to something a reader's eye can track and
 *  centres what is left over. */
export function placeholderMeasure(ph: PlaceholderPages): { measure: number; margin: number } {
  const screen = editor.getScreenSize();
  const dock = ph.dock.cols();
  const pane = Math.max(20, (screen.width > 0 ? screen.width : 100) - dock);
  const measure = Math.max(24, Math.min(72, pane - 8));
  return { measure, margin: Math.max(1, Math.floor((pane - measure) / 2)) };
}

/** Greedy word wrap at `cols`, measured the way the terminal measures — the
 *  message carries host names and ssh's own punctuation, so character counts
 *  are not column counts. */
export function wrapToMeasure(textValue: string, cols: number): string[] {
  const out: string[] = [];
  let line = "";
  for (const word of textValue.split(/\s+/).filter(Boolean)) {
    if (!line) line = word;
    else if (editor.stringWidth(line) + 1 + editor.stringWidth(word) <= cols) line += " " + word;
    else {
      out.push(line);
      line = word;
    }
  }
  if (line) out.push(line);
  return out.length > 0 ? out : [""];
}

export function placeholderSpec(ph: PlaceholderPages, s: AgentSession): WidgetSpec {
  const p = s.pending!;
  const { measure, margin } = placeholderMeasure(ph);
  const wrapped = (t: string, style: Record<string, unknown>): WidgetSpec[] =>
    wrapToMeasure(t, measure).map((l) => label(l, { style }));
  const body: WidgetSpec[] = [
    label(`${PREPARING_GLYPH} ${s.label}`, { style: { bold: true } }),
    spacer(1),
    ...wrapped(p.message, { fg: pendingMsgFg(p) }),
    spacer(1),
  ];
  // No hint line under the message: the two buttons below say what can be
  // done, and the dock's "Enter to retry · menu to dismiss" copy describes
  // the *row's* affordances, which are not the ones on this page.
  if (pendingActionable(p)) {
    body.push(
      endRow(
        button(editor.t("dock.ctx_retry"), {
          intent: "primary",
          key: "placeholder-retry",
        }),
        spacer(1),
        // "Delete", not "Dismiss": this does not put a notice away, it gets
        // rid of the workspace — the row goes, the window closes, and a
        // worktree the create had already added is removed with it. A label
        // that reads as "do nothing" on a button that destroys something is
        // the wrong way round.
        button(editor.t("dock.ctx_delete"), {
          intent: "danger",
          key: "placeholder-dismiss",
        }),
      ),
    );
  }
  // Nothing else while it is still working: the message is the whole content
  // of the wait, and a line of reassurance under it is one more thing to
  // read on the way to the only fact that matters.
  return col(spacer(1), row(spacer(margin), col(...body), spacer(margin)));
}

export function renderPlaceholderPage(ph: PlaceholderPages, s: AgentSession): void {
  const bufferId = s.pending?.bufferId;
  if (!bufferId) return;
  let panel = ph.placeholderPanels.get(s.id);
  if (!panel) {
    const panelId = ph.nextPanelId++;
    // `autoFocusFirst: false`: the page opens as something to read. The
    // buttons are there when there is something to decide, and Tab reaches
    // them; seeding focus onto Retry the moment a create starts would arm
    // Enter on an action nobody has asked for yet.
    panel = new WidgetPanel(bufferId, panelId, { autoFocusFirst: false });
    ph.placeholderPanels.set(s.id, panel);
    ph.placeholderWindows.set(panelId, s.id);
  }
  panel.set(placeholderSpec(ph, s));
}

/** Drop a placeholder page — the workspace became real, or went away. */
// The workspace whose placeholder page is this panel, if it is one.
export function placeholderWindowOf(ph: PlaceholderPages, panelId: number): WindowId | undefined {
  return ph.placeholderWindows.get(panelId);
}

export function dropPlaceholderPage(ph: PlaceholderPages, id: WindowId): void {
  const panel = ph.placeholderPanels.get(id);
  if (!panel) return;
  panel.unmount();
  ph.placeholderPanels.delete(id);
  for (const [panelId, window] of ph.placeholderWindows) {
    if (window === id) ph.placeholderWindows.delete(panelId);
  }
}

// ── Pending placeholder row presentation (single source of truth) ─────────
//
// A being-created placeholder is drawn on two surfaces with different
// shapes: the compact tree line (`sessionNodeEntry`) and the card
// continuation lines (`sessionCardExtraLines`). The *shape* differs per
// surface, but the phase → colour / affordance mapping must not: these
// helpers own it so the surfaces can't drift (they had — creating rows
// disagreed on the hint and on whether the message italicised).

// Message colour: red once the create has failed, amber while it is still
// creating or is paused (interrupted, awaiting resume).
export function pendingMsgFg(p: PendingCreate): string {
  return p.phase === "error" ? "diagnostic.error_fg" : "diagnostic.warning_fg";
}

// `error` and `paused` are actionable — Enter retries / resumes them — while
// `creating` is passive (the create is running; the only action is Dismiss).
export function pendingActionable(p: PendingCreate): boolean {
  return p.phase !== "creating";
}

// Set (or, with an empty name, clear) the manual name for a session and
// refresh its resolved label. Clearing lets the auto-name / host label take
// over again.
export function renameWorkspace(ph: PlaceholderPages, s: AgentSession, name: string): void {
  const rootKey = normRoot(s.root);
  const store = loadNames(ph.dockStore);
  const trimmed = name.trim();
  const id = workspaceIdOf(s);
  if (id) {
    const idKey = stableIdKey(id);
    if (trimmed) store[idKey] = trimmed;
    else delete store[idKey];
    // Keep the per-root entry in step when it can only mean this
    // workspace, so root-keyed lookups (a later discovered row at this
    // root, a legacy workspace file) agree with the rename / clear.
    // With a co-tenant present the entry may still name *that*
    // workspace, so it is left alone — touching it is exactly the
    // "renaming the extracted workspace renamed the original too" bug.
    // A still-being-created workspace is borrowing its project's root the
    // same way, so it never writes the root entry either.
    if (!hasLiveCoTenant(ph.dockStore, s) && !s.pending) {
      if (trimmed) store[rootKey] = trimmed;
      else delete store[rootKey];
    }
  } else {
    if (trimmed) store[rootKey] = trimmed;
    else delete store[rootKey];
  }
  saveNames(ph.dockStore);
  applyResolvedLabel(ph, s);
}
