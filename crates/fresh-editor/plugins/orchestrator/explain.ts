/// <reference path="../lib/fresh.d.ts" />

// The Explain State popup: why a workspace reads as working, needing you,
// done or idle.

import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, endRow, label, spacer } from "../lib/widgets.ts";
import { type AgentStateRules, STATE_SYMBOL, recentLineCount } from "./agent_state.ts";
import { type DockStore, workspaceCustomName } from "./dock_store.ts";
import { withAccel } from "./form_widgets.ts";
import { type AgentSession, type StateExplanation } from "./types.ts";

const editor = getEditor();

// The Explain State popup, while it is open. Make one with
// `createExplainPopup`; only this module reads or changes its fields.
export interface ExplainPopup {
  agentState: AgentStateRules;
  dockStore: DockStore;
  panel: FloatingWidgetPanel | null;
  // What the popup is showing, so a resize can rebuild it: the host wraps
  // its prose to the panel's width, which a resize changes.
  showing: { s: AgentSession; ex: StateExplanation } | null;
}

export function createExplainPopup(agentState: AgentStateRules, dockStore: DockStore): ExplainPopup {
  return {
    agentState,
    dockStore,
    panel: null,
    showing: null,
  };
}

// ── Explain State popup ────────────────────────────────────────────────
// The chain behind a badge is several lines, and the status bar elides
// it to a few words on a normal-width terminal, so it opens as a small
// popup; the one-line summary still goes to the status bar and the log.
const EXPLAIN_MODE = "orchestrator-explain";

function closeExplainPopup(xp: ExplainPopup): void {
  if (!xp.panel) return;
  xp.panel.unmount();
  xp.panel = null;
  xp.showing = null;
}

function buildExplainSpec(xp: ExplainPopup, s: AgentSession, ex: StateExplanation): WidgetSpec {
  const dim = { fg: "ui.menu_disabled_fg" };
  const sym = STATE_SYMBOL[ex.state];
  const name = workspaceCustomName(xp.dockStore, s) || s.hostLabel || s.label;
  const head = label([
    { text: `${sym.glyph} ${ex.state}`, style: { fg: sym.fg, bold: true } },
    { text: `   ${name}`, style: { bold: true } },
  ]);
  // A reason runs long — it quotes a rule's pattern, or the terminal line
  // that matched — so it wraps to the popup's width, which is the host's to
  // know. The leading two spaces are what each continuation row starts at,
  // so a wrapped reason stays inside its own bullet.
  const reasons = ex.reasons.map((r) => label(`  \u{2022} ${r}`, { wrap: true }));
  const rules = label(
    editor.t("explain.rules_loaded", { version: String(ex.rules.version), source: ex.rules.source }),
    { style: dim },
  );
  const parts: WidgetSpec[] = [head, spacer(0), ...reasons, spacer(0), rules];
  if (ex.recentLines.length > 0) {
    parts.push(spacer(0), label(editor.t("explain.recent_lines"), { style: dim }));
    // **Not wrapped.** These are the agent's screen lines, not prose: one
    // of them can be hundreds of columns, and `recentLines` goes to 50, so
    // reflowing would push the close button off the panel — and a progress
    // bar or a table reflowed is a different picture. The row is cut at the
    // border instead, and says so: the head is the part that matched a rule.
    for (const l of ex.recentLines.slice(-recentLineCount(xp.agentState))) {
      parts.push(label(`  ${l}`, { style: { ...dim, italic: true }, elide: "tail" }));
    }
  }
  parts.push(
    spacer(0),
    endRow(withAccel(button(editor.t("machine.btn_close"), { key: "explain-close" }), "Esc")),
  );
  return col(...parts);
}

export function renderExplainPopup(xp: ExplainPopup): void {
  if (xp.panel && xp.showing) {
    xp.panel.update(buildExplainSpec(xp, xp.showing.s, xp.showing.ex));
  }
}

export function openExplainPopup(xp: ExplainPopup, s: AgentSession, ex: StateExplanation): void {
  closeExplainPopup(xp);
  xp.showing = { s, ex };
  xp.panel = new FloatingWidgetPanel();
  xp.panel.mount(buildExplainSpec(xp, s, ex), {
    widthPct: 70,
    heightPct: 60,
    focusMarker: true,
    title: editor.t("explain.title"),
    closable: true,
    mode: EXPLAIN_MODE,
  });
  editor.floatingPanelControl(xp.panel.id(), "fullscreen", 1);
  xp.panel.setFocusKey("explain-close");
}

function handleExplainEvent(xp: ExplainPopup, e: WidgetEvt): void {
  if (e.event_type === "cancel") {
    // Esc / click-outside: the host already unmounted the panel.
    xp.panel = null;
    xp.showing = null;
    return;
  }
  if (e.event_type === "activate" && e.widget_key === "explain-close") closeExplainPopup(xp);
}

// Hand `e` to the Explain popup if it is that panel's; false when it is not.
export function routeExplainEvent(xp: ExplainPopup, e: WidgetEvt): boolean {
  if (!(xp.panel && e.panel_id === xp.panel.id())) return false;
  handleExplainEvent(xp, e);
  return true;
}

// The Explain popup's mode and keys; call once at startup.
export function registerExplain(xp: ExplainPopup): void {
  editor.defineMode(EXPLAIN_MODE, [["Enter", "orchestrator_explain_close"]], true, true);
  registerHandler("orchestrator_explain_close", () => closeExplainPopup(xp));
}
