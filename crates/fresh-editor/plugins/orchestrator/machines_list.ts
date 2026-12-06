/// <reference path="../lib/fresh.d.ts" />

// The Machines list: the saved machines, opened from the Machine control
// or the palette, and how discovery reaches each one.

import { DISCOVER_ALL_KEY, type DiscoverTarget, type FormSeed } from "../lib/discovery.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, flexSpacer, label, labeledSection, list, row, spacer, styledRow } from "../lib/widgets.ts";
import { FORM_WIDTH_PCT, NOTE_STYLE, footerRule, isListEvent, withAccel } from "./form_widgets.ts";
import { type MachineDialog, openMachineDialog } from "./machine_dialog.ts";
import { type Machines, invalidateMachines, refreshSshHosts, loadMachines, machineKindTag, machineSummary, machineWorkspaceCount, sshTargetParts, unaddedSshHosts } from "./machines.ts";
import { type Sessions, allSessions, ownsWindow } from "./sessions.ts";
import { type AgentSession, type Machine } from "./types.ts";
import { agoText } from "./util.ts";

const editor = getEditor();

// The Machines list, while it is open. Make one with `createMachinesList`;
// only this module reads or changes its fields.
export interface MachinesList {
  machines: Machines;
  sessions: Sessions;
  machineDialog: MachineDialog;
  panel: FloatingWidgetPanel | null;
  cursor: { index: number } | null;
}

export function createMachinesList(machines: Machines, sessions: Sessions, machineDialog: MachineDialog): MachinesList {
  return {
    machines,
    sessions,
    machineDialog,
    panel: null,
    cursor: null,
  };
}

// --- Machines (§5.4) --------------------------------------------------------

const MACHINES_MODE = "orchestrator-machines";

interface MachinesRow {
  key: string;
  machine: Machine;
}

function machinesRows(ml: MachinesList): MachinesRow[] {
  const saved = loadMachines(ml.machines);
  return saved.map((m) => ({ key: m.id, machine: m }));
}

/** The transport that reaches `m`, or null when its record is too incomplete. */
function machineTransport(m: Machine): RemoteAgentTransport | null {
  if (m.kind === "kubernetes") {
    if (!m.namespace || !m.pod) return null;
    return {
      kind: "kubectl-exec",
      context: m.context || null,
      namespace: m.namespace,
      pod: m.pod,
      container: null,
      workspace: m.path || null,
    };
  }
  const { user, host, port } = sshTargetParts(m.target);
  if (!host) return null;
  return {
    kind: "ssh",
    user: user || null,
    host,
    port,
    identity_file: m.identity || null,
    remote_path: m.path || null,
    extra_args: m.options ? m.options.split(/\s+/).filter(Boolean) : [],
  };
}

/** The identity `m` attaches as, built like a session's `remote.detail` so a
 *  configured machine can be recognised among the open windows. */
function machineFacetKey(m: Machine): string {
  if (m.kind === "kubernetes") return `kubernetes:${m.namespace}/${m.pod}`;
  // The facet carries no port, so it is dropped here too.
  const { user, host } = sshTargetParts(m.target);
  return `ssh:${user ? `${user}@${host}` : host}`;
}

/** Machines with an open window first, then configured machines without one. */
export function scanTargets(ml: MachinesList): DiscoverTarget[] {
  const active = editor.activeWindow();
  const saved = loadMachines(ml.machines);
  const byMachine = new Map<string, DiscoverTarget>();
  for (const s of allSessions(ml.sessions)) {
    // Discovered worktrees and placeholders have no window to borrow.
    if (!ownsWindow(s.id) || s.pending) continue;
    const key = s.remote ? `${s.remote.kind}:${s.remote.detail}` : "local";
    const label = s.remote ? `${s.remote.detail} · ${s.remote.kind}` : editor.t("machine.local");
    const seen = byMachine.get(key);
    const seenWindow =
      seen && seen.spec && "kind" in seen.spec && seen.spec.kind === "window"
        ? (seen.spec.window ?? active)
        : null;
    // The active window wins, then the lowest id, so the choice is stable.
    if (!seen || s.id === active || (seenWindow !== active && s.id < seenWindow!)) {
      byMachine.set(key, {
        key,
        label,
        spec: { kind: "window", window: s.id },
        connects: false,
        reach: discoverReachOf(s.remote, saved),
      });
    }
  }
  // With no orchestrator session, the active window is still scannable.
  if (byMachine.size === 0) {
    byMachine.set("active", {
      key: "active",
      label: editor.getAuthorityLabel() || editor.t("machine.local"),
      spec: { kind: "window", window: active },
      connects: false,
      reach: { kind: "option", key: "local" },
    });
  }
  const targets = [...byMachine.values()].sort((a, b) => {
    const aHere = a.key === "local" || a.key === "active";
    const bHere = b.key === "local" || b.key === "active";
    if (aHere !== bHere) return aHere ? -1 : 1;
    return a.label.localeCompare(b.label);
  });
  for (const m of saved) {
    if (byMachine.has(machineFacetKey(m))) continue;
    // No window, so the scan dials it. Core builds that connection with
    // trust blocked, so it is read-only.
    const transport = machineTransport(m);
    targets.push({
      key: `machine:${m.id}`,
      label: m.name,
      spec: transport,
      connects: transport !== null,
      reach: { kind: "option", key: m.id },
    });
  }
  // "All machines" goes last because it is the expensive choice, and only
  // when there is more than one machine to scan.
  if (targets.filter((t) => t.spec !== null).length > 1) {
    targets.push({
      key: DISCOVER_ALL_KEY,
      label: editor.t("machine.all"),
      spec: null,
      connects: false,
      all: true,
    });
  }
  return targets;
}

/** Where the form opens for a window's machine: the saved machine matching
 *  its facet, else the window's own host or pod. Only a window with no
 *  remote is Local. */
function discoverReachOf(
  remote: AgentSession["remote"],
  saved: Machine[],
): FormSeed {
  if (!remote) return { kind: "option", key: "local" };
  const facet = `${remote.kind}:${remote.detail}`;
  const match = saved.find((m) => machineFacetKey(m) === facet);
  if (match) return { kind: "option", key: match.id };
  if (remote.kind === "kubernetes") {
    const slash = remote.detail.indexOf("/");
    return slash >= 0
      ? { kind: "kubernetes", namespace: remote.detail.slice(0, slash), pod: remote.detail.slice(slash + 1) }
      : { kind: "kubernetes", namespace: "", pod: remote.detail };
  }
  if (remote.kind === "ssh") return { kind: "ssh", target: remote.detail };
  // A devcontainer is located from the project path in the prefill.
  return { kind: "option", key: remote.kind === "devcontainer" ? "devcontainer" : "local" };
}

export function openMachinesDialog(ml: MachinesList): void {
  // Another `fresh` may have added, edited or removed a machine since this
  // session last read them. Re-read before the list goes on screen.
  invalidateMachines(ml.machines);
  void refreshSshHosts(ml.machines).then((changed) => {
    if (changed) renderMachinesDialog(ml);
  });
  const idx = ml.cursor?.index ?? 0;
  ml.cursor = { index: Math.max(0, Math.min(idx, machinesRows(ml).length - 1)) };
  ml.panel = new FloatingWidgetPanel();
  // The Projects dialog's frame and grid, so the two managers read alike.
  ml.panel.mount(buildMachinesSpec(ml), {
    widthPct: FORM_WIDTH_PCT,
    heightPct: 70,
    focusMarker: true,
    labelAlign: "right",
    title: editor.t("machine.list_title"),
    closable: true,
    mode: MACHINES_MODE,
  });
  editor.floatingPanelControl(ml.panel.id(), "fullscreen", 1);
  ml.panel.setFocusKey("machines");
  ml.panel.setSelectedIndex("machines", ml.cursor.index);
}

function closeMachinesDialog(ml: MachinesList): void {
  if (ml.panel) {
    ml.panel.unmount();
    ml.panel = null;
  }
  ml.cursor = null;
}

// The list's columns, sized to what they hold: the longest name and the
// longest address, each plus a gap.
interface MachinesCols {
  name: number;
  addr: number;
}

function machinesCols(rows: MachinesRow[]): MachinesCols {
  const w = (s: string): number => editor.stringWidth(s);
  return {
    name: Math.max(0, ...rows.map((r) => w(machineRowName(r)))) + 3,
    addr: Math.max(0, ...rows.map((r) => w(machineRowAddress(r)))) + 3,
  };
}

function machineRowName(r: MachinesRow): string {
  return r.machine.name;
}

function machineRowAddress(r: MachinesRow): string {
  return machineSummary(r.machine);
}

// `name  kind  address  state`: the state is the last test's answer, with
// the workspaces open on it.
function machinesRowEntry(ml: MachinesList, r: MachinesRow, cols: MachinesCols): TextPropertyEntry {
  const dim = { fg: "ui.menu_disabled_fg" };
  const pad = (s: string, n: number): string => s + " ".repeat(Math.max(0, n - editor.stringWidth(s)));
  const m = r.machine;
  const t = m.lastTest;
  const state: StyledSegment[] = [
    t === null
      ? { text: "—", style: dim }
      : t.ok
      ? { text: editor.t("machine.test_ok"), style: { fg: "ui.help_key_fg" } }
      : { text: `✗ ${agoText(t.at)}`, style: { fg: "diagnostic.error_fg" } },
  ];
  const n = machineWorkspaceCount(ml.machines, m);
  if (n > 0) state.push({ text: ` · ${editor.t("machine.workspaces", { n: String(n) })}`, style: dim });
  return styledRow([
    { text: pad(machineRowName(r), cols.name) },
    { text: pad(machineKindTag(m), 5), style: dim },
    { text: pad(machineRowAddress(r), cols.addr), style: dim },
    ...state,
  ]);
}

// The machines in a box, and one footer: add a machine, open the selected
// one, close. Local is not listed: there is nothing to set up about it, and
// every machine picker offers it first.
function buildMachinesSpec(ml: MachinesList): WidgetSpec {
  const st = ml.cursor!;
  const rows = machinesRows(ml);
  const sel = rows[st.index] ?? null;
  const cols = machinesCols(rows);
  return col(
    spacer(0),
    row(spacer(2), labeledSection({
      label: rows.length
        ? editor.t("machine.list_count", { count: String(rows.length) })
        : editor.t("machine.list_title"),
      child: list({
        items: rows.map((r) => machinesRowEntry(ml, r, cols)),
        itemKeys: rows.map((r) => r.key),
        selectedIndex: st.index,
        // Three rows even when empty, so the box reads as a list.
        visibleRows: Math.max(3, Math.min(8, rows.length)),
        key: "machines",
      }),
    })),
    ...machinesHint(ml),
    spacer(0),
    footerRule(),
    spacer(0),
    row(
      spacer(2),
      button(`+ ${editor.t("machine.add")}`, { key: "machines-add" }),
      spacer(3),
      // Opens the selected machine to edit. Inert with nothing selected.
      withAccel(
        button(editor.t("machine.btn_edit_more"), {
          key: "machines-open",
          disabled: !sel,
        }),
        "⏎",
      ),
      flexSpacer(),
      withAccel(button(editor.t("machine.btn_close"), { key: "machines-close" }), "Esc"),
      spacer(2),
    ),
    spacer(0),
  );
}

// Under the list, in the list's inner column: how many config hosts are
// waiting to be added, and how.
function machinesHint(ml: MachinesList): WidgetSpec[] {
  const n = unaddedSshHosts(ml.machines).length;
  if (n === 0) return [];
  return [label(`  ${editor.t("machine.hosts_not_added", { count: String(n) })}`, { style: NOTE_STYLE })];
}

export function renderMachinesDialog(ml: MachinesList): void {
  if (ml.panel && ml.cursor) {
    ml.panel.update(buildMachinesSpec(ml));
    ml.panel.setSelectedIndex("machines", ml.cursor.index);
  }
}

function machinesSelected(ml: MachinesList): MachinesRow | null {
  return ml.cursor ? machinesRows(ml)[ml.cursor.index] ?? null : null;
}

// Open the selected machine to edit it.
function openSelectedMachine(ml: MachinesList): void {
  const row = machinesSelected(ml);
  if (!row) return;
  closeMachinesDialogKeepDock(ml);
  openMachineDialog(ml.machineDialog, row.machine, () => openMachinesDialog(ml));
}

// Enter on the list or a button is the control's own; this is Enter with
// nothing focused, which opens the highlighted machine.
const MACHINES_MODE_BINDINGS: string[][] = [
  ["Enter", "orchestrator_machines_enter"],
];

function handleMachinesEvent(ml: MachinesList, e: WidgetEvt): void {
  const st = ml.cursor!;
  if (e.event_type === "cancel") {
    ml.panel = null;
    closeMachinesDialog(ml);
    return;
  }
  if (isListEvent(e as { event_type: string; widget_key?: string; payload?: unknown }, "machines")) {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const idx = typeof payload.index === "number" ? payload.index : -1;
    if (e.event_type === "select" && idx >= 0) {
      const changed = idx !== st.index;
      st.index = idx;
      // The open button's label follows the row.
      if (changed) renderMachinesDialog(ml);
    } else if (e.event_type === "activate") {
      if (idx >= 0) st.index = idx;
      openSelectedMachine(ml);
    }
    return;
  }
  if (e.event_type !== "activate") return;
  switch (e.widget_key) {
    case "machines-add":
      closeMachinesDialogKeepDock(ml);
      openMachineDialog(ml.machineDialog, null, () => openMachinesDialog(ml));
      return;
    case "machines-open":
      openSelectedMachine(ml);
      return;
    case "machines-close":
      closeMachinesDialog(ml);
      return;
  }
}

// Hand `e` to the Machines list if it is that panel's; false when it is not.
export function routeMachinesEvent(ml: MachinesList, e: WidgetEvt): boolean {
  if (!(ml.panel && ml.cursor && e.panel_id === ml.panel.id())) return false;
  handleMachinesEvent(ml, e);
  return true;
}

// Close the list on the way to a dialog that comes back to it: the dock
// stays blurred meanwhile.
function closeMachinesDialogKeepDock(ml: MachinesList): void {
  if (ml.panel) {
    ml.panel.unmount();
    ml.panel = null;
  }
}

// The Machines list's mode, keys and palette command handler; call once at
// startup.
export function registerMachinesList(ml: MachinesList): void {
  editor.defineMode(MACHINES_MODE, MACHINES_MODE_BINDINGS, true, true);
  registerHandler("orchestrator_machines_enter", () => {
    if (!ml.panel || !ml.cursor) return;
    const focus = ml.panel.focusKey();
    if (focus === "machines" || focus === "") openSelectedMachine(ml);
  });
  registerHandler("orchestrator_machines", () => {
    if (ml.panel) return;
    openMachinesDialog(ml);
  });
}
