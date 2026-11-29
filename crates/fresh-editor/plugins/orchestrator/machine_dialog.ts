/// <reference path="../lib/fresh.d.ts" />

// The Add / Edit Machine dialog: an SSH host or a Kubernetes pod, with the
// Test that checks it can be reached.

import { PathPicker } from "../lib/pickers.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, endRow, flexSpacer, label, radio, row, spacer } from "../lib/widgets.ts";
import { FORM_LABEL_W, NOTE_STYLE, WARN_STYLE, applyTextChange, field, fieldColumnRow, fieldOf, footerRule, formLabel, splitLabel, withAccel } from "./form_widgets.ts";
import { machineById, newMachineId, removeMachine, sshTargetParts, testMachine, unaddedSshHosts, upsertMachine } from "./machines.ts";
import { browseSource } from "./repositories.ts";
import { type SshConfigHost, parseSshTarget, sshConfigHosts, sshResolvedTarget } from "./ssh.ts";
import { type Field, type Machine, type MachineKind, type MachineTest } from "./types.ts";
import { agoText, parentDir, tildePath } from "./util.ts";

const editor = getEditor();

// --- Add / Edit Machine (§5.3) ----------------------------------------------

export interface MachineDialogState {
  id: string | null;
  kind: MachineKind;
  // The hosts `~/.ssh/config` names: a Host that is one of them shows what
  // it resolves to.
  hosts: SshConfigHost[];
  // The last test before this form opened; a test run here replaces it.
  lastTest: MachineTest | null;
  // Remove… was pressed and waits for a yes.
  confirmRemove: boolean;
  // What the machine reached when the form opened (host or pod): while it
  // stays, the machine keeps its name.
  origReach: string;
  // Identity file: typed, or picked with Browse… beside it — the shared path
  // picker, on this computer (ssh reads the key locally), picking a file.
  identityPicker: PathPicker;
  name: Field;
  target: Field;
  identity: Field;
  options: Field;
  context: Field;
  namespace: Field;
  pod: Field;
  path: Field;
  test: { state: "idle" | "running" | "ok" | "fail"; summary: string; detail: string };
  // Which test's answer is still wanted: an edit after a test started makes
  // its result stale.
  testToken: number;
  error: string;
  returnTo: MachineDialogReturn;
  // The machine Save wrote, for a dialog that goes back to a picker.
  savedKey?: string;
  // Where a `"discover"` return goes: the Import sessions dialog, handed the
  // machine saved (null after a cancel).
  onDone?: (savedKey: string | null) => void;
}

// Where the Add / Edit Machine dialog goes when it closes: the list or picker
// that opened it.
export type MachineDialogReturn = "machines" | "form" | "repos" | "discover" | null;

export const MACHINE_DIALOG_MODE = "orchestrator-machine-dialog";

let machineDialog: MachineDialogState | null = null;

let machinePanel: FloatingWidgetPanel | null = null;

export const MACHINE_DIALOG_WIDTH_PCT = 60;

/** Open Add Machine (`existing` null) or Edit Machine. `template` seeds it
 *  from a machine known only by its address, such as the host of an open
 *  window. */
export function openMachineDialog(
  existing: Machine | null,
  returnTo: MachineDialogReturn,
  template?: Partial<Machine>,
  onDone?: (savedKey: string | null) => void,
): void {
  const m = existing ?? (template ? { ...blankMachine(), ...template } : null);
  const d: MachineDialogState = {
    id: existing?.id ?? null,
    kind: m?.kind ?? "ssh",
    hosts: sshConfigHosts(),
    lastTest: existing?.lastTest ?? null,
    confirmRemove: false,
    name: fieldOf(m?.name ?? ""),
    origReach: m ? (m.kind === "ssh" ? (sshTargetParts(m.target).host || m.target) : m.pod) : "",
    identityPicker: new PathPicker({
      source: browseSource,
      key: "machine-identity",
      browseKey: "machine-identity-browse",
      listKey: "machine-browse-list",
      label: splitLabel("form.ssh_identity_label").label,
      labelWidth: FORM_LABEL_W,
      value: () => d.identity,
      // From the typed file's folder, or `~/.ssh`.
      start: (typed) => ({ machineKey: "local", dir: typed ? parentDir(typed) : "~/.ssh", files: true }),
      onPick: (path) => {
        d.identity = fieldOf(tildePath(path));
      },
      // What sits beside the keys in `~/.ssh` but is not one: the public
      // halves, and ssh's own files. Listed, but dimmed.
      dim: (name) => name.endsWith(".pub") || SSH_DIR_NON_KEYS.has(name),
      hint: (value) => (value.endsWith(".pub") ? editor.t("machine.identity_pub_hint") : null),
      render: () => {
        if (machineDialog === d) renderMachineDialog();
      },
      panel: () => (machineDialog === d ? machinePanel : null),
    }),
    target: fieldOf(m?.target ?? ""),
    identity: fieldOf(m?.identity ?? ""),
    options: fieldOf(m?.options ?? ""),
    context: fieldOf(m?.context ?? ""),
    namespace: fieldOf(m?.namespace ?? ""),
    pod: fieldOf(m?.pod ?? ""),
    path: fieldOf(m?.path ?? ""),
    test: { state: "idle", summary: "", detail: "" },
    testToken: 0,
    error: "",
    returnTo,
    onDone,
  };
  machineDialog = d;
  machinePanel = new FloatingWidgetPanel();
  machinePanel.mount(buildMachineDialogSpec(), {
    widthPct: MACHINE_DIALOG_WIDTH_PCT,
    heightPct: 70,
    focusMarker: true,
    labelAlign: "right",
    title: existing
      ? editor.t("machine.form_title", { name: existing.name })
      : editor.t("machine.add_title"),
    closable: true,
    mode: MACHINE_DIALOG_MODE,
  });
  editor.floatingPanelControl(machinePanel.id(), "fullscreen", 1);
  // Straight to what the machine reaches. For a new ssh machine the Host
  // field is a combo box of the config hosts, closed until asked: typing,
  // ↓ / Alt+↓, or its arrow opens it (`completion_request`) — a list that
  // opened on focus would cover the fields under it as the form is walked.
  const first = machineDialog.kind === "ssh" ? "machine-target" : "machine-context";
  machinePanel.setFocusKey(first);
}

/** Files `~/.ssh` holds that are not a private key. */
export const SSH_DIR_NON_KEYS = new Set(["known_hosts", "known_hosts.old", "config", "authorized_keys", "environment"]);

export function blankMachine(): Machine {
  return {
    id: "",
    name: "",
    kind: "ssh",
    target: "",
    identity: "",
    options: "",
    context: "",
    namespace: "",
    pod: "",
    path: "",
    lastTest: null,
  };
}

export function closeMachineDialog(reopen: boolean): void {
  const returnTo = machineDialog?.returnTo ?? null;
  const savedKey = machineDialog?.savedKey ?? null;
  const onDone = machineDialog?.onDone;
  if (machinePanel) {
    machinePanel.unmount();
    machinePanel = null;
  }
  machineDialog = null;
  if (reopen) machineDialogHost.afterClose(returnTo, savedKey, onDone);
}

// Where the dialog goes back to once it closes, which `orchestrator.ts`
// fills in: the Machines list, the Projects dialog, the discovery flow, or
// the New Workspace form. `savedKey` is the machine saved, or null after a
// cancel.
export const machineDialogHost = {
  afterClose: (
    _returnTo: MachineDialogReturn | null,
    _savedKey: string | null,
    _onDone: ((savedKey: string | null) => void) | undefined,
  ): void => {},
};

// A machine is named by what it reaches: the ssh host (a config alias as
// written, else the host of `user@host:port`), or the pod. An existing
// machine keeps the name it has while that stays the same.
export function machineDialogName(d: MachineDialogState): string {
  const reach = d.kind === "ssh"
    ? (sshTargetParts(d.target.value.trim()).host || d.target.value.trim())
    : d.pod.value.trim();
  if (d.id !== null && d.name.value.trim() && reach === d.origReach) return d.name.value.trim();
  return reach;
}

export function machineFromDialog(d: MachineDialogState): Machine {
  return {
    id: d.id ?? newMachineId(),
    name: machineDialogName(d),
    kind: d.kind,
    target: d.target.value.trim(),
    identity: d.identity.value.trim(),
    options: d.options.value.trim(),
    context: d.context.value.trim(),
    namespace: d.namespace.value.trim(),
    pod: d.pod.value.trim(),
    path: d.path.value.trim(),
    lastTest: d.test.state === "ok" || d.test.state === "fail"
      ? { ok: d.test.state === "ok", at: Date.now(), summary: d.test.summary }
      : d.lastTest,
  };
}

// One machine, as a plain form: right-aligned labels, the editable fields,
// what is known about it (what a config name resolves to, the last test)
// in the same column without brackets, and the buttons in one footer.
export function buildMachineDialogSpec(): WidgetSpec {
  const d = machineDialog!;
  const isNew = d.id === null;
  const children: WidgetSpec[] = [spacer(0)];
  // Only a new machine picks its kind; an existing one is what it is.
  if (isNew) {
    children.push(
      radio([editor.t("backend.ssh"), editor.t("backend.kubernetes")], {
        selectedIndex: d.kind === "ssh" ? 0 : 1,
        label: editor.t("machine.kind"),
        labelWidth: FORM_LABEL_W,
        key: "machine-kind",
      }),
      spacer(0),
    );
  }
  if (d.kind === "ssh") {
    children.push(
      ...field(formLabel("machine.host"), d.target, {
        key: "machine-target",
        // A new SSH machine's Host offers the `~/.ssh/config` hosts not yet
        // added (`suggestMachineHosts`): say so with the combo arrow.
        combo: d.id === null && unaddedSshHosts().length > 0,
      }),
    );
    const h = d.hosts.find((x) => x.alias === d.target.value.trim());
    if (h) children.push(machineFact("machine.resolves_to", [{ text: sshResolvedTarget(h) }]));
    // The key file: typed, or picked with the shared browser beside it. The
    // field fills what the row leaves beside the button — the host sizes it
    // from the width it is laid out at.
    children.push(
      ...d.identityPicker.rows(),
      ...field(splitLabel("form.ssh_options_label").label, d.options, { key: "machine-options" }),
    );
  } else {
    children.push(
      ...field(splitLabel("form.k8s_context_label").label, d.context, { key: "machine-context" }),
      ...field(formLabel("form.k8s_namespace_label"), d.namespace, { key: "machine-namespace" }),
      ...field(formLabel("form.k8s_pod_label"), d.pod, {
        key: "machine-pod",
        note: editor.t("machine.pod_note"),
      }),
    );
  }
  children.push(
    ...field(editor.t("machine.path"), d.path, { key: "machine-path" }),
    machineFact("machine.last_test", machineTestSegments(d)),
    fieldColumnRow(withAccel(button(editor.t("machine.btn_test"), { key: "machine-test" }), "^T")),
  );
  if (d.test.state === "fail" && d.test.detail) {
    children.push(label(d.test.detail, { labelWidth: FORM_LABEL_W, style: NOTE_STYLE, wrap: true }));
  }
  if (d.error) {
    children.push(label(`✗ ${d.error}`, {
      labelWidth: FORM_LABEL_W,
      style: { fg: "diagnostic.error_fg", bold: true },
    }));
  }
  children.push(spacer(0), footerRule(), spacer(0));
  if (d.confirmRemove) {
    children.push(
      label(`  ⚠ ${editor.t("machine.remove_confirm", { name: d.name.value.trim() })}`, {
        style: WARN_STYLE,
        wrap: true,
      }),
      endRow(
        button(editor.t("form.btn_cancel_short"), { key: "machine-remove-no" }),
        spacer(3),
        button(editor.t("machine.btn_remove"), { intent: "danger", key: "machine-remove-yes" }),
        spacer(2),
      ),
    );
    return col(...children);
  }
  const save = button(editor.t("machine.btn_save"), {
    intent: "primary",
    key: "machine-save",
  });
  // Remove on the left, away from Save; Cancel and Save on the right.
  children.push(row(
    spacer(2),
    ...(isNew ? [] : [button(editor.t("machine.btn_remove_more"), { intent: "danger", key: "machine-remove" })]),
    flexSpacer(),
    withAccel(button(editor.t("form.btn_cancel_short"), { key: "machine-cancel" }), "Esc"),
    spacer(3),
    withAccel(save, "^⏎"),
    spacer(2),
  ));
  return col(...children);
}

// A read-only row in the form's label column: `Label: value`, no brackets.
// The value is one column in, where a field's text starts after its `[`.
export function machineFact(key: string, value: StyledSegment[]): WidgetSpec {
  return label([{ text: `${formLabel(key).padStart(FORM_LABEL_W)}:  ` }, ...value]);
}

// The last test: one running now, the answer it gave, or the one before.
export function machineTestSegments(d: MachineDialogState): StyledSegment[] {
  if (d.test.state === "running") {
    return [{ text: editor.t("machine.testing"), style: NOTE_STYLE }];
  }
  if (d.test.state === "ok") return [{ text: `✓ ${editor.t("machine.connected")} · ${d.test.summary}`, style: { fg: "ui.help_key_fg" } }];
  if (d.test.state === "fail") return [{ text: `✗ ${d.test.summary}`, style: { fg: "diagnostic.error_fg" } }];
  const t = d.lastTest;
  if (!t) return [{ text: editor.t("machine.never_tested"), style: NOTE_STYLE }];
  const when = agoText(t.at);
  return t.ok
    ? [{ text: `✓ ${editor.t("machine.connected")} · ${t.summary} · ${when}`, style: { fg: "ui.help_key_fg" } }]
    : [{ text: `✗ ${t.summary} · ${when}`, style: { fg: "diagnostic.error_fg" } }];
}

export function renderMachineDialog(): void {
  if (machinePanel && machineDialog) machinePanel.update(buildMachineDialogSpec());
}

export function runMachineTest(): void {
  const d = machineDialog;
  if (!d) return;
  d.error = "";
  d.test = { state: "running", summary: "", detail: "" };
  const token = ++d.testToken;
  renderMachineDialog();
  void testMachine(machineFromDialog(d)).then((r) => {
    if (machineDialog !== d || d.testToken !== token) return;
    d.test = { state: r.ok ? "ok" : "fail", summary: r.summary, detail: r.detail };
    renderMachineDialog();
  });
}

export function saveMachineDialog(): void {
  const d = machineDialog;
  if (!d) return;
  const m = machineFromDialog(d);
  d.error = m.kind === "ssh" && !parseSshTarget(m.target).dest
    ? editor.t("machine.err_target")
    : m.kind === "kubernetes" && (!m.namespace || !m.pod)
    ? editor.t("machine.err_ns_pod")
    : "";
  if (d.error) {
    renderMachineDialog();
    return;
  }
  // An existing machine keeps its last test when this session did not run one.
  if (!m.lastTest && d.id) m.lastTest = machineById(d.id)?.lastTest ?? null;
  upsertMachine(m);
  d.savedKey = m.id;
  closeMachineDialog(true);
}

export const MACHINE_DIALOG_MODE_BINDINGS: string[][] = [
  ["Enter", "orchestrator_machine_enter"],
  ["C-Enter", "orchestrator_machine_save", "shortcut"],
  ["C-t", "orchestrator_machine_test"],
  // In the identity file's browser: Esc closes it (not the dialog), ⌫ goes
  // up a folder — what its hint says.
  ["Escape", "orchestrator_machine_browse_close", "on:machine-browse-list"],
  ["Backspace", "orchestrator_machine_browse_up", "on:machine-browse-list"],
];

editor.defineMode(MACHINE_DIALOG_MODE, MACHINE_DIALOG_MODE_BINDINGS, true, true);

registerHandler("orchestrator_machine_browse_close", () => {
  machineDialog?.identityPicker.close();
});

registerHandler("orchestrator_machine_browse_up", () => {
  if (machineDialog && machinePanel) machineDialog.identityPicker.up(machinePanel.focusKey());
});

// Enter that no control used: a text field's — including the Host field's
// after its suggestion list, not stepped into, closed itself. It saves.
// Buttons, the file browser's list and a highlighted suggestion answer
// their own Enter before this binding is asked.
registerHandler("orchestrator_machine_enter", () => {
  if (!machineDialog || !machinePanel) return;
  if (machinePanel.focusKey() === "machine-kind") return;
  if (machineDialog.confirmRemove) return;
  saveMachineDialog();
});

registerHandler("orchestrator_machine_save", () => saveMachineDialog());

registerHandler("orchestrator_machine_test", () => runMachineTest());

export function askRemoveMachine(ask: boolean): void {
  const d = machineDialog;
  if (!d || d.id === null) return;
  d.confirmRemove = ask;
  renderMachineDialog();
  machinePanel?.setFocusKey(ask ? "machine-remove-no" : "machine-remove");
}

// Forget the machine and go back to the list; nothing on the machine changes.
export function removeMachineFromDialog(): void {
  const d = machineDialog;
  if (!d || d.id === null) return;
  removeMachine(d.id);
  closeMachineDialog(true);
}

// The Host field offers the `~/.ssh/config` hosts not yet added as machines,
// narrowed by what is typed — the way the Machines dialog's hint says to add
// one. Nothing is offered once the field names a host exactly.
export function suggestMachineHosts(): void {
  const d = machineDialog;
  if (!d || !machinePanel || d.kind !== "ssh" || d.id !== null) return;
  const typed = d.target.value.trim().toLowerCase();
  const items = unaddedSshHosts()
    .map((h) => h.alias)
    .filter((a) => a.toLowerCase().includes(typed) && a.toLowerCase() !== typed);
  setMachineHostSuggestions(items);
}

export function setMachineHostSuggestions(items: string[]): void {
  machinePanel?.setCompletions("machine-target", items);
}

export function handleMachineDialogEvent(e: WidgetEvt): void {
  const d = machineDialog!;
  if (e.event_type === "cancel") {
    // Esc / the native `[×]`: the host unmounted the panel already.
    machinePanel = null;
    closeMachineDialog(true);
    return;
  }
  if (e.event_type === "focus") {
    // Focus alone does not open the Host list; leaving Host closes it.
    if (e.widget_key !== "machine-target") setMachineHostSuggestions([]);
    // Leaving the identity file's browser closes it.
    d.identityPicker.focusMoved(e.widget_key ?? "");
    return;
  }
  if (e.event_type === "completion_request" && e.widget_key === "machine-target") {
    // ↓ / Alt+↓ or the arrow on a closed Host list.
    suggestMachineHosts();
    return;
  }
  if (e.event_type === "completion_accept" && e.widget_key === "machine-target") {
    // The host put the host name in the field and reported the `change`;
    // an accepted name needs no more suggestions.
    setMachineHostSuggestions([]);
    return;
  }
  if (d.identityPicker.handle(e)) return;
  if (e.event_type === "change" && e.widget_key === "machine-kind") {
    const idx = ((e.payload ?? {}) as Record<string, unknown>).index;
    if (typeof idx === "number") {
      d.kind = idx === 0 ? "ssh" : "kubernetes";
      d.test = { state: "idle", summary: "", detail: "" };
      d.error = "";
      renderMachineDialog();
    }
    return;
  }
  if (e.event_type === "change") {
    const slots: Record<string, Field> = {
      "machine-target": d.target,
      "machine-identity": d.identity,
      "machine-options": d.options,
      "machine-context": d.context,
      "machine-namespace": d.namespace,
      "machine-pod": d.pod,
      "machine-path": d.path,
    };
    const slot = e.widget_key ? slots[e.widget_key] : undefined;
    if (slot) {
      applyTextChange(slot, e.payload);
      // Host decides whether a "Resolves to" row shows.
      if (slot === d.target) {
        suggestMachineHosts();
        renderMachineDialog();
      }
      // An edit outdates the test's answer and any validation error.
      if (d.test.state !== "idle" || d.error) {
        d.test = { state: "idle", summary: "", detail: "" };
        d.error = "";
        d.testToken++;
        renderMachineDialog();
      }
    }
    return;
  }
  if (e.event_type === "activate") {
    if (e.widget_key === "machine-save") saveMachineDialog();
    else if (e.widget_key === "machine-test") runMachineTest();
    else if (e.widget_key === "machine-cancel") closeMachineDialog(true);
    else if (e.widget_key === "machine-remove") askRemoveMachine(true);
    else if (e.widget_key === "machine-remove-no") askRemoveMachine(false);
    else if (e.widget_key === "machine-remove-yes") removeMachineFromDialog();
  }
}

// Hand `e` to the Add / Edit Machine dialog if it is that panel's; false when it is not.
export function routeMachineDialogEvent(e: WidgetEvt): boolean {
  if (!(machinePanel && machineDialog && e.panel_id === machinePanel.id())) return false;
  handleMachineDialogEvent(e);
  return true;
}
