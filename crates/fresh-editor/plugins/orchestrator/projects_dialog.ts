/// <reference path="../lib/fresh.d.ts" />

// The Projects dialog (add, manage and clone projects) and the question
// the form asks when a project has no clone on the chosen machine: where
// is it, or where should it be cloned. Design: §4.11–§4.17 of
// docs/internal/orchestrator-sessions.md.

import { PathPicker, machinePicker } from "../lib/pickers.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, endRow, label, labeledSection, list, radio, row, spacer } from "../lib/widgets.ts";
import { FORM_HEIGHT_PCT, FORM_LABEL_W, FORM_WIDTH_PCT, NOTE_STYLE, SECTION_STYLE, WARN_STYLE, actionButton, applyTextChange, field, fieldColumnRow, fieldOf, footerRule, formLabel, formToggle, gap, isListEvent, sectionHeader } from "./form_widgets.ts";
import { pathIsInsideGitWorkTree } from "./git.ts";
import { openMachineDialog } from "./machine_dialog.ts";
import { invalidateMachines } from "./machines.ts";
import { DEFAULT_CLONE_NEW_TO, type ProjectAdd, addProject, browseSource, checkClonePath, cloneBase, cloneMachineKeys, cloneTarget, invalidateRepositories, loadRepositories, machineKeyLabel, placeParent, remoteIdentity, removeRepository, repoById, repoNameFromRemote, repoRemoteLabel, setCloneBase, startClone, upsertRepository } from "./repositories.ts";
import { type CloneJob, type ClonePathCheck, type Field, type Repository } from "./types.ts";
import { expandHome, lastErrorLine, parentDir, samePath, tildePath } from "./util.ts";

const editor = getEditor();

// A clone whose dialog closed while it ran reports in the status bar instead.
// On success `record` saves what the clone was for and returns the project's
// name for the message, or null when it already reported a problem; then
// `landed` redraws what may be showing the project now.
export function finishDetachedClone(
  res: SpawnResult,
  path: string,
  machineKey: string,
  record: () => string | null,
  landed: () => void,
): void {
  if (res.exit_code !== 0) {
    const reason = lastErrorLine(res) || String(res.exit_code);
    editor.setStatus(editor.t("status.prefix", { msg: editor.t("form.clone_failed", { reason }) }));
    return;
  }
  const name = record();
  if (name === null) return;
  editor.setStatus(editor.t("repo.cloned_in_background", { name, path, machine: machineKeyLabel(machineKey) }));
  landed();
}

// What the Projects dialog may do with the New Workspace form. Whoever opens
// the dialog hands it in, and the dialog keeps it for as long as it is open.
export interface FormLink {
  // Open the form on a project and machine (`⏎ New workspace here`).
  openOn(repoId: string, machineKey: string): void;
  // Redraw the form if one is open: a clone it shows may have finished.
  redraw(): void;
  // Only when the dialog was opened from the form, which was set aside and
  // waits for it to close.
  setAside?: {
    // Point that form at a project (and machine, when given). False when
    // the form is gone.
    point(repoId: string, machineKey: string | null): boolean;
    // Bring it back.
    resume(): void;
  };
}

// The question itself.
export interface PlaceAsk {
  repoId: string;
  machineKey: string;
  how: "clone" | "existing";
  clonePath: Field;
  // The clone's parent becomes this machine's clone folder.
  rememberBase: boolean;
  folder: Field;
  check: ClonePathCheck | null;
  checking: boolean;
  token: number;
  // The Folder field, Browse… and its browser.
  browse: PathPicker;
  cloning: { path: string; job: CloneJob } | null;
  // The dialog let go of this question while its clone ran: the clone still
  // finishes and is recorded, but reports in the status bar.
  detached: boolean;
  error: string;
}

// What the question sits in: the launch form, or the Projects dialog.
export interface PlaceHost {
  panel(): FloatingWidgetPanel | null;
  render(): void;
  // The answer was saved (true), or the question was dropped (false).
  done(saved: boolean): void;
  // A clone the question started finished after the question closed: redraw
  // whatever may be showing the project now.
  landed(): void;
}

export function newPlaceAsk(r: Repository, machineKey: string, how: "clone" | "existing" | undefined, host: PlaceHost): PlaceAsk {
  const a: PlaceAsk = {
    repoId: r.id,
    machineKey,
    how: how ?? (r.remote ? "clone" : "existing"),
    clonePath: fieldOf(cloneTarget(r, machineKey)),
    rememberBase: false,
    folder: fieldOf(r.clones[machineKey] ?? ""),
    check: null,
    checking: false,
    token: 0,
    browse: new PathPicker({
      source: browseSource,
      key: "place_folder",
      browseKey: "place_browse",
      listKey: "place_browse_list",
      label: formLabel("repo.folder"),
      labelWidth: FORM_LABEL_W,
      fieldWidth: 44,
      value: () => a.folder,
      start: (typed) => ({
        machineKey: a.machineKey,
        dir: typed ? parentDir(typed) : "~",
        picksAny: repoById(a.repoId)?.kind === "folder",
      }),
      onPick: (path) => {
        a.folder = fieldOf(path);
        void placeRecheck(a, host);
      },
      render: () => host.render(),
      panel: () => host.panel(),
    }),
    cloning: null,
    detached: false,
    error: "",
  };
  return a;
}

// The rows of the question, without its buttons (the host places those).
export function placeAskRows(a: PlaceAsk): WidgetSpec[] {
  const r = repoById(a.repoId);
  if (!r) return [];
  const machine = machineKeyLabel(a.machineKey);
  const note = (t: string, style: Partial<OverlayOptions> = NOTE_STYLE): WidgetSpec =>
    label(t, { labelWidth: FORM_LABEL_W, style, wrap: true });
  if (a.cloning) {
    return [note(editor.t("form.cloning", { remote: remoteIdentity(r.remote), where: `${machine} : ${a.cloning.path}` }))];
  }
  const out: WidgetSpec[] = [];
  if (r.remote) {
    out.push(radio([editor.t("place.clone_it"), editor.t("place.already_there")], {
      selectedIndex: a.how === "clone" ? 0 : 1,
      label: editor.t("place.how"),
      labelWidth: FORM_LABEL_W,
      key: "place_how",
    }));
  }
  if (a.how === "clone") {
    out.push(
      ...field(formLabel("place.clone_into"), a.clonePath, { key: "place_clone_path" }),
      note(`${r.remote}  →  ${machine}`),
    );
    const parent = placeParent(a.clonePath.value);
    if (parent && parent !== cloneBase(a.machineKey)) {
      out.push(formToggle(a.rememberBase, editor.t("place.remember_base", { base: parent, machine }), "place_remember_base"));
    }
  } else {
    out.push(...a.browse.rows());
    out.push(...placeCheckRows(a, r, note));
  }
  if (a.error) out.push(note(`✗ ${a.error}`, { fg: "diagnostic.error_fg" }));
  return out;
}

export function placeCheckRows(
  a: PlaceAsk,
  r: Repository,
  note: (t: string, s?: Partial<OverlayOptions>) => WidgetSpec,
): WidgetSpec[] {
  const machine = machineKeyLabel(a.machineKey);
  const bad = { fg: "diagnostic.error_fg" };
  const good = { fg: "diagnostic.info_fg" };
  if (a.checking) return [note(editor.t("repo.checking"))];
  const c = a.check;
  if (!c || c.state === "empty") return [];
  const st = { branch: c.branch || "HEAD", state: c.dirty ? editor.t("repo.dirty") : editor.t("repo.clean") };
  switch (c.state) {
    case "ok":
      return [note(`✓ ${editor.t(r.remote ? "repo.path_ok" : "repo.path_ok_local", st)}`, good)];
    case "not_git":
      return r.kind === "folder"
        ? [note(`✓ ${editor.t("repo.plain_folder_found")}`, good)]
        : [note(`✗ ${editor.t("repo.path_not_git")}`, bad)];
    case "wrong_remote":
      return [note(`✗ ${editor.t("repo.path_wrong_remote", { origin: c.origin ? remoteIdentity(c.origin) : editor.t("repo.no_origin") })}`, bad)];
    case "missing":
      return [note(`✗ ${editor.t("repo.path_missing", { machine })}`, bad)];
    case "unreachable":
      return [note(`✗ ${editor.t("repo.path_unreachable", { machine, reason: c.error })}`, bad)];
  }
  return [];
}

// Whether the primary button can go.
export function placeReady(a: PlaceAsk): boolean {
  if (a.cloning || a.checking) return false;
  if (a.how === "clone") return !!a.clonePath.value.trim();
  const r = repoById(a.repoId);
  const c = a.check?.state;
  return !!a.folder.value.trim() && (c === "ok" || (c === "not_git" && r?.kind === "folder"));
}

export function placeGoLabel(a: PlaceAsk, thenLaunch: boolean): string {
  if (a.how === "clone") return editor.t(thenLaunch ? "form.btn_clone_launch" : "repo.btn_clone");
  return editor.t(thenLaunch ? "place.use_and_launch" : "place.use_folder");
}

export async function placeRecheck(a: PlaceAsk, host: PlaceHost): Promise<void> {
  const r = repoById(a.repoId);
  const p = a.folder.value.trim();
  const token = ++a.token;
  if (!r || !p) {
    a.check = null;
    a.checking = false;
    host.render();
    return;
  }
  a.checking = true;
  host.render();
  const c = await checkClonePath(a.machineKey, p, r.remote);
  if (a.token !== token) return;
  a.check = c;
  a.checking = false;
  // A folder inside the clone is the clone.
  if (c.state === "ok" && c.top && !samePath(a.machineKey, p, c.top)) {
    a.folder = fieldOf(a.machineKey === "local" ? tildePath(c.top) : c.top);
    host.panel()?.setValue("place_folder", a.folder.value, a.folder.cursor);
  }
  host.render();
}

let placeTimer = 0;

export function schedulePlaceRecheck(a: PlaceAsk, host: PlaceHost): void {
  const token = ++a.token;
  const mine = ++placeTimer;
  void editor.delay(350).then(() => {
    if (a.token !== token || mine !== placeTimer) return;
    void placeRecheck(a, host);
  });
}

// Save the answer: clone first when that is the answer.
export async function placeGo(a: PlaceAsk, host: PlaceHost): Promise<void> {
  const r = repoById(a.repoId);
  if (!r || !placeReady(a)) return;
  if (a.how === "existing") {
    r.clones[a.machineKey] = a.folder.value.trim();
    upsertRepository(r);
    host.done(true);
    return;
  }
  const path = a.clonePath.value.trim();
  // What this machine's clone was when the clone started (Change… replaces it).
  const before = r.clones[a.machineKey];
  if (a.rememberBase) setCloneBase(a.machineKey, placeParent(path));
  const job = startClone(a.machineKey, r.remote, path);
  if (!job) {
    a.error = editor.t("repo.err_no_ssh");
    host.render();
    return;
  }
  a.cloning = { path, job };
  a.error = "";
  host.render();
  host.panel()?.setFocusKey("place_cancel");
  const res = await job.done;
  if (job.cancelled) return;
  a.cloning = null;
  // The project gets its clone on this machine whether or not the question
  // is still on screen; only a question still on screen goes on from here.
  // Recorded on the project as it is now, not as it was when the clone
  // started: a project removed meanwhile is not brought back, and a clone
  // recorded for this machine meanwhile (somewhere else) is not replaced.
  const record = (): string | null => {
    const now = repoById(r.id);
    if (!now) return r.name;
    const known = now.clones[a.machineKey];
    if (known && known !== before && !samePath(a.machineKey, known, path)) {
      editor.setStatus(editor.t("status.prefix", {
        msg: editor.t("repo.err_remote_taken", { name: now.name, path: known, machine: machineKeyLabel(a.machineKey) }),
      }));
      return null;
    }
    now.clones[a.machineKey] = path;
    upsertRepository(now);
    return now.name;
  };
  if (a.detached) {
    finishDetachedClone(res, path, a.machineKey, record, () => host.landed());
    return;
  }
  if (res.exit_code !== 0) {
    a.error = editor.t("form.clone_failed", { reason: lastErrorLine(res) || String(res.exit_code) });
    host.render();
    return;
  }
  if (record() === null) {
    host.render();
    return;
  }
  host.done(true);
}

export async function placeCancel(a: PlaceAsk, host: PlaceHost): Promise<void> {
  const c = a.cloning;
  a.cloning = null;
  if (c) await c.job.cancel();
  host.done(false);
}

// Let go of a place question, as a dialog does when it closes or moves on.
// A clone it started is not stopped: it finishes in the background and the
// project still gets its clone (see `placeGo`). Only Cancel stops a clone.
export function detachPlace(a: PlaceAsk | null | undefined): void {
  if (a?.cloning) a.detached = true;
}

// Esc, or the dialog's Done: drop the question, like closing it. A clone it
// started carries on in the background; the Cancel button is what stops one.
export function dropPlace(a: PlaceAsk, host: PlaceHost): void {
  detachPlace(a);
  host.done(false);
}

// A widget event for the question; true when it was one.
export function handlePlaceEvent(a: PlaceAsk, host: PlaceHost, e: WidgetEvt): boolean {
  const key = e.widget_key ?? "";
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  if (a.browse.handle(e)) return true;
  if (!key.startsWith("place_")) return false;
  if (e.event_type === "change" && key === "place_how") {
    a.how = payload.index === 1 ? "existing" : "clone";
    a.error = "";
    host.render();
    if (a.how === "existing" && a.folder.value.trim()) void placeRecheck(a, host);
    return true;
  }
  if (e.event_type === "toggle" && key === "place_remember_base") {
    a.rememberBase = typeof payload.checked === "boolean" ? payload.checked : !a.rememberBase;
    host.render();
    return true;
  }
  if (e.event_type === "change" && (key === "place_clone_path" || key === "place_folder")) {
    const slot = key === "place_clone_path" ? a.clonePath : a.folder;
    const before = slot.value;
    applyTextChange(slot, e.payload);
    if (slot.value === before) return true;
    a.error = "";
    if (key === "place_folder") schedulePlaceRecheck(a, host);
    host.render();
    return true;
  }
  if (e.event_type !== "activate") return true;
  if (key === "place_go") {
    void placeGo(a, host);
  } else if (key === "place_cancel") {
    void placeCancel(a, host);
  }
  return true;
}

export interface RepoDialogState {
  // The New Workspace form, as this dialog may use it.
  form: FormLink;
  // "add": the Add Repository shape; "manage": the list and one repository.
  mode: "manage" | "add";
  repoId: string | null;
  // Add Repository's source fields.
  url: Field;
  name: Field;
  urlCheck: { state: "idle" | "running" | "ok" | "fail"; text: string };
  // Add Project's switch: clone (or point at a clone of) a git URL, or add a
  // folder that is already on a machine.
  addFrom: "url" | "folder";
  // Whether the user has typed these themselves; until then they follow the
  // URL / the folder.
  nameTouched: boolean;
  pathTouched: boolean;
  // A folder's git clone with no origin: the remote typed for it, once
  // `Set a remote URL…` asked for one.
  setRemote: Field | null;
  // `Clone and add`: save once the clone lands.
  saveAfterClone: boolean;
  urlToken: number;
  cloneNewTo: Field;
  // MAIN CLONE: the machine being looked at and its path.
  machineKey: string;
  path: Field;
  check: ClonePathCheck | null;
  checking: boolean;
  checkToken: number;
  cloning: { job: CloneJob } | null;
  // The Path field, Browse… and its browser.
  browse: PathPicker;
  // Adding a folder that is a clone: whether its `origin` becomes the
  // project's remote, or it stays on this machine only.
  useOrigin: boolean;
  error: string;
  // `Remove…` pressed: the repository's row asks before it goes.
  confirmRemove: boolean;
  // The advanced per-machine rows are open, and the one being answered.
  machinesOpen: boolean;
  place: PlaceAsk | null;
  // Add Project, Git URL: the Path's parent becomes the machine's clone folder.
  rememberBase: boolean;
}

export const REPOS_MODE = "orchestrator-repos";

let repoDialog: RepoDialogState | null = null;

let repoPanel: FloatingWidgetPanel | null = null;

// The Add Machine dialog opened from here comes back here.
let repoDialogAfterMachine: RepoDialogState | null = null;

// The remote the dialog is working with: the saved repository's, or the one
// being added.
export function repoDialogRemote(d: RepoDialogState): string {
  if (d.mode === "add") {
    if (d.addFrom === "url") return d.url.value.trim();
    if (d.check?.state !== "ok") return "";
    if (d.check.origin) return d.useOrigin ? d.check.origin : "";
    return d.setRemote?.value.trim() ?? "";
  }
  return repoById(d.repoId)?.remote ?? "";
}

export function openRepositoriesDialog(opts: {
  repoId?: string | null;
  machineKey?: string | null;
  form: FormLink;
  add?: { from: "url" | "folder"; path: string } | null;
}): void {
  invalidateRepositories();
  invalidateMachines();
  const repos = loadRepositories();
  const repoId = opts.repoId && repoById(opts.repoId) ? opts.repoId : repos[0]?.id ?? null;
  const machineKey = opts.machineKey ?? "local";
  const add = opts.add ?? (repos.length === 0 ? { from: lastAddFrom(), path: "" } : null);
  const d: RepoDialogState = {
    form: opts.form,
    mode: add ? "add" : "manage",
    repoId: add ? null : repoId,
    url: fieldOf(""),
    name: fieldOf(""),
    urlCheck: { state: "idle", text: "" },
    addFrom: add?.from ?? "url",
    nameTouched: false,
    pathTouched: !!add?.path,
    setRemote: null,
    saveAfterClone: false,
    urlToken: 0,
    cloneNewTo: fieldOf(add ? DEFAULT_CLONE_NEW_TO : repoById(repoId)?.cloneNewTo ?? DEFAULT_CLONE_NEW_TO),
    machineKey,
    path: fieldOf(add?.path ?? (repoById(repoId)?.clones[machineKey] ?? "")),
    check: null,
    checking: false,
    checkToken: 0,
    cloning: null,
    browse: new PathPicker({
      source: browseSource,
      key: "repo_path",
      browseKey: "repo_browse",
      listKey: "repo_browse_list",
      label: formLabel("repo.path"),
      labelWidth: FORM_LABEL_W,
      fieldWidth: 44,
      value: () => d.path,
      // The typed path's folder when it names one, else home. A clone (or a
      // path still to be made) is looked at from its parent, so it shows
      // among its neighbours.
      start: (typed) => ({
        machineKey: d.machineKey,
        dir: typed ? (d.check?.state === "missing" || d.check?.state === "ok" ? parentDir(typed) : typed) : "~",
        picksAny: browsePicksAnyFolder(d),
      }),
      onPick: (path) => {
        d.pathTouched = true;
        d.path = fieldOf(path);
        void recheckRepoPath();
      },
      render: () => {
        if (repoDialog === d) renderRepoDialog();
      },
      panel: () => (repoDialog === d ? repoPanel : null),
    }),
    error: "",
    confirmRemove: false,
    useOrigin: true,
    machinesOpen: false,
    place: null,
    rememberBase: false,
  };
  repoDialog = d;
  // From New Workspace's `Change…`: that machine's row, asking.
  const r = repoById(repoId);
  if (!add && opts.form.setAside && r && opts.machineKey) {
    repoDialog.machinesOpen = true;
    repoDialog.place = newPlaceAsk(r, opts.machineKey, "existing", repoPlaceHost(repoDialog));
  }
  mountRepoPanel();
  if (repoDialog.place) {
    repoPanel?.setFocusKey("place_folder");
    void placeRecheck(repoDialog.place, repoPlaceHost(repoDialog));
  } else {
    void recheckRepoPath();
  }
}

// Git URL: until the user picks a Path, it is the machine's clone folder
// plus the name (`~/src/<name>`).
export function urlPathFollowsName(d: RepoDialogState): void {
  const name = d.name.value.trim();
  d.path = fieldOf(name ? `${cloneBase(d.machineKey).replace(/\/+$/, "")}/${name}` : "");
  repoPanel?.setValue("repo_path", d.path.value, d.path.cursor);
  scheduleRepoPathCheck();
}

// The Add Project switch opens where it was last left.
export const ADD_FROM_KEY = "orchestrator.last_add_from";

export function lastAddFrom(): "url" | "folder" {
  return editor.getGlobalState(ADD_FROM_KEY) === "folder" ? "folder" : "url";
}

export function mountRepoPanel(): void {
  const d = repoDialog;
  if (!d) return;
  if (repoPanel) repoPanel.unmount();
  repoPanel = new FloatingWidgetPanel();
  repoPanel.mount(buildRepoDialogSpec(), {
    widthPct: FORM_WIDTH_PCT,
    heightPct: FORM_HEIGHT_PCT,
    focusMarker: true,
    labelAlign: "right",
    title: d.mode === "add" ? editor.t("repo.add_title") : editor.t("repo.title"),
    closable: true,
    mode: REPOS_MODE,
  });
  editor.floatingPanelControl(repoPanel.id(), "fullscreen", 1);
  const focus = d.mode === "add"
    ? (d.addFrom === "url" ? "repo_url" : d.path.value ? "repo_name" : "repo_path")
    : "repo_list";
  repoPanel.setFocusKey(focus);
}

export function renderRepoDialog(): void {
  if (!repoPanel || !repoDialog) return;
  repoPanel.update(buildRepoDialogSpec());
  const i = loadRepositories().findIndex((r) => r.id === repoDialog!.repoId);
  if (repoDialog.mode === "manage" && i >= 0) repoPanel.setSelectedIndex("repo_list", i);
}

// Close, and go back where the dialog was opened from.
export function closeRepoDialog(): void {
  const d = repoDialog;
  // A clone still running finishes on its own (see `runRepoClone`,
  // `placeGo`); only Cancel stops one.
  detachPlace(d?.place);
  if (repoPanel) {
    repoPanel.unmount();
    repoPanel = null;
  }
  repoDialog = null;
  d?.form.setAside?.resume();
}

// Each machine a main clone can live on, marked with this repository's state
// on it: `✓ Local` has a main clone, `· build-01` has none. (A dropdown cell is
// 20 columns wide, so the path itself is left to the Path row.)
export function repoMachineOptions(d: RepoDialogState): { key: string; label: string }[] {
  const r = d.mode === "manage" ? repoById(d.repoId) : null;
  return cloneMachineKeys().map((k) => {
    const name = machineKeyLabel(k);
    if (d.mode === "add") return { key: k, label: name };
    return { key: k, label: `${r?.clones[k] ? "✓" : "·"} ${name}` };
  });
}

export function buildRepoDialogSpec(): WidgetSpec {
  const d = repoDialog;
  if (!d) return col();
  const kids: WidgetSpec[] = [...gap()];
  const repos = loadRepositories();
  if (d.mode === "manage") {
    kids.push(
      row(spacer(2), actionButton(`+ ${editor.t("repo.add")}`, "repo_add")),
      ...gap(),
    );
    if (repos.length === 0) {
      kids.push(label(`  ${editor.t("repo.none_yet")}`, { style: NOTE_STYLE }));
    } else {
      const w = Math.max(12, ...repos.map((r) => r.name.length)) + 3;
      // Boxed, like Browse, so it reads as a list to pick from.
      kids.push(row(spacer(2), labeledSection({
        label: editor.t("repo.list_title", { count: String(repos.length) }),
        child: list({
          items: repos.map((r) => ({ text: `${r.name.padEnd(w)}${repoRemoteLabel(r)}` })),
          itemKeys: repos.map((r) => r.id),
          selectedIndex: Math.max(0, repos.findIndex((r) => r.id === d.repoId)),
          visibleRows: Math.min(6, repos.length),
          key: "repo_list",
        }),
      })));
    }
    kids.push(...gap());
    const r = repoById(d.repoId);
    if (r) {
      kids.push(
        label(`  ${r.name.toUpperCase()} ${"─".repeat(400)}`, { style: SECTION_STYLE }),
        ...gap(),
        ...repoActionRows(d, r),
        ...gap(),
        label(`${formLabel("repo.remote").padStart(FORM_LABEL_W)}: ${r.remote || (r.kind === "folder" ? editor.t("repo.remote_none_folder") : editor.t("repo.remote_none_local"))}`),
        ...repoWhereSummaryRows(d, r),
      );
    }
  } else {
    kids.push(...addProjectRows(d));
  }
  kids.push(...gap(), footerRule(), ...gap());
  if (d.error) kids.push(label(`  ${d.error}`, { style: { fg: "diagnostic.error_fg", bold: true }, wrap: true }));
  kids.push(repoFooterRow(d), ...gap());
  return col(...kids);
}

// The Machine row and the Path row under it — the same pair in Add Project's
// two shapes and in a project's own section.
export function repoMachinePathRows(d: RepoDialogState, pathLabel: string): WidgetSpec[] {
  const opts = repoMachineOptions(d);
  const idx = Math.max(0, opts.findIndex((o) => o.key === d.machineKey));
  return [
    machinePicker({
      options: opts.map((o) => o.label),
      selectedIndex: idx,
      label: formLabel("form.machine"),
      labelWidth: FORM_LABEL_W,
      key: "repo_machine",
      addKey: "repo_add_machine",
      addLabel: `+ ${editor.t("machine.add")}`,
    }),
    ...d.browse.rows(formLabel(pathLabel)),
  ];
}

// Add Project (§4.16): what it is added from, then only that source's fields.
export function addProjectRows(d: RepoDialogState): WidgetSpec[] {
  const out: WidgetSpec[] = [
    radio([editor.t("repo.from_url"), editor.t("repo.from_folder")], {
      selectedIndex: d.addFrom === "url" ? 0 : 1,
      label: editor.t("repo.add_from"),
      labelWidth: FORM_LABEL_W,
      key: "repo_add_from",
    }),
    ...gap(),
  ];
  const note = (txt: string, style: Partial<OverlayOptions> = NOTE_STYLE): WidgetSpec =>
    label(txt, { labelWidth: FORM_LABEL_W, style, wrap: true });
  if (d.addFrom === "url") {
    out.push(...field(formLabel("repo.url"), d.url, { key: "repo_url", placeholder: editor.t("repo.url_placeholder") }));
    const st = d.urlCheck.state;
    if (st !== "idle") {
      out.push(note(
        st === "running" ? editor.t("repo.checking")
          : st === "ok" ? `✓ ${d.urlCheck.text ? editor.t("repo.url_ok_branch", { branch: d.urlCheck.text }) : editor.t("repo.url_ok")}`
          : `✗ ${d.urlCheck.text}`,
        st === "fail" ? { fg: "diagnostic.error_fg" } : st === "ok" ? { fg: "diagnostic.info_fg" } : NOTE_STYLE,
      ));
    }
    out.push(
      ...field(formLabel("repo.name"), d.name, { key: "repo_name" }),
      ...gap(),
      sectionHeader("repo.section_main_clone"),
      ...gap(),
      ...repoMachinePathRows(d, "repo.path"),
      ...addUrlPathRows(d, note),
    );
    return out;
  }
  out.push(...repoMachinePathRows(d, "repo.folder"), ...addFolderRows(d, note));
  return out;
}

// Git URL: what the Path is, and so what the primary button will do there.
export function addUrlPathRows(d: RepoDialogState, note: (t: string, s?: Partial<OverlayOptions>) => WidgetSpec): WidgetSpec[] {
  const machine = machineKeyLabel(d.machineKey);
  // A clone somewhere other than the machine's clone folder can make that
  // its clone folder.
  const parent = placeParent(d.path.value);
  const remember = d.check?.state === "missing" && !d.cloning && parent && parent !== cloneBase(d.machineKey)
    ? [formToggle(d.rememberBase, editor.t("place.remember_base", { base: parent, machine }), "repo_remember_base")]
    : [];
  if (d.cloning) {
    return [note(editor.t("repo.cloning")), fieldColumnRow(actionButton(editor.t("form.btn_cancel_short"), "repo_clone_cancel"))];
  }
  if (d.checking) return [note(editor.t("repo.checking"))];
  const c = d.check;
  if (!c || c.state === "empty") return [];
  const bad = { fg: "diagnostic.error_fg" };
  switch (c.state) {
    case "missing":
      return [note(editor.t("repo.will_clone_here")), ...remember];
    case "ok":
      return [note(`✓ ${editor.t("repo.existing_clone", {
        branch: c.branch || "HEAD",
        state: c.dirty ? editor.t("repo.dirty") : editor.t("repo.clean"),
      })}`, { fg: "diagnostic.info_fg" })];
    case "wrong_remote":
      return [note(`✗ ${editor.t("repo.path_wrong_remote", { origin: c.origin ? remoteIdentity(c.origin) : editor.t("repo.no_origin") })}`, bad)];
    case "not_git":
      return [note(`✗ ${editor.t("repo.path_taken")}`, bad)];
    case "unreachable":
      return [note(`✗ ${editor.t("repo.path_unreachable", { machine, reason: c.error })}`, bad)];
  }
  return [];
}

// Folder on a machine: what is there, and — for a clone — which remote the
// project gets.
export function addFolderRows(d: RepoDialogState, note: (t: string, s?: Partial<OverlayOptions>) => WidgetSpec): WidgetSpec[] {
  const machine = machineKeyLabel(d.machineKey);
  const bad = { fg: "diagnostic.error_fg" };
  const name = [...gap(), ...field(formLabel("repo.name"), d.name, { key: "repo_name" })];
  if (d.checking) return [note(editor.t("repo.checking"))];
  const c = d.check;
  if (!c || c.state === "empty") return [];
  switch (c.state) {
    case "missing":
      return [note(`✗ ${editor.t("repo.path_missing", { machine })}`, bad)];
    case "unreachable":
      return [note(`✗ ${editor.t("repo.path_unreachable", { machine, reason: c.error })}`, bad)];
    case "not_git":
      return [
        note(`✓ ${editor.t("repo.plain_folder_found")}`, { fg: "diagnostic.info_fg" }),
        note(editor.t("repo.plain_folder_means")),
        ...name,
      ];
  }
  // A git clone (a wrong remote cannot happen here: nothing is asked of it).
  const out: WidgetSpec[] = [
    note(`✓ ${editor.t("repo.path_ok_local", {
      branch: c.branch || "HEAD",
      state: c.dirty ? editor.t("repo.dirty") : editor.t("repo.clean"),
    })}`, { fg: "diagnostic.info_fg" }),
    ...gap(),
    sectionHeader("repo.section_its_remote"),
    ...gap(),
  ];
  if (c.origin) {
    out.push(
      note(editor.t("repo.origin_is", { remote: c.origin })),
      radio([
        editor.t("repo.use_origin_choice"),
        editor.t("repo.keep_local_choice"),
      ], {
        selectedIndex: d.useOrigin ? 0 : 1,
        label: editor.t("repo.remote_choice"),
        labelWidth: FORM_LABEL_W,
        key: "repo_remote_choice",
      }),
    );
  } else if (d.setRemote) {
    out.push(
      note(editor.t("repo.no_origin_set")),
      ...field(formLabel("repo.remote_url"), d.setRemote, { key: "repo_set_remote", placeholder: editor.t("repo.url_placeholder") }),
    );
  } else {
    out.push(
      note(editor.t("repo.no_origin_stays")),
      fieldColumnRow(actionButton(editor.t("repo.set_remote"), "repo_set_remote_btn")),
    );
  }
  out.push(...name);
  return out;
}

// A path the primary action may save. Managing: a matching clone, a plain
// folder's folder, or nothing (which forgets the machine's). Adding: what
// the chosen source can take — a clone of the URL, or a folder that is there.
export function repoPathSavable(d: RepoDialogState): boolean {
  if (d.checking || d.cloning) return false;
  const c = d.check;
  if (d.mode === "add") {
    if (d.addFrom === "url") return d.urlCheck.state === "ok" && c?.state === "ok";
    return c?.state === "ok" || c?.state === "not_git";
  }
  if (repoById(d.repoId)?.kind === "folder" && c?.state === "not_git") return true;
  return !c || c.state === "empty" || c.state === "ok";
}

// The selected repository's own actions, under its name: start a workspace
// on it, or remove it — which asks first, in place.
export function repoActionRows(d: RepoDialogState, r: Repository): WidgetSpec[] {
  if (d.confirmRemove) {
    return [
      label(`⚠ ${editor.t("repo.remove_confirm", { name: r.name })}`, { labelWidth: FORM_LABEL_W, style: WARN_STYLE }),
      fieldColumnRow(
        actionButton(editor.t("form.btn_cancel_short"), "repo_remove_no"),
        spacer(4),
        button(editor.t("repo.remove_yes"), { intent: "danger", key: "repo_remove_yes" }),
      ),
    ];
  }
  return [
    fieldColumnRow(
      actionButton(editor.t("repo.new_here_btn"), "repo_new_here"),
      spacer(4),
      actionButton(editor.t("repo.remove_btn"), "repo_remove"),
    ),
  ];
}

// Where the project is: one line, and — behind `▹ Machines` — a row per
// machine to set, change or forget it by hand (§4.11). Nobody needs those
// rows to get going: New Workspace asks the first time (§4.17).
export function repoWhereSummaryRows(d: RepoDialogState, r: Repository): WidgetSpec[] {
  const on = cloneMachineKeys().filter((k) => r.clones[k]).map((k) => machineKeyLabel(k));
  const out: WidgetSpec[] = [
    label(
      `${formLabel("repo.on").padStart(FORM_LABEL_W)}: ${on.length ? on.join(" · ") : editor.t("repo.on_none")}`,
      { wrap: true },
    ),
    ...gap(),
    fieldColumnRow(actionButton(editor.t(d.machinesOpen ? "repo.machines_hide" : "repo.machines_show"), "repo_machines_toggle")),
  ];
  if (!d.machinesOpen) return out;
  out.push(...gap());
  // The paths as one column, so each row's buttons line up.
  const shown = (k: string) => (r.clones[k] ? tildePath(r.clones[k]) : "—");
  const pathW = Math.max(12, ...cloneMachineKeys().map((k) => shown(k).length));
  for (const k of cloneMachineKeys()) {
    const name = machineKeyLabel(k);
    const path = r.clones[k];
    if (d.place && d.place.machineKey === k) {
      out.push(
        label(`${name.padStart(FORM_LABEL_W)}:`, { style: { bold: true } }),
        ...placeAskRows(d.place),
        fieldColumnRow(
          actionButton(editor.t("form.btn_cancel_short"), "place_cancel"),
          spacer(4),
          button(`  ${placeGoLabel(d.place, false)}  `, { intent: "primary", key: "place_go", disabled: !placeReady(d.place) }),
        ),
        ...gap(),
      );
      continue;
    }
    const kids: WidgetSpec[] = [label(`${name.padStart(FORM_LABEL_W)}: ${shown(k).padEnd(pathW)}`), spacer(3)];
    if (path) {
      kids.push(actionButton(editor.t("repo.m_change"), `repo_m_change:${k}`), spacer(2), actionButton(editor.t("repo.m_forget"), `repo_m_forget:${k}`));
    } else {
      if (r.remote) kids.push(actionButton(editor.t("repo.m_clone"), `repo_m_clone:${k}`), spacer(2));
      kids.push(actionButton(editor.t("repo.m_pick"), `repo_m_pick:${k}`));
    }
    out.push(row(...kids));
  }
  out.push(fieldColumnRow(actionButton(`+ ${editor.t("repo.add_machine")}`, "repo_add_machine")));
  return out;
}

export function repoPlaceHost(d: RepoDialogState): PlaceHost {
  return {
    panel: () => (repoDialog === d ? repoPanel : null),
    render: () => {
      if (repoDialog === d) renderRepoDialog();
    },
    done: () => {
      const k = d.place?.machineKey;
      d.place = null;
      if (repoDialog !== d) return;
      renderRepoDialog();
      if (k) repoPanel?.setFocusKey(repoById(d.repoId)?.clones[k] ? `repo_m_change:${k}` : `repo_m_pick:${k}`);
    },
    landed: () => {
      renderRepoDialog();
      d.form.redraw();
    },
  };
}

export function repoFooterRow(d: RepoDialogState): WidgetSpec {
  const ok = repoPathSavable(d);
  if (d.mode === "add") {
    // A URL whose Path is not there yet is cloned by the primary button,
    // and the button says so.
    const cloneFirst = d.addFrom === "url" && !d.checking && !d.cloning && d.check?.state === "missing";
    const primary = cloneFirst
      ? button(`  ${editor.t("repo.btn_clone_add")}  `, {
        intent: "primary",
        key: "repo_clone_add",
        disabled: d.urlCheck.state !== "ok" || !d.name.value.trim(),
      })
      : button(`  ${editor.t("repo.btn_add")}  `, { intent: "primary", key: "repo_save", disabled: !ok || !d.name.value.trim() });
    return endRow(
      actionButton(editor.t("form.btn_cancel_short"), "repo_cancel"),
      spacer(5),
      primary,
      spacer(3),
    );
  }
  // Managing saves per row, so the footer only leaves: back to the form that
  // opened it, or out.
  const done = d.form.setAside ? editor.t("repo.back_to_form_btn") : editor.t("repo.done");
  return endRow(button(`  ${done}  `, { intent: "primary", key: "repo_done" }), spacer(3));
}

// ── Checks ───────────────────────────────────────────────────────────────────

// Re-check the Path on the selected machine. Debounced by the caller; a newer
// check makes an older answer stale.
export async function recheckRepoPath(): Promise<void> {
  const d = repoDialog;
  if (!d) return;
  const token = ++d.checkToken;
  const p = d.path.value.trim();
  if (!p) {
    d.check = null;
    d.checking = false;
    renderRepoDialog();
    return;
  }
  d.checking = true;
  renderRepoDialog();
  // Adding a folder asks only what is there; everything else checks the
  // path against the project's remote.
  const folder = d.mode === "add" && d.addFrom === "folder";
  const c = await checkClonePath(d.machineKey, p, folder ? "" : repoDialogRemote(d));
  if (repoDialog !== d || d.checkToken !== token) return;
  const originBefore = d.check?.origin ?? "";
  d.check = c;
  d.checking = false;
  if (folder && c.state === "ok" && c.top && !samePath(d.machineKey, p, c.top)) {
    // A folder inside a clone is that clone: the Folder becomes its top.
    d.path = fieldOf(d.machineKey === "local" ? tildePath(c.top) : c.top);
    repoPanel?.setValue("repo_path", d.path.value, d.path.cursor);
  }
  if (folder) {
    // A clone's origin is offered as the remote; the name follows it, or
    // the folder's own name, until the user types one.
    if (c.origin !== originBefore) d.useOrigin = !!c.origin;
    if (c.state !== "ok" || c.origin) d.setRemote = null;
    if (!d.nameTouched && (c.state === "ok" || c.state === "not_git")) {
      const n = c.origin ? repoNameFromRemote(c.origin) : editor.pathBasename(p.replace(/\/+$/, ""));
      d.name = fieldOf(n);
      repoPanel?.setValue("repo_name", d.name.value, d.name.cursor);
    }
  }
  renderRepoDialog();
}

let repoPathTimer = 0;

export function scheduleRepoPathCheck(): void {
  const d = repoDialog;
  if (!d) return;
  d.checkToken++;
  const token = d.checkToken;
  const mine = ++repoPathTimer;
  void editor.delay(350).then(() => {
    if (repoDialog !== d || d.checkToken !== token || mine !== repoPathTimer) return;
    void recheckRepoPath();
  });
}

// Add Repository's source (§4.16): a URL is asked with `git ls-remote`; a
// local path is a repository whose origin becomes the remote and which
// becomes the Local main clone.
export async function checkRepoUrl(): Promise<void> {
  const d = repoDialog;
  if (!d || d.mode !== "add") return;
  const token = ++d.urlToken;
  const v = d.url.value.trim();
  if (!v) {
    d.urlCheck = { state: "idle", text: "" };
    renderRepoDialog();
    return;
  }
  // A path to a working tree is a folder on this machine — the other source;
  // any other path (a bare repository, say) is a remote like a URL.
  const looksLocal = v.startsWith("/") || v.startsWith("~") || v.startsWith(".");
  const inside = looksLocal && (await pathIsInsideGitWorkTree(expandHome(v)));
  if (repoDialog !== d || d.urlToken !== token) return;
  if (inside) {
    d.urlCheck = { state: "fail", text: editor.t("repo.url_is_folder") };
    renderRepoDialog();
    return;
  }
  d.urlCheck = { state: "running", text: "" };
  renderRepoDialog();
  const r = await editor.spawnHostProcess("git", ["ls-remote", "--symref", v, "HEAD"]);
  if (repoDialog !== d || d.urlToken !== token) return;
  if (r.exit_code !== 0) {
    d.urlCheck = { state: "fail", text: lastErrorLine(r) || editor.t("repo.url_unreachable") };
  } else {
    const m = /ref:\s+refs\/heads\/(\S+)\s+HEAD/.exec(r.stdout || "");
    d.urlCheck = { state: "ok", text: m ? m[1] : "" };
  }
  renderRepoDialog();
}

let repoUrlTimer = 0;

export function scheduleRepoUrlCheck(): void {
  const d = repoDialog;
  if (!d) return;
  const mine = ++repoUrlTimer;
  void editor.delay(500).then(() => {
    if (repoDialog !== d || mine !== repoUrlTimer) return;
    void checkRepoUrl();
  });
}

// Whether Browse can pick a folder that is not a clone: Add Project's
// Folder source, and a plain-folder project's folder.
export function browsePicksAnyFolder(d: RepoDialogState): boolean {
  if (d.mode === "add") return d.addFrom === "folder";
  return repoById(d.repoId)?.kind === "folder";
}

// ── Clone (§4.15) ────────────────────────────────────────────────────────────

export async function runRepoClone(): Promise<void> {
  const d = repoDialog;
  if (!d) return;
  const remote = repoDialogRemote(d);
  const path = d.path.value.trim();
  if (!remote || !path) return;
  const job = startClone(d.machineKey, remote, path);
  if (!job) {
    d.error = editor.t("repo.err_no_ssh");
    renderRepoDialog();
    return;
  }
  d.cloning = { job };
  d.error = "";
  // What "Clone and add" will save, taken now: closing the dialog doesn't
  // stop the clone, and a clone that finishes after it closed is still added.
  const add: ProjectAdd = {
    name: d.name.value.trim(),
    remote,
    path,
    machineKey: d.machineKey,
    plain: false,
    rememberBase: d.addFrom === "url" && d.rememberBase,
    cloneNewTo: d.cloneNewTo.value.trim() || DEFAULT_CLONE_NEW_TO,
  };
  renderRepoDialog();
  repoPanel?.setFocusKey("repo_clone_cancel");
  const res = await job.done;
  if (job.cancelled) return;
  // Done, one way or another. The dialog may be closed, set aside for Add
  // Machine, or showing something else by now — its fields stay editable
  // while the clone runs — so the result is recorded from `add`, taken when
  // the clone started, never from what the dialog shows now.
  d.cloning = null;
  const here = repoDialog === d && d.mode === "add";
  if (res.exit_code !== 0) {
    const msg = editor.t("form.clone_failed", { reason: lastErrorLine(res) || String(res.exit_code) });
    if (!here) {
      editor.setStatus(editor.t("status.prefix", { msg }));
      return;
    }
    d.error = msg;
    await recheckRepoPath();
    repoPanel?.setFocusKey("repo_save");
    return;
  }
  d.saveAfterClone = false;
  const added = addProject(add);
  if ("error" in added) {
    if (here) {
      d.error = added.error;
      renderRepoDialog();
    } else {
      editor.setStatus(editor.t("status.prefix", { msg: added.error }));
    }
    return;
  }
  editor.setGlobalState(ADD_FROM_KEY, "url");
  if (here) {
    showAddedProject(d, added.repo);
    return;
  }
  editor.setStatus(editor.t("repo.cloned_in_background", {
    name: added.repo.name,
    path: add.path,
    machine: machineKeyLabel(add.machineKey),
  }));
  renderRepoDialog();
  d.form.redraw();
}

export async function cancelRepoClone(): Promise<void> {
  const d = repoDialog;
  if (!d) return;
  d.saveAfterClone = false;
  const c = d.cloning;
  d.cloning = null;
  renderRepoDialog();
  if (c) {
    await c.job.cancel();
    await recheckRepoPath();
  }
}

export function saveRepoDialog(): void {
  const d = repoDialog;
  if (!d || !repoPathSavable(d)) return;
  const path = d.path.value.trim();
  const cloneNewTo = d.cloneNewTo.value.trim() || DEFAULT_CLONE_NEW_TO;
  if (d.mode === "add") {
    const name = d.name.value.trim();
    const remote = repoDialogRemote(d);
    if (!name) {
      d.error = editor.t("repo.err_name");
      renderRepoDialog();
      return;
    }
    if (!path || (d.addFrom === "url" && d.urlCheck.state !== "ok")) {
      d.error = editor.t("repo.err_source");
      renderRepoDialog();
      return;
    }
    const added = addProject({
      name,
      remote,
      path,
      machineKey: d.machineKey,
      plain: d.addFrom === "folder" && d.check?.state === "not_git",
      rememberBase: d.addFrom === "url" && d.rememberBase,
      cloneNewTo,
    });
    if ("error" in added) {
      d.error = added.error;
      renderRepoDialog();
      return;
    }
    editor.setGlobalState(ADD_FROM_KEY, d.addFrom);
    showAddedProject(d, added.repo);
  }
}

// After a project is added: back to the form that asked for it, with it
// picked, or on to the project in the dialog.
export function showAddedProject(d: RepoDialogState, r: Repository): void {
  if (d.form.setAside?.point(r.id, null)) {
    closeRepoDialog();
    return;
  }
  d.mode = "manage";
  d.repoId = r.id;
  d.error = "";
  mountRepoPanel();
}

// Switch the dialog to another repository or machine: the Path shows that
// pair's main clone.
export function repoDialogShow(repoId: string | null, machineKey: string): void {
  const d = repoDialog;
  if (!d) return;
  d.repoId = repoId;
  d.machineKey = machineKey;
  const r = repoById(repoId);
  d.cloneNewTo = fieldOf(r?.cloneNewTo ?? DEFAULT_CLONE_NEW_TO);
  d.path = fieldOf(r?.clones[machineKey] ?? "");
  d.confirmRemove = false;
  detachPlace(d.place);
  d.place = null;
  d.browse.reset();
  d.error = "";
  repoPanel?.setValue("repo_path", d.path.value, d.path.cursor);
  repoPanel?.setValue("repo_clone_new_to", d.cloneNewTo.value, d.cloneNewTo.cursor);
  void recheckRepoPath();
}

// Each gets only what the focused control left: an open dropdown closes on
// its own Esc, a list row and a button take their own Enter, a field its
// own Backspace.
export const REPOS_MODE_BINDINGS: string[][] = [
  ["Enter", "orchestrator_repos_enter"],
  ["C-Enter", "orchestrator_repos_save", "shortcut"],
  ["Escape", "orchestrator_repos_escape"],
  ["Backspace", "orchestrator_repos_backspace"],
];

editor.defineMode(REPOS_MODE, REPOS_MODE_BINDINGS, true, true);

// Ctrl+Enter: Add Repository saves; managing has nothing to save, so it is Done.
registerHandler("orchestrator_repos_save", () => {
  const d = repoDialog;
  if (d?.place) void placeGo(d.place, repoPlaceHost(d));
  else if (d?.mode === "manage") closeRepoDialog();
  else saveRepoDialog();
});

registerHandler("orchestrator_repos_enter", () => {
  const d = repoDialog;
  if (!d || !repoPanel) return;
  const focus = repoPanel.focusKey();
  // In a machine row's question, Enter on its text answers it.
  if (d.place && (focus === "place_folder" || focus === "place_clone_path")) {
    void placeGo(d.place, repoPlaceHost(d));
    return;
  }
  // Enter on a text field saves (Add Repository) or checks the path now
  // (managing, which saves once the check passes). A button, the dropdown
  // and a list row answered their own Enter before this binding.
  if (["repo_path", "repo_url", "repo_name", "repo_clone_new_to"].includes(focus)) {
    if (focus === "repo_url") {
      void checkRepoUrl();
      return;
    }
    if (d.mode === "manage") {
      if (focus === "repo_path") void recheckRepoPath();
      return;
    }
    saveRepoDialog();
  }
});

registerHandler("orchestrator_repos_escape", () => {
  const d = repoDialog;
  if (!d || !repoPanel) return;
  // Esc closes a folder browser first, then drops the question, then closes
  // the dialog. Like the `[×]`, it never stops a clone: one still running
  // finishes in the background, and its Cancel button is what stops it.
  if (d.place) {
    if (!d.place.browse.close()) dropPlace(d.place, repoPlaceHost(d));
    return;
  }
  if (d.browse.close()) return;
  closeRepoDialog();
});

registerHandler("orchestrator_repos_backspace", () => {
  const d = repoDialog;
  if (!d || !repoPanel) return;
  // In a browser, Backspace goes up a folder.
  const focus = repoPanel.focusKey();
  if (d.place?.browse.up(focus)) return;
  d.browse.up(focus);
});

export function handleRepoDialogEvent(e: WidgetEvt): void {
  const d = repoDialog!;
  if (e.event_type === "cancel") {
    // Esc / the native `[×]`: the host unmounted the panel already.
    repoPanel = null;
    closeRepoDialog();
    return;
  }
  if (e.event_type === "focus") {
    // Leaving a folder browser closes it.
    d.browse.focusMoved(e.widget_key ?? "");
    d.place?.browse.focusMoved(e.widget_key ?? "");
    return;
  }
  if (d.place && handlePlaceEvent(d.place, repoPlaceHost(d), e)) return;
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  if (e.event_type === "activate" && e.widget_key?.startsWith("repo_m_")) {
    // A machine row's button: `repo_m_<action>:<machine key>`.
    const [action, ...rest] = e.widget_key.slice("repo_m_".length).split(":");
    const k = rest.join(":");
    const r = repoById(d.repoId);
    if (!r) return;
    if (action === "forget") {
      delete r.clones[k];
      upsertRepository(r);
      renderRepoDialog();
      repoPanel?.setFocusKey(`repo_m_pick:${k}`);
      return;
    }
    detachPlace(d.place);
    d.place = newPlaceAsk(r, k, action === "clone" ? "clone" : "existing", repoPlaceHost(d));
    renderRepoDialog();
    const first = d.place.how === "clone" ? "place_clone_path" : "place_folder";
    repoPanel?.setFocusKey(first);
    if (d.place.how === "existing" && d.place.folder.value) void placeRecheck(d.place, repoPlaceHost(d));
    return;
  }
  if (e.event_type === "activate" && e.widget_key === "repo_machines_toggle") {
    d.machinesOpen = !d.machinesOpen;
    detachPlace(d.place);
    d.place = null;
    renderRepoDialog();
    return;
  }
  if (isListEvent(e as { event_type: string; widget_key?: string; payload?: unknown }, "repo_list")) {
    const idx = typeof payload.index === "number" ? payload.index : -1;
    const r = loadRepositories()[idx];
    if (!r) return;
    if (e.event_type === "select" && r.id !== d.repoId) {
      detachPlace(d.place);
      d.place = null;
      repoDialogShow(r.id, d.machineKey);
      renderRepoDialog();
    } else if (e.event_type === "activate") {
      repoDialogShow(r.id, d.machineKey);
      newWorkspaceOnRepo();
    }
    return;
  }
  if (d.browse.handle(e)) return;
  if (e.event_type === "change" && e.widget_key === "repo_add_from") {
    const next = payload.index === 1 ? "folder" : "url";
    if (next !== d.addFrom) {
      // Each source keeps what was typed into it; the Path is re-read
      // against the other source's rules.
      d.addFrom = next;
      editor.setGlobalState(ADD_FROM_KEY, next);
      d.browse.reset();
      d.error = "";
      if (next === "url" && !d.pathTouched) urlPathFollowsName(d);
      renderRepoDialog();
      void recheckRepoPath();
    }
    return;
  }
  if (e.event_type === "toggle" && e.widget_key === "repo_remember_base") {
    d.rememberBase = typeof payload.checked === "boolean" ? payload.checked : !d.rememberBase;
    renderRepoDialog();
    return;
  }
  if (e.event_type === "change" && e.widget_key === "repo_remote_choice") {
    d.useOrigin = payload.index !== 1;
    renderRepoDialog();
    return;
  }
  if (e.event_type === "change" && e.widget_key === "repo_machine") {
    const idx = payload.index;
    const opt = typeof idx === "number" ? repoMachineOptions(d)[idx] : undefined;
    if (opt && opt.key !== d.machineKey) {
      if (d.mode === "add") {
        // Adding keeps what was typed; a URL's untouched Path stays the
        // default location, now on the other machine, and a folder is
        // looked for anew.
        d.machineKey = opt.key;
        d.browse.reset();
        if (d.addFrom === "folder") {
          d.path = fieldOf("");
          d.pathTouched = false;
          repoPanel?.setValue("repo_path", "", 0);
        } else if (!d.pathTouched) {
          // The other machine's clone folder.
          urlPathFollowsName(d);
        }
        void recheckRepoPath();
      } else {
        repoDialogShow(d.repoId, opt.key);
      }
      renderRepoDialog();
    }
    return;
  }
  if (e.event_type === "change") {
    const slots: Record<string, Field> = {
      repo_path: d.path,
      repo_url: d.url,
      repo_name: d.name,
      repo_clone_new_to: d.cloneNewTo,
    };
    if (d.setRemote) slots.repo_set_remote = d.setRemote;
    const slot = e.widget_key ? slots[e.widget_key] : undefined;
    if (!slot) return;
    const before = slot.value;
    applyTextChange(slot, e.payload);
    if (slot.value === before) return;
    d.error = "";
    if (e.widget_key === "repo_path") {
      d.pathTouched = true;
      scheduleRepoPathCheck();
      renderRepoDialog();
    } else if (e.widget_key === "repo_url") {
      // The name follows the URL, and the Path follows the name into the
      // default clone location, until the user types their own.
      if (!d.nameTouched) {
        d.name = fieldOf(repoNameFromRemote(d.url.value));
        repoPanel?.setValue("repo_name", d.name.value, d.name.cursor);
      }
      if (!d.pathTouched) urlPathFollowsName(d);
      d.urlCheck = { state: "idle", text: "" };
      scheduleRepoUrlCheck();
      renderRepoDialog();
    } else if (e.widget_key === "repo_name") {
      d.nameTouched = true;
      if (d.addFrom === "url" && !d.pathTouched) urlPathFollowsName(d);
      renderRepoDialog();
    } else if (e.widget_key === "repo_set_remote") {
      renderRepoDialog();
    }
    return;
  }
  if (e.event_type !== "activate") return;
  switch (e.widget_key) {
    case "repo_add":
      d.mode = "add";
      d.repoId = null;
      d.url = fieldOf("");
      d.name = fieldOf("");
      d.urlCheck = { state: "idle", text: "" };
      d.addFrom = lastAddFrom();
      d.nameTouched = false;
      d.pathTouched = false;
      d.setRemote = null;
      d.useOrigin = true;
      d.cloneNewTo = fieldOf(DEFAULT_CLONE_NEW_TO);
      d.machineKey = "local";
      d.path = fieldOf("");
      d.check = null;
      d.browse.reset();
      d.error = "";
      mountRepoPanel();
      return;
    case "repo_add_machine":
      // Add Machine, then back here with the new machine selected.
      repoDialogAfterMachine = d;
      if (repoPanel) {
        repoPanel.unmount();
        repoPanel = null;
      }
      repoDialog = null;
      openMachineDialog(null, resumeRepoDialogAfterMachine);
      return;
    case "repo_clone_add":
      // The button's label already says it clones: no second question.
      d.saveAfterClone = true;
      void runRepoClone();
      return;
    case "repo_set_remote_btn":
      d.setRemote = fieldOf("");
      renderRepoDialog();
      repoPanel?.setFocusKey("repo_set_remote");
      return;
    case "repo_clone_cancel":
      void cancelRepoClone();
      return;
    case "repo_save":
      saveRepoDialog();
      return;
    case "repo_cancel":
      // Cancel means stop: a clone this Add started is stopped with it.
      if (d.cloning) void cancelRepoClone();
      if (d.mode === "add" && !d.form.setAside && loadRepositories().length > 0) {
        d.mode = "manage";
        d.repoId = loadRepositories()[0].id;
        repoDialogShow(d.repoId, d.machineKey);
        mountRepoPanel();
        return;
      }
      closeRepoDialog();
      return;
    case "repo_remove":
      d.confirmRemove = true;
      renderRepoDialog();
      repoPanel?.setFocusKey("repo_remove_no");
      return;
    case "repo_remove_no":
      d.confirmRemove = false;
      renderRepoDialog();
      repoPanel?.setFocusKey("repo_remove");
      return;
    case "repo_remove_yes": {
      if (!d.repoId) return;
      removeRepository(d.repoId);
      const next = loadRepositories()[0]?.id ?? null;
      repoDialogShow(next, d.machineKey);
      renderRepoDialog();
      return;
    }
    case "repo_done":
      closeRepoDialog();
      return;
    case "repo_new_here":
      newWorkspaceOnRepo();
      return;
  }
}

// Hand `e` to the Projects dialog if it is that panel's; false when it is not.
export function routeRepoDialogEvent(e: WidgetEvt): boolean {
  if (!(repoPanel && repoDialog && e.panel_id === repoPanel.id())) return false;
  handleRepoDialogEvent(e);
  return true;
}

// `⏎ New workspace here`: the launch form on this repository and machine.
export function newWorkspaceOnRepo(): void {
  const d = repoDialog;
  if (!d || !d.repoId) return;
  const repoId = d.repoId;
  const key = d.machineKey;
  if (d.form.setAside?.point(repoId, key)) {
    closeRepoDialog();
    return;
  }
  detachPlace(d.place);
  if (repoPanel) {
    repoPanel.unmount();
    repoPanel = null;
  }
  repoDialog = null;
  d.form.openOn(repoId, key);
}

// Back from Add Machine (opened by `+ Add machine…`): the dialog as it was,
// on the machine just saved.
export function resumeRepoDialogAfterMachine(savedKey: string | null): void {
  const d = repoDialogAfterMachine;
  repoDialogAfterMachine = null;
  if (!d) return;
  repoDialog = d;
  invalidateMachines();
  if (savedKey) {
    d.machineKey = savedKey;
    d.path = fieldOf(repoById(d.repoId)?.clones[savedKey] ?? "");
  }
  mountRepoPanel();
  repoPanel?.setFocusKey("repo_path");
  void recheckRepoPath();
}

