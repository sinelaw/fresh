/// <reference path="../lib/fresh.d.ts" />

// The Projects dialog (add, manage and clone projects) and the question
// the form asks when a project has no clone on the chosen machine: where
// is it, or where should it be cloned. Design: §4.11–§4.17 of
// docs/internal/orchestrator-sessions.md.

import { PathPicker, machinePicker } from "../lib/pickers.ts";
import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, endRow, label, labeledSection, list, radio, row, spacer } from "../lib/widgets.ts";
import { FORM_HEIGHT_PCT, FORM_LABEL_W, FORM_WIDTH_PCT, NOTE_STYLE, SECTION_STYLE, WARN_STYLE, actionButton, applyTextChange, field, fieldColumnRow, fieldOf, footerRule, formLabel, formToggle, gap, isListEvent, sectionHeader } from "./form_widgets.ts";
import { pathIsInsideGitWorkTree } from "./git.ts";
import { type MachineDialog, openMachineDialog } from "./machine_dialog.ts";
import { type Machines, invalidateMachines } from "./machines.ts";
import { DEFAULT_CLONE_NEW_TO, type ProjectAdd, type Projects, addProject, browseSource, checkClonePath, cloneBase, cloneMachineKeys, cloneTarget, invalidateRepositories, loadRepositories, machineKeyLabel, placeParent, remoteIdentity, removeRepository, repoById, repoNameFromRemote, repoRemoteLabel, setCloneBase, startClone, upsertRepository } from "./repositories.ts";
import { type CloneJob, type ClonePathCheck, type Field, type Repository } from "./types.ts";
import { expandHome, lastErrorLine, parentDir, samePath, tildePath } from "./util.ts";

const editor = getEditor();

// The Projects dialog while it is open, the one set aside for Add Machine,
// and the timers behind its live path and URL checks. Make one with
// `createProjectsDialog`; only this module reads or changes its fields.
export interface ProjectsDialog {
  projects: Projects;
  machines: Machines;
  machineDialog: MachineDialog;
  placeTimer: number;
  dialog: RepoDialogState | null;
  panel: FloatingWidgetPanel | null;
  // The Add Machine dialog opened from here comes back here.
  waitingForMachine: RepoDialogState | null;
  pathTimer: number;
  urlTimer: number;
}

export function createProjectsDialog(projects: Projects, machines: Machines, machineDialog: MachineDialog): ProjectsDialog {
  return {
    projects,
    machines,
    machineDialog,
    placeTimer: 0,
    dialog: null,
    panel: null,
    waitingForMachine: null,
    pathTimer: 0,
    urlTimer: 0,
  };
}

// A clone whose dialog closed while it ran reports in the status bar instead.
// On success `record` saves what the clone was for and returns the project's
// name for the message, or null when it already reported a problem; then
// `landed` redraws what may be showing the project now.
function finishDetachedClone(
  pd: ProjectsDialog,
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
  editor.setStatus(editor.t("repo.cloned_in_background", { name, path, machine: machineKeyLabel(pd.projects, machineKey) }));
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

export function newPlaceAsk(pd: ProjectsDialog, r: Repository, machineKey: string, how: "clone" | "existing" | undefined, host: PlaceHost): PlaceAsk {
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
      source: browseSource(pd.projects),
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
        picksAny: repoById(pd.projects, a.repoId)?.kind === "folder",
      }),
      onPick: (path) => {
        a.folder = fieldOf(path);
        void placeRecheck(pd, a, host);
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
export function placeAskRows(pd: ProjectsDialog, a: PlaceAsk): WidgetSpec[] {
  const r = repoById(pd.projects, a.repoId);
  if (!r) return [];
  const machine = machineKeyLabel(pd.projects, a.machineKey);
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
    out.push(...placeCheckRows(pd, a, r, note));
  }
  if (a.error) out.push(note(`✗ ${a.error}`, { fg: "diagnostic.error_fg" }));
  return out;
}

function placeCheckRows(
  pd: ProjectsDialog,
  a: PlaceAsk,
  r: Repository,
  note: (t: string, s?: Partial<OverlayOptions>) => WidgetSpec,
): WidgetSpec[] {
  const machine = machineKeyLabel(pd.projects, a.machineKey);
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
export function placeReady(pd: ProjectsDialog, a: PlaceAsk): boolean {
  if (a.cloning || a.checking) return false;
  if (a.how === "clone") return !!a.clonePath.value.trim();
  const r = repoById(pd.projects, a.repoId);
  const c = a.check?.state;
  return !!a.folder.value.trim() && (c === "ok" || (c === "not_git" && r?.kind === "folder"));
}

export function placeGoLabel(a: PlaceAsk, thenLaunch: boolean): string {
  if (a.how === "clone") return editor.t(thenLaunch ? "form.btn_clone_launch" : "repo.btn_clone");
  return editor.t(thenLaunch ? "place.use_and_launch" : "place.use_folder");
}

async function placeRecheck(pd: ProjectsDialog, a: PlaceAsk, host: PlaceHost): Promise<void> {
  const r = repoById(pd.projects, a.repoId);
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
  const c = await checkClonePath(pd.projects, a.machineKey, p, r.remote);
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

function schedulePlaceRecheck(pd: ProjectsDialog, a: PlaceAsk, host: PlaceHost): void {
  const token = ++a.token;
  const mine = ++pd.placeTimer;
  void editor.delay(350).then(() => {
    if (a.token !== token || mine !== pd.placeTimer) return;
    void placeRecheck(pd, a, host);
  });
}

// Save the answer: clone first when that is the answer.
export async function placeGo(pd: ProjectsDialog, a: PlaceAsk, host: PlaceHost): Promise<void> {
  const r = repoById(pd.projects, a.repoId);
  if (!r || !placeReady(pd, a)) return;
  if (a.how === "existing") {
    r.clones[a.machineKey] = a.folder.value.trim();
    upsertRepository(pd.projects, r);
    host.done(true);
    return;
  }
  const path = a.clonePath.value.trim();
  // What this machine's clone was when the clone started (Change… replaces it).
  const before = r.clones[a.machineKey];
  if (a.rememberBase) setCloneBase(a.machineKey, placeParent(path));
  const job = startClone(pd.projects, a.machineKey, r.remote, path);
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
    const now = repoById(pd.projects, r.id);
    if (!now) return r.name;
    const known = now.clones[a.machineKey];
    if (known && known !== before && !samePath(a.machineKey, known, path)) {
      editor.setStatus(editor.t("status.prefix", {
        msg: editor.t("repo.err_remote_taken", { name: now.name, path: known, machine: machineKeyLabel(pd.projects, a.machineKey) }),
      }));
      return null;
    }
    now.clones[a.machineKey] = path;
    upsertRepository(pd.projects, now);
    return now.name;
  };
  if (a.detached) {
    finishDetachedClone(pd, res, path, a.machineKey, record, () => host.landed());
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

async function placeCancel(a: PlaceAsk, host: PlaceHost): Promise<void> {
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
export function handlePlaceEvent(pd: ProjectsDialog, a: PlaceAsk, host: PlaceHost, e: WidgetEvt): boolean {
  const key = e.widget_key ?? "";
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  if (a.browse.handle(e)) return true;
  if (!key.startsWith("place_")) return false;
  if (e.event_type === "change" && key === "place_how") {
    a.how = payload.index === 1 ? "existing" : "clone";
    a.error = "";
    host.render();
    if (a.how === "existing" && a.folder.value.trim()) void placeRecheck(pd, a, host);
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
    if (key === "place_folder") schedulePlaceRecheck(pd, a, host);
    host.render();
    return true;
  }
  if (e.event_type !== "activate") return true;
  if (key === "place_go") {
    void placeGo(pd, a, host);
  } else if (key === "place_cancel") {
    void placeCancel(a, host);
  }
  return true;
}

interface RepoDialogState {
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

const REPOS_MODE = "orchestrator-repos";

// The remote the dialog is working with: the saved repository's, or the one
// being added.
function repoDialogRemote(pd: ProjectsDialog, d: RepoDialogState): string {
  if (d.mode === "add") {
    if (d.addFrom === "url") return d.url.value.trim();
    if (d.check?.state !== "ok") return "";
    if (d.check.origin) return d.useOrigin ? d.check.origin : "";
    return d.setRemote?.value.trim() ?? "";
  }
  return repoById(pd.projects, d.repoId)?.remote ?? "";
}

export function openRepositoriesDialog(pd: ProjectsDialog, opts: {
  repoId?: string | null;
  machineKey?: string | null;
  form: FormLink;
  add?: { from: "url" | "folder"; path: string } | null;
}): void {
  invalidateRepositories(pd.projects);
  invalidateMachines(pd.machines);
  const repos = loadRepositories(pd.projects);
  const repoId = opts.repoId && repoById(pd.projects, opts.repoId) ? opts.repoId : repos[0]?.id ?? null;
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
    cloneNewTo: fieldOf(add ? DEFAULT_CLONE_NEW_TO : repoById(pd.projects, repoId)?.cloneNewTo ?? DEFAULT_CLONE_NEW_TO),
    machineKey,
    path: fieldOf(add?.path ?? (repoById(pd.projects, repoId)?.clones[machineKey] ?? "")),
    check: null,
    checking: false,
    checkToken: 0,
    cloning: null,
    browse: new PathPicker({
      source: browseSource(pd.projects),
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
        picksAny: browsePicksAnyFolder(pd, d),
      }),
      onPick: (path) => {
        d.pathTouched = true;
        d.path = fieldOf(path);
        void recheckRepoPath(pd);
      },
      render: () => {
        if (pd.dialog === d) renderRepoDialog(pd);
      },
      panel: () => (pd.dialog === d ? pd.panel : null),
    }),
    error: "",
    confirmRemove: false,
    useOrigin: true,
    machinesOpen: false,
    place: null,
    rememberBase: false,
  };
  pd.dialog = d;
  // From New Workspace's `Change…`: that machine's row, asking.
  const r = repoById(pd.projects, repoId);
  if (!add && opts.form.setAside && r && opts.machineKey) {
    pd.dialog.machinesOpen = true;
    pd.dialog.place = newPlaceAsk(pd, r, opts.machineKey, "existing", repoPlaceHost(pd, pd.dialog));
  }
  mountRepoPanel(pd);
  if (pd.dialog.place) {
    pd.panel?.setFocusKey("place_folder");
    void placeRecheck(pd, pd.dialog.place, repoPlaceHost(pd, pd.dialog));
  } else {
    void recheckRepoPath(pd);
  }
}

// Git URL: until the user picks a Path, it is the machine's clone folder
// plus the name (`~/src/<name>`).
function urlPathFollowsName(pd: ProjectsDialog, d: RepoDialogState): void {
  const name = d.name.value.trim();
  d.path = fieldOf(name ? `${cloneBase(d.machineKey).replace(/\/+$/, "")}/${name}` : "");
  pd.panel?.setValue("repo_path", d.path.value, d.path.cursor);
  scheduleRepoPathCheck(pd);
}

// The Add Project switch opens where it was last left.
const ADD_FROM_KEY = "orchestrator.last_add_from";

function lastAddFrom(): "url" | "folder" {
  return editor.getGlobalState(ADD_FROM_KEY) === "folder" ? "folder" : "url";
}

function mountRepoPanel(pd: ProjectsDialog): void {
  const d = pd.dialog;
  if (!d) return;
  if (pd.panel) pd.panel.unmount();
  pd.panel = new FloatingWidgetPanel();
  pd.panel.mount(buildRepoDialogSpec(pd), {
    widthPct: FORM_WIDTH_PCT,
    heightPct: FORM_HEIGHT_PCT,
    focusMarker: true,
    labelAlign: "right",
    title: d.mode === "add" ? editor.t("repo.add_title") : editor.t("repo.title"),
    closable: true,
    mode: REPOS_MODE,
  });
  editor.floatingPanelControl(pd.panel.id(), "fullscreen", 1);
  const focus = d.mode === "add"
    ? (d.addFrom === "url" ? "repo_url" : d.path.value ? "repo_name" : "repo_path")
    : "repo_list";
  pd.panel.setFocusKey(focus);
}

export function renderRepoDialog(pd: ProjectsDialog): void {
  if (!pd.panel || !pd.dialog) return;
  pd.panel.update(buildRepoDialogSpec(pd));
  const i = loadRepositories(pd.projects).findIndex((r) => r.id === pd.dialog!.repoId);
  if (pd.dialog.mode === "manage" && i >= 0) pd.panel.setSelectedIndex("repo_list", i);
}

// Close, and go back where the dialog was opened from.
function closeRepoDialog(pd: ProjectsDialog): void {
  const d = pd.dialog;
  // A clone still running finishes on its own (see `runRepoClone`,
  // `placeGo`); only Cancel stops one.
  detachPlace(d?.place);
  if (pd.panel) {
    pd.panel.unmount();
    pd.panel = null;
  }
  pd.dialog = null;
  d?.form.setAside?.resume();
}

// Each machine a main clone can live on, marked with this repository's state
// on it: `✓ Local` has a main clone, `· build-01` has none. (A dropdown cell is
// 20 columns wide, so the path itself is left to the Path row.)
function repoMachineOptions(pd: ProjectsDialog, d: RepoDialogState): { key: string; label: string }[] {
  const r = d.mode === "manage" ? repoById(pd.projects, d.repoId) : null;
  return cloneMachineKeys(pd.projects).map((k) => {
    const name = machineKeyLabel(pd.projects, k);
    if (d.mode === "add") return { key: k, label: name };
    return { key: k, label: `${r?.clones[k] ? "✓" : "·"} ${name}` };
  });
}

function buildRepoDialogSpec(pd: ProjectsDialog): WidgetSpec {
  const d = pd.dialog;
  if (!d) return col();
  const kids: WidgetSpec[] = [...gap()];
  const repos = loadRepositories(pd.projects);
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
          items: repos.map((r) => ({ text: `${r.name.padEnd(w)}${repoRemoteLabel(pd.projects, r)}` })),
          itemKeys: repos.map((r) => r.id),
          selectedIndex: Math.max(0, repos.findIndex((r) => r.id === d.repoId)),
          visibleRows: Math.min(6, repos.length),
          key: "repo_list",
        }),
      })));
    }
    kids.push(...gap());
    const r = repoById(pd.projects, d.repoId);
    if (r) {
      kids.push(
        label(`  ${r.name.toUpperCase()} ${"─".repeat(400)}`, { style: SECTION_STYLE }),
        ...gap(),
        ...repoActionRows(d, r),
        ...gap(),
        label(`${formLabel("repo.remote").padStart(FORM_LABEL_W)}: ${r.remote || (r.kind === "folder" ? editor.t("repo.remote_none_folder") : editor.t("repo.remote_none_local"))}`),
        ...repoWhereSummaryRows(pd, d, r),
      );
    }
  } else {
    kids.push(...addProjectRows(pd, d));
  }
  kids.push(...gap(), footerRule(), ...gap());
  if (d.error) kids.push(label(`  ${d.error}`, { style: { fg: "diagnostic.error_fg", bold: true }, wrap: true }));
  kids.push(repoFooterRow(pd, d), ...gap());
  return col(...kids);
}

// The Machine row and the Path row under it — the same pair in Add Project's
// two shapes and in a project's own section.
function repoMachinePathRows(pd: ProjectsDialog, d: RepoDialogState, pathLabel: string): WidgetSpec[] {
  const opts = repoMachineOptions(pd, d);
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
function addProjectRows(pd: ProjectsDialog, d: RepoDialogState): WidgetSpec[] {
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
      ...repoMachinePathRows(pd, d, "repo.path"),
      ...addUrlPathRows(pd, d, note),
    );
    return out;
  }
  out.push(...repoMachinePathRows(pd, d, "repo.folder"), ...addFolderRows(pd, d, note));
  return out;
}

// Git URL: what the Path is, and so what the primary button will do there.
function addUrlPathRows(pd: ProjectsDialog, d: RepoDialogState, note: (t: string, s?: Partial<OverlayOptions>) => WidgetSpec): WidgetSpec[] {
  const machine = machineKeyLabel(pd.projects, d.machineKey);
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
function addFolderRows(pd: ProjectsDialog, d: RepoDialogState, note: (t: string, s?: Partial<OverlayOptions>) => WidgetSpec): WidgetSpec[] {
  const machine = machineKeyLabel(pd.projects, d.machineKey);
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
function repoPathSavable(pd: ProjectsDialog, d: RepoDialogState): boolean {
  if (d.checking || d.cloning) return false;
  const c = d.check;
  if (d.mode === "add") {
    if (d.addFrom === "url") return d.urlCheck.state === "ok" && c?.state === "ok";
    return c?.state === "ok" || c?.state === "not_git";
  }
  if (repoById(pd.projects, d.repoId)?.kind === "folder" && c?.state === "not_git") return true;
  return !c || c.state === "empty" || c.state === "ok";
}

// The selected repository's own actions, under its name: start a workspace
// on it, or remove it — which asks first, in place.
function repoActionRows(d: RepoDialogState, r: Repository): WidgetSpec[] {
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
function repoWhereSummaryRows(pd: ProjectsDialog, d: RepoDialogState, r: Repository): WidgetSpec[] {
  const on = cloneMachineKeys(pd.projects).filter((k) => r.clones[k]).map((k) => machineKeyLabel(pd.projects, k));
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
  const pathW = Math.max(12, ...cloneMachineKeys(pd.projects).map((k) => shown(k).length));
  for (const k of cloneMachineKeys(pd.projects)) {
    const name = machineKeyLabel(pd.projects, k);
    const path = r.clones[k];
    if (d.place && d.place.machineKey === k) {
      out.push(
        label(`${name.padStart(FORM_LABEL_W)}:`, { style: { bold: true } }),
        ...placeAskRows(pd, d.place),
        fieldColumnRow(
          actionButton(editor.t("form.btn_cancel_short"), "place_cancel"),
          spacer(4),
          button(`  ${placeGoLabel(d.place, false)}  `, { intent: "primary", key: "place_go", disabled: !placeReady(pd, d.place) }),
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

function repoPlaceHost(pd: ProjectsDialog, d: RepoDialogState): PlaceHost {
  return {
    panel: () => (pd.dialog === d ? pd.panel : null),
    render: () => {
      if (pd.dialog === d) renderRepoDialog(pd);
    },
    done: () => {
      const k = d.place?.machineKey;
      d.place = null;
      if (pd.dialog !== d) return;
      renderRepoDialog(pd);
      if (k) pd.panel?.setFocusKey(repoById(pd.projects, d.repoId)?.clones[k] ? `repo_m_change:${k}` : `repo_m_pick:${k}`);
    },
    landed: () => {
      renderRepoDialog(pd);
      d.form.redraw();
    },
  };
}

function repoFooterRow(pd: ProjectsDialog, d: RepoDialogState): WidgetSpec {
  const ok = repoPathSavable(pd, d);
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
async function recheckRepoPath(pd: ProjectsDialog): Promise<void> {
  const d = pd.dialog;
  if (!d) return;
  const token = ++d.checkToken;
  const p = d.path.value.trim();
  if (!p) {
    d.check = null;
    d.checking = false;
    renderRepoDialog(pd);
    return;
  }
  d.checking = true;
  renderRepoDialog(pd);
  // Adding a folder asks only what is there; everything else checks the
  // path against the project's remote.
  const folder = d.mode === "add" && d.addFrom === "folder";
  const c = await checkClonePath(pd.projects, d.machineKey, p, folder ? "" : repoDialogRemote(pd, d));
  if (pd.dialog !== d || d.checkToken !== token) return;
  const originBefore = d.check?.origin ?? "";
  d.check = c;
  d.checking = false;
  if (folder && c.state === "ok" && c.top && !samePath(d.machineKey, p, c.top)) {
    // A folder inside a clone is that clone: the Folder becomes its top.
    d.path = fieldOf(d.machineKey === "local" ? tildePath(c.top) : c.top);
    pd.panel?.setValue("repo_path", d.path.value, d.path.cursor);
  }
  if (folder) {
    // A clone's origin is offered as the remote; the name follows it, or
    // the folder's own name, until the user types one.
    if (c.origin !== originBefore) d.useOrigin = !!c.origin;
    if (c.state !== "ok" || c.origin) d.setRemote = null;
    if (!d.nameTouched && (c.state === "ok" || c.state === "not_git")) {
      const n = c.origin ? repoNameFromRemote(c.origin) : editor.pathBasename(p.replace(/\/+$/, ""));
      d.name = fieldOf(n);
      pd.panel?.setValue("repo_name", d.name.value, d.name.cursor);
    }
  }
  renderRepoDialog(pd);
}

function scheduleRepoPathCheck(pd: ProjectsDialog): void {
  const d = pd.dialog;
  if (!d) return;
  d.checkToken++;
  const token = d.checkToken;
  const mine = ++pd.pathTimer;
  void editor.delay(350).then(() => {
    if (pd.dialog !== d || d.checkToken !== token || mine !== pd.pathTimer) return;
    void recheckRepoPath(pd);
  });
}

// Add Repository's source (§4.16): a URL is asked with `git ls-remote`; a
// local path is a repository whose origin becomes the remote and which
// becomes the Local main clone.
async function checkRepoUrl(pd: ProjectsDialog): Promise<void> {
  const d = pd.dialog;
  if (!d || d.mode !== "add") return;
  const token = ++d.urlToken;
  const v = d.url.value.trim();
  if (!v) {
    d.urlCheck = { state: "idle", text: "" };
    renderRepoDialog(pd);
    return;
  }
  // A path to a working tree is a folder on this machine — the other source;
  // any other path (a bare repository, say) is a remote like a URL.
  const looksLocal = v.startsWith("/") || v.startsWith("~") || v.startsWith(".");
  const inside = looksLocal && (await pathIsInsideGitWorkTree(expandHome(v)));
  if (pd.dialog !== d || d.urlToken !== token) return;
  if (inside) {
    d.urlCheck = { state: "fail", text: editor.t("repo.url_is_folder") };
    renderRepoDialog(pd);
    return;
  }
  d.urlCheck = { state: "running", text: "" };
  renderRepoDialog(pd);
  const r = await editor.spawnHostProcess("git", ["ls-remote", "--symref", v, "HEAD"]);
  if (pd.dialog !== d || d.urlToken !== token) return;
  if (r.exit_code !== 0) {
    d.urlCheck = { state: "fail", text: lastErrorLine(r) || editor.t("repo.url_unreachable") };
  } else {
    const m = /ref:\s+refs\/heads\/(\S+)\s+HEAD/.exec(r.stdout || "");
    d.urlCheck = { state: "ok", text: m ? m[1] : "" };
  }
  renderRepoDialog(pd);
}

function scheduleRepoUrlCheck(pd: ProjectsDialog): void {
  const d = pd.dialog;
  if (!d) return;
  const mine = ++pd.urlTimer;
  void editor.delay(500).then(() => {
    if (pd.dialog !== d || mine !== pd.urlTimer) return;
    void checkRepoUrl(pd);
  });
}

// Whether Browse can pick a folder that is not a clone: Add Project's
// Folder source, and a plain-folder project's folder.
function browsePicksAnyFolder(pd: ProjectsDialog, d: RepoDialogState): boolean {
  if (d.mode === "add") return d.addFrom === "folder";
  return repoById(pd.projects, d.repoId)?.kind === "folder";
}

// ── Clone (§4.15) ────────────────────────────────────────────────────────────

async function runRepoClone(pd: ProjectsDialog): Promise<void> {
  const d = pd.dialog;
  if (!d) return;
  const remote = repoDialogRemote(pd, d);
  const path = d.path.value.trim();
  if (!remote || !path) return;
  const job = startClone(pd.projects, d.machineKey, remote, path);
  if (!job) {
    d.error = editor.t("repo.err_no_ssh");
    renderRepoDialog(pd);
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
  renderRepoDialog(pd);
  pd.panel?.setFocusKey("repo_clone_cancel");
  const res = await job.done;
  if (job.cancelled) return;
  // Done, one way or another. The dialog may be closed, set aside for Add
  // Machine, or showing something else by now — its fields stay editable
  // while the clone runs — so the result is recorded from `add`, taken when
  // the clone started, never from what the dialog shows now.
  d.cloning = null;
  const here = pd.dialog === d && d.mode === "add";
  if (res.exit_code !== 0) {
    const msg = editor.t("form.clone_failed", { reason: lastErrorLine(res) || String(res.exit_code) });
    if (!here) {
      editor.setStatus(editor.t("status.prefix", { msg }));
      return;
    }
    d.error = msg;
    await recheckRepoPath(pd);
    pd.panel?.setFocusKey("repo_save");
    return;
  }
  d.saveAfterClone = false;
  const added = addProject(pd.projects, add);
  if ("error" in added) {
    if (here) {
      d.error = added.error;
      renderRepoDialog(pd);
    } else {
      editor.setStatus(editor.t("status.prefix", { msg: added.error }));
    }
    return;
  }
  editor.setGlobalState(ADD_FROM_KEY, "url");
  if (here) {
    showAddedProject(pd, d, added.repo);
    return;
  }
  editor.setStatus(editor.t("repo.cloned_in_background", {
    name: added.repo.name,
    path: add.path,
    machine: machineKeyLabel(pd.projects, add.machineKey),
  }));
  renderRepoDialog(pd);
  d.form.redraw();
}

async function cancelRepoClone(pd: ProjectsDialog): Promise<void> {
  const d = pd.dialog;
  if (!d) return;
  d.saveAfterClone = false;
  const c = d.cloning;
  d.cloning = null;
  renderRepoDialog(pd);
  if (c) {
    await c.job.cancel();
    await recheckRepoPath(pd);
  }
}

function saveRepoDialog(pd: ProjectsDialog): void {
  const d = pd.dialog;
  if (!d || !repoPathSavable(pd, d)) return;
  const path = d.path.value.trim();
  const cloneNewTo = d.cloneNewTo.value.trim() || DEFAULT_CLONE_NEW_TO;
  if (d.mode === "add") {
    const name = d.name.value.trim();
    const remote = repoDialogRemote(pd, d);
    if (!name) {
      d.error = editor.t("repo.err_name");
      renderRepoDialog(pd);
      return;
    }
    if (!path || (d.addFrom === "url" && d.urlCheck.state !== "ok")) {
      d.error = editor.t("repo.err_source");
      renderRepoDialog(pd);
      return;
    }
    const added = addProject(pd.projects, {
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
      renderRepoDialog(pd);
      return;
    }
    editor.setGlobalState(ADD_FROM_KEY, d.addFrom);
    showAddedProject(pd, d, added.repo);
  }
}

// After a project is added: back to the form that asked for it, with it
// picked, or on to the project in the dialog.
function showAddedProject(pd: ProjectsDialog, d: RepoDialogState, r: Repository): void {
  if (d.form.setAside?.point(r.id, null)) {
    closeRepoDialog(pd);
    return;
  }
  d.mode = "manage";
  d.repoId = r.id;
  d.error = "";
  mountRepoPanel(pd);
}

// Switch the dialog to another repository or machine: the Path shows that
// pair's main clone.
function repoDialogShow(pd: ProjectsDialog, repoId: string | null, machineKey: string): void {
  const d = pd.dialog;
  if (!d) return;
  d.repoId = repoId;
  d.machineKey = machineKey;
  const r = repoById(pd.projects, repoId);
  d.cloneNewTo = fieldOf(r?.cloneNewTo ?? DEFAULT_CLONE_NEW_TO);
  d.path = fieldOf(r?.clones[machineKey] ?? "");
  d.confirmRemove = false;
  detachPlace(d.place);
  d.place = null;
  d.browse.reset();
  d.error = "";
  pd.panel?.setValue("repo_path", d.path.value, d.path.cursor);
  pd.panel?.setValue("repo_clone_new_to", d.cloneNewTo.value, d.cloneNewTo.cursor);
  void recheckRepoPath(pd);
}

// Each gets only what the focused control left: an open dropdown closes on
// its own Esc, a list row and a button take their own Enter, a field its
// own Backspace.
const REPOS_MODE_BINDINGS: string[][] = [
  ["Enter", "orchestrator_repos_enter"],
  ["C-Enter", "orchestrator_repos_save", "shortcut"],
  ["Escape", "orchestrator_repos_escape"],
  ["Backspace", "orchestrator_repos_backspace"],
];

function handleRepoDialogEvent(pd: ProjectsDialog, e: WidgetEvt): void {
  const d = pd.dialog!;
  if (e.event_type === "cancel") {
    // Esc / the native `[×]`: the host unmounted the panel already.
    pd.panel = null;
    closeRepoDialog(pd);
    return;
  }
  if (e.event_type === "focus") {
    // Leaving a folder browser closes it.
    d.browse.focusMoved(e.widget_key ?? "");
    d.place?.browse.focusMoved(e.widget_key ?? "");
    return;
  }
  if (d.place && handlePlaceEvent(pd, d.place, repoPlaceHost(pd, d), e)) return;
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  if (e.event_type === "activate" && e.widget_key?.startsWith("repo_m_")) {
    // A machine row's button: `repo_m_<action>:<machine key>`.
    const [action, ...rest] = e.widget_key.slice("repo_m_".length).split(":");
    const k = rest.join(":");
    const r = repoById(pd.projects, d.repoId);
    if (!r) return;
    if (action === "forget") {
      delete r.clones[k];
      upsertRepository(pd.projects, r);
      renderRepoDialog(pd);
      pd.panel?.setFocusKey(`repo_m_pick:${k}`);
      return;
    }
    detachPlace(d.place);
    d.place = newPlaceAsk(pd, r, k, action === "clone" ? "clone" : "existing", repoPlaceHost(pd, d));
    renderRepoDialog(pd);
    const first = d.place.how === "clone" ? "place_clone_path" : "place_folder";
    pd.panel?.setFocusKey(first);
    if (d.place.how === "existing" && d.place.folder.value) void placeRecheck(pd, d.place, repoPlaceHost(pd, d));
    return;
  }
  if (e.event_type === "activate" && e.widget_key === "repo_machines_toggle") {
    d.machinesOpen = !d.machinesOpen;
    detachPlace(d.place);
    d.place = null;
    renderRepoDialog(pd);
    return;
  }
  if (isListEvent(e as { event_type: string; widget_key?: string; payload?: unknown }, "repo_list")) {
    const idx = typeof payload.index === "number" ? payload.index : -1;
    const r = loadRepositories(pd.projects)[idx];
    if (!r) return;
    if (e.event_type === "select" && r.id !== d.repoId) {
      detachPlace(d.place);
      d.place = null;
      repoDialogShow(pd, r.id, d.machineKey);
      renderRepoDialog(pd);
    } else if (e.event_type === "activate") {
      repoDialogShow(pd, r.id, d.machineKey);
      newWorkspaceOnRepo(pd);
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
      if (next === "url" && !d.pathTouched) urlPathFollowsName(pd, d);
      renderRepoDialog(pd);
      void recheckRepoPath(pd);
    }
    return;
  }
  if (e.event_type === "toggle" && e.widget_key === "repo_remember_base") {
    d.rememberBase = typeof payload.checked === "boolean" ? payload.checked : !d.rememberBase;
    renderRepoDialog(pd);
    return;
  }
  if (e.event_type === "change" && e.widget_key === "repo_remote_choice") {
    d.useOrigin = payload.index !== 1;
    renderRepoDialog(pd);
    return;
  }
  if (e.event_type === "change" && e.widget_key === "repo_machine") {
    const idx = payload.index;
    const opt = typeof idx === "number" ? repoMachineOptions(pd, d)[idx] : undefined;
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
          pd.panel?.setValue("repo_path", "", 0);
        } else if (!d.pathTouched) {
          // The other machine's clone folder.
          urlPathFollowsName(pd, d);
        }
        void recheckRepoPath(pd);
      } else {
        repoDialogShow(pd, d.repoId, opt.key);
      }
      renderRepoDialog(pd);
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
      scheduleRepoPathCheck(pd);
      renderRepoDialog(pd);
    } else if (e.widget_key === "repo_url") {
      // The name follows the URL, and the Path follows the name into the
      // default clone location, until the user types their own.
      if (!d.nameTouched) {
        d.name = fieldOf(repoNameFromRemote(d.url.value));
        pd.panel?.setValue("repo_name", d.name.value, d.name.cursor);
      }
      if (!d.pathTouched) urlPathFollowsName(pd, d);
      d.urlCheck = { state: "idle", text: "" };
      scheduleRepoUrlCheck(pd);
      renderRepoDialog(pd);
    } else if (e.widget_key === "repo_name") {
      d.nameTouched = true;
      if (d.addFrom === "url" && !d.pathTouched) urlPathFollowsName(pd, d);
      renderRepoDialog(pd);
    } else if (e.widget_key === "repo_set_remote") {
      renderRepoDialog(pd);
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
      mountRepoPanel(pd);
      return;
    case "repo_add_machine":
      // Add Machine, then back here with the new machine selected.
      pd.waitingForMachine = d;
      if (pd.panel) {
        pd.panel.unmount();
        pd.panel = null;
      }
      pd.dialog = null;
      openMachineDialog(pd.machineDialog, null, (savedKey) => resumeRepoDialogAfterMachine(pd, savedKey));
      return;
    case "repo_clone_add":
      // The button's label already says it clones: no second question.
      d.saveAfterClone = true;
      void runRepoClone(pd);
      return;
    case "repo_set_remote_btn":
      d.setRemote = fieldOf("");
      renderRepoDialog(pd);
      pd.panel?.setFocusKey("repo_set_remote");
      return;
    case "repo_clone_cancel":
      void cancelRepoClone(pd);
      return;
    case "repo_save":
      saveRepoDialog(pd);
      return;
    case "repo_cancel":
      // Cancel means stop: a clone this Add started is stopped with it.
      if (d.cloning) void cancelRepoClone(pd);
      if (d.mode === "add" && !d.form.setAside && loadRepositories(pd.projects).length > 0) {
        d.mode = "manage";
        d.repoId = loadRepositories(pd.projects)[0].id;
        repoDialogShow(pd, d.repoId, d.machineKey);
        mountRepoPanel(pd);
        return;
      }
      closeRepoDialog(pd);
      return;
    case "repo_remove":
      d.confirmRemove = true;
      renderRepoDialog(pd);
      pd.panel?.setFocusKey("repo_remove_no");
      return;
    case "repo_remove_no":
      d.confirmRemove = false;
      renderRepoDialog(pd);
      pd.panel?.setFocusKey("repo_remove");
      return;
    case "repo_remove_yes": {
      if (!d.repoId) return;
      removeRepository(pd.projects, d.repoId);
      const next = loadRepositories(pd.projects)[0]?.id ?? null;
      repoDialogShow(pd, next, d.machineKey);
      renderRepoDialog(pd);
      return;
    }
    case "repo_done":
      closeRepoDialog(pd);
      return;
    case "repo_new_here":
      newWorkspaceOnRepo(pd);
      return;
  }
}

// Hand `e` to the Projects dialog if it is that panel's; false when it is not.
export function routeRepoDialogEvent(pd: ProjectsDialog, e: WidgetEvt): boolean {
  if (!(pd.panel && pd.dialog && e.panel_id === pd.panel.id())) return false;
  handleRepoDialogEvent(pd, e);
  return true;
}

// `⏎ New workspace here`: the launch form on this repository and machine.
function newWorkspaceOnRepo(pd: ProjectsDialog): void {
  const d = pd.dialog;
  if (!d || !d.repoId) return;
  const repoId = d.repoId;
  const key = d.machineKey;
  if (d.form.setAside?.point(repoId, key)) {
    closeRepoDialog(pd);
    return;
  }
  detachPlace(d.place);
  if (pd.panel) {
    pd.panel.unmount();
    pd.panel = null;
  }
  pd.dialog = null;
  d.form.openOn(repoId, key);
}

// Back from Add Machine (opened by `+ Add machine…`): the dialog as it was,
// on the machine just saved.
function resumeRepoDialogAfterMachine(pd: ProjectsDialog, savedKey: string | null): void {
  const d = pd.waitingForMachine;
  pd.waitingForMachine = null;
  if (!d) return;
  pd.dialog = d;
  invalidateMachines(pd.machines);
  if (savedKey) {
    d.machineKey = savedKey;
    d.path = fieldOf(repoById(pd.projects, d.repoId)?.clones[savedKey] ?? "");
  }
  mountRepoPanel(pd);
  pd.panel?.setFocusKey("repo_path");
  void recheckRepoPath(pd);
}

// The Projects dialog's mode and keys; call once at startup.
export function registerProjectsDialog(pd: ProjectsDialog): void {
  editor.defineMode(REPOS_MODE, REPOS_MODE_BINDINGS, true, true);
  // Ctrl+Enter: Add Repository saves; managing has nothing to save, so it is Done.
  registerHandler("orchestrator_repos_save", () => {
    const d = pd.dialog;
    if (d?.place) void placeGo(pd, d.place, repoPlaceHost(pd, d));
    else if (d?.mode === "manage") closeRepoDialog(pd);
    else saveRepoDialog(pd);
  });
  registerHandler("orchestrator_repos_enter", () => {
    const d = pd.dialog;
    if (!d || !pd.panel) return;
    const focus = pd.panel.focusKey();
    // In a machine row's question, Enter on its text answers it.
    if (d.place && (focus === "place_folder" || focus === "place_clone_path")) {
      void placeGo(pd, d.place, repoPlaceHost(pd, d));
      return;
    }
    // Enter on a text field saves (Add Repository) or checks the path now
    // (managing, which saves once the check passes). A button, the dropdown
    // and a list row answered their own Enter before this binding.
    if (["repo_path", "repo_url", "repo_name", "repo_clone_new_to"].includes(focus)) {
      if (focus === "repo_url") {
        void checkRepoUrl(pd);
        return;
      }
      if (d.mode === "manage") {
        if (focus === "repo_path") void recheckRepoPath(pd);
        return;
      }
      saveRepoDialog(pd);
    }
  });
  registerHandler("orchestrator_repos_escape", () => {
    const d = pd.dialog;
    if (!d || !pd.panel) return;
    // Esc closes a folder browser first, then drops the question, then closes
    // the dialog. Like the `[×]`, it never stops a clone: one still running
    // finishes in the background, and its Cancel button is what stops it.
    if (d.place) {
      if (!d.place.browse.close()) dropPlace(d.place, repoPlaceHost(pd, d));
      return;
    }
    if (d.browse.close()) return;
    closeRepoDialog(pd);
  });
  registerHandler("orchestrator_repos_backspace", () => {
    const d = pd.dialog;
    if (!d || !pd.panel) return;
    // In a browser, Backspace goes up a folder.
    const focus = pd.panel.focusKey();
    if (d.place?.browse.up(focus)) return;
    d.browse.up(focus);
  });
}
