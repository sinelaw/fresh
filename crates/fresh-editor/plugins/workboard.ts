/// <reference path="./lib/fresh.d.ts" />

/**
 * Workboard — named boards of cards, on one full-screen panel. A card is the
 * same thing whatever it stands for: an Orchestrator workspace, a coding
 * agent running outside the editor, a session found in history, a task the
 * user wrote down, or anything another plugin lists. Each of those is a
 * *backend* implementing one interface (`WorkboardSource`, registered with
 * `registerSource`); the board knows nothing more about any of them than
 * what that interface says.
 *
 * A board has columns the user edits and picks which backends feed it. The
 * editor starts with two: **Agents** (workspaces and every agent session, in
 * Backlog / Needs me / Working / Review / Shipped, placed by agent state) and
 * **Tasks** (hand-made cards in To do / Doing / Done). A board fed by agents
 * also has the agent lenses:
 *
 *   Inbox     what needs you first: waiting agents, then finished work to
 *             review, then what is running, then what is parked
 *   Projects  grouped by the repo each one works in
 *   Folders   the folders of the backends that file theirs (the dock's)
 *   Board     the board's columns
 *
 * Plus a status-bar beacon (`● 2 waiting  ✓ 1 done`) that is empty while
 * nothing needs you; clicking it jumps to the agent that has waited longest.
 *
 * The editor's own backends: `workspaces` (the Orchestrator's), `external`
 * (agents running outside the editor, from `live-sessions` through the
 * Orchestrator), `detected` (sessions a scan found, from `agent-discovery`)
 * and `tasks` (hand-made cards, saved with the editor). Projects are resolved
 * by `lib/project_identity.ts`, as the session scan resolves them. Sorting,
 * grouping and layout are pure and live in the plugin's own modules:
 * `workboard/model.ts`, `workboard/view.ts`, and the backends' mappings in
 * `workboard/workspaces.ts`, `workboard/sources.ts` and `workboard/tasks.ts`.
 */

import type { LiveSession } from "./lib/live_sessions.ts";
import { LOCAL_AUTHORITY } from "./lib/open_outside.ts";
import { resolveProjects } from "./lib/project_identity.ts";
import { FloatingWidgetPanel, focusAdvance, type WidgetSpec } from "./lib/widgets.ts";
import { WindowMachines } from "./lib/window_machines.ts";
import {
  type AgentState,
  beaconText,
  type BoardDef,
  boardColumns,
  boardIncludes,
  type Card,
  cardKey,
  type ColumnDef,
  columnOf,
  type FolderLike,
  freshId,
  groupsFor,
  isLensId,
  type LensId,
  lensesFor,
  nextAttention,
  normalizeBoard,
  normalizeSaved,
  type OutsideOpen,
  outsideOpenText,
  parseDue,
  parseFolderGroupId,
  parseLabels,
  pinFor,
  pinOf,
  setPin,
  type SavedState,
  sortBoards,
  type SourceFolders,
  stateOf,
  taskColumns,
  type TaskFields,
  trackSince,
  type Translate,
  type WorkboardApi,
  type WorkboardItem,
  type WorkboardSource,
  withoutCovered,
} from "./workboard/model.ts";
import { claudeTranscriptFolder, detectedItemId, detectedItems, liveSessionItem, parseDetectedItemId } from "./workboard/sources.ts";
import {
  createTask,
  moveTask,
  normalizeTasks,
  rehomeTasks,
  removeTask,
  type Task,
  taskItem,
  updateTask,
} from "./workboard/tasks.ts";
import {
  ADD_KEY,
  BOARD_EDIT_KEY,
  BOARD_KEY,
  BOARD_PICK_KEY,
  CARD_TREE_KEYS,
  cardItemKey,
  cardKeyOf,
  COLUMNS_KEY,
  groupIdOf,
  groupItemKey,
  KEYED_COMMANDS,
  LENS_TABS_KEY,
  LIST_KEY_PREFIX,
  listKey,
  MAX_COLUMNS,
  PAGE_KEYS,
  type PageView,
  panelSpec,
  treeItemKeys,
} from "./workboard/view.ts";
import { workspaceItem, type WorkspaceLike, workspaceState } from "./workboard/workspaces.ts";

const editor = getEditor();

/** `editor.t`, as the pure modules take it: they word the board, and run
 *  without an editor in the unit tests. */
const t: Translate = (key, args) => editor.t(key, args);

// ── The Orchestrator's surface, as far as the workspaces backend uses it ───

interface OrchestratorLike {
  listWorkspaces(): WorkspaceLike[];
  listFolders(): FolderLike[];
  getWorkspace(target: string | number): { explain?: { question?: string | null } } | null;
  focusWorkspace(target: string | number, options?: { asJump?: boolean }): Promise<boolean>;
  moveWorkspace(target: string | number, folderId: string | null): boolean;
  /** Agents running outside the editor that no workspace stands for. */
  listExternalSessions?(): LiveSession[];
  openExternalSession?(key: string): Promise<boolean>;
  externalSessionOpensOutside?(key: string): OutsideOpen | null;
}

/** Looked up on every use: plugins load in no fixed order, and the
 *  Orchestrator can be turned off and on while the editor runs. */
function orchestrator(): OrchestratorLike | null {
  return editor.getPluginApi("orchestrator") as OrchestratorLike | null;
}

// ── State ──────────────────────────────────────────────────────────────────

const STATE_KEY = "state";
const MODE = "workboard";
const TICK_MS = 1000;
const BEACON = "attention";

// ── What the board saves ─────────────────────────────────────────────────
//
// **One record per key.** Each board is saved under `board:<id>`, each task
// under `task:<id>`, and which board is up under `current`. The editor merges
// a plugin's saved state into its file key by key, so with one record per
// key a save touches only the records this editor changed: two editors open
// at once (two projects) cannot overwrite each other's boards or cards, as
// they did while every board and every card shared one key. Each still sees
// the other's new records the next time it starts.

const CURRENT_KEY = "current";
const BOARD_PREFIX = "board:";
const TASK_PREFIX = "task:";
/** The tasks as the first version of task cards saved them: one list. */
const LEGACY_TASKS_KEY = "tasks";
/** What this editor last read or wrote under each key (as JSON), so a save
 *  writes only what changed and deletes only what this editor removed. */
const written = new Map<string, string>();

function records(prefix: string): unknown[] {
  return editor.getGlobalStateKeys()
    .filter((k) => k.startsWith(prefix))
    .map((k) => editor.getGlobalState(k));
}

/** The saved boards. With none saved yet, the boards an older Workboard
 *  saved under `state` (or the two every user starts with) — read, and
 *  never written back: an older editor still reads that key as its own. */
function loadSaved(): SavedState {
  const boards = sortBoards(records(BOARD_PREFIX).map(normalizeBoard).filter((b): b is BoardDef => b !== null));
  if (boards.length === 0) return normalizeSaved(editor.getGlobalState(STATE_KEY), t);
  for (const b of boards) written.set(`${BOARD_PREFIX}${b.id}`, JSON.stringify(b));
  const cur = editor.getGlobalState(CURRENT_KEY);
  if (typeof cur === "string") written.set(CURRENT_KEY, cur);
  return { version: 2, board: typeof cur === "string" && boards.some((b) => b.id === cur) ? cur : boards[0].id, boards };
}

/** Write every record of `want` (key → value) that differs from what was
 *  last written, and delete the keys under `prefix` this editor wrote that
 *  `want` no longer has. */
function writeRecords(prefix: string, want: Map<string, unknown>): void {
  for (const [k, v] of want) {
    const json = JSON.stringify(v);
    if (written.get(k) === json) continue;
    editor.setGlobalState(k, v);
    written.set(k, json);
  }
  for (const k of [...written.keys()]) {
    if (k.startsWith(prefix) && !want.has(k)) {
      editor.setGlobalState(k, null);
      written.delete(k);
    }
  }
}

// **Read once the editor has handed the saved state over, and never
// before.** While this module loads, the editor may not have copied its
// saved plugin state into the plugin runtime yet; a read then finds
// nothing, and a write then would put the defaults over what was saved.
// So the board starts from the defaults in memory, reads what was saved on
// `ready` (or when it is first opened, if that comes sooner), and writes
// nothing until it has.
let saved: SavedState = normalizeSaved(undefined, t);
let loaded = false;

function ensureLoaded(): void {
  if (loaded) return;
  loaded = true;
  saved = loadSaved();
  tasks = loadTasks();
}
let since = new Map<string, { state: AgentState | null; since: number }>();
/** The current board's cards. */
let cards: Card[] = [];
/** Every backend's cards, whatever board is up: what the beacon counts and
 *  Next Waiting Agent jumps among. */
let everyCard: Card[] = [];
let panel: FloatingWidgetPanel | null = null;
/** Which card each tree's cursor is on (tree key → card key, the Board's
 *  too), from the host's `select` events and from `reveal`: the card, not
 *  the row, is what the keys act on. The host's cursor follows its item as
 *  the cards move; `syncHost` moves it on when that card leaves the tree. */
const selected = new Map<string, string>();
/** What `syncHost` last told the host, per tree: the item the cursor is on
 *  and the open groups. A host-side change (an arrow key, a fold) arrives as
 *  an event and updates these too, so nothing is pushed back needlessly. */
const pushed = new Map<string, string>();
const pushedOpen = new Map<string, string>();
/** A list tree whose cursor is on a group heading, by tree: the heading's
 *  item key. Set from `select`, cleared when a card is selected; while set,
 *  `syncHost` keeps the cursor on the heading rather than putting it back
 *  on the card last selected. */
const onHeading = new Map<string, string>();
/** Groups the user folded, from `expand` events, so a group appearing
 *  later does not reset the others. */
const collapsed = new Set<string>();
/** Each tree's item keys in the last spec pushed, to read an event's
 *  `index` back to the item it names. */
let itemKeysByTree = new Map<string, string[]>();
/** The last spec pushed, to skip identical repaints. */
let lastFrame = "";

function save(): void {
  ensureLoaded();
  writeRecords(BOARD_PREFIX, new Map(saved.boards.map((b) => [`${BOARD_PREFIX}${b.id}`, b])));
  if (written.get(CURRENT_KEY) !== saved.board) {
    editor.setGlobalState(CURRENT_KEY, saved.board);
    written.set(CURRENT_KEY, saved.board);
  }
}

function currentBoard(): BoardDef {
  return saved.boards.find((b) => b.id === saved.board) ?? saved.boards[0];
}

// ── Backends ───────────────────────────────────────────────────────────────

const sources = new Map<string, WorkboardSource>();
/** When each source last had `refresh` called. */
const refreshedAt = new Map<string, number>();
const DEFAULT_REFRESH_MS = 30_000;
/** Opening the board refreshes any source this stale. */
const OPEN_REFRESH_MS = 10_000;

function registerSource(source: WorkboardSource): () => void {
  sources.set(source.id, source);
  refreshedAt.delete(source.id);
  // Only with the board up: the editor's own backends register while this
  // module loads, before the state a refresh reads exists. The next tick
  // lists them anyway.
  if (panel) {
    refreshSources();
    refresh();
    render();
  }
  return () => {
    if (sources.get(source.id) !== source) return;
    sources.delete(source.id);
    refreshedAt.delete(source.id);
    refresh();
    render();
  };
}

/** Ask each source for fresh items once its interval (or `maxAge`, when
 *  given) has passed; redraw as each answers. */
function refreshSources(maxAge?: number): void {
  const now = Date.now();
  for (const src of sources.values()) {
    if (!src.refresh) continue;
    const last = refreshedAt.get(src.id);
    if (last !== undefined && now - last < (maxAge ?? src.refreshMs ?? DEFAULT_REFRESH_MS)) continue;
    refreshedAt.set(src.id, now);
    void Promise.resolve()
      .then(() => src.refresh!())
      .catch((e) => editor.debug(`workboard: source ${src.id} failed to refresh: ${e}`))
      .finally(() => {
        refresh();
        paintBeacon();
        render();
      });
  }
}

/** A backend's call, guarded: one backend failing must not take the board
 *  down with it. */
function guarded<T>(src: WorkboardSource, what: string, f: () => T, fallback: T): T {
  try {
    return f();
  } catch (e) {
    editor.debug(`workboard: source ${src.id} failed to ${what}: ${e}`);
    return fallback;
  }
}

// The workspaces backend: the Orchestrator's workspaces. What a workspace
// says about itself is `workboard/workspaces.ts`'s; here is only which API
// to ask and how to open or file one.

/** How to reach each listed workspace, by its item id. */
const workspaceTargets = new Map<string, WindowId>();

registerSource({
  id: "workspaces",
  label: t("source.workspaces"),
  kind: "running",
  list: () => {
    const orch = orchestrator();
    if (!orch) return [];
    workspaceTargets.clear();
    return orch.listWorkspaces()
      .filter((w) => w.kind !== "discovered")
      .map((ws) => {
        // Only the open board shows questions, and each one costs the
        // Orchestrator a full listing: the beacon needs none.
        let question: string | null = null;
        if (panel && ws.kind !== "pending" && workspaceState(ws) === "blocked") {
          try {
            question = orch.getWorkspace(ws.workspaceId)?.explain?.question?.trim() || null;
          } catch {
            question = null;
          }
        }
        const machine = ws.backend ? `window:${ws.workspaceId}` : "local";
        const item = workspaceItem(ws, question, machine, t);
        workspaceTargets.set(item.id, ws.workspaceId);
        return item;
      });
  },
  open: async (id, options) => {
    const target = workspaceTargets.get(id);
    if (target === undefined) return t("reason.gone");
    const ok = await orchestrator()?.focusWorkspace(target, options?.asJump ? { asJump: true } : undefined);
    return ok ? null : "";
  },
  folders: () => orchestrator()?.listFolders() ?? [],
  file: (id, folderId) => {
    const target = workspaceTargets.get(id);
    if (target === undefined) return t("reason.gone");
    orchestrator()?.moveWorkspace(target, folderId);
    return null;
  },
});

/** Agents running outside the editor: the `live-sessions` plugin finds them
 *  and the Orchestrator keeps those no workspace stands for, as its dock
 *  lists them. Opening one does what the dock row's Open does. */
registerSource({
  id: "external",
  label: t("source.external"),
  kind: "running",
  list: () => (orchestrator()?.listExternalSessions?.() ?? []).map(liveSessionItem),
  refresh: () => (editor.getPluginApi("live-sessions") as { refresh(): Promise<void> } | null)?.refresh(),
  refreshMs: 60_000,
  open: async (key) => {
    const ok = await orchestrator()?.openExternalSession?.(key);
    return ok ? null : t("reason.not_running");
  },
  // A Codex Cloud task opens its page in the browser, a Desktop session
  // its app: nothing in the editor to close the board onto.
  opensOutside: (key) => orchestrator()?.externalSessionOpensOutside?.(key) ?? null,
});

/** The Claude transcript folder of each found session that recorded no
 *  directory, by item id: what `withoutCovered` matches it on. */
const detectedFolders = new Map<string, string>();

/** Sessions the `agent-discovery` scan found on disk or in a multiplexer,
 *  on every reachable machine. Opening one imports it, as the Import
 *  sessions dialog's Enter does. */
registerSource({
  id: "detected",
  label: t("source.detected"),
  kind: "history",
  list: () => {
    const found = editor.getPluginApi("agent-discovery")?.detectedSessions() ?? [];
    detectedFolders.clear();
    for (const d of found) {
      const folder = claudeTranscriptFolder(d);
      if (folder) detectedFolders.set(detectedItemId(d), folder);
    }
    return detectedItems(found, Date.now());
  },
  refresh: () => editor.getPluginApi("agent-discovery")?.scan(),
  refreshMs: 5 * 60_000,
  open: (id) => {
    const api = editor.getPluginApi("agent-discovery");
    const ref = parseDetectedItemId(id);
    if (!api || !ref) return t("reason.no_import");
    return api.importSession(ref.machineKey, ref.sessionId, ref.tool || undefined);
  },
});

// The tasks backend: cards the user makes, saved with the editor (the same
// on every project). Its records and their operations are
// `workboard/tasks.ts`'s.

function loadTasks(): Task[] {
  const own = normalizeTasks(records(TASK_PREFIX));
  for (const t of own) written.set(`${TASK_PREFIX}${t.id}`, JSON.stringify(t));
  // Tasks saved as one list move to a key each, and the list goes.
  const legacy = normalizeTasks(editor.getGlobalState(LEGACY_TASKS_KEY)).filter((t) => !own.some((o) => o.id === t.id));
  for (const t of legacy) {
    editor.setGlobalState(`${TASK_PREFIX}${t.id}`, t);
    written.set(`${TASK_PREFIX}${t.id}`, JSON.stringify(t));
  }
  if (editor.getGlobalState(LEGACY_TASKS_KEY) !== undefined) editor.setGlobalState(LEGACY_TASKS_KEY, null);
  return [...own, ...legacy].sort((a, b) => a.created - b.created || a.id.localeCompare(b.id));
}

let tasks: Task[] = [];

function setTasks(next: Task[]): void {
  ensureLoaded();
  tasks = next;
  writeRecords(TASK_PREFIX, new Map(tasks.map((t) => [`${TASK_PREFIX}${t.id}`, t])));
}

registerSource({
  id: "tasks",
  label: t("source.tasks"),
  kind: "tasks",
  list: () => tasks.map(taskItem),
  move: (id, column, before) => {
    setTasks(moveTask(tasks, id, column, Date.now(), before));
    return true;
  },
  create: (board, column, fields) => {
    const made = createTask(tasks, board, column, fields, Date.now());
    setTasks(made.tasks);
    return made.id;
  },
  update: (id, fields) => setTasks(updateTask(tasks, id, fields, Date.now())),
  remove: (id) => setTasks(removeTask(tasks, id)),
});

// ── Cards ──────────────────────────────────────────────────────────────────

/** Refresh `cards` (the board's) and `everyCard` from every backend. */
function refresh(): void {
  const board = currentBoard();
  const listed: Card[] = [];
  const now = Date.now();
  for (const src of sources.values()) {
    const items = guarded(src, "list", () => src.list(), [] as WorkboardItem[]);
    for (const item of items) {
      const key = cardKey(src.id, item.id);
      const aliases = item.aliases?.map((a) => cardKey(src.id, a));
      listed.push({ key, source: src.id, kind: src.kind, item: withProject(item), since: now, pin: null, ...(aliases ? { aliases } : {}) });
    }
  }
  const all = withoutCovered(listed, (c) => (c.source === "detected" ? detectedFolders.get(c.item.id) ?? null : null));
  since = trackSince(since, all, now);
  for (const c of all) c.since = since.get(c.key)?.since ?? now;
  everyCard = all;
  cards = all
    .filter((c) => boardIncludes(board, { id: c.source, kind: c.kind }))
    .filter((c) => c.item.board === undefined || c.item.board === board.id)
    .map((c) => ({ ...c, pin: pinOf(board, c) }));
}

function cardByKey(key: string | null | undefined): Card | null {
  return key ? cards.find((c) => c.key === key) ?? null : null;
}

// ── Projects ──────────────────────────────────────────────────────────────

/** Each directory's project, by `machine\ndirectory`, as
 *  `lib/project_identity.ts` resolves it: every checkout of a repository,
 *  wherever it sits, under its remote. Until it answers, a card is grouped
 *  by its directory. */
const projects = new Map<string, { id: string; label: string }>();
/** When each `machine\ndirectory` was last asked: a repository can gain a
 *  remote, so the answer is asked for again after `RESOLVE_AGAIN_MS`. */
const askedAt = new Map<string, number>();
const RESOLVE_AGAIN_MS = 60_000;
/** Machines with a resolution in flight: one at a time per machine. */
const resolving = new Set<string>();
const windowMachines = new WindowMachines(editor);
editor.on("window_closed", ({ id }) => windowMachines.close(id));
let localMachine: Promise<FreshMachine> | null = null;

/** The machine an item's directory is on: this computer unless the item
 *  says otherwise, or runs elsewhere (a cloud session, an SSH host's) — then
 *  its backend names its project, if anyone does. */
function machineOf(item: WorkboardItem): string | null {
  if (item.machine !== undefined) return item.machine;
  return item.where ? null : "local";
}

function openMachine(machine: string): Promise<FreshMachine> {
  if (machine.startsWith("window:")) return windowMachines.get(machine.slice("window:".length));
  if (!localMachine) {
    localMachine = editor.openMachine(LOCAL_AUTHORITY);
    localMachine.catch(() => (localMachine = null));
  }
  return localMachine;
}

/** `item` with its project, when resolved; a resolution is started for its
 *  directory when it is due. A backend's own project stands. */
function withProject(item: WorkboardItem): WorkboardItem {
  if (item.project || !item.cwd) return item;
  const machine = machineOf(item);
  if (machine === null) return item;
  const project = projects.get(`${machine}\n${item.cwd}`);
  // Asked again even when an answer is cached: `queueResolve` waits out
  // `RESOLVE_AGAIN_MS`, and a repository that has since gained a remote
  // moves under it.
  queueResolve(machine, item.cwd);
  return project ? { ...item, project } : item;
}

const dueByMachine = new Map<string, Set<string>>();

function queueResolve(machine: string, dir: string): void {
  const k = `${machine}\n${dir}`;
  if ((askedAt.get(k) ?? -Infinity) + RESOLVE_AGAIN_MS > Date.now()) return;
  const due = dueByMachine.get(machine) ?? new Set<string>();
  due.add(dir);
  dueByMachine.set(machine, due);
  pumpResolve(machine);
}

/** Resolve every directory due on `machine` in one batch: one round of
 *  file reads, two for linked worktrees. */
function pumpResolve(machine: string): void {
  const due = dueByMachine.get(machine);
  if (resolving.has(machine) || !due || due.size === 0) return;
  dueByMachine.delete(machine);
  const dirs = [...due];
  const now = Date.now();
  for (const d of dirs) askedAt.set(`${machine}\n${d}`, now);
  resolving.add(machine);
  void openMachine(machine)
    .then((m) => resolveProjects(m, dirs))
    .then((found) => {
      for (const [dir, p] of found) projects.set(`${machine}\n${dir}`, { id: p.id, label: p.label });
      refresh();
      render();
    })
    .catch((e) => editor.debug(`workboard: resolving projects on ${machine} failed: ${e}`))
    .finally(() => {
      resolving.delete(machine);
      pumpResolve(machine);
    });
}

// ── Beacon ─────────────────────────────────────────────────────────────────

editor.defineConfigBoolean("status_bar_beacon", {
  default: true,
  description:
    "Show how many agents are waiting on you, and how many finished, in the status bar. Empty when nothing needs you; click it to jump there.",
});

editor.registerStatusBarElement(BEACON, t("statusbar.beacon"));
const beaconToken = `{${editor.pluginName()}:${BEACON}}`;

function beaconEnabled(): boolean {
  const cfg = (editor.getPluginConfig() ?? {}) as { status_bar_beacon?: boolean };
  return cfg.status_bar_beacon !== false;
}

/** Put the beacon on the status bar's right for this run, unless the user
 *  already placed it (or turned it off). Written to the runtime layer, not
 *  to config.json, so turning the setting off removes it at next start. */
function placeBeacon(): void {
  if (!beaconEnabled()) return;
  const bar = editor.getConfig().editor?.status_bar ?? {};
  const placed = [...(bar.left ?? []), ...(bar.right ?? [])].includes(beaconToken);
  if (!placed) editor.setSetting("editor.status_bar.right", [beaconToken, ...(bar.right ?? [])]);
}

function paintBeacon(): void {
  const buf = editor.getActiveBufferId();
  if (!buf) return;
  editor.setStatusBarValue(buf, BEACON, beaconEnabled() ? beaconText(everyCard, t) : "");
}

/** Jump to the agent that has waited longest, else the oldest finished
 *  work nobody has looked at. */
async function jumpNext(): Promise<void> {
  refresh();
  const card = nextAttention(everyCard);
  if (!card) {
    editor.setStatus(t("status.nothing_needs_you"));
    return;
  }
  // As a jump, so Orchestrator: Jump Back returns to where this came from.
  await sources.get(card.source)?.open?.(card.item.id, { asJump: true });
}

// ── The board panel ───────────────────────────────────────────────────────

/** A notice shown on the board until `until` (epoch ms): why a card did
 *  not open. The board covers the status bar, so it says so itself. */
let notice: { text: string; until: number; info?: boolean } | null = null;
const NOTICE_MS = 8000;

function say(text: string, info = false): void {
  editor.setStatus(t("status.say", { text }));
  notice = { text, until: Date.now() + NOTICE_MS, info };
  render();
}

/** Whether the user turned on Nerd Font icons: the board draws its tabs,
 *  marks and fields from them when so, plain Unicode otherwise. */
function nerdFont(): boolean {
  const cfg = (editor.getConfig() ?? {}) as { editor?: { nerd_font_icons?: boolean } };
  return cfg.editor?.nerd_font_icons === true;
}

/** Every backend as a board's lenses and settings ask about it. */
function sourceInfo() {
  return [...sources.values()].map((s) => ({ id: s.id, kind: s.kind, hasFolders: !!s.folders }));
}

/** The lenses the current board offers. */
function boardLenses(): LensId[] {
  return lensesFor(currentBoard(), sourceInfo());
}

/** The lens the current board shows: its own, while it offers it. */
function currentLens(): LensId {
  const lenses = boardLenses();
  const b = currentBoard();
  return lenses.includes(b.lens) ? b.lens : lenses[0];
}

/** The backends that file the current board's cards in folders. */
function filing(): SourceFolders[] {
  const board = currentBoard();
  const out: SourceFolders[] = [];
  for (const s of sources.values()) {
    if (!s.folders || !boardIncludes(board, s)) continue;
    out.push({ source: s.id, folders: guarded(s, "list folders", () => s.folders!(), [] as FolderLike[]) });
  }
  return out;
}

/** A backend cards can be made in, on the current board. */
function taskSource(): WorkboardSource | null {
  const board = currentBoard();
  for (const s of sources.values()) {
    if (s.kind === "tasks" && s.create && boardIncludes(board, s)) return s;
  }
  return null;
}

/** The card the cursor was last on, if this lens shows it: the Inbox,
 *  say, files no hand-made card, and one it does not show is not under
 *  the cursor (nor a card to land back on). */
function shownCurrent(): Card | null {
  const card = cardByKey(current);
  if (!card || currentLens() === "board") return card;
  return groupsFor(currentLens(), cards, currentBoard(), filing(), t).some((g) => g.cards.some((c) => c.key === card.key))
    ? card
    : null;
}

/** What the hints say about the card under the cursor. */
function focusedInfo() {
  const card = shownCurrent();
  if (!card) return null;
  return {
    deletable: !!sources.get(card.source)?.remove,
    pinned: currentLens() === "board" && pinOf(currentBoard(), card) !== null,
  };
}

function viewInput() {
  const now = Date.now();
  if (notice && notice.until <= now) notice = null;
  return {
    board: currentBoard(),
    boards: saved.boards.map((b) => ({ id: b.id, name: b.name })),
    lenses: boardLenses(),
    lens: currentLens(),
    cards,
    filing: filing(),
    now,
    selected,
    collapsed,
    notice: notice?.text ?? null,
    noticeIsInfo: notice?.info ?? false,
    nerd: nerdFont(),
    page: pageView(),
    canAdd: taskSource() !== null,
    focused: focusedInfo(),
    asking: asking !== null,
    width: editor.getScreenSize().width,
    textWidth: (s: string) => editor.stringWidth(s),
    keys: keyLabels(),
    t,
  };
}

/** The keys of the board's commands the view shows, as the editor names
 *  them: what the user bound, in the editor's spelling (`Alt+A`). */
function keyLabels(): Record<string, string> {
  const out: Record<string, string> = {};
  for (const command of KEYED_COMMANDS) {
    const k = editor.getKeybindingLabel(command, MODE);
    if (k) out[command] = k;
  }
  return out;
}

/** The board the header's switch shows, as last told to the host (or as
 *  the host reported it after a pick). Once the switch has been used the
 *  host keeps its own choice and reads the spec's no more, so a board
 *  changed any other way (`[` `]`, a script, a delete) is pushed to it. */
let pushedPick = -1;

function render(): void {
  if (!panel) return;
  const spec: WidgetSpec = panelSpec(viewInput());
  const frame = JSON.stringify(spec);
  if (frame !== lastFrame) {
    lastFrame = frame;
    itemKeysByTree = treeItemKeys(spec);
    panel.update(spec);
    syncHost();
  }
  const pick = saved.boards.findIndex((b) => b.id === saved.board);
  if (pick !== pushedPick) {
    panel.setDropdown(BOARD_PICK_KEY, pick);
    pushedPick = pick;
  }
}

/** Forget what the host was told, so the next `syncHost` tells it all:
 *  for a fresh panel, or once the trees' cards are a different set. */
function resetHostSync(): void {
  pushed.clear();
  pushedOpen.clear();
  pushedPick = -1;
}

/** Tell the host to put `tree`'s cursor on `item`, unless it was told. */
function pushSelection(tree: string, item: string): void {
  if (!panel || pushed.get(tree) === item) return;
  panel.mutate({ kind: "setSelectedKey", widgetKey: tree, key: item });
  pushed.set(tree, item);
}

/** Bring each tree's host-side cursor and folds into line with the cards.
 *
 *  Once a tree has state of its own the host keeps it and stops reading the
 *  spec's `selectedIndex` / `expandedKeys` (as `pkg.ts` documents), so a
 *  re-render alone cannot move them: a group that appears later stays
 *  folded, and a cursor whose card left the tree stays on its row. Each
 *  tree's cursor goes on its card — the first card when its card has left
 *  the tree — and its folds are pushed when the groups change. */
function syncHost(): void {
  if (!panel) return;
  for (const [tree, keys] of itemKeysByTree) {
    const list = tree.startsWith(LIST_KEY_PREFIX);
    if (list) {
      const open = keys.filter((k) => {
        const g = groupIdOf(k);
        return g !== null && !collapsed.has(g);
      });
      const sig = open.join("\n");
      if (pushedOpen.get(tree) !== sig) {
        panel.mutate({ kind: "setExpandedKeys", widgetKey: tree, keys: open });
        pushedOpen.set(tree, sig);
      }
    }
    const want = selected.get(tree);
    const heading = onHeading.get(tree);
    let row = heading !== undefined ? keys.indexOf(heading) : -1;
    if (row < 0) {
      onHeading.delete(tree);
      row = want ? keys.indexOf(cardItemKey(want)) : -1;
    }
    if (row < 0) {
      selected.delete(tree);
      row = keys.findIndex((k) => cardKeyOf(k) !== null);
      if (row < 0) continue;
      selected.set(tree, cardKeyOf(keys[row])!);
    }
    // A card inside a folded group is not on screen: leave the cursor where
    // the host has it rather than put it on a hidden row. (A folded
    // heading is on screen.)
    if (list && groupIdOf(keys[row]) === null && insideFolded(keys, row)) continue;
    pushSelection(tree, keys[row]);
  }
  const want = selected.get(BOARD_KEY);
  if (currentLens() === "board" && want && cardByKey(want)) pushSelection(BOARD_KEY, want);
}

/** Whether row `row` of a list tree sits under a folded group heading. */
function insideFolded(keys: readonly string[], row: number): boolean {
  for (let i = row; i >= 0; i--) {
    const g = groupIdOf(keys[i]);
    if (g !== null) return collapsed.has(g);
  }
  return false;
}

/** The card the cursor is on, whichever lens shows it: what a lens switch
 *  keeps the cursor on. Set from every `select` the host reports and by
 *  `reveal`. */
let current: string | null = null;

/** The tree `card` shows in, on the current lens. */
function treeOf(card: Card): string {
  const lens = currentLens();
  return lens === "board" ? BOARD_KEY : listKey(lens);
}

/** Put the cursor on `card` in the tree that shows it, unfold the group it
 *  sits in, and focus that tree — the host scrolls the selection into view.
 *  With `keepFolds` (a lens switch, a reopen: the cursor only stays with
 *  its card) a folded group stays folded and the cursor rests on its
 *  heading instead. */
function reveal(card: Card, keepFolds = false): void {
  if (!panel) return;
  const lens = currentLens();
  const tree = treeOf(card);
  selected.set(tree, card.key);
  onHeading.delete(tree);
  current = card.key;
  if (lens !== "board") {
    const home = groupsFor(lens, cards, currentBoard(), filing(), t).find((g) => g.cards.some((c) => c.key === card.key));
    if (home && keepFolds && collapsed.has(home.id)) onHeading.set(tree, groupItemKey(home.id));
    else if (home) collapsed.delete(home.id);
  }
  render();
  // The spec may be unchanged (the card was already the tree's), but the
  // host's cursor may not be on it: push it regardless.
  pushed.delete(tree);
  pushedOpen.delete(tree);
  syncHost();
  panel.mutate({ kind: "setFocusKey", widgetKey: tree });
}

/** The card under the cursor of the focused tree: its recorded card while
 *  that card is still in the tree, else the first card (where `syncHost`
 *  puts the host's cursor too). */
function focusedCard(): Card | null {
  if (!panel) return null;
  return cardInTree(panel.focusKey());
}

function cardInTree(tree: string): Card | null {
  if (tree === BOARD_KEY) {
    if (currentLens() !== "board") return null;
    const groups = groupsFor("board", cards, currentBoard(), filing(), t);
    const shown = groups.flatMap((g) => g.cards);
    const want = selected.get(BOARD_KEY);
    return shown.find((c) => c.key === want) ?? shown[0] ?? null;
  }
  const keys = itemKeysByTree.get(tree) ?? [];
  const want = selected.get(tree);
  if (want && keys.includes(cardItemKey(want))) return cardByKey(want);
  return cardByKey(cardKeyOf(keys.find((k) => cardKeyOf(k) !== null) ?? ""));
}

function openBoard(): void {
  if (panel) {
    closeBoard();
    return;
  }
  ensureLoaded();
  refreshSources(OPEN_REFRESH_MS);
  refresh();
  lastFrame = "";
  page = null;
  panel = new FloatingWidgetPanel();
  // A fresh panel has no host-side state yet: everything is pushed anew.
  resetHostSync();
  const spec = panelSpec(viewInput());
  itemKeysByTree = treeItemKeys(spec);
  lastFrame = JSON.stringify(spec);
  panel.mount(spec, { widthPct: 100, heightPct: 100, title: t("panel.title"), closable: true, mode: MODE });
  // Cover the whole frame, dock included: the board is the overview. And be
  // that tall, not as tall as the rows, so the trees fill it and scroll.
  editor.floatingPanelControl(panel.id(), "fullscreen", 1);
  editor.floatingPanelControl(panel.id(), "fill", 1);
  // No frame: the board is the whole screen, a view of its own rather than
  // a dialog over the editor, and a ring around the screen parts it from
  // nothing. Esc closes it, as the hints say.
  editor.floatingPanelControl(panel.id(), "frameless", 1);
  // Back on the card it was closed on — unless something now waits for
  // you, which is what the board opens to show.
  const was = shownCurrent();
  if (was && !nextAttention(cards.filter((c) => !c.item.active))) reveal(was, true);
  else focusLensStart();
}

/** On opening a lens, start on what needs you: the first waiting card,
 *  else the first card. */
function focusLensStart(): void {
  // What needs you first; with nothing waiting, the lens's first card — a
  // tree must hold the focus, or the board's keys would have no card to act
  // on.
  const lens = currentLens();
  const waiting = nextAttention(cards.filter((c) => !c.item.active));
  const start = waiting ?? groupsFor(lens, cards, currentBoard(), filing(), t).flatMap((g) => g.cards)[0] ?? null;
  if (start) reveal(start);
  // An empty Board still takes the keys: left on the header's board
  // switch, the arrows would switch boards.
  else panel?.mutate({ kind: "setFocusKey", widgetKey: lens === "board" ? BOARD_KEY : listKey(lens) });
}

function closeBoard(): void {
  if (!panel) return;
  page = null;
  panel.unmount();
  panel = null;
}

// ── Lenses and boards ───────────────────────────────────────────────────────

function setLens(lens: LensId): void {
  // Saved and reopened on, so an unknown name would break every later open.
  if (!isLensId(lens) || !boardLenses().includes(lens)) return;
  const board = currentBoard();
  if (lens === currentLens()) return;
  board.lens = lens;
  save();
  render();
  // The same card stays under the cursor, wherever this lens files it —
  // or on its group's heading, if that group is folded.
  const keep = shownCurrent();
  if (keep) reveal(keep, true);
  else focusLensStart();
}

function cycleLens(delta: number): void {
  const lenses = boardLenses();
  const i = lenses.indexOf(currentLens());
  setLens(lenses[(i + delta + lenses.length) % lenses.length]);
}

/** The `n`th lens the board offers (from the digit keys). */
function lensAt(n: number): void {
  const l = boardLenses()[n];
  if (l) setLens(l);
}

/** The card each board was left on, by board id: switching back lands on
 *  it again. */
const leftOn = new Map<string, string>();

/** Show board `id`. */
function switchBoard(id: string): void {
  if (!saved.boards.some((b) => b.id === id)) return;
  page = null;
  if (current) leftOn.set(saved.board, current);
  saved.board = id;
  save();
  refresh();
  selected.clear();
  onHeading.clear();
  resetHostSync();
  render();
  const back = cardByKey(leftOn.get(id));
  if (back) reveal(back);
  else focusLensStart();
}

function cycleBoard(delta: number): void {
  const i = saved.boards.findIndex((b) => b.id === saved.board);
  const n = saved.boards.length;
  switchBoard(saved.boards[(i + delta + n) % n].id);
}

/** Step the cursor to the next card that wants you: every waiting agent,
 *  then every piece of finished work, each in the order the lens shows
 *  them, and round again. From a card that wants nothing, the first one
 *  after it — waiting before finished. */
function selectNextWaiting(): void {
  const order = groupsFor(currentLens(), cards, currentBoard(), filing(), t).flatMap((g) => g.cards);
  const wanted = [
    ...order.filter((c) => stateOf(c) === "blocked"),
    ...order.filter((c) => stateOf(c) === "done"),
  ];
  if (wanted.length === 0) {
    say(t("notice.nothing_waiting"), true);
    return;
  }
  const cur = focusedCard()?.key;
  const at = wanted.findIndex((c) => c.key === cur);
  if (at >= 0) {
    reveal(wanted[(at + 1) % wanted.length]);
    return;
  }
  const i = order.findIndex((c) => c.key === cur);
  const rest = [...order.slice(i + 1), ...order.slice(0, i + 1)];
  reveal(rest.find((c) => stateOf(c) === "blocked") ?? rest.find((c) => stateOf(c) === "done") ?? wanted[0]);
}

// ── Opening a card ──────────────────────────────────────────────────────────

/** Open a card through its backend: null when it opened, else the reason
 *  it did not. */
async function openThroughBackend(card: Card): Promise<string | null> {
  const src = sources.get(card.source);
  if (!src?.open) return t("reason.nothing_opens");
  try {
    return (await src.open(card.item.id)) || null;
  } catch (e) {
    return (e instanceof Error ? e.message : String(e)) || t("reason.failed");
  }
}

/** What opening `card` does when it shows nothing in the editor (where,
 *  the URL, the commands), as its backend says; null when it opens here. */
function opensOutside(card: Card): OutsideOpen | null {
  const src = sources.get(card.source);
  if (!src?.opensOutside) return null;
  const o = guarded(src, "say where it opens", () => src.opensOutside!(card.item.id), null);
  return o && o.where ? o : null;
}

/** Open `card`. A card the user makes opens in the card editor. One that
 *  opens outside the editor (a cloud task's page in the browser) asks
 *  first, in the editor's confirmation dialog, showing exactly what will
 *  run, and leaves the board up and focused on it. Anything else opens and
 *  closes the board; when it cannot be opened, the board comes back on the
 *  same card with the reason — the user was choosing from it, and dropping
 *  them back in the editor lost their place for nothing. */
async function openCard(card: Card): Promise<void> {
  const src = sources.get(card.source);
  if (src?.update) {
    editCard(card);
    return;
  }
  const outside = opensOutside(card);
  if (outside?.commands?.length === 0) {
    // Its backend would run nothing for it: say so rather than ask.
    say(t("notice.not_web_address", { title: card.item.title }));
    return;
  }
  if (outside) {
    askToOpenOutside(card, outside);
    return;
  }
  // Closed first: opening may show something of its own (the New
  // Workspace form, for a found session) that the board would cover.
  closeBoard();
  const why = await openThroughBackend(card);
  if (why !== null) backOnBoard(card, couldNotOpen(card, why));
}

/** Why `card` did not open, as the board says it. */
function couldNotOpen(card: Card, why: string): string {
  const title = card.item.title;
  return why ? t("notice.could_not_open_why", { title, why }) : t("notice.could_not_open", { title });
}

/** Put the board back up on `card` — opening it may have closed the board —
 *  saying `text` there. */
function backOnBoard(card: Card, text: string, info = false): void {
  if (!panel) openBoard();
  const again = cardByKey(card.key);
  if (again) reveal(again);
  say(text, info);
}

// The editor's confirmation dialog, which draws over the board. One open
// at a time; `asking` says what it is about.

const CONFIRM_ID = "workboard-confirm";
type Asking =
  | { kind: "discard" }
  | { kind: "open-outside"; key: string; open: OutsideOpen }
  | { kind: "delete-card"; key: string }
  | { kind: "delete-board"; board: string };
let asking: Asking | null = null;

/** Ask, in the editor's confirmation dialog; the board's hint line says
 *  the dialog's keys while it is up. */
function confirm(opts: Parameters<typeof editor.showConfirm>[0]): void {
  editor.showConfirm(opts);
  render();
}

function askToOpenOutside(card: Card, open: OutsideOpen): void {
  asking = { kind: "open-outside", key: card.key, open };
  current = card.key;
  const several = (open.commands?.length ?? 0) > 1;
  confirm({
    id: CONFIRM_ID,
    title: t("confirm.outside_title"),
    message: outsideOpenText(card.item.title, open, t),
    detail: several ? t("confirm.outside_detail_several") : t("confirm.outside_detail"),
    buttons: [
      { id: "yes", label: t("confirm.open_in", { where: open.where }) },
      { id: "no", label: t("confirm.cancel") },
    ],
  });
}

editor.on("confirm_result", (data) => {
  if (data.id !== CONFIRM_ID) return;
  const a = asking;
  asking = null;
  render();
  if (!a) return;
  const yes = data.button_id === "yes";
  switch (a.kind) {
    case "discard":
      if (yes) closePage();
      return;
    case "open-outside":
      if (yes) void openOutsideConfirmed(a);
      else backTo(a.key);
      return;
    case "delete-card":
      if (yes) deleteCardConfirmed(a.key);
      else backTo(a.key);
      return;
    case "delete-board":
      if (yes) deleteBoardConfirmed(a.board);
      return;
  }
});

/** Back to the card a question was about. */
function backTo(key: string): void {
  const card = cardByKey(key);
  if (card && !page) reveal(card);
}

/** The confirmation said yes: open the card outside the editor. The board
 *  stays up and focused on the card, and says what happened. */
async function openOutsideConfirmed(asked: { key: string; open: OutsideOpen }): Promise<void> {
  const card = cardByKey(asked.key);
  if (!card) {
    render();
    return;
  }
  reveal(card);
  // What was confirmed is what runs: if the session changed while the
  // dialog was up (a new URL, or it now opens in the editor), ask again
  // with what it would do now rather than run something not shown.
  const now = opensOutside(card);
  if (JSON.stringify(now) !== JSON.stringify(asked.open)) {
    if (now) askToOpenOutside(card, now);
    else void openCard(card);
    return;
  }
  const why = await openThroughBackend(card);
  if (why === null) backOnBoard(card, t("notice.opened_outside", { title: card.item.title }), true);
  else backOnBoard(card, couldNotOpen(card, why));
}

// ── Moving cards between columns ─────────────────────────────────────────────

/** The board widget's `move`: the card `key` dropped (or `Shift`+arrowed)
 *  into column `to`, at `index` among its cards. A backend that keeps its
 *  cards' columns (tasks) stores the column and the place — just above the
 *  next of its own cards there; any other card is pinned to the column on
 *  this board (its place in it is its state's), and moving it back where it
 *  goes on its own removes the pin. */
function boardMove(key: string, to: string, index: number): void {
  const card = cardByKey(key);
  const board = currentBoard();
  if (!card || !board.columns.some((c) => c.id === to)) return;
  const src = sources.get(card.source);
  if (src?.move) {
    const there = boardColumns(cards, board).find((g) => g.id === to)?.cards.filter((c) => c.key !== key) ?? [];
    const below = there.slice(Math.max(0, index)).find((c) => c.source === card.source);
    guarded(src, "move", () => src.move!(card.item.id, to, below ? below.item.id : null), false);
  } else if (to !== columnOf(card, board)) {
    setPin(board, card, pinFor(card, board, to));
    save();
  }
  refresh();
  // Answer the move even when it changed nothing (a card this board keeps
  // in its state's place, a backend that refused): until the board comes
  // back, the host draws the card where it was asked to go.
  lastFrame = "";
  reveal(cardByKey(card.key) ?? card);
}

function unpin(): void {
  const card = focusedCard();
  const board = currentBoard();
  if (!card || currentLens() !== "board" || pinOf(board, card) === null) return;
  setPin(board, card, null);
  save();
  refresh();
  reveal(cardByKey(card.key) ?? card);
}

// ── Pages: a card, a board's columns, a board ──────────────────────────────

type Page =
  | {
    kind: "card";
    /** The card being edited, or null for a new one. */
    key: string | null;
    /** The lens a new card was made from: the form shows on the Board,
     *  and cancelling goes back there. */
    from?: LensId;
    source: string;
    title: string;
    notes: string;
    labels: string;
    due: string;
    column: string;
    error: string;
  }
  | { kind: "columns"; rows: ColumnDef[]; error: string }
  | { kind: "board"; board: string | null; name: string; sources: Set<string>; error: string };

let page: Page | null = null;
/** The page as it opened, to tell whether Esc would throw edits away. */
let pageWas = "";

/** A page's values, comparable. */
function pageSig(p: Page): string {
  const { error: _error, ...values } = p;
  return JSON.stringify(values, (_k, v) => (v instanceof Set ? [...v].sort() : v));
}

function pageDirty(): boolean {
  return page !== null && pageSig(page) !== pageWas;
}

/** The page as the view draws it. */
function pageView(): PageView | null {
  if (!page) return null;
  const board = currentBoard();
  switch (page.kind) {
    case "card": {
      const p = page;
      return {
        kind: "card",
        isNew: p.key === null,
        title: p.title,
        notes: p.notes,
        labels: p.labels,
        due: p.due,
        columns: board.columns.map((c) => c.name),
        column: Math.max(0, board.columns.findIndex((c) => c.id === p.column)),
        error: p.error,
      };
    }
    case "columns":
      return { kind: "columns", board: board.name, rows: page.rows.map((r) => ({ id: r.id, name: r.name })), error: page.error };
    case "board": {
      const p = page;
      return {
        kind: "board",
        isNew: p.board === null,
        name: p.name,
        sources: [...sources.values()].map((s) => ({ id: s.id, label: s.label, on: p.sources.has(s.id) })),
        canDelete: p.board !== null && saved.boards.length > 1,
        error: p.error,
      };
    }
  }
}

/** Open a page and put the keyboard in its first field. */
function showPage(next: Page, focus: string): void {
  page = next;
  pageWas = pageSig(next);
  render();
  panel?.mutate({ kind: "setFocusKey", widgetKey: focus });
}

/** Leave the page, back to the board on the card it was about. */
function closePage(): void {
  const was = page;
  page = null;
  if (was?.kind === "card" && was.key === null && was.from && was.from !== currentLens()) setLens(was.from);
  render();
  // A new card was never on the board: back to the card the cursor was on.
  const key = was?.kind === "card" && was.key ? was.key : current;
  const card = cardByKey(key);
  if (card) reveal(card);
  else focusLensStart();
}

/** A new card on the current board, in the column under the cursor. */
function addCard(): void {
  const src = taskSource();
  if (!src) {
    const k = editor.getKeybindingLabel("workboard_board_settings", MODE);
    say(k ? t("notice.no_tasks_key", { key: k }) : t("notice.no_tasks"), true);
    return;
  }
  // A card is shown on the Board lens only: made from a list lens, it
  // would be made where nobody can see it. Cancelling goes back.
  const from = currentLens();
  if (from !== "board") setLens("board");
  const board = currentBoard();
  const under = panel?.focusKey() === BOARD_KEY ? cardInTree(BOARD_KEY) : null;
  const column = under ? columnOf(under, board) : board.columns[0].id;
  showPage(
    { kind: "card", key: null, from, source: src.id, title: "", notes: "", labels: "", due: "", column, error: "" },
    PAGE_KEYS.cardTitle,
  );
}

function editCard(card: Card): void {
  const i = card.item;
  showPage(
    {
      kind: "card",
      key: card.key,
      source: card.source,
      title: i.title,
      notes: i.notes ?? "",
      labels: (i.labels ?? []).join(", "),
      due: i.due ?? "",
      column: columnOf(card, currentBoard()),
      error: "",
    },
    PAGE_KEYS.cardTitle,
  );
}

function saveCard(p: Extract<Page, { kind: "card" }>): void {
  const src = sources.get(p.source);
  const title = p.title.trim();
  const due = parseDue(p.due);
  if (!title) return showError(t("error.card_title"), PAGE_KEYS.cardTitle);
  if (!due) return showError(t("error.due"), PAGE_KEYS.cardDue);
  if (!src?.create || !src.update) return showError(t("error.cannot_make"));
  const fields: TaskFields = { title, notes: p.notes, labels: parseLabels(p.labels), due: due.due };
  let key = p.key;
  if (key === null) {
    const id = guarded(src, "create", () => src.create!(currentBoard().id, p.column, fields), "");
    if (!id) return showError(t("error.not_made"));
    key = cardKey(src.id, id);
  } else {
    const card = cardByKey(key);
    if (!card) return showError(t("error.card_gone"));
    guarded(src, "update", () => src.update!(card.item.id, fields), undefined);
    if (columnOf(card, currentBoard()) !== p.column) guarded(src, "move", () => src.move?.(card.item.id, p.column), false);
  }
  page = null;
  refresh();
  render();
  const card = cardByKey(key);
  if (card) reveal(card);
}

/** Ask, then delete the card under the cursor (or the one being edited). */
function deleteCard(card: Card | null): void {
  if (!card) return;
  const src = sources.get(card.source);
  if (!src?.remove) {
    say(t("notice.not_deletable", { title: card.item.title }), true);
    return;
  }
  asking = { kind: "delete-card", key: card.key };
  confirm({
    id: CONFIRM_ID,
    title: t("confirm.delete_card_title"),
    message: t("confirm.delete_card_message", { title: card.item.title }),
    buttons: [
      { id: "yes", label: t("confirm.delete"), destructive: true },
      { id: "no", label: t("confirm.cancel") },
    ],
  });
}

function deleteCardConfirmed(key: string): void {
  const card = cardByKey(key);
  const src = card && sources.get(card.source);
  if (!card || !src?.remove) return;
  // The cursor stays where the card was: on the card after it in its
  // column (or list), else the one before.
  const near = neighbours(card);
  guarded(src, "remove", () => src.remove!(card.item.id), undefined);
  page = null;
  refresh();
  render();
  const next = near.map(cardByKey).find((c) => c !== null);
  if (next) reveal(next);
  else focusLensStart();
}

/** The cards beside `card` where the lens shows it, nearest first: the
 *  next in its column (or group), then the previous, then the rest. */
function neighbours(card: Card): string[] {
  const groups = groupsFor(currentLens(), cards, currentBoard(), filing(), t);
  const home = groups.find((g) => g.cards.some((c) => c.key === card.key));
  if (!home) return [];
  const i = home.cards.findIndex((c) => c.key === card.key);
  return [...home.cards.slice(i + 1), ...home.cards.slice(0, i).reverse()].map((c) => c.key);
}

function editColumns(): void {
  const rows = currentBoard().columns.map((c) => ({ ...c }));
  showPage({ kind: "columns", rows, error: "" }, `${PAGE_KEYS.colName}${rows[0].id}`);
}

function saveColumns(p: Extract<Page, { kind: "columns" }>): void {
  const rows = p.rows.map((r) => ({ ...r, name: r.name.trim() }));
  const blank = rows.find((r) => !r.name);
  if (blank) return showError(t("error.column_name"), `${PAGE_KEYS.colName}${blank.id}`);
  const board = currentBoard();
  board.columns = rows;
  const ids = rows.map((r) => r.id);
  // Pins to a column that is gone go with it; a card the board made moves
  // to the first column.
  for (const [k, v] of Object.entries(board.pins)) if (!ids.includes(v)) delete board.pins[k];
  setTasks(rehomeTasks(tasks, board.id, ids, ids[0]));
  save();
  selected.clear();
  onHeading.clear();
  resetHostSync();
  page = null;
  refresh();
  render();
  // Back on the card the page was opened from, wherever its column went.
  const keep = shownCurrent();
  if (keep) reveal(keep);
  else focusLensStart();
}

function boardPage(id: string | null): void {
  const b = id ? saved.boards.find((x) => x.id === id) : null;
  const on = new Set<string>();
  for (const s of sources.values()) {
    if (b ? boardIncludes(b, s) : s.kind === "tasks") on.add(s.id);
  }
  showPage({ kind: "board", board: b?.id ?? null, name: b?.name ?? "", sources: on, error: "" }, PAGE_KEYS.boardName);
}

function saveBoard(p: Extract<Page, { kind: "board" }>): void {
  const name = p.name.trim();
  if (!name) return showError(t("error.board_name"), PAGE_KEYS.boardName);
  const twin = saved.boards.find((b) => b.id !== p.board && b.name.toLowerCase() === name.toLowerCase());
  if (twin) return showError(t("error.board_taken", { name: twin.name }), PAGE_KEYS.boardName);
  // Every backend that is not a task one on: say `*`, so one registered
  // later shows here too, as it would on the board the editor starts with.
  const others = [...sources.values()].filter((s) => s.kind !== "tasks");
  const all = others.length > 0 && others.every((s) => p.sources.has(s.id));
  // A source the board names that is not registered now (its plugin off,
  // or not loaded yet) is kept: the form could not show it, so it was not
  // turned off.
  const was = p.board ? saved.boards.find((b) => b.id === p.board)?.sources ?? [] : [];
  const absent = was.filter((id) => id !== "*" && !sources.has(id));
  const chosen = [
    ...(all ? ["*"] : others.filter((s) => p.sources.has(s.id)).map((s) => s.id)),
    ...[...sources.values()].filter((s) => s.kind === "tasks" && p.sources.has(s.id)).map((s) => s.id),
    ...absent,
  ];
  if (chosen.length === 0) return showError(t("error.no_sources"));
  if (p.board === null) {
    const id = freshId(name, saved.boards.map((b) => b.id));
    const order = Math.max(-1, ...saved.boards.map((b) => b.order ?? 0)) + 1;
    saved.boards.push({ id, name, columns: taskColumns(t), sources: chosen, lens: "board", pins: {}, order });
    page = null;
    switchBoard(id);
    return;
  }
  const b = saved.boards.find((x) => x.id === p.board);
  if (b) {
    b.name = name;
    b.sources = chosen;
  }
  save();
  page = null;
  refresh();
  render();
  focusLensStart();
}

function deleteBoard(id: string | null): void {
  const b = id ? saved.boards.find((x) => x.id === id) : null;
  if (!b || saved.boards.length <= 1) return;
  const n = tasks.filter((t) => t.board === b.id).length;
  asking = { kind: "delete-board", board: b.id };
  confirm({
    id: CONFIRM_ID,
    title: t("confirm.delete_board_title"),
    message: n === 0
      ? t("confirm.delete_board_message", { name: b.name })
      : t(n === 1 ? "confirm.delete_board_message_one" : "confirm.delete_board_message_other", { name: b.name, count: String(n) }),
    detail: t("confirm.delete_board_detail"),
    buttons: [
      { id: "yes", label: t("confirm.delete_board"), destructive: true },
      { id: "no", label: t("confirm.cancel") },
    ],
  });
}

function deleteBoardConfirmed(id: string): void {
  if (saved.boards.length <= 1) return;
  // On to the board beside it in the switch: the next, else the previous.
  const at = saved.boards.findIndex((b) => b.id === id);
  saved.boards = saved.boards.filter((b) => b.id !== id);
  setTasks(tasks.filter((t) => t.board !== id));
  page = null;
  switchBoard(saved.boards[Math.min(Math.max(0, at), saved.boards.length - 1)].id);
}

/** Say what is wrong with the page, and put the keyboard on the field at
 *  fault when there is one. */
function showError(error: string, field?: string): void {
  if (!page) return;
  page.error = error;
  render();
  if (field) panel?.mutate({ kind: "setFocusKey", widgetKey: field });
}

function savePage(): void {
  if (!page) return;
  switch (page.kind) {
    case "card":
      return saveCard(page);
    case "columns":
      return saveColumns(page);
    case "board":
      return saveBoard(page);
  }
}

/** A widget event on a page. */
function pageEvent(e: { widget_key: string; event_type: string; payload?: unknown }): void {
  const p = page;
  if (!p) return;
  const K = PAGE_KEYS;
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  const value = typeof payload.value === "string" ? payload.value : null;
  const key = e.widget_key;
  if (e.event_type === "change") {
    if (p.kind === "card") {
      if (key === K.cardTitle && value !== null) p.title = value;
      else if (key === K.cardNotes && value !== null) p.notes = value;
      else if (key === K.cardLabels && value !== null) p.labels = value;
      else if (key === K.cardDue && value !== null) p.due = value;
      else if (key === K.cardColumn && typeof payload.index === "number") {
        p.column = currentBoard().columns[payload.index]?.id ?? p.column;
      }
    } else if (p.kind === "columns" && key.startsWith(K.colName) && value !== null) {
      const row = p.rows.find((r) => r.id === key.slice(K.colName.length));
      if (row) row.name = value;
    } else if (p.kind === "board" && key === K.boardName && value !== null) {
      p.name = value;
    }
    return;
  }
  if (e.event_type === "toggle" && p.kind === "board" && key.startsWith(K.boardSource)) {
    const id = key.slice(K.boardSource.length);
    if (payload.checked === true) p.sources.add(id);
    else p.sources.delete(id);
    render();
    return;
  }
  if (e.event_type !== "activate") return;
  if (key === K.cardSave || key === K.colsSave || key === K.boardSave) return savePage();
  if (key === K.cardCancel || key === K.colsCancel || key === K.boardCancel) return closePage();
  if (key === K.cardDelete && p.kind === "card") return deleteCard(cardByKey(p.key));
  if (key === K.boardDelete && p.kind === "board") return deleteBoard(p.board);
  if (p.kind === "columns") {
    const at = (prefix: string) => (key.startsWith(prefix) ? p.rows.findIndex((r) => r.id === key.slice(prefix.length)) : -1);
    let i: number;
    if ((i = at(K.colUp)) > 0) [p.rows[i - 1], p.rows[i]] = [p.rows[i], p.rows[i - 1]];
    else if ((i = at(K.colDown)) >= 0 && i < p.rows.length - 1) [p.rows[i], p.rows[i + 1]] = [p.rows[i + 1], p.rows[i]];
    else if ((i = at(K.colDelete)) >= 0 && p.rows.length > 1) {
      // Focus goes to the row that took its place (or the new last
      // one): the removed button's key is gone with its row.
      p.rows.splice(i, 1);
      p.error = "";
      render();
      panel?.mutate({ kind: "setFocusKey", widgetKey: `${K.colName}${p.rows[Math.min(i, p.rows.length - 1)].id}` });
      return;
    }
    else if (key === K.colAdd && p.rows.length < MAX_COLUMNS) {
      const id = freshId("column", [...p.rows.map((r) => r.id), ...currentBoard().columns.map((c) => c.id)]);
      // Empty, so what is typed is its name (a prefilled one was typed
      // after); saving it unnamed says so, on this field.
      p.rows.push({ id, name: "" });
      render();
      panel?.mutate({ kind: "setFocusKey", widgetKey: `${K.colName}${id}` });
      return;
    } else return;
    p.error = "";
    render();
  }
}

// ── Folders: filing by drag ──────────────────────────────────────────────────

/** Folders lens: a card dropped on a folder heading, or on a card filed in
 *  one, is filed in that folder by its backend ("Not in a folder" unfiles
 *  it). Only within one backend's folders; a drop that cannot file the
 *  card says why rather than doing nothing. */
function fileDropped(itemKey: string, target: string): void {
  const card = cardByKey(cardKeyOf(itemKey));
  const src = card && sources.get(card.source);
  if (!card || !src) return;
  const gid = groupIdOf(target);
  const other = gid === null ? cardByKey(cardKeyOf(target)) : null;
  const folder = gid !== null ? parseFolderGroupId(gid) : null;
  // Dropped back where it came from, or on nothing to file into.
  if (other?.key === card.key || (gid !== null && !folder) || (gid === null && other?.item.folder === undefined)) return;
  if (!src.file || card.item.folder === undefined) {
    // Exactly the cards `folderGroups` puts under "Outside the editor", so
    // the refusal says it in that group's words, not the source's label.
    say(t("notice.cannot_file_outside", { title: card.item.title }), true);
    return;
  }
  const into = folder ? folder.source : other!.source;
  if (into !== card.source) {
    say(t("notice.cannot_file_other", { title: card.item.title }), true);
    return;
  }
  const folderId = folder ? folder.folderId || null : other!.item.folder;
  if (folderId === undefined || folderId === card.item.folder) return;
  const why = guarded(src, "file", () => src.file!(card.item.id, folderId!), null);
  if (why) {
    say(t("notice.could_not_move", { title: card.item.title, why }));
    return;
  }
  refresh();
  reveal(cardByKey(card.key) ?? card);
}

// ── Keys and events ───────────────────────────────────────────────────────

const isTree = (key: string) => (CARD_TREE_KEYS as readonly string[]).includes(key);

/** The item an event on a tree names: its `key`, else its `index` read back
 *  against the keys last pushed. */
function eventItem(treeKey: string, payload: Record<string, unknown>): string | null {
  if (typeof payload.key === "string") return payload.key;
  if (typeof payload.index === "number") return itemKeysByTree.get(treeKey)?.[payload.index] ?? null;
  return null;
}

editor.on("widget_event", (e) => {
  if (!panel || e.panel_id !== panel.id()) return;
  // Esc, the [×], or a click outside: the host has already unmounted it.
  if (e.event_type === "cancel") {
    panel = null;
    page = null;
    return;
  }
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  if (e.widget_key === BOARD_PICK_KEY) {
    // The switch closed without a pick (Esc, a click on it): the keys go
    // back to the cards. A closed switch takes ←/→ as "the next board",
    // which a user reaching for the next card does not mean.
    if (e.event_type === "dropdown_open" && payload.open === false && !page) {
      const card = shownCurrent();
      if (card) reveal(card);
      else focusLensStart();
      return;
    }
    if (e.event_type !== "change" || typeof payload.index !== "number") return;
    // The host shows the pick now; `render` puts the current board back
    // whenever the pick does not lead to it.
    pushedPick = payload.index;
    if (page) {
      // A page's edits are not thrown away by a click in the header.
      say(t("notice.save_first"));
    } else if (payload.index >= saved.boards.length) {
      // The last option is "+ New board…".
      boardPage(null);
    } else {
      switchBoard(saved.boards[payload.index].id);
    }
    render();
    return;
  }
  if (page) {
    pageEvent(e);
    return;
  }
  if (e.event_type === "activate") {
    if (e.widget_key === ADD_KEY) return addCard();
    if (e.widget_key === COLUMNS_KEY) return editColumns();
    if (e.widget_key === BOARD_EDIT_KEY) return boardPage(saved.board);
  }
  if (e.widget_key === LENS_TABS_KEY) {
    const lens = boardLenses()[typeof payload.index === "number" ? payload.index : -1];
    if (e.event_type === "select" && lens) setLens(lens);
    return;
  }
  // Focus arriving on a tree or the Board (Tab, a click on the header and
  // back) comes without a `select`: the card it lands on is current now.
  if (e.event_type === "focus" && (isTree(e.focus_key) || e.focus_key === BOARD_KEY)) {
    const landed = cardInTree(e.focus_key);
    if (landed) current = landed.key;
  }
  if (e.widget_key === BOARD_KEY) {
    const key = typeof payload.key === "string" ? payload.key : null;
    if (!key) return;
    if (e.event_type === "select") {
      selected.set(BOARD_KEY, key);
      current = key;
      pushed.set(BOARD_KEY, key);
      // The hints say what the keys do to this card.
      render();
    } else if (e.event_type === "activate") {
      const card = cardByKey(key);
      if (card) void openCard(card);
    } else if (e.event_type === "move" && typeof payload.to === "string" && typeof payload.index === "number") {
      boardMove(key, payload.to, payload.index);
    }
    return;
  }
  if (!isTree(e.widget_key)) return;
  const item = eventItem(e.widget_key, payload);
  switch (e.event_type) {
    case "select": {
      const key = item && cardKeyOf(item);
      if (key) {
        selected.set(e.widget_key, key);
        current = key;
        onHeading.delete(e.widget_key);
      } else if (item && groupIdOf(item) !== null) {
        onHeading.set(e.widget_key, item);
      }
      if (item) pushed.set(e.widget_key, item);
      return;
    }
    case "activate": {
      const card = cardByKey(item && cardKeyOf(item));
      if (card) void openCard(card);
      // Enter on a group heading folds or unfolds it, as a click does.
      const gid = item && groupIdOf(item);
      if (gid) {
        collapsed.has(gid) ? collapsed.delete(gid) : collapsed.add(gid);
        pushedOpen.delete(e.widget_key);
        syncHost();
      }
      return;
    }
    case "expand": {
      const gid = item && groupIdOf(item);
      if (gid) payload.expanded === false ? collapsed.add(gid) : collapsed.delete(gid);
      // The host made this change itself; record it as already told.
      pushedOpen.set(
        e.widget_key,
        (itemKeysByTree.get(e.widget_key) ?? [])
          .filter((k) => {
            const g = groupIdOf(k);
            return g !== null && !collapsed.has(g);
          })
          .join("\n"),
      );
      return;
    }
    case "drop":
      if (currentLens() === "folders" && typeof payload.key === "string" && typeof payload.target === "string") {
        fileDropped(payload.key, payload.target);
      }
      return;
  }
});

/** A board key: does nothing while a page is open. A page's text field
 *  takes typed letters before any binding sees them, but a focused button
 *  does not, and a letter must not act on the board behind the form. */
const boardKey = (f: () => void) => () => {
  if (!page) f();
};
/** Tab: on a page, the next field; on the board, the next lens. */
const tab = (delta: number) => () => {
  if (page) panel?.command(focusAdvance(delta));
  else cycleLens(delta);
};
registerHandler("workboard_next_lens", tab(1));
registerHandler("workboard_prev_lens", tab(-1));
for (let i = 0; i < 4; i++) registerHandler(`workboard_lens_${i + 1}`, boardKey(() => lensAt(i)));
registerHandler("workboard_unpin", boardKey(unpin));
registerHandler("workboard_select_next_waiting", boardKey(selectNextWaiting));
registerHandler("workboard_close", boardKey(closeBoard));
registerHandler("workboard_prev_board", boardKey(() => cycleBoard(-1)));
registerHandler("workboard_next_board", boardKey(() => cycleBoard(1)));
registerHandler("workboard_add_card", boardKey(addCard));
registerHandler(
  "workboard_edit_card",
  boardKey(() => {
    const card = focusedCard();
    if (card) void openCard(card);
  }),
);
registerHandler("workboard_delete_card", boardKey(() => deleteCard(focusedCard())));
registerHandler("workboard_save_page", savePage);
// Esc leaves a page for the board — asking first when that would throw
// edits away; on the board, it closes it.
registerHandler("workboard_escape", () => {
  if (!page) return closeBoard();
  if (!pageDirty()) return closePage();
  asking = { kind: "discard" };
  confirm({
    id: CONFIRM_ID,
    title: t("confirm.discard_title"),
    message: t("confirm.discard_message"),
    buttons: [
      { id: "yes", label: t("confirm.discard"), destructive: true },
      { id: "no", label: t("confirm.keep_editing") },
    ],
  });
});
registerHandler("workboard_columns", boardKey(editColumns));
registerHandler("workboard_board_settings", boardKey(() => boardPage(saved.board)));
// The command palette, over the board: the board's keymap holds every key
// that reaches it, Ctrl+P included.
registerHandler("workboard_palette", () => editor.executeAction("command_palette"));

// The board's own commands. Moving, opening (Enter), folding (←/→ on a
// heading) and stepping between Board columns (←/→ on a card) are the
// widgets' own keys — the list trees' and the Board's. The board's keys are not scoped to the
// card trees: an empty board has none to focus, and a first card must be
// addable on it. Tab is dialog-wide — the lens switch on the board, the
// next field on a page.
editor.defineMode(
  MODE,
  [
    ["Tab", "workboard_next_lens", "shortcut"],
    ["S-Tab", "workboard_prev_lens", "shortcut"],
    ["BackTab", "workboard_prev_lens", "shortcut"],
    // The board's own shortcuts are Alt chords, not plain characters: a
    // plain letter is text — a tree's type-ahead, a field's input — and a
    // shortcut on one acts when the user meant to type.
    ["M-1", "workboard_lens_1"],
    ["M-2", "workboard_lens_2"],
    ["M-3", "workboard_lens_3"],
    ["M-4", "workboard_lens_4"],
    // Alt+←/→, not Alt+[ / Alt+]: a terminal sends Alt+[ as the start of
    // an escape sequence.
    ["M-Left", "workboard_prev_board"],
    ["M-Right", "workboard_next_board"],
    // Moving a card on the Board (Shift+arrows, dragging) is the board
    // widget's own: it raises `move`.
    ["M-a", "workboard_add_card"],
    ["M-e", "workboard_edit_card"],
    ["M-d", "workboard_delete_card"],
    ["Delete", "workboard_delete_card"],
    ["M-p", "workboard_unpin"],
    ["M-n", "workboard_select_next_waiting"],
    ["M-c", "workboard_columns"],
    ["M-b", "workboard_board_settings"],
    ["C-p", "workboard_palette", "shortcut"],
    ["C-s", "workboard_save_page", "shortcut"],
    ["Escape", "workboard_escape"],
  ],
  true,
  false,
);

// ── Wiring ────────────────────────────────────────────────────────────────

/** With the board closed only the beacon needs fresh counts, and a few
 *  seconds' lag there costs nothing: listing every workspace is the
 *  Orchestrator's work, so it is done every `IDLE_TICKS`th tick. */
const IDLE_TICKS = 3;
let ticks = 0;
registerHandler("workboard_tick", () => {
  ticks++;
  if (!panel && ticks % IDLE_TICKS !== 0) return;
  // Sources are asked only while the board shows them: the beacon counts
  // what is in hand.
  if (panel) refreshSources();
  refresh();
  paintBeacon();
  render();
});
editor.setInterval(TICK_MS, "workboard_tick");

registerHandler("workboard_paint_beacon", paintBeacon);
for (const event of ["buffer_activated", "after_file_open", "focus_gained"]) {
  editor.on(event, "workboard_paint_beacon");
}
registerHandler("workboard_ready", () => {
  ensureLoaded();
  placeBeacon();
  refresh();
  paintBeacon();
});
editor.on("ready", "workboard_ready");
editor.on("config_changed", "workboard_ready");

editor.on("status_bar_token_clicked", (data) => {
  if (data.plugin_name === editor.pluginName() && data.token_name === BEACON) void jumpNext();
});

registerHandler("workboard_toggle", openBoard);
registerHandler("workboard_jump_next", () => void jumpNext());
/** A board page from the palette: the board opens first when it is not up,
 *  and a page already open is not replaced. */
const fromPalette = (f: () => void) => () => {
  if (!panel) openBoard();
  if (!page) f();
};
editor.registerCommand("%cmd.open", "%cmd.open_desc", "workboard_toggle", null, { terminalBypass: true });
registerHandler("workboard_new_board", fromPalette(() => boardPage(null)));
registerHandler("workboard_edit_columns", fromPalette(editColumns));
registerHandler("workboard_edit_board", fromPalette(() => boardPage(saved.board)));
editor.registerCommand("%cmd.new_board", "%cmd.new_board_desc", "workboard_new_board", null, { terminalBypass: true });
editor.registerCommand("%cmd.columns", "%cmd.columns_desc", "workboard_edit_columns", null, { terminalBypass: true });
editor.registerCommand("%cmd.board_settings", "%cmd.board_settings_desc", "workboard_edit_board", null, { terminalBypass: true });
editor.registerCommand("%cmd.jump_next", "%cmd.jump_next_desc", "workboard_jump_next", null, { terminalBypass: true });
// View ▸ Workboard, with the other panels: under the orchestrator's dock (the
// end of the menu if that isn't there).
editor.addMenuItem({
  menu: "View",
  label: t("menu.workboard"),
  action: "workboard_toggle",
  after: "orchestrator_dock_toggle",
});

editor.exportPluginApi("workboard", {
  open: () => {
    if (!panel) openBoard();
  },
  close: closeBoard,
  setLens: (lens: LensId) => {
    // A script can pass anything; saying so beats a board that will not
    // open on the bad lens it would otherwise have saved.
    if (!isLensId(lens)) {
      throw new Error(`workboard: unknown lens ${JSON.stringify(lens)} (inbox, projects, folders, board)`);
    }
    setLens(lens);
  },
  setBoard: (board: string) => {
    ensureLoaded();
    const b = saved.boards.find((x) => x.id === board || x.name === board);
    if (!b) throw new Error(`workboard: no board ${JSON.stringify(board)} (${saved.boards.map((x) => x.name).join(", ")})`);
    switchBoard(b.id);
  },
  registerSource,
} satisfies WorkboardApi);
