/**
 * Workboard's model: cards from any backend, sorted, grouped and placed on
 * named boards. Pure — no `editor` — so it is unit-tested without one
 * (`tests/workboard_model.test.ts`).
 *
 * **A card is the same thing whatever it stands for.** Every backend — the
 * Orchestrator's workspaces, agents running outside the editor, sessions
 * found in history, the user's own hand-made tasks, and any source another
 * plugin registers — implements one interface (`WorkboardSource`) and lists
 * `WorkboardItem`s. The board keeps no notion of what a workspace is: what a
 * workspace says about itself (its branch, its failed create, its agent's
 * question) is said by its backend, in the item's generic fields.
 *
 * A board has its own columns, which the user edits, and picks which
 * backends feed it. Four lenses over a board's cards:
 *   * Inbox    — urgency first: needs you, ready to review, working, parked,
 *                then sessions found in history.
 *   * Projects — one group per project (`lib/project_identity.ts`).
 *   * Folders  — the folders of the backends that file their items (the
 *                Orchestrator dock's), so a hand-made arrangement is a lens.
 *   * Board    — the board's columns. A card goes to the column its backend
 *                keeps it in (a task), else the one it is pinned to, else the
 *                column that claims its state, else the first.
 * The first three are about agents: they show cards that have a state, and
 * only on a board one of whose backends lists such cards.
 */

import { encodeProjectDir } from "../lib/claude_code_format.ts";
import { commandLine, type OutsideOpen } from "../lib/open_outside.ts";

export type { OutsideOpen };

/** `editor.t`, handed in: the model and the view are pure, and run without
 *  an editor in the unit tests, which pass one reading the `en` table of
 *  `workboard.i18n.json`. Argument values must be strings. */
export type Translate = (key: string, args?: Record<string, string>) => string;

export type AgentState = "working" | "blocked" | "done" | "idle" | "unknown";

// ── Backends: what feeds a board ─────────────────────────────────────────────

/** One card's worth of data, as a backend lists it. Only `id` and `title`
 *  are required; every other field is something the card shows, or a way
 *  the board files or places it, when the backend has it to say. */
export interface WorkboardItem {
  /** Unique within its source, stable across `list()` calls. */
  id: string;
  /** Other ids the same thing has gone by, for one whose id can change
   *  between runs (a workspace whose window was not saved gets a new one):
   *  what the board saved under them — a pin — is still its. */
  aliases?: string[];
  title: string;
  /** An agent's state: the card's mark, its Inbox section, the column it
   *  goes to on its own. Omitted for a plain card (a task), which has no
   *  mark and is shown on the Board lens only. */
  state?: AgentState;
  /** The agent (`claude`, `codex`) or tool that runs it. */
  agent?: string;
  /** Its working directory, when it has one on a machine. */
  cwd?: string;
  /** Its git branch, when known. */
  branch?: string;
  /** Its project, as `lib/project_identity.ts` names one; without it, the
   *  board resolves `cwd` itself, on this computer, when `where` is unset. */
  project?: { id: string; label: string };
  /** Where it runs when not on this computer: `cloud`, an SSH host, an app. */
  where?: string;
  /** What it is waiting for, when it is waiting. */
  question?: string;
  /** One line about it when it is not waiting (`stopped`, `codex cloud`). */
  status?: string;
  /** The status is a problem (a create that failed): drawn in the alarm ink. */
  alarm?: boolean;
  /** The quieter detail on a card's second line (a branch, the agent). */
  detail?: string;
  /** A short badge in the card's corner (`±2 ↑1`). */
  changes?: string;
  /** Idle, but with work nobody has looked at (uncommitted, unpushed): it
   *  waits in the column that claims `review`, not `backlog`. */
  unshipped?: boolean;
  /** The folder its backend files it in (`null`: in none), for a backend
   *  that has `folders()`. */
  folder?: string | null;
  /** The one the user is in now: drawn as such, never a jump's target. */
  active?: boolean;
  /** Counts in the status-bar beacon and is a target of Next Waiting Agent:
   *  something in the editor the user can be taken to. */
  attention?: boolean;
  /** Last activity, epoch ms. */
  updatedAt?: number;
  /** A task's labels, drawn as chips. */
  labels?: string[];
  /** A task's due date, `YYYY-MM-DD`. */
  due?: string;
  /** A task's notes. */
  notes?: string;
  /** Its place in its column, for a backend that keeps an order of its own
   *  (lower is higher up). Cards without one follow, soonest due first. */
  rank?: number;
  /** The column the backend keeps this card in (a task's own column). It
   *  wins over every automatic placement while the board has that column. */
  column?: string;
  /** The one board the card belongs to (a task); unset: every board its
   *  backend feeds. */
  board?: string;
  /** Which machine `cwd` is on, for resolving its project: `local`, or
   *  `window:<id>` for a workspace on a remote backend. Unset: `local`
   *  unless `where` says it runs elsewhere. */
  machine?: string;
}

/** A task's editable fields. */
export interface TaskFields {
  title: string;
  notes: string;
  labels: string[];
  due: string | null;
}

/** The part of the Orchestrator's `FolderSummary` a folder lens needs. */
export interface FolderLike {
  folderId: string;
  name: string;
  parent: string | null;
  depth: number;
}

/** A backend: where a board's cards come from. The editor's own are
 *  registered this way too — workspaces, sessions outside the editor,
 *  sessions found in history, hand-made tasks — and each capability below
 *  is optional, so a backend implements what it can do. */
export interface WorkboardSource {
  /** Unique among sources; part of each card's key, so keep it stable. */
  id: string;
  label: string;
  /** `running`: live items, placed by state. `history`: found on disk,
   *  listed apart and parked. `tasks`: cards the user makes and edits on
   *  the board itself (needs `create`, `update`, `remove`, `move`). */
  kind: "running" | "history" | "tasks";
  /** The items now. Called on every board refresh, so answer from what is
   *  in hand; fetch in `refresh`. */
  list(): WorkboardItem[];
  /** Ask for fresh items: when the board opens, and every `refreshMs` while
   *  it stays open. */
  refresh?(): void | Promise<void>;
  /** How often `refresh` runs while the board is open. Default 30 s. */
  refreshMs?: number;
  /** Enter or a double click on the item (`asJump` from Next Waiting
   *  Agent). Return a reason to show when it could not be opened. A `tasks`
   *  backend's items open in the board's card editor instead. */
  open?(id: string, options?: { asJump?: boolean }): void | string | null | Promise<void | string | null>;
  /** What opening the item does when that is outside the editor, or null
   *  when it opens in the editor. An item that opens outside asks first,
   *  showing exactly what will run, and the board stays open on it. */
  opensOutside?(id: string): OutsideOpen | null;
  /** The folders this backend files its items in (`item.folder`). */
  folders?(): FolderLike[];
  /** File an item in a folder (`null`: in none). Return a reason when not. */
  file?(id: string, folderId: string | null): void | string | null;
  /** Keep an item in a column of a board: the backend stores it
   *  (`item.column`), and with `before` its place there too (`item.rank`):
   *  just above the item `before`, or at the bottom for null. `before` is
   *  omitted when only the column changes. Return false when it cannot. */
  move?(id: string, column: string, before?: string | null): boolean;
  /** Make a card on `board`, in `column`; returns its id. */
  create?(board: string, column: string, fields: TaskFields): string;
  /** Change a card's fields. */
  update?(id: string, fields: TaskFields): void;
  /** Remove a card. */
  remove?(id: string): void;
}

/** The Workboard's surface, reachable through
 *  `editor.getPluginApi("workboard")`. */
export interface WorkboardApi {
  open(): void;
  close(): void;
  /** The lens the current board shows (and opens on next time). */
  setLens(lens: LensId): void;
  /** Show the board with this id or name. Throws for an unknown one. */
  setBoard(board: string): void;
  /** Add a source of cards; returns a function that removes it. A source
   *  with the id of one already registered replaces it. */
  registerSource(source: WorkboardSource): () => void;
}

declare global {
  interface FreshPluginRegistry {
    workboard: WorkboardApi;
  }
}

// ── Cards ──────────────────────────────────────────────────────────────────

/** One card as the board shows it: an item, the backend it came from, and
 *  what the board itself keeps about it. */
export interface Card {
  /** Durable key: `<source>:<item id>`. */
  key: string;
  source: string;
  kind: WorkboardSource["kind"];
  item: WorkboardItem;
  /** When the board first saw it in its current state (ms). */
  since: number;
  /** The column this board's user pinned it to, if any. */
  pin: string | null;
  /** Its item's aliases, as card keys: where its pin may also be saved. */
  aliases?: string[];
}

export function cardKey(source: string, id: string): string {
  return `${source}:${id}`;
}

/** A card's agent state: a found session is parked whatever it last did;
 *  a plain card has none. */
export function stateOf(card: Pick<Card, "kind" | "item">): AgentState | null {
  if (card.kind === "history") return "idle";
  return card.item.state ?? null;
}

/** Whether a card belongs on the agent lenses (Inbox, Projects, Folders). */
export function isAgentCard(card: Pick<Card, "kind" | "item">): boolean {
  return stateOf(card) !== null;
}

/** Lower is more urgent. */
export function urgency(state: AgentState | null): number {
  switch (state) {
    case "blocked":
      return 0;
    case "done":
      return 1;
    case "working":
      return 2;
    case "idle":
      return 3;
    default:
      return 4;
  }
}

/** Drop the sessions found in history whose directory is already on the
 *  board — a workspace's root, or where a running session works: that
 *  card is the one for that work.
 *
 *  A found session that recorded no directory (a Claude Code transcript
 *  whose records carry no `cwd`, as a session moved to the background
 *  writes) is matched by `claudeFolderOf`: the folder Claude filed its
 *  transcript under, which is its directory encoded
 *  (`lib/claude_code_format.ts`). Only then: a session that recorded its
 *  directory is compared by path. The encoding is lossy (`/a-b` and `/a/b`
 *  both become `-a-b`), so a directory-less session from a directory whose
 *  name collides with a covered one's is dropped too; rare, and the
 *  alternative is a duplicate card for every such session. */
export function withoutCovered(
  cards: readonly Card[],
  claudeFolderOf: (card: Card) => string | null = () => null,
): Card[] {
  const trim = (p: string) => p.replace(/[\\/]+$/, "");
  const covered = new Set<string>();
  const coveredFolders = new Set<string>();
  for (const c of cards) {
    if (c.kind !== "running" || c.item.where || !c.item.cwd) continue;
    covered.add(trim(c.item.cwd));
    coveredFolders.add(encodeProjectDir(c.item.cwd));
  }
  return cards.filter((c) => {
    if (c.kind !== "history" || c.item.where !== undefined) return true;
    if (c.item.cwd) return !covered.has(trim(c.item.cwd));
    const folder = claudeFolderOf(c);
    return folder === null || !coveredFolders.has(folder);
  });
}

// ── Boards ──────────────────────────────────────────────────────────────────

export type LensId = "inbox" | "projects" | "folders" | "board";

/** Every lens, in tab order. A lens's name is `lens.<id>` in the plugin's
 *  translations. */
export const LENSES: readonly { id: LensId }[] = [
  { id: "inbox" },
  { id: "projects" },
  { id: "folders" },
  { id: "board" },
];

/** What a column is for. The first four are where an agent's card goes on
 *  its own; `done` (work that is finished) is reached only by hand, and
 *  colours the column as finished. */
export type Slot = "backlog" | "needs" | "working" | "review" | "done";

export const SLOTS: readonly Slot[] = ["backlog", "needs", "working", "review", "done"];

export interface ColumnDef {
  id: string;
  name: string;
  /** The cards that come here on their own: an agent waiting (`needs`),
   *  working, finished or idle with work to look at (`review`), idle and
   *  clean (`backlog`). */
  slot?: Slot;
}

export interface BoardDef {
  id: string;
  name: string;
  columns: ColumnDef[];
  /** The backends that feed it, by source id. `*` is every backend that is
   *  not a `tasks` one, those registered later included. */
  sources: string[];
  lens: LensId;
  /** Cards the user moved to a column by hand (card key → column id). */
  pins: Record<string, string>;
  /** Where it sits among the boards: given once, when it is made, so
   *  removing a board leaves the others' records as they were. */
  order?: number;
}

/** Every source a board's `sources` lets in. */
export function boardIncludes(board: BoardDef, source: { id: string; kind: WorkboardSource["kind"] }): boolean {
  return board.sources.includes(source.id) || (source.kind !== "tasks" && board.sources.includes("*"));
}

/** The columns of the board every user starts with: where agents' cards
 *  go on their own. Their ids are the ones pins were saved under before
 *  boards had columns of their own, so those pins still land. The names
 *  are written in the user's language when the board is made, and saved
 *  with it: from then on they are the user's to rename, and the ids stay. */
export function agentColumns(t: Translate): ColumnDef[] {
  return [
    { id: "backlog", name: t("column.backlog"), slot: "backlog" },
    { id: "needs", name: t("column.needs"), slot: "needs" },
    { id: "working", name: t("column.working"), slot: "working" },
    { id: "review", name: t("column.review"), slot: "review" },
    { id: "shipped", name: t("column.shipped"), slot: "done" },
  ];
}

/** A new task board's columns. */
export function taskColumns(t: Translate): ColumnDef[] {
  return [
    { id: "todo", name: t("column.todo"), slot: "backlog" },
    { id: "doing", name: t("column.doing"), slot: "working" },
    { id: "done", name: t("column.done"), slot: "done" },
  ];
}

export function agentsBoard(t: Translate): BoardDef {
  return { id: "agents", name: t("board.agents"), columns: agentColumns(t), sources: ["*", "tasks"], lens: "inbox", pins: {} };
}

export function tasksBoard(t: Translate): BoardDef {
  return { id: "tasks", name: t("board.tasks"), columns: taskColumns(t), sources: ["tasks"], lens: "board", pins: {} };
}

/** The lenses a board offers: the agent lenses only when a backend feeding
 *  it lists agents, Folders only when one of them files its items. */
export function lensesFor(
  board: BoardDef,
  sources: readonly { id: string; kind: WorkboardSource["kind"]; hasFolders: boolean }[],
): LensId[] {
  const fed = sources.filter((s) => boardIncludes(board, s));
  const agents = fed.some((s) => s.kind !== "tasks");
  if (!agents) return ["board"];
  return LENSES.map((l) => l.id).filter((id) => id !== "folders" || fed.some((s) => s.hasFolders));
}

/** The column a card goes to on its own. */
export function autoSlot(card: Pick<Card, "kind" | "item">): Slot {
  switch (stateOf(card)) {
    case "blocked":
      return "needs";
    case "working":
      return "working";
    case "done":
      return "review";
    case null:
      return "backlog";
    default:
      return card.item.unshipped ? "review" : "backlog";
  }
}

/** Where `card` sits on `board`: the column its backend keeps it in, else
 *  the one it is pinned to, else the column that claims its state, else
 *  the first column. */
export function columnOf(card: Card, board: BoardDef): string {
  const has = (id: string | null | undefined): id is string => !!id && board.columns.some((c) => c.id === id);
  if (has(card.item.column)) return card.item.column;
  if (has(card.pin)) return card.pin;
  return autoColumn(card, board);
}

/** The column `card` goes to with no pin: the one claiming its state, else
 *  the first. */
export function autoColumn(card: Card, board: BoardDef): string {
  const slot = autoSlot(card);
  return board.columns.find((c) => c.slot === slot)?.id ?? board.columns[0]?.id ?? "";
}

/** The keys `card`'s pin is saved under: its own and its aliases'. A pin
 *  is written under all of them, so it is found again when the card comes
 *  back under another id. */
function pinKeys(card: Pick<Card, "key" | "aliases">): string[] {
  return [card.key, ...(card.aliases ?? [])];
}

/** The column `card` is pinned to on `board`, under any of its keys. */
export function pinOf(board: BoardDef, card: Pick<Card, "key" | "aliases">): string | null {
  for (const k of pinKeys(card)) if (board.pins[k]) return board.pins[k];
  return null;
}

/** Pin `card` to `column` on `board` (`null`: unpin it), under every key. */
export function setPin(board: BoardDef, card: Pick<Card, "key" | "aliases">, column: string | null): void {
  for (const k of pinKeys(card)) {
    if (column === null) delete board.pins[k];
    else board.pins[k] = column;
  }
}

/** The pin a card has once moved to `column`: none when that is where it
 *  would go on its own. */
export function pinFor(card: Card, board: BoardDef, column: string): string | null {
  return column === autoColumn(card, board) ? null : column;
}

// ── Groups ──────────────────────────────────────────────────────────────────

/** A titled run of cards (an Inbox section, a project, a folder, a column). */
export interface Group {
  id: string;
  label: string;
  /** Colours the header: the state a whole Inbox section stands for. */
  tone: AgentState | null;
  cards: Card[];
}

/** Stable sort by urgency, then longest in that state first. */
function byUrgency(a: Card, b: Card): number {
  return urgency(stateOf(a)) - urgency(stateOf(b)) || a.since - b.since;
}

/** Plain cards in a column: in the order the user put them, then soonest
 *  due first, undated after, then oldest first — a list someone works down. */
function byOrder(a: Card, b: Card): number {
  const ra = a.item.rank ?? Infinity;
  const rb = b.item.rank ?? Infinity;
  return ra !== rb ? (ra < rb ? -1 : 1) : byDue(a, b);
}

function byDue(a: Card, b: Card): number {
  const da = a.item.due ?? "￿";
  const db = b.item.due ?? "￿";
  return da < db ? -1 : da > db ? 1 : a.since - b.since;
}

/** Inbox: four sections in the order they need you; empty ones are left
 *  out. Needs-you and review are oldest first — the one that has waited
 *  longest is next — while working and parked keep the backends' order. */
export function inboxGroups(cards: readonly Card[], t: Translate): Group[] {
  const sections: { id: string; label: string; tone: AgentState; states: AgentState[]; oldestFirst: boolean }[] = [
    { id: "needs", label: t("inbox.needs"), tone: "blocked", states: ["blocked"], oldestFirst: true },
    { id: "review", label: t("inbox.review"), tone: "done", states: ["done"], oldestFirst: true },
    { id: "working", label: t("inbox.working"), tone: "working", states: ["working"], oldestFirst: false },
    { id: "parked", label: t("inbox.parked"), tone: "idle", states: ["idle", "unknown"], oldestFirst: false },
  ];
  const live = cards.filter((c) => c.kind === "running" && isAgentCard(c));
  const groups: Group[] = [];
  for (const s of sections) {
    const members = live.filter((c) => s.states.includes(stateOf(c)!));
    if (members.length === 0) continue;
    if (s.oldestFirst) members.sort((a, b) => a.since - b.since);
    groups.push({ id: s.id, label: s.label, tone: s.tone, cards: members });
  }
  // Sessions found in history are not waiting on anyone: last, newest first.
  const history = cards
    .filter((c) => c.kind === "history")
    .sort((a, b) => (b.item.updatedAt ?? 0) - (a.item.updatedAt ?? 0));
  if (history.length > 0) groups.push({ id: "detected", label: t("inbox.detected"), tone: null, cards: history });
  return groups;
}

function basename(path: string): string {
  const trimmed = path.replace(/[\\/]+$/, "");
  return trimmed.slice(Math.max(trimmed.lastIndexOf("/"), trimmed.lastIndexOf("\\")) + 1) || trimmed;
}

/** What a card's project is, for grouping: its resolved identity when it
 *  has one, else its directory. */
export function projectKey(item: WorkboardItem): string {
  return item.project?.id ?? `path:${item.cwd ?? ""}`;
}

/** A card's project, as a heading or a cell names it. */
export function projectOf(item: WorkboardItem, t: Translate): string {
  return item.project?.label ?? (basename(item.cwd ?? "") || t("group.no_directory"));
}

/** How long a card's age reads: a found session's since its last activity,
 *  anything else's since it entered its state. */
export function cardAge(card: Card, now: number): number {
  return card.kind === "history" && card.item.updatedAt !== undefined ? now - card.item.updatedAt : now - card.since;
}

/** The project key of a card with no directory and no project: a session
 *  that did not say where it works. */
const NO_PROJECT = "path:";

/** Projects: one group per project, alphabetical, each sorted by urgency;
 *  agents with no directory last, since they belong to no project. Two
 *  projects that would read the same (`api` here and `api` there) are told
 *  apart by their identity, which names the host or the path. */
export function projectGroups(cards: readonly Card[], t: Translate): Group[] {
  const byKey = new Map<string, Card[]>();
  for (const c of cards.filter(isAgentCard)) {
    const k = projectKey(c.item);
    byKey.set(k, [...(byKey.get(k) ?? []), c]);
  }
  const named = [...byKey].map(([k, members]) => ({ k, label: projectOf(members[0].item, t), members }));
  const groups = named.map(({ k, label, members }) => ({
    id: `project:${k}`,
    label: named.some((o) => o.k !== k && o.label === label) ? k.replace(/^(repo|root|path):/, "") : label,
    tone: null,
    cards: members.sort(byUrgency),
  }));
  const last = (g: Group) => (g.id === `project:${NO_PROJECT}` ? 1 : 0);
  return groups.sort((a, b) => last(a) - last(b) || a.label.localeCompare(b.label));
}

/** A folder's full name, its ancestors first: `Work / Billing`. */
export function folderPath(folderId: string, folders: readonly FolderLike[]): string {
  const names: string[] = [];
  const seen = new Set<string>();
  let id: string | null = folderId;
  while (id !== null && !seen.has(id)) {
    seen.add(id);
    const f = folders.find((x) => x.folderId === id);
    if (!f) break;
    names.unshift(f.name);
    id = f.parent;
  }
  return names.join(" / ");
}

/** A folder of one backend, as the Folders lens files it. */
export interface SourceFolders {
  source: string;
  folders: readonly FolderLike[];
}

/** The group id a folder's heading carries: which backend's, which folder
 *  (`""`: in none of that backend's). */
export function folderGroupId(source: string, folderId: string): string {
  return `folder:${JSON.stringify([source, folderId])}`;
}

/** What `folderGroupId` packed, or null for another group id. */
export function parseFolderGroupId(id: string): { source: string; folderId: string } | null {
  if (!id.startsWith("folder:")) return null;
  try {
    const v: unknown = JSON.parse(id.slice("folder:".length));
    if (Array.isArray(v) && v.length === 2 && typeof v[0] === "string" && typeof v[1] === "string") {
      return { source: v[0], folderId: v[1] };
    }
  } catch {
    // Not one of ours.
  }
  return null;
}

/** Folders: each filing backend's cards filed in none of its folders, then
 *  its folders in its own order — the dock's order, unfiled workspaces
 *  first. Members keep the backend's order: the user
 *  arranged them, so this lens does not re-sort. An empty folder is listed
 *  too: it is where a card dragged onto it goes. Agents from backends that
 *  do not file theirs are grouped as Outside the editor. */
export function folderGroups(cards: readonly Card[], filing: readonly SourceFolders[], t: Translate): Group[] {
  const groups: Group[] = [];
  const agents = cards.filter(isAgentCard);
  for (const { source, folders } of filing) {
    const known = new Set(folders.map((f) => f.folderId));
    const loose = agents.filter(
      (c) => c.source === source && c.item.folder !== undefined && (c.item.folder === null || !known.has(c.item.folder)),
    );
    if (loose.length > 0) groups.push({ id: folderGroupId(source, ""), label: t("group.not_in_folder"), tone: null, cards: loose });
    for (const f of folders) {
      const members = agents.filter((c) => c.source === source && c.item.folder === f.folderId);
      groups.push({ id: folderGroupId(source, f.folderId), label: folderPath(f.folderId, folders), tone: null, cards: members });
    }
  }
  const filers = new Set(filing.map((f) => f.source));
  const outside = agents.filter((c) => !filers.has(c.source) || c.item.folder === undefined);
  if (outside.length > 0) groups.push({ id: "outside", label: t("group.outside"), tone: null, cards: outside });
  return groups;
}

/** Board columns, every column present even when empty so cards have
 *  somewhere to go. Agents first, by urgency; then plain cards, in the
 *  order the user put them. */
export function boardColumns(cards: readonly Card[], board: BoardDef): Group[] {
  return board.columns.map((col) => ({
    id: col.id,
    label: col.name,
    tone: null,
    cards: cards
      .filter((c) => columnOf(c, board) === col.id)
      .sort((a, b) => {
        const pa = isAgentCard(a) ? 0 : 1;
        const pb = isAgentCard(b) ? 0 : 1;
        return pa - pb || (pa === 0 ? byUrgency(a, b) : byOrder(a, b));
      }),
  }));
}

export function groupsFor(
  lens: LensId,
  cards: readonly Card[],
  board: BoardDef,
  filing: readonly SourceFolders[],
  t: Translate,
): Group[] {
  switch (lens) {
    case "inbox":
      return inboxGroups(cards, t);
    case "projects":
      return projectGroups(cards, t);
    case "folders":
      return folderGroups(cards, filing, t);
    case "board":
      return boardColumns(cards, board);
  }
}

// ── Attention ───────────────────────────────────────────────────────────────

/** The status-bar beacon: how many agents want you, and how many finished
 *  work nobody has looked at. Empty when there is nothing to act on, so it
 *  takes no room — a light that is always on is a light nobody reads.
 *  Counts only what its backend marks `attention`: something in the
 *  editor there is to jump to. */
export function beaconText(cards: readonly Card[], t: Translate): string {
  let blocked = 0;
  let done = 0;
  for (const c of cards) {
    if (!c.item.attention) continue;
    const s = stateOf(c);
    if (s === "blocked") blocked++;
    else if (s === "done") done++;
  }
  const parts: string[] = [];
  if (blocked > 0) parts.push(`● ${t("beacon.waiting", { count: String(blocked) })}`);
  if (done > 0) parts.push(`✓ ${t("beacon.done", { count: String(done) })}`);
  return parts.join("  ");
}

/** The card to visit next: the longest-waiting agent that needs you, else
 *  the oldest unseen finished work — never the one already open. */
export function nextAttention(cards: readonly Card[]): Card | null {
  const open = cards.filter((c) => c.item.attention && !c.item.active);
  for (const state of ["blocked", "done"] as const) {
    const hit = open.filter((c) => stateOf(c) === state).sort((a, b) => a.since - b.since)[0];
    if (hit) return hit;
  }
  return null;
}

/** Short, coarse age: `<1m`, `4m`, `2h`, `3d`. No seconds: a counter that
 *  changed every tick would rebuild the board every tick for nothing. */
export function formatAge(ms: number, t: Translate): string {
  const m = Math.floor(Math.max(0, ms) / 60_000);
  if (m < 1) return t("age.under_minute");
  if (m < 60) return t("age.minutes", { n: String(m) });
  const h = Math.floor(m / 60);
  if (h < 48) return t("age.hours", { n: String(h) });
  return t("age.days", { n: String(Math.floor(h / 24)) });
}

/** Track when each card entered its current state. A card seen for the
 *  first time counts from `now`: the board cannot know earlier. */
export function trackSince(
  prev: ReadonlyMap<string, { state: AgentState | null; since: number }>,
  cards: readonly Pick<Card, "key" | "kind" | "item">[],
  now: number,
): Map<string, { state: AgentState | null; since: number }> {
  const next = new Map<string, { state: AgentState | null; since: number }>();
  for (const c of cards) {
    const state = stateOf(c);
    const old = prev.get(c.key);
    next.set(c.key, old && old.state === state ? old : { state, since: now });
  }
  return next;
}

// ── Tasks: due dates and labels ─────────────────────────────────────────────

/** Labels as typed: comma-separated, trimmed, empties and repeats dropped. */
export function parseLabels(text: string): string[] {
  const out: string[] = [];
  for (const raw of text.split(",")) {
    const l = raw.trim();
    // `ui` and `UI` are one label: the first spelling stands.
    if (l && !out.some((o) => o.toLowerCase() === l.toLowerCase())) out.push(l);
  }
  return out;
}

/** A due date as typed: `YYYY-MM-DD`, or empty for none. Null for one that
 *  is not a real date. */
export function parseDue(text: string): { due: string | null } | null {
  const t = text.trim();
  if (t === "") return { due: null };
  const m = /^(\d{4})-(\d{2})-(\d{2})$/.exec(t);
  if (!m) return null;
  const [y, mo, d] = [Number(m[1]), Number(m[2]), Number(m[3])];
  const date = new Date(Date.UTC(y, mo - 1, d));
  if (date.getUTCFullYear() !== y || date.getUTCMonth() !== mo - 1 || date.getUTCDate() !== d) return null;
  return { due: t };
}

/** Today, `YYYY-MM-DD`, in the local time zone. */
export function today(now: number): string {
  const d = new Date(now);
  const p = (n: number) => String(n).padStart(2, "0");
  return `${d.getFullYear()}-${p(d.getMonth() + 1)}-${p(d.getDate())}`;
}

/** How a due date reads on a card, and how urgent it is. */
export function dueText(due: string, now: number, t: Translate): { text: string; tone: "overdue" | "soon" | "later" } {
  const day = today(now);
  const days = Math.round((Date.parse(`${due}T00:00:00Z`) - Date.parse(`${day}T00:00:00Z`)) / 86_400_000);
  if (days < 0) return { text: days === -1 ? t("due.yesterday") : t("due.overdue", { days: String(-days) }), tone: "overdue" };
  if (days === 0) return { text: t("due.today"), tone: "soon" };
  if (days === 1) return { text: t("due.tomorrow"), tone: "soon" };
  const [y, mo, d] = due.split("-");
  const args = { month: t(`month.${Number(mo)}`), day: String(Number(d)), year: y };
  // Another year's date says its year: "Dec 25" alone reads as this one.
  return { text: y === day.slice(0, 4) ? t("due.date", args) : t("due.date_year", args), tone: "later" };
}

// ── Opening outside the editor ──────────────────────────────────────────────

/** The confirmation's text for opening `name` outside the editor: where it
 *  opens and every command, one per line, as they will run. The URL is
 *  shown on its own only when no command carries it. */
export function outsideOpenText(name: string, o: OutsideOpen, t: Translate): string {
  const lines = [t("outside.opens_in", { name, where: o.where })];
  const cmds = o.commands ?? [];
  if (cmds.length > 0) {
    lines.push("", cmds.length === 1 ? t("outside.will_run") : t("outside.will_run_each"));
    for (const argv of cmds) lines.push(`  ${commandLine(argv, o.quoting)}`);
  }
  if (o.url && !cmds.some((argv) => argv.includes(o.url!))) lines.push("", t("outside.url"), `  ${o.url}`);
  return lines.join("\n");
}

// ── Saved state ─────────────────────────────────────────────────────────────

const LENS_IDS = new Set<string>(LENSES.map((l) => l.id));
const SLOT_IDS = new Set<string>(SLOTS);

/** Whether `x` names a lens — `setLens` is reachable from scripts, which
 *  can pass anything. */
export function isLensId(x: unknown): x is LensId {
  return typeof x === "string" && LENS_IDS.has(x);
}

/** What the board saves between runs: the boards and which one is up. The
 *  cards themselves are their backends' (a task backend saves its own). */
export interface SavedState {
  version: 2;
  board: string;
  boards: BoardDef[];
}

function str(x: unknown): string | null {
  return typeof x === "string" && x !== "" ? x : null;
}

/** A saved board read back, or null when it is not one. */
export function normalizeBoard(raw: unknown): BoardDef | null {
  if (raw === null || typeof raw !== "object") return null;
  const r = raw as Record<string, unknown>;
  const id = str(r.id);
  const name = str(r.name);
  if (!id || !name || !Array.isArray(r.columns)) return null;
  const columns: ColumnDef[] = [];
  for (const c of r.columns as unknown[]) {
    if (c === null || typeof c !== "object") continue;
    const cr = c as Record<string, unknown>;
    const cid = str(cr.id);
    const cname = str(cr.name);
    if (!cid || !cname || columns.some((x) => x.id === cid)) continue;
    const col: ColumnDef = { id: cid, name: cname };
    if (typeof cr.slot === "string" && SLOT_IDS.has(cr.slot) && !columns.some((x) => x.slot === cr.slot)) {
      col.slot = cr.slot as Slot;
    }
    columns.push(col);
  }
  if (columns.length === 0) return null;
  const sources = Array.isArray(r.sources) ? (r.sources as unknown[]).filter((s): s is string => typeof s === "string") : [];
  const pins: Record<string, string> = {};
  if (r.pins !== null && typeof r.pins === "object") {
    for (const [k, v] of Object.entries(r.pins as Record<string, unknown>)) {
      if (typeof v === "string" && columns.some((c) => c.id === v)) pins[k] = v;
    }
  }
  return {
    id,
    name,
    columns,
    sources,
    lens: isLensId(r.lens) ? r.lens : "board",
    pins,
    ...(typeof r.order === "number" && Number.isFinite(r.order) ? { order: r.order } : {}),
  };
}

/** Boards in the order they were made. */
export function sortBoards(boards: readonly BoardDef[]): BoardDef[] {
  return [...boards].sort((a, b) => (a.order ?? 0) - (b.order ?? 0) || a.id.localeCompare(b.id));
}

/** A pin's key from before cards were keyed by their source: a workspace's
 *  id or root, or `src:<source>:<item>`. */
function migratePinKey(k: string): string {
  return k.startsWith("src:") ? k.slice("src:".length) : `workspaces:${k}`;
}

/** Read the boards saved under one key, as the Workboard kept them before
 *  each board had a key of its own — dropping anything malformed rather
 *  than failing: a hand-edited or older file must not stop the board from
 *  opening. The state saved before boards existed (`{ lens, pins }`) becomes
 *  the Agents board, with its lens and pins, next to a new Tasks board.
 *  Each board gets its place as its `order`. */
export function normalizeSaved(raw: unknown, t: Translate): SavedState {
  const r = raw !== null && typeof raw === "object" ? (raw as Record<string, unknown>) : {};
  if (r.version === 2 && Array.isArray(r.boards)) {
    const boards: BoardDef[] = [];
    for (const b of r.boards as unknown[]) {
      const nb = normalizeBoard(b);
      if (nb && !boards.some((x) => x.id === nb.id)) boards.push(nb);
    }
    if (boards.length > 0) {
      const board = typeof r.board === "string" && boards.some((b) => b.id === r.board) ? r.board : boards[0].id;
      return { version: 2, board, boards: boards.map((b, i) => ({ ...b, order: i })) };
    }
  }
  const agents = agentsBoard(t);
  if (isLensId(r.lens)) agents.lens = r.lens;
  if (r.pins !== null && typeof r.pins === "object") {
    for (const [k, v] of Object.entries(r.pins as Record<string, unknown>)) {
      if (typeof v === "string" && agents.columns.some((c) => c.id === v)) agents.pins[migratePinKey(k)] = v;
    }
  }
  return { version: 2, board: agents.id, boards: [{ ...agents, order: 0 }, { ...tasksBoard(t), order: 1 }] };
}

/** An id for a new board or column, unique among `taken`, read from its
 *  name where it can be. */
export function freshId(name: string, taken: readonly string[]): string {
  const base = name.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "") || "item";
  let id = base;
  for (let n = 2; taken.includes(id); n++) id = `${base}-${n}`;
  return id;
}
