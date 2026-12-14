/** Workboard's model (`workboard/model.ts`), and the pure halves of the
 *  workspaces and tasks backends (`workboard/workspaces.ts`,
 *  `workboard/tasks.ts`): sorting, grouping, placement on a board's own
 *  columns, saved state, and a task's fields. */
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { shellQuote, windowsQuote } from "../lib/open_outside.ts";
import {
  agentsBoard,
  autoColumn,
  beaconText,
  boardColumns,
  boardIncludes,
  type BoardDef,
  type Card,
  cardAge,
  cardKey,
  columnOf,
  dueText,
  folderGroupId,
  folderGroups,
  formatAge,
  freshId,
  inboxGroups,
  isLensId,
  lensesFor,
  nextAttention,
  normalizeBoard,
  normalizeSaved,
  outsideOpenText,
  parseDue,
  parseFolderGroupId,
  parseLabels,
  pinFor,
  pinOf,
  setPin,
  projectGroups,
  sortBoards,
  tasksBoard,
  trackSince,
  type WorkboardItem,
  type WorkboardSource,
  withoutCovered,
} from "../workboard/model.ts";
import {
  createTask,
  moveTask,
  normalizeTasks,
  rehomeTasks,
  removeTask,
  type Task,
  taskItem,
  updateTask,
} from "../workboard/tasks.ts";
import { workspaceItem, type WorkspaceLike } from "../workboard/workspaces.ts";

/** The board's words as the editor says them in English: the `en` table of
 *  `workboard.i18n.json`, with `%{name}` filled in as `editor.t` does. */
const EN: Record<string, string> = JSON.parse(readFileSync(join(import.meta.dirname, "..", "workboard.i18n.json"), "utf8")).en;
const t = (key: string, args?: Record<string, string>): string =>
  (EN[key] ?? key).replace(/%\{(\w+)\}/g, (whole: string, name: string) => args?.[name] ?? whole);

let failures = 0;
function eq(actual: unknown, expected: unknown, name: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) {
    console.log(`FAIL ${name}\n  got      ${a}\n  expected ${e}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

function ws(name: string, state: WorkspaceLike["agentState"], extra: Partial<WorkspaceLike> = {}): WorkspaceLike {
  return {
    kind: "live",
    workspaceId: `ws-${name}`,
    active: false,
    folderId: null,
    name,
    root: `/r/api/${name}`,
    projectPath: "/r/api",
    agentState: state,
    title: "",
    ...extra,
  };
}

/** A card from any backend. */
function card(
  source: string,
  kind: WorkboardSource["kind"],
  item: WorkboardItem,
  since = 0,
  pin: string | null = null,
): Card {
  return { key: cardKey(source, item.id), source, kind, item, since, pin };
}

/** A workspace's card, as the workspaces backend lists it. */
function wcard(w: WorkspaceLike, since = 0, pin: string | null = null, question: string | null = null): Card {
  return card("workspaces", "running", workspaceItem(w, question, "local", t), since, pin);
}

const names = (cs: Card[]) => cs.map((c) => c.item.title);
const agents: BoardDef = agentsBoard(t);

// ── Inbox ──────────────────────────────────────────────────────────────────

const rate = wcard(ws("rate-limit", "blocked"), 300, null, "Postgres or Redis?");
const login = wcard(ws("login-fix", "blocked"), 100);
const tabs = wcard(ws("tab-names", "done"), 50);
const lsp = wcard(ws("lsp-cache", "working"), 10);
const bill = wcard(ws("billing-ui", "working"), 5);
const blog = wcard(ws("blog-post", "idle"), 1);
const all = [rate, login, tabs, lsp, bill, blog];

const inbox = inboxGroups(all, t);
eq(inbox.map((g) => g.id), ["needs", "review", "working", "parked"], "inbox: sections in the order they need you");
eq(names(inbox[0].cards), ["login-fix", "rate-limit"], "inbox: the agent that has waited longest comes first");
eq(names(inbox[2].cards), ["lsp-cache", "billing-ui"], "inbox: working keeps the backend's order");
eq(inboxGroups([lsp], t).map((g) => g.id), ["working"], "inbox: empty sections are left out");
// The Orchestrator reports a pending row's agent state as "idle"; the phase
// is what says where it stands.
const pending = (phase: "creating" | "error" | "paused") =>
  wcard(ws(`p-${phase}`, "idle", { kind: "pending", pending: { phase, message: "x" } }));
eq(inboxGroups([pending("creating")], t).map((g) => g.id), ["working"], "inbox: a workspace being created counts as working");
eq(inboxGroups([pending("error")], t).map((g) => g.id), ["needs"], "inbox: a failed create needs you (retry or dismiss)");
eq(inboxGroups([pending("paused")], t).map((g) => g.id), ["parked"], "inbox: a paused create is parked");
eq(autoColumn(pending("creating"), agents), "working", "board: a create in flight is Working");

// ── Workspaces backend: what a workspace says about itself ────────────────

eq(pending("error").item.status, "failed: x", "workspace: a failed create says why");
eq(pending("error").item.alarm, true, "workspace: and says it as an alarm");
eq(wcard(ws("t", "done")).item.status, "finished, not looked at", "workspace: finished work says so");
eq(wcard(ws("g", "idle", { git: { branch: "feat/x", dirty: 2, ahead: 1 } })).item.changes, "±2 ↑1", "workspace: its working tree in the corner");
eq(wcard(ws("g", "idle", { git: { branch: "feat/x" } })).item.branch, "feat/x", "workspace: its branch, which the card's second line shows");
eq(rate.item.question, "Postgres or Redis?", "workspace: a waiting agent's question");
eq([wcard(ws("l", "idle")).item.attention, wcard(ws("d", "idle", { kind: "discovered" })).item.attention], [true, false], "workspace: a live one is somewhere to jump to; a discovered one is not");

// ── Projects ───────────────────────────────────────────────────────────────

const web1 = card("x", "running", { id: "w1", title: "w1", state: "idle", cwd: "/r/web" });
const web2 = card("x", "running", { id: "w2", title: "w2", state: "blocked", cwd: "/r/web" });
const api1 = card("x", "running", { id: "a1", title: "a1", state: "idle", cwd: "/r/api" });
const projects = projectGroups([api1, web1, web2], t);
eq(projects.map((g) => g.label), ["api", "web"], "projects: one group per directory until resolved, alphabetical");
eq(names(projects[1].cards), ["w2", "w1"], "projects: each group sorted by urgency");

const acme = { id: "repo:github.com/acme/api", label: "acme/api" };
const cloneA = card("x", "running", { id: "ca", title: "feature-a", state: "working", cwd: "/home/me/api", project: acme });
const cloneB = card("x", "running", { id: "cb", title: "feature-b", state: "idle", cwd: "/tmp/api-copy", project: acme });
const other = card("x", "running", { id: "o", title: "x", state: "idle", project: { id: "repo:github.com/other/api", label: "other/api" } });
const notes = card("x", "running", { id: "n", title: "y", state: "idle", cwd: "/home/me/notes" });
eq(
  projectGroups([cloneA, cloneB, other, notes], t).map((g) => [g.label, g.cards.length]),
  [["acme/api", 2], ["notes", 1], ["other/api", 1]],
  "projects: clones share an identity, wherever they sit",
);
const twinA = card("x", "running", { id: "ta", title: "ta", state: "idle", project: { id: "root:/a/app", label: "app" } });
const twinB = card("x", "running", { id: "tb", title: "tb", state: "idle", project: { id: "root:/b/app", label: "app" } });
eq(projectGroups([twinA, twinB], t).map((g) => g.label), ["/a/app", "/b/app"], "projects: two that read the same are told apart");
const nowhere = card("x", "running", { id: "nw", title: "nowhere", state: "idle" });
eq(projectGroups([nowhere, web1, api1], t).map((g) => g.label), ["api", "web", "No directory"], "projects: agents with no directory come last");

// ── Folders ────────────────────────────────────────────────────────────────

const folders = [
  { folderId: "f1", name: "Work", parent: null, depth: 0 },
  { folderId: "f2", name: "Billing", parent: "f1", depth: 1 },
  { folderId: "f3", name: "Empty", parent: null, depth: 0 },
];
const filing = [{ source: "workspaces", folders }];
const inBilling = wcard(ws("inv", "working", { folderId: "f2" }));
const inWork = wcard(ws("ops", "idle", { folderId: "f1" }));
const lost = wcard(ws("old", "idle", { folderId: "gone" }));
const fg = folderGroups([inBilling, rate, inWork, lost], filing, t);
eq(fg.map((g) => g.label), ["Not in a folder", "Work", "Work / Billing", "Empty"], "folders: unfiled first, as the dock lists them, then the backend's order, full names, an empty folder listed as somewhere to drop");
eq(fg[3].cards.length, 0, "folders: the empty folder has no cards");
eq(names(fg[0].cards), ["rate-limit", "old"], "folders: unfiled and unknown folders land together");
eq(parseFolderGroupId(folderGroupId("workspaces", "f2")), { source: "workspaces", folderId: "f2" }, "folders: a heading names its backend and folder");
eq(parseFolderGroupId("outside"), null, "folders: another heading names none");

// ── Board: placement on a board's own columns ─────────────────────────────

const at = (c: Card) => columnOf(c, agents);
eq(at(wcard(ws("a", "blocked"))), "needs", "board: waiting goes to the column for needs");
eq(at(wcard(ws("a", "working"))), "working", "board: working goes to the column for working");
eq(at(wcard(ws("a", "done"))), "review", "board: finished goes to the column for review");
eq(at(wcard(ws("a", "idle", { git: { dirty: 2 } }))), "review", "board: idle with uncommitted work waits in review");
eq(at(wcard(ws("a", "idle", { git: { ahead: 1 } }))), "review", "board: idle with unpushed commits waits in review");
eq(at(wcard(ws("a", "idle", { git: { dirty: 0 } }))), "backlog", "board: clean and idle is backlog");

const pinned = wcard(ws("shipped-one", "blocked"), 0, "shipped");
const cols = boardColumns([rate, tabs, pinned, blog], agents);
eq(cols.map((c) => c.id), ["backlog", "needs", "working", "review", "shipped"], "board: every column, even empty");
eq(names(cols[4].cards), ["shipped-one"], "board: a pin wins over the automatic column");
eq(names(cols[1].cards), ["rate-limit"], "board: the pinned card left its automatic column");
eq(columnOf({ ...pinned, pin: "gone" }, agents), "needs", "board: a pin to a column that is gone is ignored");

// A board whose columns claim nothing: every card in the first column.
const plain: BoardDef = { ...tasksBoard(t), columns: [{ id: "a", name: "A" }, { id: "b", name: "B" }] };
eq(columnOf(rate, plain), "a", "board: with no column for its state, the first column");

const movable = wcard(ws("m", "working"));
eq(pinFor(movable, agents, "review"), "review", "pin: moving off its own column pins it");
eq(pinFor({ ...movable, pin: "review" }, agents, "working"), null, "pin: moving back onto the automatic column clears the pin");
{
  // A workspace that comes back under a new id (its window was not saved)
  // keeps its pin: it is saved under its folder too.
  const board = { ...agents, pins: {} as Record<string, string> };
  setPin(board, { key: "workspaces:ws-1", aliases: ["workspaces:root:/p"] }, "review");
  eq(pinOf(board, { key: "workspaces:ws-2", aliases: ["workspaces:root:/p"] }), "review", "pin: found again under a new id, by its folder");
  setPin(board, { key: "workspaces:ws-2", aliases: ["workspaces:root:/p"] }, null);
  eq(pinOf(board, { key: "workspaces:ws-2", aliases: ["workspaces:root:/p"] }), null, "pin: unpinned under every key");
  eq(wcard(ws("g", "idle")).item.aliases?.[0]?.startsWith("root:"), true, "workspace: its folder is an alias of its id");
}

// ── Tasks: plain cards ─────────────────────────────────────────────────────

const t0 = createTask([], "tasks", "todo", { title: "  Write the release notes ", notes: "draft\n\n", labels: ["docs"], due: "2026-12-05" }, 1000);
eq(t0.tasks[0], {
  id: t0.id,
  board: "tasks",
  column: "todo",
  title: "Write the release notes",
  notes: "draft",
  labels: ["docs"],
  due: "2026-12-05",
  rank: 0,
  created: 1000,
  updated: 1000,
}, "task: made trimmed, on its board, in its column");
const t1 = createTask(t0.tasks, "tasks", "todo", { title: "b", notes: "", labels: [], due: null }, 1000);
eq(t1.id !== t0.id, true, "task: two made in the same millisecond get two ids");
let ts: Task[] = moveTask(t1.tasks, t0.id, "doing", 2000);
eq(ts.find((t) => t.id === t0.id)?.column, "doing", "task: moved to another column");
ts = updateTask(ts, t0.id, { title: "Notes", notes: "", labels: [], due: null }, 3000);
eq([ts[0].title, ts[0].due, ts[0].updated], ["Notes", null, 3000], "task: updated");
eq(removeTask(ts, t0.id).map((t) => t.id), [t1.id], "task: removed");
{
  // Order within a column: made at the bottom; dragged above another, or to
  // the bottom; the rest renumbered top to bottom.
  let o: Task[] = [];
  for (const title of ["a", "b", "c"]) o = createTask(o, "tasks", "todo", { title, notes: "", labels: [], due: null }, 1000 + o.length).tasks;
  const order = (xs: Task[], column = "todo") =>
    xs.filter((t) => t.column === column).sort((x, y) => x.rank - y.rank).map((t) => t.title);
  const id = (title: string) => o.find((t) => t.title === title)!.id;
  eq(order(o), ["a", "b", "c"], "task order: each new card at the bottom");
  eq(order(moveTask(o, id("c"), "todo", 2000, id("a"))), ["c", "a", "b"], "task order: dragged above another");
  eq(order(moveTask(o, id("a"), "todo", 2000, null)), ["b", "c", "a"], "task order: dragged to the bottom");
  const across = moveTask(o, id("b"), "doing", 2000, null);
  eq([order(across), order(across, "doing")], [["a", "c"], ["b"]], "task order: into another column");
  eq(moveTask(o, id("b"), "todo", 2000), o, "task order: no place and no new column: nothing changes");
  eq(normalizeTasks([{ id: "x", board: "b", column: "c", title: "t", created: 42 }])[0].rank, 42, "task order: saved without one, in the order made");
}
eq(rehomeTasks(ts, "tasks", ["todo"], "todo").map((t) => t.column), ["todo", "todo"], "task: a column that is gone sends its cards to the fallback");
eq(normalizeTasks([{ id: "a", board: "b", column: "c", title: "t", due: "soon", labels: [1, "x"] }, { id: "a" }, "junk"]).map((t) => [t.id, t.due, t.labels]), [["a", null, ["x"]]], "task: malformed saved tasks are dropped or mended");

const item = taskItem(t0.tasks[0]);
eq([item.state, item.column, item.board, item.labels, item.due], [undefined, "todo", "tasks", ["docs"], "2026-12-05"], "task: a plain card, kept in its column, on its board");
const task = (id: string, column: string, due?: string) =>
  card("tasks", "tasks", { id, title: id, column, board: "tasks", ...(due ? { due } : {}) });
const tb = tasksBoard(t);
const tcols = boardColumns([task("later", "todo", "2026-12-20"), task("undated", "todo"), task("soon", "todo", "2026-12-03"), task("wip", "doing")], tb);
eq(tcols.map((c) => names(c.cards)), [["soon", "later", "undated"], ["wip"], []], "board: plain cards in their own columns, soonest due first");
{
  const ranked = (id: string, rank: number, due?: string) =>
    card("tasks", "tasks", { id, title: id, column: "todo", board: "tasks", rank, ...(due ? { due } : {}) });
  const cols = boardColumns([ranked("second", 1), ranked("first", 0, "2027-01-01"), task("unranked", "todo", "2026-12-03")], tb);
  eq(names(cols[0].cards), ["first", "second", "unranked"], "board: the user's order first, whatever is due; cards with none follow");
}
eq(columnOf({ ...task("x", "doing"), pin: "done" }, tb), "doing", "board: the column a backend keeps a card in wins over a pin");
eq(inboxGroups([task("a", "todo")], t).length, 0, "inbox: plain cards are not agents");
eq(projectGroups([task("a", "todo")], t).length, 0, "projects: nor here");
eq(folderGroups([task("a", "todo")], filing, t).length, 3, "folders: nor here (only the empty folders)");

// ── Boards: what feeds them, which lenses ─────────────────────────────────

const srcs = [
  { id: "workspaces", kind: "running" as const, hasFolders: true },
  { id: "external", kind: "running" as const, hasFolders: false },
  { id: "tasks", kind: "tasks" as const, hasFolders: false },
];
eq([boardIncludes(agents, srcs[0]), boardIncludes(agents, srcs[2]), boardIncludes(tb, srcs[0])], [true, true, false], "boards: `*` lets in every backend but tasks; a task board only its own");
eq(lensesFor(agents, srcs), ["inbox", "projects", "folders", "board"], "lenses: an agent board has all four");
eq(lensesFor(tb, srcs), ["board"], "lenses: a task board is its columns");
eq(lensesFor({ ...agents, sources: ["external"] }, srcs), ["inbox", "projects", "board"], "lenses: no Folders without a backend that files");

// ── Beacon and jumping ─────────────────────────────────────────────────────

eq(beaconText(all, t), "● 2 waiting  ✓ 1 done", "beacon: waiting and done counts");
eq(beaconText([lsp, blog], t), "", "beacon: empty when nothing needs you");
eq(beaconText([tabs], t), "✓ 1 done", "beacon: done alone");

eq(nextAttention(all)?.item.title, "login-fix", "jump: the longest-waiting agent first");
const inLogin = wcard(ws("login-fix", "blocked", { active: true }), 100);
eq(nextAttention([rate, inLogin, tabs])?.item.title, "rate-limit", "jump: never the one already open");
eq(nextAttention([tabs, lsp])?.item.title, "tab-names", "jump: finished work when nobody is waiting");
eq(nextAttention([lsp, blog]), null, "jump: nothing to do");

// ── Sessions from other backends ──────────────────────────────────────────

const ext = card("ext", "running", { id: "claude-local/1", title: "fix-ci", state: "blocked", agent: "claude", cwd: "/home/me/ci", question: "Run the tests?" });
const old1 = card("hist", "history", { id: "a", title: "old", state: "working", cwd: "/home/me/old", updatedAt: 1000 });
const old2 = card("hist", "history", { id: "b", title: "older", state: "idle", cwd: "/home/me/older", updatedAt: 500 });
eq(ext.key, "ext:claude-local/1", "source: a card's key names its backend");
const mixed = inboxGroups([old2, ext, old1, blog], t);
eq(mixed.map((g) => g.id), ["needs", "parked", "detected"], "inbox: a waiting outside session needs you; history comes last");
eq(names(mixed[2].cards), ["old", "older"], "inbox: history newest first");
eq(autoColumn(old1, agents), "backlog", "board: history is parked in the backlog");
eq(cardAge({ ...old1, since: 9000 }, 10_000), 9000, "age: a found session counts from its last activity");
eq(cardAge(ext, 10_000), 10_000, "age: a running one from when it entered its state");
eq(folderGroups([inWork, ext, old1], filing, t).map((g) => g.label), ["Work", "Work / Billing", "Empty", "Outside the editor"], "folders: agents of backends that do not file have their own group");
eq(beaconText([ext], t), "", "beacon: counts only what is somewhere to jump to");
eq(nextAttention([ext, tabs])?.item.title, "tab-names", "jump: never to a session outside the editor");

const atHome = card("workspaces", "running", { id: "home", title: "home", state: "idle", cwd: "/home/me/old/" });
const coveredByRun = card("hist", "history", { id: "c", title: "ci", state: "idle", cwd: "/home/me/ci" });
const away = card("hist", "history", { id: "d", title: "remote", state: "idle", cwd: "/home/me/old", where: "devbox" });
eq(
  names(withoutCovered([atHome, ext, old1, old2, coveredByRun, away])),
  ["home", "fix-ci", "older", "remote"],
  "covered: a found session where a workspace or running session already is drops out; another machine's stays",
);

// A Claude transcript with no `cwd` (a session moved to the background) is
// known by the folder Claude filed it under: its directory, encoded.
const noDir = card("hist", "history", { id: "e", title: "claude 4b35b51e", state: "idle" });
const noDirElsewhere = card("hist", "history", { id: "f", title: "claude 9c0ffee0", state: "idle" });
const folderOf = (c: Card) => ({ e: "-home-me-old", f: "-home-me-elsewhere" } as Record<string, string>)[c.item.id] ?? null;
eq(
  names(withoutCovered([atHome, noDir, noDirElsewhere], folderOf)),
  ["home", "claude 9c0ffee0"],
  "covered: a found session with no directory drops out when its transcript's folder is a covered directory's",
);
eq(names(withoutCovered([atHome, noDir])), ["home", "claude 4b35b51e"], "covered: with no folder to go by, it stays");

// ── Time in state ──────────────────────────────────────────────────────────

const s1 = trackSince(new Map(), [lsp], 1000);
eq(s1.get(lsp.key), { state: "working", since: 1000 }, "since: first seen counts from now");
const s2 = trackSince(s1, [lsp], 5000);
eq(s2.get(lsp.key)?.since, 1000, "since: unchanged state keeps its start");
const s3 = trackSince(s2, [{ ...lsp, item: { ...lsp.item, state: "blocked" } }], 9000);
eq(s3.get(lsp.key), { state: "blocked", since: 9000 }, "since: a new state restarts the clock");
eq(trackSince(s3, [], 10000).size, 0, "since: a gone card is forgotten");

eq([formatAge(3000, t), formatAge(42_000, t), formatAge(4 * 60_000, t), formatAge(5 * 3600_000, t), formatAge(3 * 86400_000, t)], [
  "<1m",
  "<1m",
  "4m",
  "5h",
  "3d",
], "age: coarse units");

// ── A task's fields as typed ───────────────────────────────────────────────

eq(parseLabels(" bug, urgent ,, bug,docs , UI, ui"), ["bug", "urgent", "docs", "UI"], "labels: trimmed, empties and repeats (in any case) dropped");
eq([parseDue(""), parseDue("2026-12-05"), parseDue("2026-02-30"), parseDue("next week")], [{ due: null }, { due: "2026-12-05" }, null, null], "due: a real date, or empty; anything else is refused");
const noon = Date.parse("2026-12-02T12:00:00");
eq(
  ["2026-11-30", "2026-12-01", "2026-12-02", "2026-12-03", "2026-12-25", "2027-12-25"].map((d) => dueText(d, noon, t)),
  [
    { text: "2d overdue", tone: "overdue" },
    { text: "due yesterday", tone: "overdue" },
    { text: "due today", tone: "soon" },
    { text: "due tomorrow", tone: "soon" },
    { text: "due Dec 25", tone: "later" },
    { text: "due Dec 25 2027", tone: "later" },
  ],
  "due: how it reads, and how urgent",
);
eq([freshId("To do", []), freshId("To do", ["to-do"]), freshId("!!!", [])], ["to-do", "to-do-2", "item"], "ids: read from the name, unique");

// ── Saved state ────────────────────────────────────────────────────────────

const fresh = normalizeSaved(undefined, t);
eq([fresh.board, fresh.boards.map((b) => b.name)], ["agents", ["Agents", "Tasks"]], "saved: nothing saved yet — an Agents board and a Tasks board");
const migrated = normalizeSaved({ lens: "board", pins: { "ws-a": "review", "src:external:k": "shipped", b: "nowhere", c: 3 } }, t);
eq(migrated.boards[0].lens, "board", "saved: the old lens is the Agents board's");
eq(migrated.boards[0].pins, { "workspaces:ws-a": "review", "external:k": "shipped" }, "saved: old pins keyed by their backend now; malformed ones dropped");
eq(normalizeSaved({ lens: "timeline" }, t).boards[0].lens, "inbox", "saved: an unknown lens falls back to Inbox");
const round = normalizeSaved(JSON.parse(JSON.stringify(migrated)), t);
eq(round, migrated, "saved: what is saved reads back the same");
eq(
  normalizeSaved({ version: 2, board: "nope", boards: [{ id: "x", name: "X", columns: [{ id: "c", name: "C", slot: "bogus" }, { id: "c", name: "dup" }], sources: ["tasks", 3], lens: "folders", pins: { k: "c", j: "gone" } }, { id: "bad" }] }, t),
  { version: 2, board: "x", boards: [{ id: "x", name: "X", columns: [{ id: "c", name: "C" }], sources: ["tasks"], lens: "folders", pins: { k: "c" }, order: 0 }] },
  "saved: malformed boards, columns, slots and pins are dropped; an unknown current board falls back",
);
eq([isLensId("board"), isLensId("nope"), isLensId(undefined)], [true, false, false], "lens: only the four lens ids are lenses");
eq(fresh.boards.map((b) => b.order), [0, 1], "saved: each board its place, given once");
eq(normalizeBoard({ ...agentsBoard(t), order: 7 })?.order, 7, "saved: a board saved under its own key reads back with its place");
eq(normalizeBoard({ id: "x" }), null, "saved: a record that is not a board is not one");
eq(
  sortBoards([{ ...tasksBoard(t), order: 1 }, { ...agentsBoard(t), order: 0 }, { ...tasksBoard(t), id: "b", order: 1 }]).map((b) => b.id),
  ["agents", "b", "tasks"],
  "saved: boards in the order they were made, by id where two share a place",
);

// ── Opening outside the editor: what the confirmation shows ────────────────

eq(shellQuote("xdg-open"), "xdg-open", "quote: a plain word stays bare");
eq(shellQuote("https://example.com/a/b"), "https://example.com/a/b", "quote: a plain URL stays bare");
eq(shellQuote("https://x.io/t?a=1&b=2"), "'https://x.io/t?a=1&b=2'", "quote: ? and & are quoted");
eq(shellQuote(""), "''", "quote: an empty argument shows as ''");
eq(shellQuote("it's"), "'it'\\''s'", "quote: a single quote is escaped the POSIX way");
eq(
  outsideOpenText("add CSV export", {
    where: "your browser",
    url: "https://chatgpt.com/codex/tasks/t1?x=1&y=2",
    commands: [["xdg-open", "https://chatgpt.com/codex/tasks/t1?x=1&y=2"]],
  }, t).split("\n"),
  ["add CSV export opens in your browser.", "", "Fresh will run:", "  xdg-open 'https://chatgpt.com/codex/tasks/t1?x=1&y=2'"],
  "outside: the command, exactly as it will run; the URL is not repeated",
);
eq(
  outsideOpenText("t", { where: "Windows", commands: [["cmd", "/c", "start", "", "https://x.io/"]] }, t).split("\n").slice(-2),
  ["Fresh will run:", "  cmd /c start '' https://x.io/"],
  "outside: an empty argument shown",
);
eq(
  outsideOpenText("t", { where: "an app", url: "app://x" }, t).split("\n"),
  ["t opens in an app.", "", "URL:", "  app://x"],
  "outside: a URL no command carries is shown on its own",
);
eq(outsideOpenText("t", { where: "an app" }, t), "t opens in an app.", "outside: nothing more to show, nothing more said");
eq(
  [windowsQuote("https://x.io/t?a=1&b=2"), windowsQuote("url.dll,FileProtocolHandler"), windowsQuote("a b"), windowsQuote(""), windowsQuote('say "hi"')],
  ["https://x.io/t?a=1&b=2", "url.dll,FileProtocolHandler", '"a b"', '""', '"say \\"hi\\""'],
  "quote: Windows-style, & left plain (no cmd reads it)",
);
eq(
  outsideOpenText("t", { where: "your browser", quoting: "windows", commands: [["rundll32", "url.dll,FileProtocolHandler", "https://x.io/?a=1&b=2"]] }, t).split("\n").at(-1),
  "  rundll32 url.dll,FileProtocolHandler https://x.io/?a=1&b=2",
  "outside: on Windows, the command as Windows reads it",
);

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
