/** Workboard's widget spec (`workboard/view.ts`): which widgets the
 *  panel is built from, their keys, and what each card says — the same
 *  card code for every backend. Layout itself is the host's, so nothing
 *  here measures; the one size rule tested is that the plugin hands the
 *  host none. */
import { agentsBoard, type BoardDef, type Card, cardKey, tasksBoard, type WorkboardItem } from "../workboard/model.ts";
import {
  cardItemKey,
  cardKeyOf,
  columnIndexOf,
  columnKey,
  groupIdOf,
  labelInk,
  listKey,
  PAGE_KEYS,
  panelSpec,
  statusText,
  treeItemKeys,
  type ViewInput,
} from "../workboard/view.ts";
import { workspaceItem, type WorkspaceLike } from "../workboard/workspaces.ts";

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

let n = 1;
function card(name: string, state: WorkspaceLike["agentState"], extra: Partial<WorkspaceLike> = {}, question: string | null = null): Card {
  const ws: WorkspaceLike = {
    kind: "live",
    workspaceId: `ws-${name}`,
    windowId: n++,
    active: false,
    folderId: null,
    name,
    root: `/r/api/${name}`,
    projectPath: "/r/api",
    agentState: state,
    title: "",
    ...extra,
  };
  const item = { ...workspaceItem(ws, question, "local"), project: { id: "repo:api", label: extra.root ? "web" : "api" } };
  return { key: cardKey("workspaces", item.id), source: "workspaces", kind: "running", item, since: 0, pin: null };
}

function task(id: string, column: string, extra: Partial<WorkboardItem> = {}): Card {
  const item: WorkboardItem = { id, title: id, column, board: "tasks", ...extra };
  return { key: cardKey("tasks", id), source: "tasks", kind: "tasks", item, since: 0, pin: null };
}

const cards = [
  card("rate-limit", "blocked", {}, "Postgres or Redis?"),
  card("tab-names", "done", { git: { branch: "tab-names", dirty: 1 } }),
  card("lsp-cache", "working", { root: "/r/web/lsp-cache", folderId: "f1" }),
  card("old-spike", "idle"),
];
const filing = [{ source: "workspaces", folders: [{ folderId: "f1", name: "Frontend", parent: null, depth: 0 }] }];
const boards = [{ id: "agents", name: "Agents" }, { id: "tasks", name: "Tasks" }];
const input = (over: Partial<ViewInput> = {}): ViewInput => ({
  board: agentsBoard(),
  boards,
  lenses: ["inbox", "projects", "folders", "board"],
  lens: "inbox",
  cards,
  filing,
  now: 0,
  selected: new Map(),
  collapsed: new Set(),
  canAdd: true,
  ...over,
});

// deno-lint-ignore no-explicit-any
type Any = any;
/** Every node of `kind` in a spec, depth first. */
function all(spec: Any, kind: string): Any[] {
  const out: Any[] = [];
  const walk = (s: Any) => {
    if (!s || typeof s !== "object") return;
    if (s.kind === kind) out.push(s);
    for (const c of s.children ?? []) walk(c);
    if (s.child) walk(s.child);
  };
  walk(spec);
  return out;
}
/** A card row's text, with `|` where the host puts the gap between its two
 *  groups. */
const segText = (e: Any) => {
  const t = e.segments.map((s: Any) => s.text);
  return e.properties?.align === "between" ? `${t.slice(0, -1).join("").trim()} | ${t.at(-1).trim()}` : t.join("").trim();
};

// ── The list lenses: one table tree ────────────────────────────────────────

const inbox = panelSpec(input());
const [table] = all(inbox, "tree");
eq(table.key, listKey("inbox"), "inbox: one tree, keyed per lens");
eq(table.columns.map((c: Any) => c.title), ["", "Name", "Status", "Project", "Branch", "For"], "inbox: drawn as a table");
eq(
  table.itemKeys.filter((k: string) => groupIdOf(k) !== null),
  ["group:needs", "group:review", "group:working", "group:parked"],
  "inbox: a heading per section, in the order they need you",
);
eq(table.itemKeys[table.selectedIndex], cardItemKey(cards[0].key), "inbox: the cursor starts on the first card, not a heading");
eq(table.nodes[1].cells[2].text, "Postgres or Redis?", "inbox: a waiting agent's question is its status");
eq(table.expandedKeys.length, 4, "inbox: every group open");
eq(all(panelSpec(input({ collapsed: new Set(["parked"]) })), "tree")[0].expandedKeys.includes("group:parked"), false, "inbox: a folded group stays folded");
eq(all(panelSpec(input({ cards: [...cards, task("t", "todo")] })), "tree")[0].itemKeys.includes(cardItemKey("tasks:t")), false, "inbox: a plain card is not listed (it is not an agent)");

{
  const texts = (spec: Any) => JSON.stringify(spec);
  eq(texts(panelSpec(input({ notice: "Could not open x: gone" }))).includes("Could not open x: gone"), true, "notice: a card that did not open says why on the board");
  eq(texts(panelSpec(input())).includes("Could not open"), false, "notice: none when there is nothing to say");
}
const chosen = panelSpec(input({ selected: new Map([[listKey("inbox"), cards[2].key]]) }));
const t2 = all(chosen, "tree")[0];
eq(t2.itemKeys[t2.selectedIndex], cardItemKey(cards[2].key), "inbox: the cursor follows the card the host last reported");

const foldersTree = all(panelSpec(input({ lens: "folders" })), "tree")[0];
eq(foldersTree.nodes.filter((x: Any) => x.depth === 1).every((x: Any) => x.draggable === true), true, "folders: cards their backend files can be dragged to another folder");
eq(table.nodes.some((x: Any) => x.draggable), false, "inbox: cards are not draggable (sorting is automatic)");

// ── The Board: a row of columns, a card tree in each ──────────────────────

const board = panelSpec(input({ lens: "board" }));
eq(all(board, "labeledSection").length, 0, "board: no frame around a column (the cards are the boxes)");
const headingText = (l: Any) => l.segments.map((s: Any) => s.text).join("").trim();
const headingsOf = (spec: Any) => all(spec, "label").filter((l: Any) => /  \d+$/.test(l.segments?.at(-1)?.text ?? "")).map(headingText);
eq(headingsOf(board), ["Backlog  1", "Needs me  1", "Working  1", "Review  1", "Shipped  0"], "board: the board's own columns, each headed by its name and count");
eq(all(board, "divider").length, 2 + 5, "board: a rule under the header, one under each column's name, one over the hints");
{
  const nerd = headingsOf(panelSpec(input({ lens: "board", nerd: true })));
  eq(nerd, ["\uf187 Backlog  1", "\uf0f3 Needs me  1", "\uf013 Working  1", "\uf06e Review  1", "\uf135 Shipped  0"], "board: with Nerd Font icons, each column wears the icon of what it is for");
  eq(JSON.stringify(board).includes("\uf0f3"), false, "board: without them, no Nerd Font glyph at all");
}
const trees = all(board, "tree");
eq(trees.map((t: Any) => t.key), [0, 1, 2, 3].map(columnKey), "board: one tree per column with cards, keyed by position");
eq(columnIndexOf(columnKey(3)), 3, "board: a column's tree key reads back to its position");
eq(all(board, "label").some((l: Any) => l.segments?.[0]?.text.trim() === "nothing here"), true, "board: an empty column has no list to focus, only a word");
eq(trees.every((t: Any) => t.cardBorders && t.itemHeight === 2 && t.wheelStep === 1), true, "board: two-line bordered cards, one row per wheel notch");
{
  const asking = trees[1].nodes[0];
  eq(segText(asking.text), "● rate-limit | <1m", "card: its mark, its name and how long");
  eq(asking.text.properties.align, "between", "card: the age sits flush right");
  eq(segText(asking.extraLines[0]), "Postgres or Redis?", "card: a waiting agent's second line is its question");
  eq(segText(trees[3].nodes[0].extraLines[0]), "api · tab-names | ±1", "card: otherwise, where it is and what changed");
  const nerdReview = all(panelSpec(input({ lens: "board", nerd: true })), "tree")[3].nodes[0];
  eq(segText(nerdReview.extraLines[0]), "\uf401 api  \ue0a0 tab-names | ±1", "card: with Nerd Font icons, the project and branch wear theirs");
}
const pinned = panelSpec(input({ lens: "board", cards: [{ ...cards[3], pin: "shipped" }] }));
{
  const segs = all(pinned, "tree")[0].nodes[0].text.segments.map((s: Any) => s.text);
  eq(segs.some((t: string) => t.includes("⊙")), true, "card: a pinned card wears the pin");
  eq(segs.findIndex((t: string) => t.includes("⊙")) < segs.indexOf(cards[3].item.title), true, "card: the pin comes before the name, so a cut-short name keeps it");
}

// ── Plain cards: the same card, a task's fields ───────────────────────────

const tb: BoardDef = tasksBoard();
const now = Date.parse("2026-12-02T12:00:00");
const taskCards = [
  task("Write notes", "todo", { labels: ["docs", "urgent"], due: "2026-12-01", notes: "draft" }),
  task("Plain", "todo"),
  task("Review PR", "doing", { due: "2026-12-25" }),
];
const tinput = (over: Partial<ViewInput> = {}) =>
  input({ board: tb, lenses: ["board"], lens: "board", cards: taskCards, filing: [], now, ...over });
const tspec = panelSpec(tinput());
eq(headingsOf(tspec), ["To do  2", "Doing  1", "Done  0"], "tasks: a task board's own columns");
{
  const [todo, doing] = all(tspec, "tree");
  const notes = todo.nodes[0];
  eq(segText(notes.text), "○ Write notes | due yesterday", "task: a plain mark, its title, and when it is due");
  eq(notes.text.segments.at(-1).style.fg, "diagnostic.error_fg", "task: overdue in the alarm ink");
  eq(segText(notes.extraLines[0]), "docs urgent | ≡", "task: its labels as chips, and a mark for notes");
  eq(notes.extraLines[0].segments[1].style.fg, labelInk("docs"), "task: each label wears its own ink, always the same one");
  eq(segText(todo.nodes[1].text), "○ Plain", "task: no age on a plain card");
  eq(segText(doing.nodes[0].text), "○ Review PR | due Dec 25", "task: a date further off reads as a date");
}
eq(all(tspec, "button").filter((b: Any) => b.key?.startsWith("lens:")).length, 0, "tasks: one lens, so no lens tabs");
eq(statusText(taskCards[0]), "", "tasks: a plain card has no status");

// ── Sizes are the host's ───────────────────────────────────────────────────

for (const lens of ["inbox", "projects", "folders", "board"] as const) {
  const spec = panelSpec(input({ lens }));
  eq(all(spec, "tree").every((t: Any) => t.visibleRows === undefined), true, `${lens}: no tree is told its height`);
}

// ── Header: the board switch, the lenses, the tools ───────────────────────

const [pick] = all(inbox, "dropdown");
eq([pick.key, pick.options, pick.selectedIndex], ["wb-board", ["Agents", "Tasks", "+ New board…"], 0], "header: a switch between boards, and a way to make one");
const lensButtons = all(inbox, "button").filter((b: Any) => b.key?.startsWith("lens:"));
eq(lensButtons.map((b: Any) => [b.label.trim(), b.intent]), [
  ["Inbox", "primary"],
  ["Projects", "normal"],
  ["Folders", "normal"],
  ["Board", "normal"],
], "header: lens tabs, the current one primary");
eq(lensButtons.every((b: Any) => b.bare && !b.focusable), true, "header: the lenses are tabs, not framed buttons, and stay out of the focus ring");
eq(lensButtons[0].style.bg, "ui.tab_active_bg", "header: the current lens is filled like the editor's active tab");
eq(
  all(inbox, "label").filter((l: Any) => /^ M-\d$/.test(l.segments?.[0]?.text ?? "")).map((l: Any) => l.segments[0].text.trim()),
  ["M-1", "M-2", "M-3", "M-4"],
  "header: each lens tab shows the Alt chord that chooses it",
);
{
  const nerdButtons = all(panelSpec(input({ nerd: true })), "button").filter((b: Any) => b.key?.startsWith("lens:"));
  eq(nerdButtons.map((b: Any) => b.label.trim()), ["\uf01c Inbox", "\uf401 Projects", "\uf07b Folders", "\uf0db Board"], "header: with Nerd Font icons, each lens wears its icon");
  const caps = all(panelSpec(input({ nerd: true })), "label").filter((l: Any) => l.text === "\ue0b6" || l.text === "\ue0b4");
  eq(caps.length, 2, "header: the current lens has rounded caps, as the editor's tabs do");
}
const tools = (spec: Any) => all(spec, "button").filter((b: Any) => b.key?.startsWith("wb-")).map((b: Any) => b.key);
eq(tools(inbox), ["wb-add", "wb-columns", "wb-board-edit"], "header: add a card, edit the columns, the board's settings");
eq(tools(panelSpec(input({ canAdd: false }))), ["wb-columns", "wb-board-edit"], "header: no add on a board that shows no hand-made cards");

// ── Empty states ───────────────────────────────────────────────────────────

eq(JSON.stringify(panelSpec(input({ cards: [] }))).includes("Nothing here yet."), true, "empty: a list lens with nothing says so");
eq(headingsOf(panelSpec(tinput({ cards: [] }))), ["To do  0", "Doing  0", "Done  0"], "empty: the Board still shows its columns, where a first card goes");

// ── Hints ──────────────────────────────────────────────────────────────────

const hintKeys = (spec: Any) => all(spec, "hintBar")[0].entries.map((e: Any) => e.keys);
eq(hintKeys(tspec), ["Enter", "M-a", "M-d", "S-←/→", "M-←/→", "Esc"], "hints: a task board — add, delete, move, boards");
eq(hintKeys(inbox), ["Enter", "M-n", "Tab/M-1-4", "M-←/→", "Esc"], "hints: the Inbox — next waiting, lenses, boards");
eq(
  [...hintKeys(tspec), ...hintKeys(inbox)].filter((k: string) => /^[^A-Z]$/.test(k) || /^[a-z0-9[\]<>]( |$)/.test(k)),
  [],
  "hints: no shortcut is a plain character — they are Alt chords",
);

// ── Pages ──────────────────────────────────────────────────────────────────

{
  const page = panelSpec(tinput({
    page: { kind: "card", isNew: false, title: "T", notes: "N", labels: "a, b", due: "", columns: ["To do", "Doing", "Done"], column: 1, error: "Due must be a date" },
  }));
  eq(all(page, "tree").length, 0, "page: takes the board's place");
  eq(all(page, "text").map((t: Any) => [t.key, t.value]), [
    [PAGE_KEYS.cardTitle, "T"],
    [PAGE_KEYS.cardLabels, "a, b"],
    [PAGE_KEYS.cardDue, ""],
    [PAGE_KEYS.cardNotes, "N"],
  ], "page: a card's title, labels, due date and notes");
  eq(all(page, "dropdown").find((d: Any) => d.key === PAGE_KEYS.cardColumn).selectedIndex, 1, "page: and its column");
  eq(all(page, "button").filter((b: Any) => b.key?.startsWith("card-")).map((b: Any) => b.key), [PAGE_KEYS.cardSave, PAGE_KEYS.cardCancel, PAGE_KEYS.cardDelete], "page: save, cancel, delete");
  eq(JSON.stringify(page).includes("Due must be a date"), true, "page: says what is wrong");
  eq(hintKeys(page), ["Tab", "C-s", "Esc"], "page: its own hints");
  const fresh = panelSpec(tinput({ page: { kind: "card", isNew: true, title: "", notes: "", labels: "", due: "", columns: ["To do"], column: 0, error: "" } }));
  eq(all(fresh, "button").some((b: Any) => b.key === PAGE_KEYS.cardDelete), false, "page: nothing to delete on a new card");
}
{
  const page = panelSpec(tinput({ page: { kind: "columns", board: "Tasks", rows: [{ id: "todo", name: "To do" }, { id: "done", name: "Done" }], error: "" } }));
  eq(all(page, "text").map((t: Any) => t.key), ["col-name:todo", "col-name:done"], "columns: one field per column, keyed by its id");
  const b = (key: string) => all(page, "button").find((x: Any) => x.key === key);
  eq([b("col-up:todo").disabled, b("col-down:done").disabled, b("col-up:done").disabled], [true, true, false], "columns: the ends cannot move further");
}
{
  const page = panelSpec(tinput({
    page: { kind: "board", isNew: true, name: "", sources: [{ id: "tasks", label: "Hand-made cards", on: true }, { id: "workspaces", label: "Workspaces", on: false }], canDelete: false, error: "" },
  }));
  eq(all(page, "toggle").map((t: Any) => [t.key, t.checked]), [["board-src:tasks", true], ["board-src:workspaces", false]], "board page: which backends feed it");
  eq(all(page, "button").some((b: Any) => b.key === PAGE_KEYS.boardDelete), false, "board page: a new board has nothing to delete");
}

// ── Reading events back ────────────────────────────────────────────────────

const keys = treeItemKeys(board);
eq([...keys.keys()], trees.map((t: Any) => t.key), "treeItemKeys: every tree in the spec");
eq(cardKeyOf(cardItemKey("workspaces:ws-1")), "workspaces:ws-1", "item keys: a card's round-trips");
eq(cardKeyOf("group:needs"), null, "item keys: a heading is not a card");

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
