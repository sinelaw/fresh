/** Workboard's widget spec (`workboard/view.ts`): which widgets the
 *  panel is built from, their keys, and what each card says — the same
 *  card code for every backend. Layout itself is the host's, so nothing
 *  here measures; the one size rule tested is that the plugin hands the
 *  host none. */
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { agentsBoard, type BoardDef, type Card, cardKey, tasksBoard, type WorkboardItem } from "../workboard/model.ts";
import {
  BOARD_KEY,
  cardItemKey,
  cardKeyOf,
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

function card(name: string, state: WorkspaceLike["agentState"], extra: Partial<WorkspaceLike> = {}, question: string | null = null): Card {
  const ws: WorkspaceLike = {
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
  const item = { ...workspaceItem(ws, question, "local", t), project: { id: "repo:api", label: extra.root ? "web" : "api" } };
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
  board: agentsBoard(t),
  boards,
  lenses: ["inbox", "projects", "folders", "board"],
  lens: "inbox",
  cards,
  filing,
  now: 0,
  selected: new Map(),
  collapsed: new Set(),
  canAdd: true,
  t,
  // As the editor names the board's keys (`getKeybindingLabel`).
  keys: {
    workboard_lens_1: "Alt+1", workboard_lens_2: "Alt+2", workboard_lens_3: "Alt+3", workboard_lens_4: "Alt+4",
    workboard_add_card: "Alt+A", workboard_columns: "Alt+C", workboard_board_settings: "Alt+B",
    workboard_delete_card: "Alt+D", workboard_unpin: "Alt+P", workboard_select_next_waiting: "Alt+N",
    workboard_prev_board: "Alt+Left", workboard_next_board: "Alt+Right",
  },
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
  const t = (segs: Any[]) => segs.map((s: Any) => s.text).join("").trim();
  return e.trailing ? `${t(e.segments)} | ${t(e.trailing)}` : t(e.segments);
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
{
  const found: Card = {
    key: cardKey("detected", "h"),
    source: "detected",
    kind: "history",
    item: { id: "h", title: "found", state: "idle", cwd: "/home/me/found" },
    since: 0,
    pin: null,
  };
  const tree = all(panelSpec(input({ lens: "folders", cards: [...cards, found] })), "tree")[0];
  const row = tree.itemKeys.indexOf(cardItemKey(found.key));
  eq(row >= 0 && tree.nodes[row].draggable === true, true, "folders: a card no backend files can be picked up too, so its drop can say why it stays");
}
eq(table.nodes.some((x: Any) => x.draggable), false, "inbox: cards are not draggable (sorting is automatic)");

// ── The Board: one board widget of columns ────────────────────────────────

const board = panelSpec(input({ lens: "board" }));
const boardOf = (spec: Any) => all(spec, "board")[0];
const headingText = (h: Any) => h.segments.map((s: Any) => s.text).join("").trim();
const headingsOf = (spec: Any) => boardOf(spec).columns.map((c: Any) => headingText(c.heading));
const cardsIn = (spec: Any, column: number) => boardOf(spec).columns[column].cards;
eq(all(board, "board").length, 1, "board: one board widget");
eq(boardOf(board).key, BOARD_KEY, "board: keyed");
eq(all(board, "tree").length, 0, "board: no trees: the columns are the board's");
eq(headingsOf(board), ["Backlog  1", "Needs me  1", "Working  1", "Review  1", "Shipped  0"], "board: the board's own columns, each headed by its name and count");
eq(boardOf(board).columns.map((c: Any) => c.key), ["backlog", "needs", "working", "review", "shipped"], "board: a column is keyed by its id, what a move names");
eq(boardOf(board).columns[1].accent, "diagnostic.error_fg", "board: a column's rule wears the ink of what it is for");
{
  const nerd = headingsOf(panelSpec(input({ lens: "board", nerd: true })));
  eq(nerd, ["\uf187 Backlog  1", "\uf0f3 Needs me  1", "\uf013 Working  1", "\uf06e Review  1", "\uf135 Shipped  0"], "board: with Nerd Font icons, each column wears the icon of what it is for");
  eq(JSON.stringify(board).includes("\uf0f3"), false, "board: without them, no Nerd Font glyph at all");
}
eq(boardOf(board).columns[4].cards.length, 0, "board: an empty column, which the host says is empty");
eq(boardOf(board).columns.flatMap((c: Any) => c.cards).every((c: Any) => c.draggable && c.lines.length === 2), true, "board: two-line cards, every one draggable");
{
  const asking = cardsIn(board, 1)[0];
  eq(asking.key, "workspaces:ws-rate-limit", "card: keyed by its card key, what select / activate / move name");
  eq(segText(asking.lines[0]), "● rate-limit | <1m", "card: its mark, its name and how long");
  eq(asking.lines[0].trailing.map((g: Any) => g.text.trim()), ["<1m"], "card: the age is the row's end group, flush right");
  eq(segText(asking.lines[1]), "Postgres or Redis? | ", "card: a waiting agent's second line is its question");
  eq(segText(cardsIn(board, 3)[0].lines[1]), "api · tab-names | ±1", "card: otherwise, where it is and what changed");
  const nerdReview = cardsIn(panelSpec(input({ lens: "board", nerd: true })), 3)[0];
  eq(segText(nerdReview.lines[1]), "\uf401 api  \ue0a0 tab-names | ±1", "card: with Nerd Font icons, the project and branch wear theirs");
}
eq(boardOf(panelSpec(input({ lens: "board", selected: new Map([[BOARD_KEY, cards[2].key]]) }))).selected, cards[2].key, "board: the recorded selection is the seed");
const pinned = panelSpec(input({ lens: "board", cards: [{ ...cards[3], pin: "shipped" }] }));
{
  const segs = cardsIn(pinned, 4)[0].lines[0].segments.map((s: Any) => s.text);
  eq(segs.some((t: string) => t.includes("⊙")), true, "card: a pinned card wears the pin");
  eq(segs.findIndex((t: string) => t.includes("⊙")) < segs.indexOf(cards[3].item.title), true, "card: the pin comes before the name, so a cut-short name keeps it");
}

// ── Plain cards: the same card, a task's fields ───────────────────────────

const tb: BoardDef = tasksBoard(t);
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
  const [todo, doing] = [cardsIn(tspec, 0), cardsIn(tspec, 1)];
  const notes = todo[0];
  eq(segText(notes.lines[0]), "○ Write notes | ", "task: a plain mark and its title, the whole first line");
  eq(segText(notes.lines[1]), "due yesterday  docs · urgent | ≡", "task: when it is due, its labels as chips, and a mark for notes");
  eq(notes.lines[1].segments[1].style.fg, "diagnostic.error_fg", "task: overdue in the alarm ink");
  eq(notes.lines[1].segments[3].style.fg, labelInk("docs"), "task: each label wears its own ink, always the same one");
  eq(segText(todo[1].lines[0]), "○ Plain | ", "task: no age on a plain card");
  eq(segText(doing[0].lines[1]), "due Dec 25 | ", "task: a date further off reads as a date");
}
eq(all(tspec, "tabs").length, 0, "tasks: one lens, so no lens tabs");
eq(statusText(taskCards[0]), "", "tasks: a plain card has no status");

// ── Sizes are the host's ───────────────────────────────────────────────────

for (const lens of ["inbox", "projects", "folders", "board"] as const) {
  const spec = panelSpec(input({ lens }));
  eq(all(spec, "tree").every((t: Any) => t.visibleRows === undefined), true, `${lens}: no tree is told its height`);
}

// ── Header: the board switch, the lenses, the tools ───────────────────────

const [pick] = all(inbox, "dropdown");
eq([pick.key, pick.options, pick.selectedIndex], ["wb-board", ["Agents", "Tasks", "+ New board…"], 0], "header: a switch between boards, and a way to make one");
const [lensTabs] = all(inbox, "tabs");
eq(lensTabs.tabs.map((t: Any) => t.label), ["Inbox", "Projects", "Folders", "Board"], "header: the lenses are tabs");
eq(lensTabs.selectedIndex, 0, "header: the current lens is the chosen tab");
eq(lensTabs.tabs.map((t: Any) => t.hint), ["Alt+1", "Alt+2", "Alt+3", "Alt+4"], "header: each lens tab shows the key that chooses it, as the editor names it");
{
  const [nerdTabs] = all(panelSpec(input({ nerd: true })), "tabs");
  eq(nerdTabs.tabs.map((t: Any) => t.label), ["\uf01c Inbox", "\uf401 Projects", "\uf07b Folders", "\uf0db Board"], "header: with Nerd Font icons, each lens wears its icon");
}
const tools = (spec: Any) => all(spec, "button").filter((b: Any) => b.key?.startsWith("wb-")).map((b: Any) => b.key);
eq(tools(inbox), ["wb-add", "wb-columns", "wb-board-edit"], "header: add a card, edit the columns, the board's settings");
eq(tools(panelSpec(input({ canAdd: false }))), ["wb-columns", "wb-board-edit"], "header: no add on a board that shows no hand-made cards");

// ── Empty states ───────────────────────────────────────────────────────────

eq(JSON.stringify(panelSpec(input({ cards: [] }))).includes("Nothing here yet."), true, "empty: a list lens with nothing says so");
eq(headingsOf(panelSpec(tinput({ cards: [] }))), ["To do  0", "Doing  0", "Done  0"], "empty: the Board still shows its columns, where a first card goes");

// ── Hints ──────────────────────────────────────────────────────────────────

const hintKeys = (spec: Any) => all(spec, "hintBar")[0].entries.map((e: Any) => e.keys);
eq(
  hintKeys(panelSpec(tinput({ focused: { deletable: true, pinned: false } }))),
  ["Enter", "Alt+A", "Alt+D", "drag/Shift+←↑↓→", "Alt+C/Alt+B", "Alt+Left/Alt+Right", "Esc"],
  "hints: a task board — add, delete this card, move, columns and board, boards",
);
eq(hintKeys(tspec), ["Enter", "Alt+A", "drag/Shift+←↑↓→", "Alt+C/Alt+B", "Alt+Left/Alt+Right", "Esc"], "hints: no delete for a card that cannot be deleted");
eq(
  hintKeys(panelSpec(input({ lens: "board", focused: { deletable: false, pinned: true } }))),
  ["Enter", "Alt+A", "Alt+P", "Alt+N", "Tab", "drag/Shift+←↑↓→", "Alt+C/Alt+B", "Alt+Left/Alt+Right", "Esc"],
  "hints: unpin, on a pinned card",
);
eq(hintKeys(inbox), ["Enter", "Alt+A", "Alt+N", "Tab", "←/→", "Alt+C/Alt+B", "Alt+Left/Alt+Right", "Esc"], "hints: the Inbox — next waiting, lenses, fold, boards");
eq(hintKeys(panelSpec(tinput({ cards: [] }))), ["Alt+A", "Alt+C/Alt+B", "Alt+Left/Alt+Right", "Esc"], "hints: an empty board — only what does something");
{
  // The bar fits itself: each hint says how much it is worth keeping.
  const bar = all(panelSpec(tinput({ focused: { deletable: true, pinned: false } })), "hintBar")[0].entries;
  const priority = (keys: string) => bar.find((e: Any) => e.keys === keys)?.priority;
  eq(priority("Esc"), undefined, "hints: Esc is never dropped");
  eq(
    ["Enter", "Alt+A", "Alt+D"].every((k) => priority(k) > priority("drag/Shift+←↑↓→") && priority(k) > priority("Alt+Left/Alt+Right")),
    true,
    "hints: on a narrow screen what a key does to this card goes last",
  );
}
eq(hintKeys(panelSpec(tinput({ asking: true }))), ["Tab/←→", "Enter", "Esc"], "hints: a dialog's keys while one is up");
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

const inboxSpec = panelSpec(input({ lens: "inbox" }));
const keys = treeItemKeys(inboxSpec);
eq([...keys.keys()], all(inboxSpec, "tree").map((t: Any) => t.key), "treeItemKeys: every tree in the spec");
eq(cardKeyOf(cardItemKey("workspaces:ws-1")), "workspaces:ws-1", "item keys: a card's round-trips");
eq(cardKeyOf("group:needs"), null, "item keys: a heading is not a card");

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
