/** Workboard's widget spec (`workboard/view.ts`): which widgets the
 *  panel is built from, their keys, and what each card says. Layout itself
 *  is the host's, so nothing here measures; the one size rule tested is that
 *  the plugin hands the host none. */
import { type Card, cardKey, type WorkspaceLike } from "../workboard/model.ts";
import {
  cardItemKey,
  cardKeyOf,
  columnKey,
  gitText,
  groupIdOf,
  listKey,
  panelSpec,
  statusText,
  treeItemKeys,
  type ViewInput,
} from "../workboard/view.ts";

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
    root: `/w/${name}`,
    projectPath: "/r/api",
    agentState: state,
    title: "",
    ...extra,
  };
  return { key: cardKey(ws), ws, since: 0, pin: null, question };
}

const cards = [
  card("rate-limit", "blocked", {}, "Postgres or Redis?"),
  card("tab-names", "done", { git: { branch: "tab-names", dirty: 1 } }),
  card("lsp-cache", "working", { projectPath: "/r/web", folderId: "f1" }),
  card("old-spike", "idle"),
];
const folders = [{ folderId: "f1", name: "Frontend", parent: null, depth: 0 }];
const input = (over: Partial<ViewInput> = {}): ViewInput => ({
  lens: "inbox",
  cards,
  folders,
  now: 0,
  selected: new Map(),
  collapsed: new Set(),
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

// ── The list lenses: one table tree ────────────────────────────────────────

const inbox = panelSpec(input());
const [table] = all(inbox, "tree");
eq(table.key, listKey("inbox"), "inbox: one tree, keyed per lens");
eq(table.columns.map((c: Any) => c.title), ["", "Workspace", "Status", "Project", "Branch", "For"], "inbox: drawn as a table");
eq(
  table.itemKeys.filter((k: string) => groupIdOf(k) !== null),
  ["group:needs", "group:review", "group:working", "group:parked"],
  "inbox: a heading per section, in the order they need you",
);
eq(table.itemKeys[table.selectedIndex], cardItemKey(cards[0].key), "inbox: the cursor starts on the first card, not a heading");
eq(table.nodes[1].cells[2].text, "Postgres or Redis?", "inbox: a waiting agent's question is its status");
eq(table.expandedKeys.length, 4, "inbox: every group open");
eq(panelSpec(input({ collapsed: new Set(["parked"]) })).children[2].expandedKeys.includes("group:parked"), false, "inbox: a folded group stays folded");

{
  const texts = (spec: Any) => JSON.stringify(spec);
  eq(texts(panelSpec(input({ notice: "Could not open x: gone" }))).includes("Could not open x: gone"), true, "notice: a card that did not open says why on the board");
  eq(texts(panelSpec(input())).includes("Could not open"), false, "notice: none when there is nothing to say");
}
const chosen = panelSpec(input({ selected: new Map([[listKey("inbox"), cards[2].key]]) }));
const t2 = all(chosen, "tree")[0];
eq(t2.itemKeys[t2.selectedIndex], cardItemKey(cards[2].key), "inbox: the cursor follows the card the host last reported");

const foldersTree = all(panelSpec(input({ lens: "folders" })), "tree")[0];
eq(foldersTree.nodes.filter((x: Any) => x.depth === 1).every((x: Any) => x.draggable === true), true, "folders: cards can be dragged to another folder");
eq(table.nodes.some((x: Any) => x.draggable), false, "inbox: cards are not draggable (sorting is automatic)");

// ── The Board: a row of sections, a card tree in each ──────────────────────

const board = panelSpec(input({ lens: "board" }));
eq(all(board, "labeledSection").length, 0, "board: no frame around a column (the cards are the boxes)");
const headingText = (l: Any) => l.segments.map((s: Any) => s.text).join("").trim();
const headings = all(board, "label").filter((l: Any) => /  \d+$/.test(l.segments?.at(-1)?.text ?? ""));
eq(
  headings.map(headingText),
  ["Backlog  1", "Needs me  1", "Working  1", "Review  1", "Shipped  0"],
  "board: five columns, each headed by its name and count",
);
eq(
  all(board, "divider").length,
  2 + 5,
  "board: a rule under the header, one under each column's name, one over the hints",
);
{
  const nerdBoard = panelSpec(input({ lens: "board", nerd: true }));
  const nerdHeadings = all(nerdBoard, "label").filter((l: Any) => /  \d+$/.test(l.segments?.at(-1)?.text ?? ""));
  eq(nerdHeadings.map(headingText), [" Backlog  1", " Needs me  1", " Working  1", " Review  1", " Shipped  0"], "board: with Nerd Font icons, each column wears its icon");
  eq(JSON.stringify(board).includes(""), false, "board: without them, no Nerd Font glyph at all");
}
const trees = all(board, "tree");
eq(trees.map((t: Any) => t.key), ["backlog", "needs", "working", "review"].map(columnKey), "board: one tree per column with cards");
eq(
  all(board, "label").some((l: Any) => l.segments?.[0]?.text.trim() === "nothing here"),
  true,
  "board: an empty column has no list to focus, only a word",
);
eq(trees.every((t: Any) => t.cardBorders && t.itemHeight === 2), true, "board: two-line bordered cards");
{
  // A card row is two groups the host spaces apart; this joins them with
  // a `|` where the gap goes.
  const segText = (e: Any) => {
    const t = e.segments.map((s: Any) => s.text);
    return e.properties?.align === "between" ? `${t.slice(0, -1).join("").trim()} | ${t.at(-1).trim()}` : t.join("").trim();
  };
  const asking = trees[1].nodes[0];
  eq(segText(asking.text), "● rate-limit | <1m", "board: a card's first line is its mark, its name and how long");
  eq(asking.text.properties.align, "between", "board: the age sits flush right on the card");
  eq(segText(asking.extraLines[0]), "Postgres or Redis?", "board: a waiting agent's second line is its question");
  const review = trees[3].nodes[0];
  eq(segText(review.extraLines[0]), "api · tab-names | ±1", "board: otherwise, where it is and what changed");
  const nerdReview = all(panelSpec(input({ lens: "board", nerd: true })), "tree")[3].nodes[0];
  eq(segText(nerdReview.extraLines[0]), " api   tab-names | ±1", "board: with Nerd Font icons, the project and branch wear theirs");
}
const pinned = panelSpec(input({ lens: "board", cards: [{ ...cards[3], pin: "shipped" }] }));
eq(all(pinned, "tree").find((t: Any) => t.key === columnKey("shipped")).nodes[0].text.segments.some((s: Any) => s.text.includes("⊙")), true, "board: a pinned card wears the pin");
{
  const segs = all(pinned, "tree").find((t: Any) => t.key === columnKey("shipped")).nodes[0].text.segments.map((s: Any) => s.text);
  eq(segs.findIndex((t: string) => t.includes("⊙")) < segs.indexOf(cards[3].ws.name), true, "board: the pin comes before the name, so a cut-short name keeps it");
}

// ── Sizes are the host's ───────────────────────────────────────────────────

for (const lens of ["inbox", "projects", "folders", "board"] as const) {
  const spec = panelSpec(input({ lens }));
  eq(all(spec, "tree").every((t: Any) => t.visibleRows === undefined), true, `${lens}: no tree is told its height`);
}

// ── Header, empty state, and reading events back ───────────────────────────

const buttons = all(inbox, "button");
eq(buttons.map((b: Any) => [b.label.trim(), b.intent]), [
  ["Inbox", "primary"],
  ["Projects", "normal"],
  ["Folders", "normal"],
  ["Board", "normal"],
], "header: lens buttons, the current one primary");
eq(buttons.every((b: Any) => b.bare && !b.focusable), true, "header: the lenses are tabs, not framed buttons, and stay out of the focus ring");
eq(buttons[0].style.bg, "ui.tab_active_bg", "header: the current lens is filled like the editor's active tab");
eq(
  all(inbox, "label").filter((l: Any) => /^ \d$/.test(l.segments?.[0]?.text ?? "")).map((l: Any) => l.segments[0].text.trim()),
  ["1", "2", "3", "4"],
  "header: each lens tab shows the number key that chooses it",
);
{
  const nerdButtons = all(panelSpec(input({ nerd: true })), "button");
  eq(nerdButtons.map((b: Any) => b.label.trim()), [" Inbox", " Projects", " Folders", " Board"], "header: with Nerd Font icons, each lens wears its icon");
  const caps = all(panelSpec(input({ nerd: true })), "label").filter((l: Any) => l.text === "" || l.text === "");
  eq(caps.length, 2, "header: the current lens has rounded caps, as the editor's tabs do");
}
eq(all(panelSpec(input({ cards: [] })), "tree").length, 0, "empty: no tree, a message instead");

const keys = treeItemKeys(board);
eq([...keys.keys()], trees.map((t: Any) => t.key), "treeItemKeys: every tree in the spec");
eq(cardKeyOf(cardItemKey("ws-1")), "ws-1", "item keys: a card's round-trips");
eq(cardKeyOf("group:needs"), null, "item keys: a heading is not a card");

// ── What a card says ───────────────────────────────────────────────────────

eq(statusText(cards[1]), "finished, not looked at", "status: unseen finished work");
eq(statusText(card("x", "unknown")), "no agent output", "status: no signal");
eq(
  statusText(card("x", "unknown", { kind: "pending", pending: { phase: "error", message: "ssh not found" } })),
  "failed: ssh not found",
  "status: a failed create says why",
);
eq(statusText(card("x", "unknown", { kind: "pending" })), "starting…", "status: a create in flight");
eq(statusText(card("x · claude", "working", { title: "claude" })), "", "status: a title already in the name is not repeated");
eq(gitText(cards[1]), "tab-names · 1 changed", "git: branch and changes");
eq(gitText(card("x", "idle", { git: { branch: "b", ahead: 2, behind: 1 } })), "b · ↑2 ↓1", "git: ahead and behind");

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
