/** Universal Search's "All workspaces" ordering, grouping and terminal row
 *  names (`lib/workspace_groups.ts`). */
import { groupByWorkspace, orderWorkspaces, terminalRowName } from "../lib/workspace_groups.ts";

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

const windows = [
  { id: "w1", label: "main", root: "/w/main" },
  { id: "w2", label: "web", root: "/w/web" },
  { id: "w3", label: "api", root: "/w/api" },
  { id: "w4", label: "box", root: "/w/box", remote: { kind: "ssh", detail: "me@box", connected: true } },
  { id: "w5", label: "docs", root: "/w/docs" },
  { id: "w6", label: "pod", root: "/w/pod", remote: { kind: "kubernetes", detail: "ns/pod", connected: false } },
];

const ids = (ws: { id: WindowId }[]) => ws.map((w) => w.id);

eq(
  ids(orderWorkspaces({ id: "w3", root: "/w/api" }, windows, [])),
  ["w3", "w1", "w2", "w4", "w5"],
  "no dock: current first, then by window id; a disconnected remote left out",
);
eq(
  ids(orderWorkspaces({ id: "w3", root: "/w/api" }, windows, [
    { windowId: "w5", name: "docs" },
    { windowId: "w3", name: "api" },
    { windowId: "w2", name: "web" },
  ])),
  ["w3", "w5", "w2", "w1", "w4"],
  "dock order for the others; ones the dock does not list after them",
);
eq(
  orderWorkspaces({ id: "w1", root: "/cwd" }, windows, [{ windowId: "w1", name: "my-app" }, { windowId: "w2", name: "" }])
    .slice(0, 2)
    .map((w) => [w.name, w.root, w.current]),
  [["my-app", "/cwd", true], ["web", "/w/web", false]],
  "dock names win over labels unless empty; the current root is the cwd given",
);
eq(
  orderWorkspaces({ id: "w4", root: "/w/box" }, windows, []).map((w) => [w.id, w.remote]),
  [["w4", true], ["w1", false], ["w2", false], ["w3", false], ["w5", false]],
  "which are on a remote host, the current one included",
);
eq(
  ids(orderWorkspaces({ id: "w4", root: "/w/box" }, windows, [])),
  ["w4", "w1", "w2", "w3", "w5"],
  "from a remote workspace, every other connected one: each runs on its own machine",
);
eq(
  ids(orderWorkspaces({ id: "w6", root: "/w/pod" }, windows, [])),
  ["w6", "w1", "w2", "w3", "w4", "w5"],
  "the current workspace leads even when not connected",
);
eq(
  orderWorkspaces({ id: "w9", root: "/gone" }, windows, []).map((w) => [w.id, w.name]),
  [["w9", ""], ["w1", "main"], ["w2", "web"], ["w3", "api"], ["w4", "box"], ["w5", "docs"]],
  "a current window missing from the list still leads",
);

type Row = { text: string; ws?: WindowId };
const ws = orderWorkspaces({ id: "w3", root: "/w/api" }, windows, []);
eq(
  groupByWorkspace<Row>(
    [
      { workspace: ws[0], matches: [{ text: "a" }, { text: "b" }] },
      { workspace: ws[1], matches: [] },
      { workspace: ws[2], matches: [{ text: "c" }] },
    ],
    (w, n) => ({ text: `${w.name} · ${n}` }),
    (m, w) => ({ ...m, ws: w.id }),
  ),
  [
    { text: "api · 2" },
    { text: "a", ws: "w3" },
    { text: "b", ws: "w3" },
    { text: "web · 1" },
    { text: "c", ws: "w2" },
  ],
  "one header per workspace with matches, matches tagged, empty groups dropped",
);

const screens = [
  { file: "/d/terminals/x/fresh-terminal-1.txt", name: "claude" },
  { file: "", name: "orphan" },
  { file: "/d/terminals/x/fresh-terminal-2.txt", name: "" },
];
eq(terminalRowName("/d/terminals/x/fresh-terminal-1.txt", screens), "claude", "an open terminal's file: its name");
eq(
  terminalRowName("/d/terminals/x/fresh-terminal-3-closed-17.txt", screens),
  "fresh-terminal-3-closed-17.txt",
  "a closed terminal's file: the file's name",
);
eq(terminalRowName("/d/terminals/x/fresh-terminal-2.txt", screens), "fresh-terminal-2.txt", "an unnamed terminal: the file's name");
eq(terminalRowName("C:\\d\\fresh-terminal-4.txt", []), "fresh-terminal-4.txt", "Windows separators");

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
