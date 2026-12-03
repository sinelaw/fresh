/// <reference path="../lib/fresh.d.ts" />

// Drawing the dock: its rows and cards, the attention and title lines, the
// filter and the menus' contents. Nothing here acts on an event; dock.ts
// does that and calls these to redraw.

import { type LiveSession } from "../lib/live_sessions.ts";
import { type WidgetSpec, button, col, divider, dropdown, flexSpacer, hintBar, label, labeledSection, list, overlay, radio, raw, row, spacer, styledRow, text, toggle, tree, treeNode } from "../lib/widgets.ts";
import { STATE_SYMBOL, sessionState } from "./agent_state.ts";
import { type DockMenuState, type DockNode, type DockUi } from "./dock_state.ts";
import { DATE_BUCKETS, type DateBucket, FOLDER_NODE_PREFIX, childFoldersOf, dateBucketOf, dockGroupBy, folderById, folderNodeKey, folderOfSession, isPinned, lastInteractionMs, sessionLastActiveDay, sessionNodeKey } from "./dock_store.ts";
import { EXTERNAL_GROUPS, type ExternalGroup, LIVE_NODE_PREFIX, PINNED_VIEW_ID, dateViewId, desktopLink, dockExpandedKeys, externalFeed, externalFolderId, externalFolderOf, externalGroupKey, externalGroupName, externalGroupOf, externalGroupProblems, externalPlan, externalUnrepresented, isExternalFolder, isViewFolder, liveByKey, liveInfoLines, liveNodeKey, liveTail, teleportedWorkspace } from "./external.ts";
import { SECTION_STYLE, footerRule, withAccel } from "./form_widgets.ts";
import { actionEligible, buildConfirmBody, busyAction } from "./lifecycle.ts";
import { pendingActionable, pendingMsgFg } from "./placeholder.ts";
import { allSessions, getSession, sessionEntries, sessionIds, stableOrderKey } from "./sessions.ts";
import { reconcileSessions, requestAllWorkspaces, sessionContent } from "./sync.ts";
import { type AgentSession, type DockFolder, type Entry, type SessionBackend } from "./types.ts";
import { normRoot, utf8Len } from "./util.ts";

const editor = getEditor();

// The dock's project scope dropdown, by widget key. It is a `list`, so ↑/↓
// and Enter are the list's own and the plugin hears `select` and `activate`;
// Esc is the dock mode's, and closes it.
export const PROJECT_MENU_KEY = "project-pick";

// The floor of the manifest's width rule (`orchestrator.manifest.json`).
// The dock's actual width is the host's; `dockWidth()` reads it back.
export const DOCK_MIN_WIDTH_COLS = 24;

// `×` (U+00D7), the multiplication sign the file explorer's close button and
// the host's native modal `[×]` use — not the ASCII letter — so all three
// close affordances read identically.
export const DOCK_CLOSE_GLYPH = "×";

// The dock column's width as the host carves it (mounted, held open at
// startup, or what it would get). `0` means the terminal is too narrow for
// a dock; content math floors at the declared minimum so it can still wrap.
export function dockWidth(): number {
  return editor.dockCols() || DOCK_MIN_WIDTH_COLS;
}

// Inner content width for a given dock width: the host reserves one
// column for the right border plus an editor-side gutter, so list rows
// get `dockWidth - 2` cells. Floored so a clamped/narrow dock still
// renders something. Drives session name/tag truncation. (The header
// divider is host-rendered via `divider()`, so it no longer needs this.)
export function dockContentCols(dockWidth: number): number {
  return Math.max(8, dockWidth - 2);
}

// The group's rows: those, matching the dock's search.
export function externalVisible(dk: DockUi): LiveSession[] {
  const needle = (dk.openDialog?.filter.value ?? "").trim().toLowerCase();
  return externalUnrepresented(dk.external).filter((s) =>
    needle === "" ||
    `${s.title} ${liveTail(dk.external, s)} ${s.agent}`.toLowerCase().includes(needle)
  );
}

export function liveStateEntry(s: LiveSession): Entry {
  const sym = STATE_SYMBOL[s.state];
  return { text: sym.glyph + " ", style: { fg: sym.fg, bold: true } };
}

// Compact: the title, and the state in the dock's indicator column. Where it
// runs is in its menu (a tail here would only be cut off at the dock's edge).
export function liveNodeEntry(dk: DockUi, s: LiveSession): TextPropertyEntry {
  return withRowMenuOnHover(cardSplitRow(
    [{ text: s.title, style: { bold: true } }],
    indicatorColumn(dk, [], liveStateEntry(s)),
  ));
}

// Card: the same two rows a workspace card has — name and agent, then where.
export function liveCardPrimary(dk: DockUi, s: LiveSession): TextPropertyEntry {
  return cardSplitRow(
    [{ text: s.title, style: { bold: true } }],
    indicatorColumn(dk, [{ text: s.agent, style: { fg: "ui.menu_disabled_fg" } }], liveStateEntry(s)),
  );
}

export function liveCardExtraLines(dk: DockUi, s: LiveSession): TextPropertyEntry[] {
  return [
    cardSplitRow([{ text: "  " + liveTail(dk.external, s), style: { fg: "ui.menu_disabled_fg", italic: true } }], []),
  ];
}

// The group header: a folder row, with the same `●n ✓n` roll-up, so a
// folded group still says when a session out there needs you.
export function externalGroupEntry(group: ExternalGroup, live: LiveSession[]): TextPropertyEntry {
  const rollup = { blocked: 0, done: 0 };
  for (const s of live) {
    if (s.state === "blocked") rollup.blocked++;
    else if (s.state === "done") rollup.done++;
  }
  return folderNodeEntry(
    { id: externalFolderId(group), name: externalGroupName(group), parent: null },
    live.length,
    rollup,
  );
}

export interface DockTree {
  nodes: TreeNode[];
  keys: string[];
  model: DockNode[];
}

// Turn the filtered session list into the tree the dock renders:
// user folders (nested) with their member sessions, then the ungrouped
// sessions at top level. When a search is active, folders with no
// matching descendant are dropped so results aren't buried under empty
// folders.
export function buildDockTree(dk: DockUi, filtered: number[]): DockTree {
  dk.dockRemoteThisBuild = null;
  dk.dockRemoteThisBuild = dockHasRemote(dk);
  dk.dockMissingThisBuild = new Map();
  try {
    return buildDockTreeRows(dk, filtered);
  } finally {
    dk.dockRemoteThisBuild = null;
    dk.dockMissingThisBuild = null;
  }
}

export function workspaceFolderMissing(dk: DockUi, s: AgentSession): boolean {
  if (s.remote || s.pending || s.discovered || !s.root) return false;
  const cached = dk.dockMissingThisBuild?.get(s.id);
  if (cached !== undefined) return cached;
  const missing = !editor.fileExists(editor.localPath(s.root));
  dk.dockMissingThisBuild?.set(s.id, missing);
  return missing;
}

export function buildDockTreeRows(dk: DockUi, filtered: number[]): DockTree {
  const nodes: TreeNode[] = [];
  const keys: string[] = [];
  const model: DockNode[] = [];

  // Pinned workspaces leave their folder for the Pinned heading at the top.
  const pinned = dk.openPanel !== null
    ? filtered.filter((id) => {
      const s = getSession(dk.sessions, id);
      return !!s && isPinned(dk.dockStore, s);
    })
    : [];
  const pinnedSet = new Set(pinned);
  const membersByFolder = new Map<string | null, number[]>();
  for (const id of filtered) {
    if (pinnedSet.has(id)) continue;
    const fid = folderOfSession(dk.dockStore, id);
    const arr = membersByFolder.get(fid) ?? [];
    arr.push(id);
    membersByFolder.set(fid, arr);
  }
  // External sessions the user filed into a folder show there (they are
  // still external: filing forks nothing); the rest stay in their
  // product's group, emitted last.
  const allLive = dk.openPanel ? externalVisible(dk) : [];
  // By date, folders are not drawn: an external session filed into one goes
  // back to its product's group.
  const byDate = dk.openPanel !== null && dockGroupBy() === "date";
  const liveByFolder = new Map<string, LiveSession[]>();
  const liveUnfiled: LiveSession[] = [];
  for (const s of allLive) {
    const fid = byDate ? null : externalFolderOf(dk.external, s.key);
    if (fid) liveByFolder.set(fid, [...(liveByFolder.get(fid) ?? []), s]);
    else liveUnfiled.push(s);
  }
  const countRec = (fid: string): number => {
    let n = (membersByFolder.get(fid) ?? []).length + (liveByFolder.get(fid)?.length ?? 0);
    for (const c of childFoldersOf(dk.dockStore, fid)) n += countRec(c.id);
    return n;
  };
  // Every session under a folder, recursively — for the attention
  // roll-up (`●2 ✓1`) on the folder row.
  const membersRec = (fid: string): number[] => {
    const out = [...(membersByFolder.get(fid) ?? [])];
    for (const c of childFoldersOf(dk.dockStore, fid)) out.push(...membersRec(c.id));
    return out;
  };
  // …and the external sessions filed under it, counted by their own state,
  // so a collapsed folder can't hide one of those that needs you either.
  const liveRec = (fid: string): LiveSession[] => {
    const out = [...(liveByFolder.get(fid) ?? [])];
    for (const c of childFoldersOf(dk.dockStore, fid)) out.push(...liveRec(c.id));
    return out;
  };
  const rollupRec = (fid: string): { blocked: number; done: number } => {
    const r = attentionCounts(dk, membersRec(fid));
    for (const s of liveRec(fid)) {
      if (s.state === "blocked") r.blocked++;
      else if (s.state === "done") r.done++;
    }
    return r;
  };
  const searching = (dk.openDialog?.filter.value ?? "") !== "";
  // A drag in progress: the row lifted, and the row a drop now would land in.
  const lifted = dk.dockDrag?.key ?? null;
  // A drop being previewed keeps its folder lit until the row lands.
  const dropKey = dockDropTargetKey(dk) ?? dk.pendingDockDrop?.landKey ?? null;
  const liftedGroup = lifted?.startsWith(LIVE_NODE_PREFIX)
    ? liveByKey(dk.external, lifted.slice(LIVE_NODE_PREFIX.length))?.agent ?? null
    : null;

  const emitFolder = (f: DockFolder, depth: number): void => {
    const entry = folderNodeEntry(f, countRec(f.id), rollupRec(f.id));
    nodes.push(
      treeNode(folderNodeKey(f.id) === dropKey ? dropTargetEntry(entry) : entry, {
        depth,
        hasChildren: true,
      }),
    );
    keys.push(folderNodeKey(f.id));
    model.push({ kind: "folder", folderId: f.id });
  };
  // "card" density (dock only) renders session leaves as fixed-height
  // multi-row cards inside a rounded border (`cardBorders` on the
  // tree); "compact" keeps the single-line row. Folders stay one
  // single-row line either way.
  const card = dk.openPanel !== null && dk.dockView === "card";
  const emitSession = (id: number, depth: number): void => {
    const plain = card ? sessionCardPrimary(dk, id) : sessionNodeEntry(dk, id);
    // Choosing a folder: a workspace is not a target. Dragged: lifted.
    const primary = dk.movePick
      ? dimEntry(plain)
      : sessionNodeKey(id) === lifted ? liftedEntry(plain) : plain;
    nodes.push(
      treeNode(primary, {
        depth,
        hasChildren: false,
        // No gutter: a row starts where a sibling folder's ▼ does, so rows
        // and folders at one level line up (at the dock's edge for the top
        // level).
        flush: true,
        // Dragged onto another row, it is filed where that row is.
        draggable: true,
        extraLines: card ? sessionCardExtraLines(dk, id) : undefined,
      }),
    );
    keys.push(sessionNodeKey(id));
    model.push({ kind: "session", sessionId: id });
  };
  const emitLive = (s: LiveSession, depth: number): void => {
    const plain = card ? liveCardPrimary(dk, s) : liveNodeEntry(dk, s);
    const primary = dk.movePick
      ? dimEntry(plain)
      : liveNodeKey(s.key) === lifted ? liftedEntry(plain) : plain;
    nodes.push(
      treeNode(primary, {
        depth,
        hasChildren: false,
        flush: true,
        draggable: true,
        extraLines: card ? liveCardExtraLines(dk, s) : undefined,
      }),
    );
    keys.push(liveNodeKey(s.key));
    model.push({ kind: "live", liveKey: s.key });
  };
  const walk = (parent: string | null, depth: number): void => {
    for (const f of childFoldersOf(dk.dockStore, parent)) {
      if (searching && countRec(f.id) === 0) continue;
      emitFolder(f, depth);
      walk(f.id, depth + 1);
      for (const sid of membersByFolder.get(f.id) ?? []) emitSession(sid, depth + 1);
      for (const s of liveByFolder.get(f.id) ?? []) emitLive(s, depth + 1);
    }
  };
  // Pinned first, then workspaces in no folder, then the folders.
  if (pinned.length > 0) {
    const heading: DockFolder = { id: PINNED_VIEW_ID, name: editor.t("dock.group_pinned"), parent: null };
    nodes.push(treeNode(folderNodeEntry(heading, pinned.length, attentionCounts(dk, pinned)), {
      depth: 0,
      hasChildren: true,
    }));
    keys.push(folderNodeKey(PINNED_VIEW_ID));
    model.push({ kind: "folder", folderId: PINNED_VIEW_ID });
    for (const sid of pinned) emitSession(sid, 1);
  }
  if (byDate) {
    // One heading per stretch of time, nearest first; under each, the most
    // recently interacted-with first, and never-used rows last, in their
    // own order.
    const byBucket = new Map<DateBucket, { id: number; at: number | null }[]>();
    const now = new Date();
    for (const id of filtered) {
      if (pinnedSet.has(id)) continue;
      const s = getSession(dk.sessions, id);
      if (!s) continue;
      const at = lastInteractionMs(dk.dockStore, s);
      const b = dateBucketOf(at, now);
      byBucket.set(b, [...(byBucket.get(b) ?? []), { id, at }]);
    }
    for (const b of DATE_BUCKETS) {
      const rows = (byBucket.get(b) ?? []).sort((x, y) => (y.at ?? 0) - (x.at ?? 0));
      if (rows.length === 0) continue;
      const ids = rows.map((r) => r.id);
      const heading: DockFolder = { id: dateViewId(b), name: editor.t("dock.date_" + b), parent: null };
      nodes.push(treeNode(folderNodeEntry(heading, ids.length, attentionCounts(dk, ids)), {
        depth: 0,
        hasChildren: true,
      }));
      keys.push(folderNodeKey(heading.id));
      model.push({ kind: "folder", folderId: heading.id });
      for (const sid of ids) emitSession(sid, 1);
    }
  } else {
    for (const sid of membersByFolder.get(null) ?? []) emitSession(sid, 0);
    walk(null, 0);
  }

  // The external sessions groups, last: the dock's own workspaces come first.
  // Absent while there is nothing in them (or the feed plugin is not loaded).
  for (const group of EXTERNAL_GROUPS) {
    const live = liveUnfiled.filter((s) => s.agent === group);
    // A group whose source failed (a sign-in that expired) stays, empty, so
    // its menu can say what went wrong; and while one of its sessions is
    // dragged from a folder, so the way home has a row to light.
    if (live.length === 0 && externalGroupProblems(dk.external, group).length === 0 && liftedGroup !== group) {
      continue;
    }
    const plainHeader = externalGroupEntry(group, live);
    const header = dk.movePick
      ? dimEntry(plainHeader)
      : externalGroupKey(group) === dropKey ? dropTargetEntry(plainHeader) : plainHeader;
    nodes.push(treeNode(header, { depth: 0, hasChildren: live.length > 0 }));
    keys.push(externalGroupKey(group));
    model.push({ kind: "folder", folderId: externalFolderId(group) });
    for (const s of live) emitLive(s, 1);
  }

  return { nodes, keys, model };
}

// One tree row for a folder: the (bold) name — the tree's own ▼/▶ already
// says it is a folder, so no glyph of its own spends two more columns on
// every level — the recursive session count in dim parentheses, and — so a collapsed
// folder can't hide a workspace that needs you — the roll-up of its
// members' blocked (`●n`) and done (`✓n`) counts in the state colours.
export function folderNodeEntry(
  f: DockFolder,
  count: number,
  rollup: { blocked: number; done: number } = { blocked: 0, done: 0 },
): TextPropertyEntry {
  // Headings in a subdued colour of their own (`ui.dock_heading_fg`, which
  // falls back to the gutter's grey): they organise the list rather than
  // being entries in it, and leave the workspace names and the state column
  // to carry the eye.
  const segs: Entry[] = [
    { text: f.name, style: { bold: true, fg: "ui.dock_heading_fg" } },
  ];
  if (count > 0) {
    segs.push({ text: `  (${count})`, style: { fg: "ui.menu_disabled_fg" } });
  }
  if (rollup.blocked > 0) {
    const sym = STATE_SYMBOL.blocked;
    segs.push({ text: `  ${sym.glyph}${rollup.blocked}`, style: { fg: sym.fg, bold: true } });
  }
  if (rollup.done > 0) {
    const sym = STATE_SYMBOL.done;
    segs.push({ text: `  ${sym.glyph}${rollup.done}`, style: { fg: sym.fg, bold: true } });
  }
  return styledRow(segs as Parameters<typeof styledRow>[0]);
}

// The backend target (host / ns·pod) as a trailing row segment — unless the
// label already carries it.
//
// A remote row's label is `<name> · ssh:<target>`, so appending the bare target
// after it prints the machine twice: exactly the duplication the cold study
// reported, and only half-fixed when the name was added to the label. On a
// narrow dock the repeat is not merely redundant, it is destructive: the row is
// one line, and the duplicate pushes the pending status — the one part that
// changes while a workspace is being created — off the end, leaving a row that
// says what the session is but never what it is doing.
export function remoteDetailSegs(s: AgentSession): Entry[] {
  const detail = s.remote?.detail;
  if (!detail || s.label.includes(detail)) return [];
  return [{
    text: "  " + detail,
    style: { fg: remoteStateFg(s.remote!.state), italic: true },
  }];
}

// What a dock row says about which workspace it is, in either density: the
// name, a warning when its folder is gone, and — for a remote session — its
// backend target (host / ns·pod), coloured by the connection state and
// skipped when the label already names it (see `remoteDetailSegs`).
// What a row reports to the left of its state column: that an Archive or
// Delete is running on it, else its git summary.
export function rowStatusLead(dk: DockUi, s: AgentSession): Entry[] {
  const busy = busyAction(dk.lifecycle, s.id);
  if (busy) {
    const text = editor.t(busy === "archive" ? "dock.busy_archiving" : "dock.busy_deleting");
    return [{ text, style: { fg: "ui.menu_disabled_fg", italic: true } }];
  }
  return gitSummary(s);
}

export function sessionNameSegs(dk: DockUi, s: AgentSession): Entry[] {
  const segs: Entry[] = [{ text: s.label, style: { bold: true } }];
  if (workspaceFolderMissing(dk, s)) {
    segs.push({ text: " ⚠", style: { fg: "diagnostic.warning_fg", bold: true } });
  }
  segs.push(...remoteDetailSegs(s));
  return segs;
}

// One tree row for a session leaf: state glyph, optional remote facet,
// and the name (highlighted when it's the active window). A single
// line — the tree owns indentation and the disclosure column. The branch is deliberately dropped in this density
// (it's the "compact" trade — card view carries it on its second line).
export function sessionNodeEntry(dk: DockUi, id: number): TextPropertyEntry {
  const s = getSession(dk.sessions, id);
  if (!s) return styledRow([{ text: editor.t("pill.unknown") }]);
  // The state and location are on the right (see `indicatorColumn`).
  const segs: Entry[] = [];
  // No "active" styling here, deliberately. The dock has exactly one
  // highlight — the tree's — and `buildDockSpec` keeps it on the active
  // session whenever the dock is blurred, so the highlight *is* the
  // answer to "which workspace am I in". A second marker on the name
  // could only ever agree with it or contradict it.
  segs.push(...sessionNameSegs(dk, s));
  // No "· on-disk worktree" tag: the hollow `○` in the status column
  // already says "a worktree with no workspace open yet", and the tag only
  // pushed the name off a narrow dock.
  // A being-created placeholder trails its status on the single compact line
  // (there's no second row to put it on).
  if (s.pending) {
    segs.push({
      text: "  " + s.pending.message,
      style: { fg: pendingMsgFg(s.pending), italic: true },
    });
    return cardSplitRow(segs, indicatorColumn(dk, [], stateGlyphEntry(dk, s), s.remote));
  }
  // The git summary (↑ahead ↓behind +added −deleted) to the left of the
  // indicator column: the host reserves the whole group before fitting the
  // name, so it stands in one column down the dock and a long name is what
  // gets cut.
  return withRowMenuOnHover(
    cardSplitRow(segs, indicatorColumn(dk, rowStatusLead(dk, s), stateGlyphEntry(dk, s), s.remote)),
  );
}

// The row's menu, offered where its status is while the pointer is over it
// (the host draws `hoverAction` in place of the right-hand group). A click
// fires the tree's `action` event, which opens the same menu as a
// right-click or F2 — the mouse's way to it without knowing either.
export const ROW_MENU_GLYPH = "⋯";

export function withRowMenuOnHover(row: TextPropertyEntry): TextPropertyEntry {
  row.properties = { ...(row.properties ?? {}), hoverAction: ROW_MENU_GLYPH };
  return row;
}

// ── The indicator column ──────────────────────────────────────────────────
//
// A dock row's state and location stand at its right edge, in one constant
// column down the dock: the state symbol is always the row's last cell, the
// location (a remote backend's glyph, coloured by its connection) the one
// two to its left. A workspace on this computer leaves the location cell
// blank rather than giving it up, so the state column never shifts — and
// the location column is only there at all while some workspace in the dock
// is remote. Whatever else a row reports (the git summary, a retry hint)
// stands to the left of the column, and the name gets what remains: the
// host reserves the whole right group before fitting the name.

export function dockHasRemote(dk: DockUi): boolean {
  if (dk.dockRemoteThisBuild !== null) return dk.dockRemoteThisBuild;
  for (const s of allSessions(dk.sessions)) if (s.remote) return true;
  return false;
}

export function indicatorColumn(
  dk: DockUi,
  lead: Entry[],
  state: Entry,
  remote?: AgentSession["remote"],
): Entry[] {
  const out: Entry[] = [...lead];
  if (out.length > 0) out.push({ text: " " });
  if (dockHasRemote(dk)) {
    out.push(
      remote
        ? { text: REMOTE_GLYPH[remote.kind], style: { fg: remoteStateFg(remote.state), bold: true } }
        : { text: " " },
      { text: " " },
    );
  }
  // Nothing to indicate — an idle workspace, or a worktree on disk with no
  // workspace open yet — is a blank cell, not a `·` or a hollow `○`: the
  // column keeps its width, so the rows that do say something (needs you,
  // done, working, failed) still line up and are all the eye finds there.
  const glyph = state.text.trimEnd();
  const quiet = glyph === ON_DISK_GLYPH || glyph === STATE_SYMBOL.idle.glyph;
  out.push(quiet ? { text: " " } : { ...state, text: glyph });
  return out;
}

// The dock's "card" density renders each session leaf as a fixed
// 2-content-row card inside the tree; with `cardBorders` the host wraps
// those rows in a rounded `╭─…─╮` border (4 screen rows total). Two
// rows, each one "what it is" on the left and "how it's doing" flush
// right, so the status columns line up down the dock:
//
//   ╭──────────────────────────────╮
//   │fresh-27            ↑2 +14 ⇅ *│   name     git · location · state
//   │▸ fix/wrapped-nav     PR #2784│   branch / project            PR
//   ╰──────────────────────────────╯
//
// It was three rows: the third held the PR badge and stood empty on
// every session without one, and the branch shared the middle row with
// the git summary as a single right-aligned group — which left it
// floating in the middle of the card instead of starting at the left
// edge. The name-repeating branch (a worktree branch usually *is* the
// workspace name) and the project tag beside the name were dropped for
// the same reason: they spent a card's scarce width on what the row
// already said.
export const DOCK_CARD_HEIGHT = 2;

// A card row split into a left group and a right group flush against
// the card's right border. Tree card rows are plain text entries (no
// host flex spacer), so the split
// point rides along as a byte offset and the host's `render_tree_card`
// — which knows the card's *actual* inner width, responsive or dragged
// — inserts the gap. Plugin-side padding could only estimate that width
// and drifted at every other one.
//
// `fadeTail` asks the host to fade a name that runs out of room into the
// row's ground rather than end it in `…` (the pane edge fade's blend).
export function cardSplitRow(left: Entry[], right: Entry[]): TextPropertyEntry {
  const row = styledRow([...left, ...right] as Parameters<typeof styledRow>[0]);
  if (right.length === 0) {
    row.properties = { fadeTail: true };
    return row;
  }
  row.properties = {
    align: "between",
    splitByte: left.reduce((n, e) => n + utf8Len(e.text), 0),
    fadeTail: true,
  };
  return row;
}

// Card line 1 (the tree node's primary text): state glyph, optional
// remote facet, the name (highlighted when active) and — for a remote
// session — its backend target, with the git summary flush right.
// Distinct from the compact `sessionNodeEntry`, which trails the git
// summary on the single line it has.
export function sessionCardPrimary(dk: DockUi, id: number): TextPropertyEntry {
  const s = getSession(dk.sessions, id);
  if (!s) return styledRow([{ text: editor.t("pill.unknown") }]);
  // The state and location are on the right (see `indicatorColumn`).
  const segs: Entry[] = [];
  // See `sessionNodeEntry`: the tree's highlight is the only one.
  segs.push(...sessionNameSegs(dk, s));
  // Right group. A being-created placeholder has no git summary; it gets
  // the one-key affordance instead ("↵ Retry"), so the row below is free
  // for the whole status message.
  if (s.pending) {
    return cardSplitRow(
      segs,
      indicatorColumn(
        dk,
        pendingActionable(s.pending)
          ? [{
            text: "↵ " + editor.t("dock.ctx_retry"),
            style: { fg: "ui.menu_disabled_fg", italic: true },
          }]
          : [],
        stateGlyphEntry(dk, s),
        s.remote,
      ),
    );
  }
  return cardSplitRow(segs, indicatorColumn(dk, rowStatusLead(dk, s), stateGlyphEntry(dk, s), s.remote));
}

// Card line 2 (the continuation row): what this workspace *is* on the
// left — its branch when that says something the name doesn't, else the
// project it belongs to — and its PR badge (or the on-disk tag) flush
// right.
export function sessionCardExtraLines(dk: DockUi, id: number): TextPropertyEntry[] {
  const s = getSession(dk.sessions, id);
  if (!s) return [];
  // A being-created placeholder spends the row on its status message
  // (the retry affordance sits on line 1).
  if (s.pending) {
    const p = s.pending;
    return [
      styledRow([{
        text: p.message,
        style: { fg: pendingMsgFg(p), italic: pendingActionable(p) },
      }]),
    ];
  }
  const dim = "ui.menu_disabled_fg";
  // The PR badge. An on-disk worktree has none, and the hollow `○` in the
  // status column already says what it is.
  const right = s.discovered ? [] : prLineEntries(s);
  // The branch earns the row only when it differs from the workspace
  // name — a worktree's branch is usually named after it, and printing
  // it twice was pure noise. Otherwise the project takes the slot: it's
  // the context the name doesn't carry. `(detached)` is reserved for a
  // real repo with no branch; a plain directory just shows its project.
  const branch = s.branch ||
    (s.discovered
      ? editor.t("pill.branch_worktree")
      : s.git?.info
      ? editor.t("pill.branch_detached")
      : "");
  const showBranch = branch !== "" && branch !== s.label;
  const proj = editor.pathBasename(projectKeyOf(s));
  const icon = showBranch ? BRANCH_ICON : PROJECT_ICON;
  const text = showBranch ? branch : proj;
  // Nothing to say that the name doesn't already say (a plain folder
  // opened as its own project, whose label *is* the folder). The row
  // stays empty rather than echoing the line above it.
  if (text === s.label) {
    return [cardSplitRow(right.length > 0 ? [] : [{ text: " " }], right)];
  }
  // No cap here: the host fits a split row to the card's real width,
  // cutting the branch and keeping the badge whole (`fit_between_row`).
  return [
    cardSplitRow(
      [
        { text: icon + " ", style: { fg: dim } },
        { text, style: { fg: dim, italic: !showBranch } },
      ],
      right,
    ),
  ];
}

// How many live sessions currently need the user / have unseen work —
// the numbers on the dock's attention line and in the folder roll-ups.
export function attentionCounts(dk: DockUi, ids: Iterable<number>): { blocked: number; done: number } {
  let blocked = 0;
  let done = 0;
  for (const id of ids) {
    const s = getSession(dk.sessions, id);
    if (!s || s.discovered) continue;
    // A create that failed waits on the user (retry or dismiss), as a
    // question does: Jump to Attention goes there and the Workboard's beacon
    // counts it, so the dock's `● n need you` counts it too.
    if (s.pending) {
      if (s.pending.phase === "error") blocked++;
      continue;
    }
    const st = sessionState(dk.agentState, s);
    if (st === "blocked") blocked++;
    else if (st === "done") done++;
  }
  return { blocked, done };
}

// =============================================================================
// Status symbol
//
// Each live session shows a single status symbol in the row's left margin —
// before the checkbox and name — so every name lines up in the same column
// regardless of state. Activity is derived from how recently the session's
// terminal printed (see `sessionState`):
//
//   working : `*` in the warning/progress colour — terminal actively printing
//   idle    : `✓` in the added/green colour       — quiet / waiting / done
//
// `*` is ASCII; `✓` (U+2713) is a single-cell glyph present in essentially
// every terminal font — both avoid the box-drawing / half-block / emoji
// glyphs that render unevenly. Colours are theme keys so they track the
// active theme. On-disk (discovered) rows have no agent process, so they get
// no symbol (a blank margin) and keep their `· on-disk` tag instead.
// =============================================================================

// Remote/cloud facet glyphs — a per-backend mark prepended to a session row
// when it has a `remote` facet (ssh / kubernetes / devcontainer). Local
// sessions have no facet, so their rows are untouched.
export const REMOTE_GLYPH: Record<SessionBackend, string> = {
  local: "",
  ssh: "⇅",
  kubernetes: "⎈",
  devcontainer: "⬢",
};

// Theme colour for a remote facet's state.
export function remoteStateFg(state: "starting" | "running" | "stopped" | "error"): string {
  switch (state) {
    case "running":
      return "diagnostic.info_fg";
    case "starting":
      return "diagnostic.warning_fg";
    case "error":
      return "diagnostic.error_fg";
    case "stopped":
      return "ui.menu_disabled_fg";
  }
}

// =============================================================================
// The dock's session list: filtering and order
// =============================================================================

// Project a session belongs to, as a comparison key. Prefer the
// canonical `projectPath` recorded at create time; fall back to
// the session root for sessions that predate the field (the base
// session, externally-created windows).
export function projectKeyOf(s: AgentSession): string {
  // The host guarantees `projectPath` is always a non-empty string
  // (defaults to `root` when no explicit project is set), so no
  // `?? root` / `|| root` defence is needed here.
  return s.projectPath;
}

// Short, human-readable label for a project key — the trailing
// `parent/base` of the path, matching the new-session form's
// `deriveProjectLabel` style.
export function projectLabel(key: string): string {
  const base = editor.pathBasename(key);
  const parent = editor.pathBasename(editor.pathDirname(key));
  if (parent && parent !== base) return `${parent}/${base}`;
  return base || key;
}

// Resolve the id list for the current filter + scope.
//
// Scope only constrains the *empty-filter* view: with no needle
// and `scope === "current"`, the list shows just the active
// project's sessions (current project first, by id). As soon as
// the user types, the search goes global regardless of scope —
// hiding a session the user is explicitly searching for would be
// the worse surprise. `scope === "all"` always shows everything,
// sorted by project (current project first) so rows are grouped
// rather than interleaved.
export function filterSessions(dk: DockUi, needle: string): number[] {
  requestAllWorkspaces(dk.sync);
  reconcileSessions(dk.sync);
  const showWorktrees = dk.openDialog?.showWorktrees ?? false;
  const hideTrivial = dk.openDialog?.hideTrivial ?? false;
  let allIds = Array.from(sessionIds(dk.sessions));
  // Lock in each session's permanent display slot up front, in Map
  // insertion (first-seen) order, before any filtering or sorting. This
  // fixes the dock's row order the first time a session appears so it never
  // reshuffles afterward (see `stableOrderKey`).
  for (const id of allIds) stableOrderKey(dk.sessions, getSession(dk.sessions, id)!);
  // "Show all worktrees" is opt-in: by default the discovered on-disk
  // worktree rows are filtered out.
  if (!showWorktrees) {
    allIds = allIds.filter((id) => !getSession(dk.sessions, id)!.discovered);
  }
  // "Hide empty/1-file sessions": drop the restored shells that hold no
  // real work. The active session is always kept (you must be able to
  // see where you are), and discovered worktree rows are governed by
  // their own toggle, not this one. A session with no summary (e.g. a
  // freshly created agent session not yet written to disk) is kept too.
  if (hideTrivial) {
    const activeId = editor.activeWindow();
    allIds = allIds.filter((id) => {
      const s = getSession(dk.sessions, id)!;
      // Keep: the active session (you must see where you are), discovered
      // worktree rows (their own toggle governs them), and any remote
      // (SSH / k8s) session. A remote session is a live connection, never an
      // "empty restored shell" — and its persisted workspace records no local
      // terminal, so it looked trivial and got dropped the instant it stopped
      // being the active card. In the dock (a live switcher) that made the
      // first card vanish on the first ↓ and desynced the selection.
      if (s.discovered || id === activeId || s.remote) return true;
      const c = sessionContent(dk.sync, s.root);
      return !c || !c.trivial;
    });
  }

  // Dock project dropdown: when a specific project is picked, restrict the
  // list to that project. `null` = all projects, the default. A search looks
  // across every project regardless: it is how a workspace is found by name
  // (Orchestrator: Open), and a match in another project is still a match.
  if (dk.openDialog?.projectFilter && !needle) {
    const want = dk.openDialog.projectFilter;
    // A being-created placeholder is always shown (its project isn't
    // meaningful until it resolves) so the user sees it appear.
    allIds = allIds.filter((id) => {
      const s = getSession(dk.sessions, id)!;
      return !!s.pending || projectKeyOf(s) === want;
    });
  }

  // A project's own checkout (root === projectPath) sorts before its linked
  // worktrees in search results. Stable: whether a worktree is discovered or
  // open, its root never equals its projectPath, so opening one never moves
  // it across this boundary.
  const isWorktree = (s: AgentSession): number =>
    normRoot(s.root) === normRoot(projectKeyOf(s)) ? 0 : 1;

  if (!needle) {
    // Most-recently-active workspaces first, at DAY granularity. Ties within
    // a day (the common case) fall back to each session's permanent
    // first-seen slot, so the list holds still as the active window switches
    // and only reorders when a workspace crosses a day boundary. Folder
    // grouping (which folder a session sits under, and the folders' own name
    // order) is applied later in `buildDockTree`; this only orders sessions
    // *within* a group.
    return allIds.slice().sort((a, b) => {
      const sa = getSession(dk.sessions, a)!;
      const sb = getSession(dk.sessions, b)!;
      const da = sessionLastActiveDay(dk.dockStore, sa);
      const db = sessionLastActiveDay(dk.dockStore, sb);
      if (da !== db) return db - da;
      return stableOrderKey(dk.sessions, sa) - stableOrderKey(dk.sessions, sb);
    });
  }

  const n = needle.toLowerCase();
  type Scored = { id: number; score: number; len: number };
  const matches: Scored[] = [];
  for (const id of allIds) {
    const s = getSession(dk.sessions, id)!;
    const label = s.label.toLowerCase();
    const root = s.root.toLowerCase();
    if (label.startsWith(n)) {
      matches.push({ id, score: 0, len: label.length });
    } else if (label.includes(n)) {
      matches.push({ id, score: 1, len: label.length });
    } else if (root.includes(n)) {
      matches.push({ id, score: 2, len: label.length });
    }
  }
  // At equal relevance, a project's own checkout sorts before its
  // worktrees (same stable `isWorktree` grouping as the browse list), so
  // the on-disk / worktree rows still trail the project's own session in
  // search results — and a result doesn't jump when a discovered worktree
  // is opened (its root/projectPath, hence its group, don't change).
  matches.sort(
    (a, b) =>
      a.score - b.score ||
      isWorktree(getSession(dk.sessions, a.id)!) -
        isWorktree(getSession(dk.sessions, b.id)!) ||
      a.len - b.len ||
      a.id - b.id,
  );
  return matches.map((m) => m.id);
}

// Distinct project keys that have at least one session in the dock's
// worktree/trivial-filtered set — the menu contents for the dock's
// project dropdown. Deliberately ignores the active `projectFilter`
// (the menu must offer every project, not just the selected one) and
// any text filter. Sorted lexically for a stable menu order.
export function dockProjectOptions(dk: DockUi): string[] {
  const showWorktrees = dk.openDialog?.showWorktrees ?? false;
  const hideTrivial = dk.openDialog?.hideTrivial ?? false;
  const activeId = editor.activeWindow();
  const keys = new Set<string>();
  for (const [id, s] of sessionEntries(dk.sessions)) {
    if (!showWorktrees && s.discovered) continue;
    if (hideTrivial && !s.discovered && id !== activeId && !s.remote) {
      const c = sessionContent(dk.sync, s.root);
      if (c && c.trivial) continue;
    }
    keys.add(projectKeyOf(s));
  }
  return Array.from(keys).sort();
}

// =============================================================================
// Pill (card) rendering — the richer multi-line list item
//
// Each session renders as a rounded `labeledSection` card with two
// content lines:
//
//   ╭────────────────────────────────────╮
//   │ * agent-auth              demo-proj │   line 1: status · name · project
//   │ #1287 ✓7/8 ●2 approved · merge ok   │   line 2: PR badge (or branch)
//   ╰────────────────────────────────────╯
//
// The host `list` widget lays these out one card per item (selection,
// scroll, and clicks all in item units) via the `itemSpecs` channel.
// =============================================================================

// Field icons (Alt-5 style) — a small glyph labels each field so its
// slot is unambiguous. `BRANCH_ICON` falls back gracefully: it's only
// decorative, and the branch name follows it.
export const PROJECT_ICON = "▣";

// `▸` (not the git-fork `⎇`, which is absent from many monospace fonts
// and renders as tofu) — matches the branch marker the dock detail line
// already uses.
export const BRANCH_ICON = "▸";

// A row's compact git summary, useful even before any PR exists —
// ahead/behind the upstream and the uncommitted diffstat
// (`+added −deleted`). The dock card takes only the `right`
// half — its name row carries the summary — so `left` (the branch) is
// the pill's alone.
export function gitSummary(s: AgentSession): Entry[] {
  const dim = "ui.menu_disabled_fg";
  const right: Entry[] = [];
  const sep = (): string => (right.length ? " " : "");
  const probe = s.git;
  // Keep the last good summary on screen while a re-poll is in flight
  // (only the very first probe, with no prior info, shows the spinner).
  const g = probe?.info;
  if (!g) {
    // Show the spinner only on the genuinely FIRST probe (never completed yet,
    // so `fetchedAt` is still 0). A directory that simply isn't a git repo
    // never gains `info`, so re-probing it every TTL would otherwise re-enter
    // "loading" and blink "…" back on each poll — a serialized change that
    // pushed a redundant widgets frame (dock flicker) every ~15s per session.
    if (probe?.status === "loading" && !probe.fetchedAt) {
      right.push({ text: "…", style: { fg: dim, italic: true } });
    }
    return right;
  }
  if (g.ahead && g.ahead > 0) {
    right.push({ text: `${sep()}↑${g.ahead}`, style: { fg: "ui.file_status_added_fg" } });
  }
  if (g.behind && g.behind > 0) {
    right.push({ text: `${sep()}↓${g.behind}`, style: { fg: "diagnostic.warning_fg" } });
  }
  if (g.added) {
    right.push({ text: `${sep()}+${g.added}`, style: { fg: "ui.file_status_added_fg" } });
  }
  if (g.deleted) {
    right.push({ text: `${sep()}−${g.deleted}`, style: { fg: "ui.file_status_deleted_fg" } });
  }
  // Nothing ahead, behind or changed says nothing: the right column stays
  // empty rather than print "clean" on every row that has no news, so the
  // rows that *do* carry a summary are the ones the eye lands on.
  return right;
}

// Card line 3: the GitHub PR badge (number, checks, comments, review,
// conflicts). Degrades to a dim placeholder when there's no PR yet,
// the probe is still running, or `gh` is unavailable.
export function prLineEntries(s: AgentSession): Entry[] {
  const dim = "ui.menu_disabled_fg";
  const probe = s.pr;
  // Keep the last good badge on screen while a re-poll is in flight —
  // don't flash a placeholder over real data (only the very first probe,
  // with no prior info, shows the spinner).
  if (probe?.info && (probe.status === "ok" || probe.status === "loading")) {
    const p = probe.info;
    const out: Entry[] = [
      { text: editor.t("pill.pr_prefix"), style: { fg: dim } },
      { text: `#${p.number}`, style: { fg: "ui.help_key_fg", bold: true } },
    ];
    // A merged or closed PR is history: its checks and review no longer
    // say anything, so the badge says what happened instead.
    if (p.state === "merged") return [...out, { text: editor.t("pill.pr_merged"), style: { fg: dim } }];
    if (p.state === "closed") return [...out, { text: editor.t("pill.pr_closed"), style: { fg: dim } }];
    if (p.isDraft) out.push({ text: editor.t("pill.pr_draft"), style: { fg: dim } });
    if (p.checksFail && p.checksFail > 0) {
      out.push({ text: ` ✗${p.checksFail}`, style: { fg: "diagnostic.error_fg" } });
    } else if (p.checksPending && p.checksPending > 0) {
      out.push({ text: ` •${p.checksPending}`, style: { fg: "diagnostic.warning_fg" } });
    } else if (p.checksPass && p.checksPass > 0) {
      out.push({ text: ` ✓${p.checksPass}`, style: { fg: "ui.file_status_added_fg" } });
    }
    if (p.comments && p.comments > 0) {
      out.push({ text: ` ●${p.comments}`, style: { fg: dim } });
    }
    if (p.reviewDecision === "APPROVED") {
      out.push({ text: editor.t("pill.pr_approved"), style: { fg: "ui.file_status_added_fg" } });
    } else if (p.reviewDecision === "CHANGES_REQUESTED") {
      out.push({ text: editor.t("pill.pr_chg_req"), style: { fg: "diagnostic.warning_fg" } });
    }
    if (p.mergeable === "CONFLICTING") {
      out.push({ text: editor.t("pill.pr_conflicts"), style: { fg: "diagnostic.error_fg" } });
    }
    return out;
  }
  // No PR (yet): nothing. An on-disk worktree's hollow `○` already says it
  // has no workspace open.
  return [];
}

// On-disk (discovered, unopened) worktrees get a dim hollow ring in the
// status column — distinct from the live `*` working / `✓` idle glyphs.
export const ON_DISK_GLYPH = "○";

// The leading status glyph for a session row: the on-disk ring for a
// discovered worktree, otherwise the live working/idle state symbol.
export function stateGlyphEntry(dk: DockUi, s: AgentSession): Entry {
  if (s.pending) {
    // A being-created row: amber `*` while creating (reads as busy/spinner,
    // same glyph as a working session), red `!` once it has failed. Colour
    // comes from the shared helper so glyph and message always agree.
    const glyph = s.pending.phase === "error" ? "! " : "* ";
    return { text: glyph, style: { fg: pendingMsgFg(s.pending), bold: true } };
  }
  if (s.discovered) {
    return { text: ON_DISK_GLYPH + " ", style: { fg: "ui.menu_disabled_fg" } };
  }
  const sym = STATE_SYMBOL[sessionState(dk.agentState, s)];
  return { text: sym.glyph + " ", style: { fg: sym.fg, bold: true } };
}

// ---------------------------------------------------------------------
// Global left dock
//
// The dock reuses the open-dialog state/panel but is mounted as a
// full-height, non-modal left column (host `floatingPanelControl`
// "dock"). It renders a single-column session list. Navigating the
// list switches the active window live (debounced), so the editor to
// the dock's right *is* the preview.
// ---------------------------------------------------------------------

// Option keys for the dock's project dropdown, in display order. Index 0
// is always "All projects" (the empty-string key); the rest are the
// projects with a session in the worktree/trivial-filtered set. The
// project menu's keyboard cursor (`projectMenuIndex`) and the list's
// `select`/`activate` handlers index into this list, so it's the single
// source of truth for both render and navigation.
export function projectMenuKeys(dk: DockUi): string[] {
  return ["", ...dockProjectOptions(dk)];
}

// The dock's project dropdown as a list: "All projects" plus every project
// with a session in the worktree/trivial-filtered set, anchored just under
// the toolbar via `overlay` so it paints over the rows below without
// reflowing them. The `●` marks the *applied* filter; the list's selection
// is the keyboard cursor (`projectMenuIndex`) — two separate signals so ↑/↓
// can move the cursor over options without yet applying them, the way a
// standard dropdown behaves. Rows are keyed by option so a click on one
// names it.
export function dockProjectMenu(dk: DockUi): WidgetSpec {
  const cur = dk.openDialog?.projectFilter ?? null;
  const keys = projectMenuKeys(dk);
  const cursor = clampMenuIndex(dk.openDialog?.projectMenuIndex ?? 0, keys.length);
  const items = keys.map((key) => {
    const applied = key === "" ? cur === null : key === cur;
    const label = key === "" ? editor.t("dock.all_projects") : projectLabel(key);
    return { text: (applied ? "● " : "  ") + label };
  });
  return overlay(
    labeledSection({
      label: editor.t("dock.menu_label"),
      child: list({
        items,
        itemKeys: keys.map((key) => `${PROJECT_MENU_KEY}:${key}`),
        selectedIndex: cursor,
        visibleRows: Math.max(1, keys.length),
        key: PROJECT_MENU_KEY,
      }),
    }),
    { key: DOCK_PROJECT_OVERLAY_KEY },
  );
}

// Clamp a menu cursor into `[0, len)`, tolerating an empty list.
export function clampMenuIndex(idx: number, len: number): number {
  if (len <= 0) return 0;
  return Math.max(0, Math.min(idx, len - 1));
}

// The dock's attention line (§2.3): how many workspaces need the user
// and how many finished unseen work, in the same glyph + colour the rows
// use. Both halves are optional; the separator only appears between two.
export function dockAttentionRow(att: { blocked: number; done: number }): WidgetSpec {
  const parts: WidgetSpec[] = [];
  if (att.blocked > 0) {
    const sym = STATE_SYMBOL.blocked;
    parts.push(
      label(`${sym.glyph} ${editor.t("dock.need_you", { n: String(att.blocked) })}`, {
        style: { fg: sym.fg, bold: true },
      }),
    );
  }
  if (att.done > 0) {
    if (parts.length > 0) {
      parts.push(label(" · ", { style: { fg: "ui.menu_disabled_fg" } }));
    }
    const sym = STATE_SYMBOL.done;
    parts.push(
      label(`${sym.glyph} ${editor.t("dock.done_count", { n: String(att.done) })}`, {
        style: { fg: sym.fg, bold: true },
      }),
    );
  }
  // Counts only: the way to the workspace that needs you is `Orchestrator:
  // Jump to Attention` (F8 by default) or the row itself.
  return row(spacer(1), ...parts, spacer(1));
}

// The dock's title bar: "Orchestrator" as a menu-bar strip spanning the dock,
// with the hide `×` pinned to the right edge (mouse-only, like the file
// explorer's; the keyboard has Toggle Dock). The accelerator that focuses
// the dock supplies the mnemonic: its letter in the title is underlined
// when the binding really is a single letter that appears in the title.
// The title strip is the Menu's button: `Orchestrator  Menu ▾`, padded to the
// dock's width so a press anywhere on it drops the Menu, with the `×` that
// hides the dock at its end. The dock narrows with the terminal, so on a
// narrow one the label shortens — `Orchestrator ▾`, then `Menu ▾` — rather
// than being cut off along with the `×`.
export function dockTitleRow(): WidgetSpec {
  const base = { fg: "ui.menu_fg", bg: "ui.menu_bg" };
  const title = editor.t("dock.title");
  const menu = editor.t("dock.menu_button");
  // The `×` and the gap before it take the last three columns.
  const room = dockWidth() - 3;
  const caret = menu.slice(menu.lastIndexOf(" ") + 1);
  const text =
    [`${title}  ${menu}`, `${title} ${caret}`, menu].find(
      (label) => editor.stringWidth(label) <= room,
    ) ?? menu;
  const width = Math.max(editor.stringWidth(text), room);
  return row(
    button(text + " ".repeat(Math.max(0, width - editor.stringWidth(text))), {
      key: "dock-menu",
      bare: true,
      style: { ...base, bold: true },
      hoverStyle: { ...base, bold: true, fg: "ui.help_key_fg" },
    }),
    flexSpacer(),
    button(DOCK_CLOSE_GLYPH, {
      key: "dock-close",
      focusable: false,
      bare: true,
      hoverStyle: { fg: "ui.tab_close_hover_fg" },
    }),
  );
}

// Smallest session-list height the dock lays out, so a short terminal
// still shows a few rows.
export const MIN_LIST_ROWS = 6;

export function buildDockSpec(dk: DockUi): WidgetSpec {
  if (!dk.openDialog) return col();
  const filtered = dk.openDialog.filteredIds;
  const activeId = editor.activeWindow();
  const dockTree = buildDockTree(dk, filtered);
  // Mirror the emitted node model so selection / activation / context
  // can resolve `dockSelKey` back to a folder or session.
  dk.openDialog.dockNodes = dockTree.model;
  dk.openDialog.dockKeys = dockTree.keys;
  // The dock has one highlight, and what it means depends on whether the
  // dock has the keyboard:
  //
  //   * Blurred — the dock is a passive mirror of the editor, so the
  //     highlight is pinned to the active session every paint. There is no
  //     cursor to preserve: nothing here is taking keys, and a highlight
  //     left on a row you are not in is a lie about where you are. This is
  //     a *re-assertion*, not a fallback — a stale key from before the dock
  //     lost focus would otherwise survive and strand the highlight.
  //   * Focused — the highlight is the cursor, and moving it live-switches
  //     the active session, so the two converge by themselves. It is left
  //     alone here so a deliberate move isn't undone mid-debounce.
  //
  // Either way one row is highlighted and it is the one whose buffers are
  // on screen (or about to be), which is why no row needs an "active"
  // marker of its own.
  //   * A row's menu is open — the menu took the keyboard, so the dock is
  //     blurred, but the highlight is the menu's target and stays on it
  //     (snapping it to the active session would point away from the row
  //     the menu is about).
  const activeKey = sessionNodeKey(activeId);
  if (dk.dockBlurred && !dk.dockMenuState && dockTree.keys.includes(activeKey)) {
    dk.openDialog.dockSelKey = activeKey;
  }
  // Keep the highlighted node key pointing at something real: default to
  // the active session's node, else the first node.
  if (!dk.openDialog.dockSelKey || !dockTree.keys.includes(dk.openDialog.dockSelKey)) {
    dk.openDialog.dockSelKey = dockTree.keys.includes(activeKey)
      ? activeKey
      : (dockTree.keys[0] ?? null);
  }
  const selIdx = dk.openDialog.dockSelKey
    ? dockTree.keys.indexOf(dk.openDialog.dockSelKey)
    : -1;

  // The action row: `[ + New ]` on the left, `/ search` and `Menu ▾` on the
  // right. Four header controls collapse to two: `+ New` goes straight to
  // the dialog (folder creation moved into `Menu ▾`, where the rare thing costs
  // the extra click), and every *setting* lives behind `Menu ▾`.
  const dockCols = dockContentCols(dockWidth());
  // Search on demand: the filter row appears when asked for, or while a
  // filter applies (the row says what the list is filtered by).
  const searchVisible = dk.openDialog.searchOpen || dk.openDialog.filter.value !== "";
  // `/ [field]`, the match count when a needle is typed.
  const searchField = Math.max(10, dockCols - 14);
  const total = dk.openDialog.filter.value === "" ? filtered.length : filterSessions(dk, "").length;
  const searchRow: WidgetSpec[] = searchVisible
    ? [row(
      text({
        value: dk.openDialog.filter.value,
        cursorByte: dk.openDialog.filter.cursor,
        label: "/",
        placeholder: editor.t("dock.filter_placeholder"),
        fieldWidth: searchField,
        key: "filter",
      }),
      flexSpacer(),
      label(
        dk.openDialog.filter.value === ""
          ? ""
          : editor.t("dock.search_count", { n: String(filtered.length), total: String(total) }),
        { style: { fg: "ui.menu_disabled_fg" } },
      ),
    )]
    : [];
  // The hints belong to the dock only while it has keyboard focus
  // (req: hide them when the editor owns the keyboard). A blurred dock
  // gives the row back to the tree.
  const showHints = !dk.dockBlurred;
  const menuOpen = dk.openDialog.projectMenuOpen || dk.openDialog.dockMenu !== null;
  // While a dropdown owns the keyboard, the hints describe the dropdown
  // (choose/select/cancel), not the session tree. The tree's own hints
  // take two rows — the dock is too narrow for four hints on one line —
  // so the context-menu key (Shift+F10 / the Menu key, the only keyboard
  // route to "Move to Folder…" and the folder actions) is discoverable
  // instead of a mouse-only secret.
  const centered = (entries: Parameters<typeof hintBar>[0]): WidgetSpec =>
    row(flexSpacer(), hintBar(entries), flexSpacer());
  const bottom: WidgetSpec[] = !showHints
    ? []
    : menuOpen
      ? [centered([
          { keys: "↑↓", label: editor.t("dock.hint_choose") },
          { keys: "Enter", label: editor.t("dock.hint_select") },
          { keys: "Esc", label: editor.t("dock.hint_cancel") },
        ])]
      // One line, not two: the dock is the switcher, and the tree it
      // leaves room for is worth more than spelling out every key. Folding
      // is said by the ▼/▶ on each heading; the row menu is also the `⋯` a
      // hovered row shows. `Enter` is dropped before `↑↓` when the dock is
      // too narrow for all three.
      : [centered(
        dockCols >= 30
          ? [
            { keys: "↑↓", label: editor.t("dock.hint_switch") },
            { keys: "Enter", label: editor.t("dock.hint_edit") },
            { keys: "F2", label: editor.t("dock.hint_menu") },
          ]
          : [
            { keys: "↑↓", label: editor.t("dock.hint_switch") },
            { keys: "F2", label: editor.t("dock.hint_menu") },
          ],
      )];
  const bottomRows = bottom.length;

  // Size the tree to fill the dock. Top chrome is the action row, the
  // search row while it is open, and the divider. The tree soaks up the
  // rest.
  const screen = editor.getScreenSize();
  const innerH = Math.max(8, screen.height > 0 ? screen.height : 30);
  // §2.3 attention line: `● 2 need you · ✓ 1 done`, only when there is
  // something to say — a dock with nothing pending stays as tall as before.
  const att = attentionCounts(dk, sessionIds(dk.sessions));
  const attentionRow: WidgetSpec[] = att.blocked > 0 || att.done > 0 ? [dockAttentionRow(att)] : [];
  // A failed workspace is reported on its own page — the one the user is
  // looking at, since creating it takes them there — not a second time here.
  // The row keeps its one-line summary, which is the list's job: *which*
  // workspace is unhappy. What it says and what to do about it belong
  // together, on the page, and having them in both places meant reading the
  // same error twice and two sets of Retry / Dismiss buttons.
  // Top chrome: the title bar, the action row, the search row while it is
  // open, the attention line when there is one, and the divider.
  const pickRows = dockPickRows(dk);
  const chromeRows = 3 + searchRow.length + attentionRow.length + pickRows.length + bottomRows;
  const listRows = Math.max(MIN_LIST_ROWS, innerH - chromeRows);
  dk.openDialog.listVisibleRows = listRows;
  // Rows of chrome above the tree (everything in chromeRows except the
  // bottom hint row) — where the first tree row lands on screen.
  dk.openDialog.dockTreeTop = chromeRows - bottomRows;

  const expandedSeed = dockTreeExpandedKeys(dk, dockTree);

  // Pin the hint bar to the dock's bottom edge. The host tree renders
  // only its actual content rows (it does not pad itself out to
  // `visibleRows`), so with few sessions the hints used to sit directly
  // under the last card with dead space *below* them. Measure the rows
  // the visible tree content occupies and fill the gap with blank,
  // non-interactive rows so `bottom` always lands on the dock's last
  // rows. Zero when the tree fills or overflows its budget.
  const treeRows = Math.min(listRows, dockTreeContentRows(dk, dockTree, expandedSeed));
  const padRows = bottomRows > 0 ? Math.max(0, listRows - treeRows) : 0;
  const bottomPad: WidgetSpec[] = padRows > 0
    ? [raw(Array.from({ length: padRows }, () => ({ text: "" })))]
    : [];

  return col(
    dockTitleRow(),
    row(
      button(editor.t("dock.new"), { intent: "primary", key: "new-session" }),
      // The Workboard, when it is loaded: every workspace and agent
      // session on one full-screen board. Mouse-only, as `/ search` is: the
      // keyboard has Workboard: Open, and the Tab ring stays the title,
      // `+ New`, the field, the list.
      ...(editor.getPluginApi("workboard")
        ? [spacer(1), button(editor.t("dock.workboard"), { key: "open-workboard", focusable: false })]
        : []),
      flexSpacer(),
      // `/ search`: the key and the word. Mouse-only — the keyboard has
      // `/` — so the Tab ring stays the title (the Menu), `+ New`, the field,
      // the list.
      button(editor.t("dock.search_btn"), {
        key: "search-toggle",
        bare: true,
        focusable: false,
        style: { fg: "ui.menu_disabled_fg" },
        hoverStyle: { fg: "ui.help_key_fg" },
      }),
    ),
    // The project (scope) dropdown floats just under the action row. The
    // Menu is a panel of its own (see `openMainMenu`).
    ...(dk.openDialog.projectMenuOpen ? [dockProjectMenu(dk)] : []),
    ...searchRow,
    ...attentionRow,
    ...pickRows,
    // Host-rendered full-width rule: it spans whatever width the dock is
    // actually drawn at (incl. a user drag), so it can't drift from the
    // chrome the way a plugin-computed `"─".repeat(width)` did.
    divider({ style: { fg: "ui.menu_disabled_fg" } }),
    tree({
      nodes: dockTree.nodes,
      itemKeys: dockTree.keys,
      selectedIndex: selIdx,
      visibleRows: listRows,
      expandedKeys: expandedSeed,
      // "card" density renders each session as a 3-content-row card
      // inside a rounded border (the pill look the pre-tree dock had);
      // "compact" keeps single-line rows. The host keeps
      // scroll/selection in node units either way.
      itemHeight: dk.dockView === "card" ? DOCK_CARD_HEIGHT : 1,
      cardBorders: dk.dockView === "card",
      // Two columns per level: a heading's name starts two in (after its
      // ▼/▶), and the rows under it start in line with that name, so they
      // read as its own. (It was one column while every row began with a
      // two-column state glyph; the state now sits at the row's right edge.)
      indentCols: 2,
      // In the dock (unlike the modal, where Up/Down forward from the
      // filter) the tree itself is the default focus — trees are always
      // focusable — so ↑↓ drive live-switch, →← fold, and Enter dives /
      // toggles a folder.
      key: "sessions",
    }),
    ...bottomPad,
    ...bottom,
  );
}

// Screen rows the dock tree's *visible* content occupies, mirroring the
// host renderer's accounting: descendants of a collapsed folder are
// skipped (same ancestor-stack walk as the host's `visible_indices`,
// against the same expansion set the tree is seeded/reconciled with), a
// folder header is one row, and a session leaf is a bordered card
// (`DOCK_CARD_HEIGHT` content rows + 2 border rows) in card density or
// a single row in compact.
export function dockTreeContentRows(dk: DockUi, t: DockTree, expandedKeys: string[]): number {
  const card = dk.dockView === "card";
  const open = new Set(expandedKeys);
  const ancestorOpen: boolean[] = [];
  let rows = 0;
  for (let i = 0; i < t.nodes.length; i++) {
    const depth = t.nodes[i].depth ?? 0;
    // Truncate the ancestor stack to this node's depth, then the node
    // is visible iff every remaining ancestor folder is open.
    ancestorOpen.length = Math.min(ancestorOpen.length, depth);
    if (ancestorOpen.every((o) => o)) {
      rows += card && t.model[i].kind !== "folder" ? DOCK_CARD_HEIGHT + 2 : 1;
    }
    // Push this node's own openness so descendants see it; leaves act
    // as open (they have no descendants to hide).
    ancestorOpen.push(t.model[i].kind !== "folder" || open.has(t.keys[i]));
  }
  return rows;
}

// The folder keys to seed the tree's expansion with. During a search
// every folder is force-open so matches aren't hidden; otherwise the
// user's persisted expansion set is used.
export function dockTreeExpandedKeys(dk: DockUi, t: DockTree): string[] {
  const searching = (dk.openDialog?.filter.value ?? "") !== "";
  if (searching) return t.keys.filter((k) => k.startsWith(FOLDER_NODE_PREFIX));
  return dockExpandedKeys(dk.external);
}

// The header's Menu offers its options as `MenuOption`s, grouped below. The
// `●` / `[✓]` marks the applied choice.

export interface MenuOption {
  key: string; // action key, e.g. "main:folder"
  label: string;
  marked?: boolean;
}

// The header's Menu, as groups: actions on the left (they open something),
// the dock's settings on the right (they flip in place, marked as the
// controls they are: `(•)` for the one view, `[✓]` for each switch), and
// hiding the dock on its own below.
export interface DockMenuGroup {
  heading: string;
  side: "left" | "right";
  opts: MenuOption[];
}

export function dockMainGroups(dk: DockUi): DockMenuGroup[] {
  if (!dk.openDialog) return [];
  const projWord = dk.openDialog.projectFilter === null
    ? editor.t("dock.all_projects")
    : editor.pathBasename(dk.openDialog.projectFilter);
  const radio = (on: boolean): string => (on ? "(•) " : "( ) ");
  const check = (on: boolean): string => (on ? "[✓] " : "[ ] ");
  return [
    {
      heading: editor.t("dock.menu_h_create"),
      side: "left",
      opts: [{ key: "main:folder", label: editor.t("dock.new_menu_folder") }],
    },
    {
      heading: editor.t("dock.menu_h_manage"),
      side: "left",
      opts: [
        { key: "main:machines", label: editor.t("dock.menu_machines") },
        { key: "main:discover", label: editor.t("dock.menu_discover") },
      ],
    },
    {
      heading: editor.t("dock.menu_h_view"),
      side: "right",
      opts: [
        { key: "main:view:compact", label: radio(dk.dockView === "compact") + editor.t("dock.menu_view_compact") },
        { key: "main:view:card", label: radio(dk.dockView === "card") + editor.t("dock.menu_view_card") },
      ],
    },
    {
      heading: editor.t("dock.menu_h_group"),
      side: "right",
      opts: [
        { key: "main:group:folders", label: radio(dockGroupBy() === "folders") + editor.t("dock.menu_group_folders") },
        { key: "main:group:date", label: radio(dockGroupBy() === "date") + editor.t("dock.menu_group_date") },
      ],
    },
    {
      heading: editor.t("dock.menu_h_show"),
      side: "right",
      opts: [
        { key: "main:empty", label: check(!dk.openDialog.hideTrivial) + editor.t("dock.show_empty") },
        { key: "main:worktrees", label: check(dk.openDialog.showWorktrees) + editor.t("dock.all_worktrees") },
        // The external sessions source that reads the Claude CLI's sign-in and a
        // private API, switchable here rather than only in Settings.
        // The Claude sources, off until asked for: each runs the user's Claude
        // CLI, and the cloud one reads its sign-in and a private API.
        ...(externalFeed()
          ? [
            {
              key: "main:claude-local",
              label: check(externalFeed()!.claudeLocalEnabled()) + editor.t("dock.claude_local"),
            },
            {
              key: "main:claude-cloud",
              label: check(externalFeed()!.claudeCloudEnabled()) + editor.t("dock.claude_cloud"),
            },
          ]
          : []),
      ],
    },
  ];
}

// A dropdown/context-menu row. Menu entries are *rows in a list*, not
// framed actions: a `[ ]` frame around every line turns the popup into a
// column of ragged brackets and leaves the highlight hugging the label
// instead of the popup. `bare` drops the frame, and `fullWidth` makes the
// row's band span whatever width the menu turns out to have.
//
// The one column of air on each side is an inset, not alignment: it is the
// same on every row and at every width.
export function menuItemButton(
  label: string,
  key: string,
  opts?: { intent?: "primary" | "danger"; disabled?: boolean },
): WidgetSpec {
  return button(" " + label + " ", {
    key,
    bare: true,
    fullWidth: true,
    intent: opts?.intent ?? "normal",
    disabled: opts?.disabled ?? false,
  });
}

// Lay out a set of menu entries so every row's focus/hover band spans the
// whole menu row rather than hugging its label.
//
// **Every row says `fullWidth` and nothing here measures anything.** This
// used to pad each label out to the widest one — with a second mode that
// handed the padding to the host instead — because `fullWidth` was itself
// padding, applied at the enclosing panel's width: filling inside an
// anchored popup stretched the popup to the panel. It is a width now (the
// host sizes the box to its content and lets the column stretch it), so a
// popup still hugs its widest row and every row's band still reaches that
// row's end. Both modes were the same request all along.
export function menuRows(
  items: { label: string; key: string; intent?: "primary" | "danger"; disabled?: boolean }[],
): WidgetSpec[] {
  return items.map((it) =>
    menuItemButton(it.label, it.key, { intent: it.intent, disabled: it.disabled })
  );
}

// The project dropdown floats over the dock's rows as a keyed overlay: the
// host reports a press outside it as a `dismiss` on its key, which closes it
// (the press still lands where it was aimed — a row click both closes the
// menu and selects the row).
export const DOCK_PROJECT_OVERLAY_KEY = "dock-project-overlay";

// Buttons are keyed `mm:<option key>`.
export const MAIN_MENU_PREFIX = "mm:";

// The Menu's project dropdown.
export const MAIN_MENU_PROJECT_KEY = "mm-project";

export function buildMainMenuSpec(dk: DockUi): WidgetSpec {
  const groups = dockMainGroups(dk);
  const colW = (which: DockMenuGroup["side"]): number => Math.max(
    ...groups.filter((g) => g.side === which)
      .flatMap((g) => [editor.stringWidth(g.heading), ...g.opts.map((o) => editor.stringWidth(o.label))]),
  ) + 3;
  const leftW = colW("left");
  const rightW = colW("right");
  const text = (t: string, w: number, style?: Partial<OverlayOptions>): WidgetSpec =>
    ({ kind: "raw", entries: [styledRow([style ? { text: t.padEnd(w), style } : { text: t.padEnd(w) }])] });
  const column = (which: DockMenuGroup["side"], w: number): WidgetSpec[] => {
    const out: WidgetSpec[] = [];
    groups.filter((g) => g.side === which).forEach((g, i) => {
      if (i > 0) out.push(text("", w));
      out.push(text(` ${g.heading.toUpperCase()}`, w, SECTION_STYLE));
      out.push(...g.opts.map((o) =>
        button(` ${o.label}`.padEnd(w), { key: MAIN_MENU_PREFIX + o.key, bare: true })));
    });
    return out;
  };
  const left = column("left", leftW);
  const right = column("right", rightW);
  // The project filter is a real dropdown: it drops its list where it
  // sits, over the panel, and scrolls when there are many projects.
  const projects = dockProjectOptions(dk);
  const cur = dk.openDialog?.projectFilter ?? null;
  const at = cur === null ? 0 : projects.indexOf(cur) + 1;
  right.push(text("", rightW));
  right.push(text(` ${editor.t("dock.menu_h_project").toUpperCase()}`, rightW, SECTION_STYLE));
  right.push(row(spacer(1), dropdown([editor.t("dock.all_projects"), ...projects.map(projectLabel)], {
    selectedIndex: Math.max(0, at),
    key: MAIN_MENU_PROJECT_KEY,
  })));
  // Two columns side by side, one rule between them: each line is a row of
  // single-line cells, so the panel stays as wide as its content.
  const rule = text(" │ ", 3, { fg: "ui.popup_border_fg" });
  const lines: WidgetSpec[] = [];
  for (let i = 0; i < Math.max(left.length, right.length); i++) {
    lines.push(row(left[i] ?? text("", leftW), rule, right[i] ?? text("", rightW)));
  }
  return col(...lines);
}

// The dialog spec: a titled section with a "Folder name:" field, an
// optional "organize <session> under this folder" checkbox, and the
// Cancel / Create Folder buttons.
export function buildCreateFolderSpec(dk: DockUi): WidgetSpec {
  const d = dk.createFolderDialog!;
  const renamingSession = d.renameSessionId !== null;
  const renaming = d.renameId !== null || renamingSession;
  const sess = d.sessionId != null ? getSession(dk.sessions, d.sessionId) : undefined;
  const organizeName = sess?.label ?? (d.liveKey ? liveByKey(dk.external, d.liveKey)?.title : undefined);
  const promptLabel = renamingSession
    ? editor.t("dock.rename_workspace_prompt")
    : editor.t("dock.new_folder_prompt");
  // The same shape as the other forms: a padded field with its label in a
  // right-aligned column, the checkbox under the field, and a footer rule
  // over Cancel and the primary button with their keys.
  const labelW = editor.stringWidth(promptLabel);
  const children: WidgetSpec[] = [
    spacer(0),
    text({
      value: d.name.value,
      cursorByte: d.name.cursor,
      label: promptLabel,
      placeholder: renamingSession ? "" : editor.t("dock.new_folder_default"),
      fullWidth: true,
      labelWidth: labelW,
      key: "folder-name",
    }),
  ];
  if (organizeName !== undefined) {
    children.push(
      toggle(d.organizeCurrent, editor.t("dock.new_folder_organize", { name: organizeName }), {
        key: "folder-organize",
        labelWidth: labelW,
      }),
    );
  }
  children.push(
    spacer(0),
    footerRule(),
    spacer(0),
    row(
      flexSpacer(),
      withAccel(button(editor.t("dock.new_folder_btn_cancel"), { key: "folder-cancel" }), "Esc"),
      spacer(3),
      withAccel(
        button(
          renaming
            ? editor.t("dock.rename_folder_btn")
            : editor.t("dock.new_folder_btn_create"),
          { intent: "primary", key: "folder-create" },
        ),
        "⏎",
      ),
      spacer(2),
    ),
    spacer(0),
  );
  // The dialog's title + border come from the native modal-frame chrome
  // (see `mountFolderDialog`), so the spec is just the content column.
  return col(...children);
}

export function buildDockMenuSpec(dk: DockUi, state: DockMenuState): WidgetSpec {
  if (state.stage === "confirm") {
    // The confirmation contents, unframed: the popup's own frame carries the title (see
    // `dockMenuEnterConfirm`). Its buttons are keyed `confirm-cancel` /
    // `confirm-<action>`, handled in the dock-menu `widget_event` block.
    return buildConfirmBody(dk.lifecycle, { action: state.action, ids: [state.target.id] });
  }
  // The external sessions group: nothing to organise, but a way to re-list now, and
  // what went wrong with a source, if anything did (a sign-in that expired).
  if (state.target.kind === "folder" && isExternalFolder(state.target.id)) {
    const group = externalGroupOf(state.target.id);
    return contextMenuSpec(
      externalGroupName(group),
      [{ label: editor.t("dock.ctx_refresh"), key: "ctx-external-refresh", intent: "primary" }],
      externalGroupProblems(dk.external, group),
    );
  }
  // An external session row: open it (attach, or its folder), file it into a
  // folder (the row moves there; nothing opens), or open its page on the web.
  if (state.target.kind === "live") {
    const s = liveByKey(dk.external, state.target.key);
    // What opening it here does comes first (none when it only opens
    // outside the editor); then the places outside it, each named: this
    // menu is also what a click on such a row opens.
    const items: { label: string; key: string; intent?: "primary" | "danger" }[] = [];
    const plan = s ? externalPlan(dk.external, s) : null;
    // Already copied here: going to that copy comes first; another teleport
    // (a second copy) is still there, below it.
    const copy = s ? teleportedWorkspace(dk.external, s) : undefined;
    if (copy) {
      items.push({ label: editor.t("dock.ctx_goto_workspace", { name: copy.label }), key: "ctx-live-goto", intent: "primary" });
    }
    if (plan?.kind === "teleport") {
      // A cloud session: look at it where it runs first, then fork it here.
      if (s?.url) {
        items.push({ label: editor.t("dock.ctx_open_browser"), key: "ctx-live-browser", ...(copy ? {} : { intent: "primary" as const }) });
      }
      items.push({ label: editor.t("dock.ctx_teleport"), key: "ctx-live-teleport" });
    } else if (plan?.kind === "ssh" || (plan?.kind === "workspace" && plan.takeover)) {
      items.push({ label: editor.t("dock.ctx_take_over"), key: "ctx-live-open", intent: "primary" });
    } else if (plan && plan.kind !== "browser") {
      items.push({ label: editor.t("dock.ctx_open"), key: "ctx-live-open", intent: "primary" });
    }
    if (s && desktopLink(s)) {
      items.push({ label: editor.t("dock.ctx_open_desktop"), key: "ctx-live-desktop", ...(items.length ? {} : { intent: "primary" as const }) });
    }
    if (s?.url && plan?.kind !== "teleport") {
      items.push({ label: editor.t("dock.ctx_open_browser"), key: "ctx-live-browser", ...(items.length ? {} : { intent: "primary" as const }) });
    }
    if (dockGroupBy() !== "date") items.push({ label: editor.t("dock.ctx_move"), key: "ctx-live-move" });
    return contextMenuSpec(s ? s.title : state.target.key, items, [], s ? liveInfoLines(dk.external, s) : []);
  }
  // A folder's context menu: organise actions (Rename / New Subfolder /
  // Delete Folder).
  if (state.target.kind === "folder") {
    const f = folderById(dk.dockStore, state.target.id);
    const label = f?.name ?? `[${state.target.id}]`;
    return contextMenuSpec(label, [
      { label: editor.t("dock.ctx_rename"), key: "ctx-rename", intent: "primary" },
      { label: editor.t("dock.ctx_new_subfolder"), key: "ctx-new-subfolder" },
      { label: editor.t("dock.ctx_refresh"), key: "ctx-refresh" },
      { label: editor.t("dock.ctx_delete_folder"), key: "ctx-delete-folder", intent: "danger" },
    ]);
  }
  const sid = state.target.id;
  const s = getSession(dk.sessions, sid);
  const label = s?.label ?? `[${sid}]`;
  // A workspace whose build hasn't finished is still a workspace: it can be
  // visited, renamed, filed into a folder and thrown away exactly like a
  // finished one, because it owns a real window from the moment the user
  // asked for it. Only two things differ — Retry appears once the build has
  // failed or been interrupted, and Archive is inert while there is no
  // worktree yet to archive.
  //
  // A *windowless* placeholder (a remote create, whose window is born by the
  // connect) genuinely has nothing to visit or rename, so it keeps the
  // narrow retry/dismiss menu.
  if (s?.pending && sid <= 0) {
    const items: { label: string; key: string; intent?: "primary" | "danger" }[] = [];
    if (pendingActionable(s.pending)) {
      items.push({ label: editor.t("dock.ctx_retry"), key: "ctx-retry", intent: "primary" });
    }
    items.push({ label: editor.t("dock.ctx_dismiss"), key: "ctx-dismiss", intent: "danger" });
    return contextMenuSpec(label, items);
  }
  const pending = s?.pending;
  const canArchive = !pending && actionEligible(dk.lifecycle, "archive", sid);
  const canDelete = pending ? true : actionEligible(dk.lifecycle, "delete", sid);
  const items: { label: string; key: string; intent?: "primary" | "danger"; disabled?: boolean }[] =
    [
      { label: editor.t("dock.ctx_visit"), key: "ctx-visit", intent: "primary" },
      { label: editor.t("dock.ctx_rename"), key: "ctx-rename-session" },
      // By date there are no folders on screen to pick from.
      ...(dockGroupBy() === "date" ? [] : [{ label: editor.t("dock.ctx_move"), key: "ctx-move" }]),
      { label: editor.t(s && isPinned(dk.dockStore, s) ? "dock.ctx_unpin" : "dock.ctx_pin"), key: "ctx-pin" },
      // Re-scans the whole list, not just this row: a worktree added or
      // removed outside the editor shows up (or goes) without reopening the
      // dock.
      { label: editor.t("dock.ctx_refresh"), key: "ctx-refresh" },
    ];
  if (pending && pendingActionable(pending)) {
    items.push({ label: editor.t("dock.ctx_retry"), key: "ctx-retry" });
  }
  // Stop only where there is an agent to stop: a workspace with no agent
  // terminal has nothing for it to do.
  if (!pending && actionEligible(dk.lifecycle, "stop", sid)) {
    items.push({ label: editor.t("dock.ctx_stop"), key: "ctx-stop" });
  }
  items.push({ label: editor.t("dock.ctx_archive"), key: "ctx-archive", disabled: !canArchive });
  // Deleting a workspace that is still being created cancels the build and
  // clears up after it (`ctx-dismiss` — the same teardown the placeholder
  // menu offered), so the entry means what it says on either kind of row.
  items.push({
    label: editor.t("dock.ctx_delete"),
    key: pending ? "ctx-dismiss" : "ctx-delete",
    intent: "danger",
    disabled: !canDelete,
  });
  return contextMenuSpec(label, items);
}

// One anchored context menu: a bold title row, the actions, and the Esc
// hint. Rows are `menuRows` — bare, uniform-width entries — so the popup
// reads as a menu rather than a stack of `[ bracketed ]` buttons and the
// focus/hover highlight spans each row edge to edge.
//
// Intentionally intrinsic-width content only: NO `labeledSection`,
// `flexSpacer` at the top level, or `fullWidth` widgets — those expand to
// the panel width and would blow the anchored popup up to ~half the screen.
// The host frames the box (its border) and sizes it to the widest row, so
// the popup hugs its items like a real context menu.
export function contextMenuSpec(
  title: string,
  items: { label: string; key: string; intent?: "primary" | "danger"; disabled?: boolean }[],
  // Warning lines under the actions (the external sessions group's source problems).
  notes: string[] = [],
  // Read-only lines under the title, before the actions: what the target is
  // (an external session row's source, folder, state).
  info: string[] = [],
): WidgetSpec {
  return col(
    { kind: "raw", entries: [styledRow([{ text: " " + title, style: { bold: true } }])] },
    ...info.map((n): WidgetSpec => ({
      kind: "raw",
      entries: [styledRow([{ text: " " + n, style: { fg: "ui.menu_disabled_fg" } }])],
    })),
    ...menuRows(items),
    ...notes.map((n): WidgetSpec => ({
      kind: "raw",
      entries: [styledRow([{ text: " " + n, style: { fg: "diagnostic.warning_fg" } }])],
    })),
    { kind: "raw", entries: [
      styledRow([
        { text: " " + editor.t("dock.ctx_esc_close"), style: { fg: "ui.menu_disabled_fg" } },
      ]),
    ] },
  );
}

/** Where a row dropped on the dock row `to` goes: the folder that row
 *  stands for — the folder itself, or the one a workspace or external
 *  session row sits in. `undefined` when `to` is no place for `row`: a
 *  workspace does not go into an external sessions group, nor beside a row
 *  that is only in one. */
export function dropFolderFor(dk: DockUi, row: DockNode, to: DockNode): string | null | undefined {
  const external = row.kind === "live";
  // By date there are no folders on screen to drop into, and a pinned row
  // stands outside its folder: dropping on either would file the row into
  // a folder the user can't see.
  if (to.kind !== "folder" && dockGroupBy() === "date") return undefined;
  if (to.kind === "session") {
    const target = getSession(dk.sessions, to.sessionId);
    if (target && isPinned(dk.dockStore, target)) return undefined;
  }
  switch (to.kind) {
    case "folder":
      // A dock heading is no place to file a row.
      if (isViewFolder(to.folderId)) return undefined;
      if (!isExternalFolder(to.folderId)) return to.folderId;
      return external ? null : undefined;
    case "session":
      return folderOfSession(dk.dockStore, to.sessionId);
    case "live": {
      const f = externalFolderOf(dk.external, to.liveKey);
      return f !== null || external ? f : undefined;
    }
  }
}

export function dockNodeAt(dk: DockUi, key: string): DockNode | null {
  const d = dk.openDialog;
  if (!d) return null;
  const i = d.dockKeys.indexOf(key);
  return i >= 0 ? d.dockNodes[i] ?? null : null;
}

/** The row (its node key) standing for where a drop right now would file the
 *  dragged row: the folder it names, or for an external session sent home,
 *  its product's group. None over a row it cannot go to, or back on itself,
 *  and none for a workspace's top level, which has no row. */
export function dockDropTargetKey(dk: DockUi): string | null {
  if (!dk.dockDrag?.target || dk.dockDrag.target === dk.dockDrag.key) return null;
  const from = dockNodeAt(dk, dk.dockDrag.key);
  const to = dockNodeAt(dk, dk.dockDrag.target);
  if (!from || !to || from.kind === "folder") return null;
  const folderId = dropFolderFor(dk, from, to);
  if (folderId === undefined) return null;
  if (folderId !== null) return folderNodeKey(folderId);
  if (from.kind !== "live") return null;
  const s = liveByKey(dk.external, from.liveKey);
  return s ? externalGroupKey(s.agent) : null;
}

/** The row being dragged: lifted out of the list — its text inverted and
 *  slanted, a chip in hand rather than a row in place. Inverted rather than
 *  dimmed: a dim colour on the selection band (the row dragged is often the
 *  selected one) is lifted back to a legible one, and would not show. */
export function liftedEntry(e: TextPropertyEntry): TextPropertyEntry {
  return restyleEntry(e, { italic: true, reversed: true });
}

/** The folder a drop would land in: the list drop-target colour across the
 *  whole row. Its own theme key, not the tab drop zone's: in several themes
 *  that one is the selection colour, and the selected row is on screen too. */
export function dropTargetEntry(e: TextPropertyEntry): TextPropertyEntry {
  return {
    ...e,
    style: { ...(e.style ?? {}), bg: "ui.list_drop_target_bg", bold: true, extendToLineEnd: true },
  };
}

// The banner above the tree while a pick is on.
export function dockPickRows(dk: DockUi): WidgetSpec[] {
  if (!dk.movePick) return [];
  return [
    label(editor.t("dock.pick_folder", { name: dk.movePick.name }), {
      style: { fg: "diagnostic.info_fg", bold: true },
    }),
    row(
      button(editor.t("dock.move_root"), { key: "pick-root" }),
      button(editor.t("dock.new_menu_folder"), { key: "pick-new" }),
      flexSpacer(),
      button(editor.t("form.btn_cancel"), { key: "pick-cancel" }),
    ),
  ];
}

// A row that is not a move target, drawn dim while a pick is on.
export function dimEntry(e: TextPropertyEntry): TextPropertyEntry {
  return restyleEntry(e, { fg: "ui.menu_disabled_fg" });
}

/** `e` with all its text in one `style`, and everything else it carries kept
 *  — a card row's `properties` (the split that holds its agent name against
 *  the right edge) above all. Rebuilding the entry from its text alone lost
 *  them, and a dimmed or lifted card ran its columns together. Its own
 *  overlays go: they colour the text the style now colours whole. */
export function restyleEntry(e: TextPropertyEntry, style: Partial<OverlayOptions>): TextPropertyEntry {
  const segments = (e.segments ?? []).map((s) => ({ text: s.text, style }));
  // Keys left out rather than set to `undefined`: the bridge sends that as
  // `null`, which the host's optional fields do not take.
  const { inlineOverlays: _dropped, ...rest } = e;
  return segments.length
    ? { ...rest, segments }
    : { ...rest, text: "", segments: [{ text: e.text, style }] };
}
