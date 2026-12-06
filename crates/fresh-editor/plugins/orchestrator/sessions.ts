/// <reference path="../lib/fresh.d.ts" />

// The workspaces the orchestrator knows (live windows, discovered worktrees
// and workspaces still being created), keyed by id, and their display order.

// The workspaces the orchestrator knows. Make one with `createSessions` and
// pass it to the functions below; only this module reads or changes its fields.

import { type AgentSession } from "./types.ts";
import { normRoot } from "./util.ts";

export interface Sessions {
  byId: Map<WindowId, AgentSession>;
  // Permanent display slot for each session, keyed by its canonical root
  // (NOT its id — a discovered worktree keeps its slot when it opens and its
  // row id is swapped for a live window id). The dock orders rows by
  // this slot ALONE, so the list never reshuffles: a row's position is fixed
  // the first time its root is seen and never depends on the session's label,
  // project, activity state, or which window is currently active. New roots
  // append at the bottom. See `stableOrderKey` / the dock branch of
  // `filterSessions`.
  rootOrder: Map<string, number>;
  nextRootOrder: number;
  // Row ids for discovered (on-disk, not-yet-opened) worktrees, keyed by
  // canonical path (`discoveredIdFor`). They stay stable across rescans so
  // the dialog selection doesn't jump when the worktree set is refreshed.
  discoveredIds: Map<string, WindowId>;
  // Windows closed for Archive / Delete that the host may still list for a
  // moment (`editor.closeWindow` is asynchronous). Syncing the session list
  // skips them rather than bringing back a row the user just removed.
  closing: Set<WindowId>;
}

export function createSessions(): Sessions {
  return {
    byId: new Map<WindowId, AgentSession>(),
    rootOrder: new Map<string, number>(),
    nextRootOrder: 0,
    discoveredIds: new Map<string, WindowId>(),
    closing: new Set<WindowId>(),
  };
}

// The workspace with this id, if known.
export function getSession(st: Sessions, id: WindowId): AgentSession | undefined {
  return st.byId.get(id);
}

export function hasSession(st: Sessions, id: WindowId): boolean {
  return st.byId.has(id);
}

export function putSession(st: Sessions, id: WindowId, s: AgentSession): void {
  st.byId.set(id, s);
}

export function dropSession(st: Sessions, id: WindowId): void {
  st.byId.delete(id);
}

// Every workspace known: live windows, discovered worktrees and workspaces
// still being created.
export function allSessions(st: Sessions): IterableIterator<AgentSession> {
  return st.byId.values();
}

export function sessionIds(st: Sessions): IterableIterator<WindowId> {
  return st.byId.keys();
}

export function sessionEntries(st: Sessions): IterableIterator<[WindowId, AgentSession]> {
  return st.byId.entries();
}

export function stableOrderKey(st: Sessions, s: AgentSession): number {
  const key = s.orderKey ?? normRoot(s.root);
  let order = st.rootOrder.get(key);
  if (order === undefined) {
    order = st.nextRootOrder++;
    st.rootOrder.set(key, order);
  }
  return order;
}

// The discovered id given to this path, if any.
export function knownDiscoveredId(st: Sessions, path: string): WindowId | undefined {
  return st.discoveredIds.get(path);
}

// Forget a path's discovered id (its worktree opened, or is gone).
export function forgetDiscoveredId(st: Sessions, path: string): void {
  st.discoveredIds.delete(path);
}

// A discovered row's id is its path in a namespace of its own, which no
// window's id is in (a window's is `ws-…`): it names a row, not a window.
const DISCOVERED_ID_PREFIX = "discovered:";

export function discoveredIdFor(st: Sessions, path: string): WindowId {
  let id = st.discoveredIds.get(path);
  if (id === undefined) {
    id = `${DISCOVERED_ID_PREFIX}${path}`;
    st.discoveredIds.set(path, id);
  }
  return id;
}

// Whether a row with this id has an editor window behind it: every row but
// a discovered worktree's does (a workspace being created has its
// placeholder window from the start).
export function ownsWindow(id: WindowId): boolean {
  return !id.startsWith(DISCOVERED_ID_PREFIX);
}

// The workspace's durable id, for a row with a window (every row but a
// discovered worktree's): what the dock's stores and the workspace server
// know it by.
export function workspaceIdOf(s: AgentSession): WindowId | undefined {
  return ownsWindow(s.id) ? s.id : undefined;
}

// A window is being closed: keep it out of the list until the host stops
// reporting it.
export function markClosing(st: Sessions, id: WindowId): void {
  st.closing.add(id);
}

export function isClosing(st: Sessions, id: WindowId): boolean {
  return st.closing.has(id);
}

// The host no longer lists these windows' closes as pending: forget every
// closing id not in `stillListed`.
export function settleClosing(st: Sessions, stillListed: ReadonlySet<WindowId>): void {
  for (const id of [...st.closing]) if (!stillListed.has(id)) st.closing.delete(id);
}
