/// <reference path="../lib/fresh.d.ts" />

// The workspaces the orchestrator knows (live windows, discovered worktrees
// and workspaces still being created), keyed by id, and their display order.

// The workspaces the orchestrator knows. Make one with `createSessions` and
// pass it to the functions below; only this module reads or changes its fields.

import { type AgentSession } from "./types.ts";
import { normRoot } from "./util.ts";

export interface Sessions {
  byId: Map<number, AgentSession>;
  // Permanent display slot for each session, keyed by its canonical root
  // (NOT its id — a discovered worktree keeps its slot when it opens and its
  // negative id is swapped for a live window id). The dock orders rows by
  // this slot ALONE, so the list never reshuffles: a row's position is fixed
  // the first time its root is seen and never depends on the session's label,
  // project, activity state, or which window is currently active. New roots
  // append at the bottom. See `stableOrderKey` / the dock branch of
  // `filterSessions`.
  rootOrder: Map<string, number>;
  nextRootOrder: number;
  // Stable synthetic ids for discovered (on-disk, not-yet-opened)
  // worktrees, keyed by canonical path. Live windows own the
  // positive id space (editor `WindowId`s); discovered rows take
  // negative ids so the two never collide and the existing
  // `getSession(id)` call sites keep working. Ids
  // stay stable across rescans so the dialog selection doesn't
  // jump when the worktree set is refreshed. `-1` is reserved as a
  // "no selection" sentinel elsewhere, so allocation starts at `-2`.
  discoveredIds: Map<string, number>;
  nextDiscoveredId: number;
  // Windows closed for Archive / Delete that the host may still list for a
  // moment (`editor.closeWindow` is asynchronous). Syncing the session list
  // skips them rather than bringing back a row the user just removed.
  closing: Set<number>;
}

export function createSessions(): Sessions {
  return {
    byId: new Map<number, AgentSession>(),
    rootOrder: new Map<string, number>(),
    nextRootOrder: 0,
    discoveredIds: new Map<string, number>(),
    nextDiscoveredId: -2,
    closing: new Set<number>(),
  };
}

// The workspace with this id, if known.
export function getSession(st: Sessions, id: number): AgentSession | undefined {
  return st.byId.get(id);
}

export function hasSession(st: Sessions, id: number): boolean {
  return st.byId.has(id);
}

export function putSession(st: Sessions, id: number, s: AgentSession): void {
  st.byId.set(id, s);
}

export function dropSession(st: Sessions, id: number): void {
  st.byId.delete(id);
}

// Every workspace known: live windows, discovered worktrees and workspaces
// still being created.
export function allSessions(st: Sessions): IterableIterator<AgentSession> {
  return st.byId.values();
}

export function sessionIds(st: Sessions): IterableIterator<number> {
  return st.byId.keys();
}

export function sessionEntries(st: Sessions): IterableIterator<[number, AgentSession]> {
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
export function knownDiscoveredId(st: Sessions, path: string): number | undefined {
  return st.discoveredIds.get(path);
}

// Forget a path's discovered id (its worktree opened, or is gone).
export function forgetDiscoveredId(st: Sessions, path: string): void {
  st.discoveredIds.delete(path);
}

export function discoveredIdFor(st: Sessions, path: string): number {
  let id = st.discoveredIds.get(path);
  if (id === undefined) {
    id = st.nextDiscoveredId--;
    st.discoveredIds.set(path, id);
  }
  return id;
}

// A window is being closed: keep it out of the list until the host stops
// reporting it.
export function markClosing(st: Sessions, id: number): void {
  st.closing.add(id);
}

export function isClosing(st: Sessions, id: number): boolean {
  return st.closing.has(id);
}

// The host no longer lists these windows' closes as pending: forget every
// closing id not in `stillListed`.
export function settleClosing(st: Sessions, stillListed: ReadonlySet<number>): void {
  for (const id of [...st.closing]) if (!stillListed.has(id)) st.closing.delete(id);
}
