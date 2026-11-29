/// <reference path="../lib/fresh.d.ts" />

// The workspaces the orchestrator knows (live windows, discovered worktrees
// and workspaces still being created), keyed by id, and their display order.

import { type AgentSession } from "./types.ts";
import { normRoot } from "./util.ts";

// =============================================================================
// Module state — editor-global, survives every dive.
// =============================================================================

export const orchestratorSessions = new Map<number, AgentSession>();

// Permanent display slot for each session, keyed by its canonical root
// (NOT its id — a discovered worktree keeps its slot when it opens and its
// negative id is swapped for a live window id). The dock orders rows by
// this slot ALONE, so the list never reshuffles: a row's position is fixed
// the first time its root is seen and never depends on the session's label,
// project, activity state, or which window is currently active. New roots
// append at the bottom. See `stableOrderKey` / the dock branch of
// `filterSessions`.
export const rootDisplayOrder = new Map<string, number>();

let nextRootDisplayOrder = 0;

export function stableOrderKey(s: AgentSession): number {
  const key = s.orderKey ?? normRoot(s.root);
  let order = rootDisplayOrder.get(key);
  if (order === undefined) {
    order = nextRootDisplayOrder++;
    rootDisplayOrder.set(key, order);
  }
  return order;
}

// Stable synthetic ids for discovered (on-disk, not-yet-opened)
// worktrees, keyed by canonical path. Live windows own the
// positive id space (editor `WindowId`s); discovered rows take
// negative ids so the two never collide and the existing
// `orchestratorSessions.get(id)` call sites keep working. Ids
// stay stable across rescans so the dialog selection doesn't
// jump when the worktree set is refreshed. `-1` is reserved as a
// "no selection" sentinel elsewhere, so allocation starts at `-2`.
export const discoveredIdByPath = new Map<string, number>();

let nextDiscoveredId = -2;

export function discoveredIdFor(path: string): number {
  let id = discoveredIdByPath.get(path);
  if (id === undefined) {
    id = nextDiscoveredId--;
    discoveredIdByPath.set(path, id);
  }
  return id;
}
