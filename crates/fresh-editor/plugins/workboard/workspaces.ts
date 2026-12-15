/**
 * The workspaces backend's half that is pure: an Orchestrator workspace as a
 * board item. Everything the board shows about a workspace — its agent's
 * state, a create that failed, its branch and working tree — is said here,
 * in the item's generic fields, so the board's cards stay one kind of card
 * whatever backend they come from. The wiring (which API to ask, how to open
 * one, how to file one in a folder) is in `workboard.ts`; this is unit-tested
 * without an editor (`tests/workboard_model.test.ts`).
 */

import type { AgentState, Translate, WorkboardItem } from "./model.ts";

/** The part of the Orchestrator's `WorkspaceSummary` this backend reads. */
export interface WorkspaceLike {
  /** `live`, `discovered`, `pending`. */
  kind: "live" | "discovered" | "pending";
  /** Its window's id, the workspace's durable identity (a `discovered`
   *  row's names the row only). */
  workspaceId: WindowId;
  active: boolean;
  folderId: string | null;
  name: string;
  root: string;
  projectPath: string;
  branch?: string;
  agentState: AgentState;
  title: string;
  git?: { branch?: string; dirty?: number; ahead?: number; behind?: number };
  backend?: string;
  pending?: { phase: "creating" | "error" | "paused"; message: string };
}

/** A workspace's item id: its workspace id, or its root for a discovered
 *  worktree, which has no workspace yet. The same key pins were saved
 *  under, so they still land. */
export function workspaceItemId(ws: Pick<WorkspaceLike, "kind" | "workspaceId" | "root">): string {
  return ws.kind !== "discovered" ? ws.workspaceId : `root:${ws.root}`;
}

/** The state a workspace is shown in. One still being created counts as
 *  working: something is happening and nobody is waiting on it. One whose
 *  create failed counts as needing you: it waits for a retry or a dismiss,
 *  and nothing else will move it. One restored but not resumed is parked.
 *  The Orchestrator reports a pending row's agent state as idle, so the
 *  kind and phase decide, not the agent state. */
export function workspaceState(ws: WorkspaceLike): AgentState {
  if (ws.kind === "pending") {
    switch (ws.pending?.phase) {
      case "error":
        return "blocked";
      case "paused":
        return "idle";
      default:
        return "working";
    }
  }
  return ws.agentState;
}

/** The working tree's state alone — `±2 ↑1` — for a card's corner. */
export function changesText(ws: WorkspaceLike): string {
  if (ws.pending?.phase === "error") return "";
  const g = ws.git;
  const out: string[] = [];
  if ((g?.dirty ?? 0) > 0) out.push(`±${g!.dirty}`);
  if ((g?.ahead ?? 0) > 0) out.push(`↑${g!.ahead}`);
  if ((g?.behind ?? 0) > 0) out.push(`↓${g!.behind}`);
  return out.join(" ");
}

/** What a workspace says about itself, one short phrase. */
export function workspaceStatus(ws: WorkspaceLike, t: Translate): string {
  if (ws.kind === "pending") {
    const p = ws.pending;
    if (p?.phase === "error") return t("ws.failed", { message: p.message });
    if (p?.phase === "paused") return t("ws.not_resumed");
    return p?.message || t("ws.starting");
  }
  switch (workspaceState(ws)) {
    case "done":
      return t("ws.finished");
    case "unknown":
      return t("ws.no_output");
    default:
      return ws.title && !ws.name.includes(ws.title) ? ws.title : "";
  }
}

/** A workspace as a board item. `question` is its waiting agent's, when
 *  asked for; `machine` is where its root is (`local`, `window:<id>`), or
 *  null when it cannot be told; `t` words its status. */
export function workspaceItem(ws: WorkspaceLike, question: string | null, machine: string | null, t: Translate): WorkboardItem {
  const failed = ws.pending?.phase === "error";
  // A create that failed has no checkout of its own yet: what git reports
  // is the placeholder's surroundings, not this workspace.
  const branch = failed ? "" : ws.git?.branch ?? ws.branch ?? "";
  const g = ws.git;
  const state = workspaceState(ws);
  return {
    id: workspaceItemId(ws),
    // Its folder, which outlives its id: a window not saved on exit (it
    // was opened on a file, or it crashed) comes back with a new id.
    ...(ws.kind !== "discovered" && ws.root ? { aliases: [`root:${ws.root}`] } : {}),
    title: ws.name,
    state,
    // Its project is resolved from its root, as the Projects lens files it.
    ...(ws.root ? { cwd: ws.root } : {}),
    ...(branch ? { branch } : {}),
    ...(question ? { question } : {}),
    status: workspaceStatus(ws, t),
    ...(failed ? { alarm: true } : {}),
    changes: changesText(ws),
    ...((g?.dirty ?? 0) > 0 || (g?.ahead ?? 0) > 0 ? { unshipped: true } : {}),
    folder: ws.folderId,
    active: ws.active,
    // Live and still-being-made workspaces are somewhere to jump to; a
    // discovered one has no window yet.
    attention: ws.kind === "live" || ws.kind === "pending",
    ...(machine ? { machine } : {}),
  };
}
