/**
 * The tasks backend's half that is pure: cards the user makes on a board —
 * a title, notes, labels and a due date, in a column of their own choosing —
 * kept as a list of records and listed as board items like any backend's.
 * The wiring (where the list is saved, the backend registered) is in
 * `workboard.ts`; this is unit-tested without an editor
 * (`tests/workboard_model.test.ts`).
 */

import type { TaskFields, WorkboardItem } from "./model.ts";

export interface Task {
  id: string;
  /** The board it is on. */
  board: string;
  /** The column it is in, on that board. */
  column: string;
  title: string;
  notes: string;
  labels: string[];
  /** `YYYY-MM-DD`, or null for none. */
  due: string | null;
  /** Its place in its column: lower is higher up. The user's order, set by
   *  dragging it; a new card goes to the bottom. */
  rank: number;
  created: number;
  updated: number;
}

/** A task as a board item: a plain card (no agent state), kept in its own
 *  column, on its own board only. */
export function taskItem(t: Task): WorkboardItem {
  return {
    id: t.id,
    title: t.title,
    column: t.column,
    board: t.board,
    updatedAt: t.updated,
    rank: t.rank,
    ...(t.labels.length > 0 ? { labels: [...t.labels] } : {}),
    ...(t.due ? { due: t.due } : {}),
    ...(t.notes ? { notes: t.notes } : {}),
  };
}

/** A task id not in `tasks`: time-ordered, so a listing reads in the order
 *  they were made. */
export function newTaskId(tasks: readonly Task[], now: number): string {
  let n = now;
  let id = `t${n.toString(36)}`;
  while (tasks.some((t) => t.id === id)) id = `t${(++n).toString(36)}`;
  return id;
}

export function createTask(
  tasks: readonly Task[],
  board: string,
  column: string,
  fields: TaskFields,
  now: number,
): { tasks: Task[]; id: string } {
  const id = newTaskId(tasks, now);
  const rank = peersOf(tasks, board, column).reduce((top, t) => Math.max(top, t.rank + 1), 0);
  const task: Task = { id, board, column, ...cleanFields(fields), rank, created: now, updated: now };
  return { tasks: [...tasks, task], id };
}

export function updateTask(tasks: readonly Task[], id: string, fields: TaskFields, now: number): Task[] {
  return tasks.map((t) => (t.id === id ? { ...t, ...cleanFields(fields), updated: now } : t));
}

/** The tasks in `column` of `board`, top to bottom. */
function peersOf(tasks: readonly Task[], board: string, column: string): Task[] {
  return tasks
    .filter((t) => t.board === board && t.column === column)
    .sort((a, b) => a.rank - b.rank || a.created - b.created);
}

/** Move a task to `column`, just above the task `before` there — at the
 *  bottom when `before` is null or not in that column; left where it is in
 *  its order when `before` is omitted and the column does not change. The
 *  column's tasks are numbered afresh, top to bottom. */
export function moveTask(
  tasks: readonly Task[],
  id: string,
  column: string,
  now: number,
  before?: string | null,
): Task[] {
  const moving = tasks.find((t) => t.id === id);
  if (!moving) return [...tasks];
  if (before === undefined && moving.column === column) return [...tasks];
  const peers = peersOf(tasks, moving.board, column).filter((t) => t.id !== id);
  let at = before ? peers.findIndex((t) => t.id === before) : -1;
  if (at < 0) at = peers.length;
  peers.splice(at, 0, moving);
  const rank = new Map(peers.map((t, i) => [t.id, i]));
  return tasks.map((t) => {
    const r = rank.get(t.id);
    if (t.id === id) {
      return t.column === column && t.rank === r ? t : { ...t, column, rank: r!, updated: now };
    }
    return r === undefined || r === t.rank ? t : { ...t, rank: r };
  });
}

export function removeTask(tasks: readonly Task[], id: string): Task[] {
  return tasks.filter((t) => t.id !== id);
}

/** A board's tasks in columns that are gone, moved to `fallback`. */
export function rehomeTasks(tasks: readonly Task[], board: string, columns: readonly string[], fallback: string): Task[] {
  return tasks.map((t) => (t.board === board && !columns.includes(t.column) ? { ...t, column: fallback } : t));
}

function cleanFields(f: TaskFields): TaskFields {
  return {
    title: f.title.trim(),
    notes: f.notes.replace(/\s+$/, ""),
    labels: [...f.labels],
    due: f.due,
  };
}

/** Read saved tasks back, dropping malformed ones. */
export function normalizeTasks(raw: unknown): Task[] {
  if (!Array.isArray(raw)) return [];
  const out: Task[] = [];
  for (const r of raw as unknown[]) {
    if (r === null || typeof r !== "object") continue;
    const t = r as Record<string, unknown>;
    const s = (x: unknown) => (typeof x === "string" ? x : "");
    const id = s(t.id);
    const title = s(t.title);
    if (!id || !title || !s(t.board) || !s(t.column) || out.some((o) => o.id === id)) continue;
    out.push({
      id,
      board: s(t.board),
      column: s(t.column),
      title,
      notes: s(t.notes),
      labels: Array.isArray(t.labels) ? (t.labels as unknown[]).filter((l): l is string => typeof l === "string") : [],
      due: typeof t.due === "string" && /^\d{4}-\d{2}-\d{2}$/.test(t.due) ? t.due : null,
      // Saved before cards had an order of their own: in the order made.
      rank: typeof t.rank === "number" ? t.rank : typeof t.created === "number" ? t.created : 0,
      created: typeof t.created === "number" ? t.created : 0,
      updated: typeof t.updated === "number" ? t.updated : 0,
    });
  }
  return out;
}
