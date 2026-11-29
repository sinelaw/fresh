/// <reference path="../lib/fresh.d.ts" />

// The New Workspace form's input history (Up / Down), kept per field in the
// editor's global state.

import { raw } from "../lib/widgets.ts";

const editor = getEditor();

// =============================================================================
// Input history (Up / Down) for the new-session form
//
// Per-field MRU lists keyed under `orchestrator.history.<field>` in
// the editor's global plugin-state store (persisted across editor
// restarts). Submit appends the resolved value to each field's
// history; Up/Down on a focused input walks the list (saving the
// user's in-progress draft on the first ↑ so ↓ can return to it).
// Capped at 100 entries per field, MRU-trimmed.
// =============================================================================

export type HistoryField = "project_path" | "name" | "cmd" | "branch";

export const HISTORY_FIELDS: HistoryField[] = ["project_path", "name", "cmd", "branch"];

export const HISTORY_CAP = 100;

export function historyKey(field: HistoryField): string {
  return `orchestrator.history.${field}`;
}

export function readHistory(field: HistoryField): string[] {
  const raw = editor.getGlobalState(historyKey(field));
  if (Array.isArray(raw)) {
    return raw.filter((v): v is string => typeof v === "string");
  }
  return [];
}

export function writeHistory(field: HistoryField, items: string[]): void {
  editor.setGlobalState(historyKey(field), items as unknown as object);
}

export function appendHistory(field: HistoryField, value: string): void {
  const v = (value || "").trim();
  if (!v) return;
  const prev = readHistory(field).filter((x) => x !== v);
  prev.unshift(v);
  if (prev.length > HISTORY_CAP) prev.length = HISTORY_CAP;
  writeHistory(field, prev);
}
