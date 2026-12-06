// The numbers behind automatic workspace names (`<project>-N`), one counter
// per project. Pure over a key/value store (the editor's global state in
// `names.ts`), so it is unit-tested without an editor
// (`tests/orchestrator_names.test.ts`).

export interface CounterStore {
  get(key: string): unknown;
  set(key: string, value: unknown): void;
}

// The last number each project's auto-names reached, by name stem
// (`sessionNameBaseFor`): the first worktree of one project is `<project>-1`
// whatever the others reached.
export const COUNTERS_KEY = "orchestrator.session_counters";
// The single counter every project shared before. A project with no entry of
// its own goes on from it, so an existing user's names do not start over.
export const LEGACY_COUNTER_KEY = "orchestrator.session_counter";

function counters(store: CounterStore): Record<string, number> {
  const v = store.get(COUNTERS_KEY);
  return v && typeof v === "object" && !Array.isArray(v) ? (v as Record<string, number>) : {};
}

const count = (v: unknown): number | null => (typeof v === "number" && Number.isFinite(v) ? v : null);

// The last auto-name number issued for the project named `base`.
export function autoSessionCounter(store: CounterStore, base: string): number {
  return count(counters(store)[base]) ?? count(store.get(LEGACY_COUNTER_KEY)) ?? 0;
}

export function setAutoSessionCounter(store: CounterStore, base: string, n: number): void {
  store.set(COUNTERS_KEY, { ...counters(store), [base]: n });
}

// Advance a project's counter past `name` when it is a `<base>-N` name the
// form generated. Monotonic, so a re-submit cannot walk it backwards.
export function claimAutoSessionName(store: CounterStore, name: string): void {
  const m = /^(.*)-(\d+)$/.exec(name);
  if (!m) return;
  const n = parseInt(m[2], 10);
  if (n > autoSessionCounter(store, m[1])) setAutoSessionCounter(store, m[1], n);
}
