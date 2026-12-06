/** Automatic workspace names' counters (`orchestrator/name_counters.ts`):
 *  one per project, going on from the counter all projects used to share. */
import {
  autoSessionCounter,
  claimAutoSessionName,
  type CounterStore,
  COUNTERS_KEY,
  LEGACY_COUNTER_KEY,
  setAutoSessionCounter,
} from "../orchestrator/name_counters.ts";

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

function store(init: Record<string, unknown> = {}): CounterStore & { data: Record<string, unknown> } {
  const data = { ...init };
  return { data, get: (k) => data[k], set: (k, v) => void (data[k] = v) };
}

{
  const s = store();
  eq(autoSessionCounter(s, "alpha"), 0, "counter: a new project starts at 0 (its first name is -1)");
  setAutoSessionCounter(s, "alpha", 1);
  eq(autoSessionCounter(s, "beta"), 0, "counter: after alpha-1, beta's first name is still beta-1");
  eq(autoSessionCounter(s, "alpha"), 1, "counter: alpha goes on from its own");
  setAutoSessionCounter(s, "beta", 1);
  eq(s.data[COUNTERS_KEY], { alpha: 1, beta: 1 }, "counter: one entry per project");
}

{
  const s = store({ [LEGACY_COUNTER_KEY]: 7 });
  eq(autoSessionCounter(s, "alpha"), 7, "legacy: a project with no entry goes on from the old shared counter");
  setAutoSessionCounter(s, "alpha", 8);
  eq(autoSessionCounter(s, "alpha"), 8, "legacy: once it has its own entry, that one counts");
  eq(autoSessionCounter(s, "beta"), 7, "legacy: other projects are unaffected");
  eq(s.data[LEGACY_COUNTER_KEY], 7, "legacy: the old key is left as it was");
}

{
  const s = store();
  claimAutoSessionName(s, "beta-3");
  eq(autoSessionCounter(s, "beta"), 3, "claim: a generated name moves its project's counter past it");
  claimAutoSessionName(s, "beta-2");
  eq(autoSessionCounter(s, "beta"), 3, "claim: never backwards");
  claimAutoSessionName(s, "my-app-4");
  eq([autoSessionCounter(s, "my-app"), autoSessionCounter(s, "alpha")], [4, 0], "claim: a stem with dashes is the project; others untouched");
  claimAutoSessionName(s, "nodigits");
  eq(Object.keys(s.data[COUNTERS_KEY] as object), ["beta", "my-app"], "claim: a name with no number changes nothing");
}

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
