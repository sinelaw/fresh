/// <reference path="./lib/fresh.d.ts" />

/**
 * The Import sessions dialog: finds agent sessions other tools are running, on
 * any machine, and rejoins them. State, rendering, scan and cache live here; the
 * row model is `lib/discovery.ts`. The orchestrator is reached through
 * `DiscoveryHost`, looked up when the dialog opens so load order does not matter.
 */

import { hub, type CollectedSession, type ScanResult } from "./lib/agent_scanner.ts";
import {
  DISCOVER_ALL_KEY,
  DISCOVER_GROUPINGS,
  DISCOVER_PROBLEMS_KEY,
  discoverAge,
  discoverGroupOf,
  discoverMatches,
  discoverIsGroup,
  discoverRowAction,
  discoverColumns,
  discoverRowCells,
  discoverRowText,
  discoverRowsFrom,
  discoverVisibleRowCount,
  quoteForAgentCmd,
  discoverVerbFor,
  DISCOVER_INDENT_COLS,
  type AgentDiscoveryApi,
  type DetectedSession,
  type DiscoverGrouping,
  type DiscoverVerb,
  type DiscoverRow,
  type DiscoverScan,
  type DiscoverTarget,
  type DiscoveryHost,
} from "./lib/discovery.ts";
import {
  FloatingWidgetPanel,
  button,
  col,
  dropdown,
  flexSpacer,
  label,
  labeledSection,
  raw,
  row,
  spacer,
  text,
  tree,
  treeNode,
  type WidgetEvt,
  type WidgetSpec,
} from "./lib/widgets.ts";

// The API's registry entry, here in the plugin's own file as well as in
// `lib/discovery.ts`: `<config_dir>/types/plugins.d.ts` is built from each
// plugin's own declarations, so without it `getPluginApi("agent-discovery")`
// reached init.ts untyped.
declare global {
  interface FreshPluginRegistry {
    "agent-discovery": AgentDiscoveryApi;
  }
}

const editor = getEditor();

// Editor methods need their receiver; the row model takes plain functions.
const t = (key: string, params?: Record<string, string>): string => editor.t(key, params);

/** The orchestrator's side of the contract, or null when it is not loaded. */
function host(): DiscoveryHost | null {
  return editor.getPluginApi("orchestrator") as DiscoveryHost | null;
}

function scanTargets(): DiscoverTarget[] {
  return host()?.scanTargets() ?? [];
}

function resumeArgv(agent: string, id: string): { argv: string[]; exact: boolean } | null {
  return host()?.resumeArgv(agent, id) ?? null;
}

// Same label column and note styling as the orchestrator's dialogs.
const FORM_LABEL_W = 15;
const NOTE_STYLE = { fg: "ui.menu_disabled_fg", italic: true } as const;

/** A button and its accelerator as one unit, so a wrapping footer never
 *  strands the accelerator on its own line. */
function withAccel(b: WidgetSpec, k: string): WidgetSpec {
  return row(b, label(k, { style: NOTE_STYLE }));
}

function fieldNote(note: string): WidgetSpec {
  return label(`↳ ${note}`, { labelWidth: FORM_LABEL_W, style: NOTE_STYLE });
}

// The dialog's keymap rides on its panel (the `mount` option `mode`), never
// on the window's editor mode: that is one slot per window, shared with every
// plugin, and a dialog that took it on open and emptied it on close wiped
// whatever lived there — vi's mode, before vi moved to the editor-wide input
// mode (issues #3305, #3395).
const DISCOVER_MODE = "agent-discovery";


// The panel's share of the terminal width.
const DISCOVER_WIDTH_PCT = 70;
// The panel's share of the terminal height.
const DISCOVER_HEIGHT_PCT = 90;
// Rows the dialog spends on everything but the results: borders and title
// (3), the top padding (1), machine and filter rows (2), the spacer under
// them (1), the results' own frame (2) and column header (1), the footer's spacer, rule and spacer
// (3), the close row (1) and a note with its spacer (2).
const DISCOVER_CHROME_ROWS = 16;
// Fewest result rows shown, however small the terminal.
const DISCOVER_MIN_TREE_ROWS = 8;

/** Rows the results area always occupies, so the buttons stay put whatever
 *  the scan found: as many as the panel has room for, so a modest answer
 *  opens up without scrolling. Sized off the whole terminal, which is what
 *  the centred panel's `heightPct` is a share of. */
function discoverTreeRows(): number {
  const h = editor.getScreenSize().height;
  const panel = Math.floor((h > 0 ? h : 30) * DISCOVER_HEIGHT_PCT / 100);
  return Math.max(DISCOVER_MIN_TREE_ROWS, panel - DISCOVER_CHROME_ROWS);
}

let discoverPanel: FloatingWidgetPanel | null = null;

interface DiscoverState {
  /** Index into `discoverMachines()`. */
  machineIndex: number;
  scanning: boolean;
  /** Identity of the scan in flight, minted per scan. A settling scan writes
   *  results only if this is still its token; the state object alone cannot
   *  tell a stale answer from a current one after a picker change. */
  scanToken: object | null;
  /** Null until the first scan. */
  rows: DiscoverRow[] | null;
  /** Empty unless the last scan failed or reported problems. */
  note: string;
  index: number;
  /** Filters the rows already in hand; never re-scans. */
  filter: { value: string; cursor: number };
  grouping: DiscoverGrouping;
  /** The last raw answer, one entry per machine scanned, so filtering and
   *  regrouping are free. */
  scans: DiscoverScan[] | null;
  /** The headings the reader has opened. Kept here even though the host
   *  toggles folds: `refreshDiscoverDialog` pushes this set with
   *  `setExpandedKeys` after every rebuild, so a fold it does not mirror is
   *  undone by the next one. */
  expanded: Set<string>;
}

// A machine's last answer and when it was given. The filter works on this,
// and the age is shown so a stale answer is not taken as current.
const discoverCache = new Map<string, { scans: DiscoverScan[]; at: number }>();

let discoverState: DiscoverState | null = null;

// Abandons the scan in flight, so closing the dialog stops a remote listing.
let discoverStop: (() => void) | null = null;

/** Every reachable machine. Resolved at scan time so a machine added since
 *  the dialog opened is included. */
function discoverAllMembers(): DiscoverTarget[] {
  return scanTargets().filter((t) => !t.all && t.spec !== null);
}

/** The folds the tree is drawn with: the reader's own set, except while the
 *  filter is on, when every group is open so the hits are visible. */
function discoverExpandedKeys(): string[] {
  const st = discoverState;
  if (!st) return [];
  if (st.filter.value === "") return [...st.expanded];
  // The problems group is not filtered, so it stays folded.
  return (st.rows ?? [])
    .filter((r) =>
      discoverIsGroup(r) && r.key !== DISCOVER_PROBLEMS_KEY
    )
    .map((r) => r.key);
}

function buildDiscoverSpec(): WidgetSpec {
  const st = discoverState!;
  const targets = scanTargets();
  const selectedIndex = Math.min(st.machineIndex, targets.length - 1);
  const selected = targets[selectedIndex] ?? null;
  // Only a record too incomplete to reach has a null spec. "All machines"
  // also has a null spec by design (its members hold theirs), so it must not
  // count as unreachable or Scan is disabled and drops out of the Tab ring.
  const unreachable = selected !== null && !selected.all && selected.spec === null;
  const rows = st.rows ?? [];
  const cached = selected ? discoverCache.get(selected.key) : undefined;
  const treeRows = discoverTreeRows();

  // The forms' shape: a padded label column (right-aligned by the panel),
  // `+ Add machine…` right beside the Machine control, the results in a
  // framed list, and a footer rule over Close.
  const body: WidgetSpec[] = [
    spacer(0),
    row(
      dropdown(
        targets.map((t) => t.label),
        {
          selectedIndex,
          label: editor.t("discover.machine"),
          labelWidth: FORM_LABEL_W,
          key: "discover-machine",
        },
      ),
      spacer(2),
      button(`+ ${editor.t("discover.add_machine")}`, { key: "discover-add-machine" }),
      spacer(3),
      withAccel(
        button(editor.t("discover.btn_scan"), {
          intent: "primary",
          key: "discover-scan",
          disabled: unreachable,
        }),
        "⏎",
      ),
    ),
    row(
      text({
        value: st.filter.value,
        cursorByte: st.filter.cursor,
        label: editor.t("discover.find"),
        placeholder: editor.t("discover.find_placeholder"),
        labelWidth: FORM_LABEL_W,
        fieldWidth: 34,
        key: "discover-filter",
      }),
      spacer(2),
      // A dropdown rather than a toggle button: it joins the Tab ring and
      // shows the current grouping rather than the next one.
      dropdown(DISCOVER_GROUPINGS.map((g) => editor.t(g.labelKey)), {
        selectedIndex: Math.max(0, DISCOVER_GROUPINGS.findIndex((g) => g.value === st.grouping)),
        key: "discover-grouping",
      }),
      flexSpacer(),
      ...(cached && !st.scanning
        ? [label(discoverAge(cached.at, t), { style: { fg: "ui.menu_disabled_fg" } })]
        : []),
    ),
    spacer(0),
  ];

  const note = unreachable
    ? editor.t("discover.not_attached", { machine: selected.label })
    : st.note;
  if (note) body.push(fieldNote(note), spacer(0));

  // Every state below fills the same `treeRows`, so the dialog keeps one
  // shape. They go in a frame, the way the other dialogs show a list.
  const results: WidgetSpec[] = [];
  const filled = (...kids: WidgetSpec[]): WidgetSpec[] => [
    ...kids,
    raw(Array.from({ length: Math.max(0, treeRows - kids.length) }, () => ({ text: "" }))),
  ];
  if (st.scanning) {
    results.push(...filled(label(editor.t("discover.scanning"))));
  } else if (st.rows === null) {
    results.push(
      ...filled(label(editor.t("discover.hint"), { style: { fg: "ui.menu_disabled_fg" } })),
    );
  } else if (rows.length === 0) {
    results.push(...filled(label(editor.t("discover.empty"))));
  } else {
    // The columns are the host's to size: it measures the cells and fits
    // them to the width it lays the list out at, with a header over them.
    const many = (st.scans?.length ?? 0) > 1;
    // Headings start collapsed so hundreds of sessions fit one screen.
    // `visibleRows` must be given: an auto-sized tree draws nothing here.
    results.push(
      tree({
        columns: discoverColumns(rows, st.grouping, many, t),
        nodes: rows.map((r) => {
          const action = discoverRowAction(r, t);
          const inColumns = r.family === "session";
          return treeNode(inColumns ? { text: "" } : discoverRowText(r), {
            depth: discoverIsGroup(r) ? 0 : 1,
            hasChildren: discoverIsGroup(r),
            ...(inColumns ? { cells: discoverRowCells(r) } : {}),
            ...(action === null ? {} : { action }),
          });
        }),
        itemKeys: rows.map((r) => r.key),
        selectedIndex: Math.min(st.index, rows.length - 1),
        visibleRows: treeRows,
        indentCols: DISCOVER_INDENT_COLS,
        // A heading folds from a click anywhere on its row, not only its glyph.
        toggleOnClick: true,
        // Read on the first frame only; `refreshDiscoverDialog` pushes later
        // fold sets with `setExpandedKeys`.
        expandedKeys: discoverExpandedKeys(),
        key: "discover-rows",
      }),
      // The tree draws only the rows it has, so the rest of the reserved
      // window is padded or the dialog shrinks after a scan.
      ...(() => {
        const drawn = discoverVisibleRowCount(rows, new Set(discoverExpandedKeys()));
        const pad = Math.max(0, treeRows - Math.min(drawn, treeRows));
        return pad > 0 ? [raw(Array.from({ length: pad }, () => ({ text: "" })))] : [];
      })(),
    );
  }

  body.push(row(spacer(2), labeledSection({ label: editor.t("discover.sessions"), child: col(...results) })));
  body.push(
    spacer(0),
    label("─".repeat(400), { style: { fg: "ui.menu_disabled_fg" } }),
    spacer(0),
    row(
      flexSpacer(),
      withAccel(button(editor.t("discover.btn_close"), { key: "discover-close" }), "Esc"),
      spacer(2),
    ),
  );
  return col(...body);
}

/** Re-derive the rows from the last answer. Never re-scans. */
function reflowDiscoverRows(): void {
  const st = discoverState;
  if (!st) return;
  st.rows = st.scans === null
    ? null
    : discoverRowsFrom(st.scans, { filter: st.filter.value, grouping: st.grouping }, resumeArgv, t);
  // While filtered every group is open and Enter cannot fold a heading, so
  // the cursor lands on the first hit rather than the heading above it.
  st.index = st.filter.value === ""
    ? 0
    : Math.max(0, st.rows?.findIndex((r) => !discoverIsGroup(r)) ?? 0);
  refreshDiscoverDialog();
}

/** Show the cached answer for the selected machine, if there is one. */
function loadDiscoverCache(): void {
  const st = discoverState;
  if (!st) return;
  const target = scanTargets()[st.machineIndex] ?? null;
  const hit = target ? discoverCache.get(target.key) : undefined;
  st.scans = hit ? hit.scans : null;
  st.expanded.clear();
  reflowDiscoverRows();
}

function refreshDiscoverDialog(): void {
  if (!discoverPanel || !discoverState) return;
  discoverPanel.update(buildDiscoverSpec());
  // The spec's selection and folds are only seeds; the host owns both once
  // the reader touches the tree. Changes decided here must be pushed, or the
  // tree draws one shape and navigates another.
  discoverPanel.setExpandedKeys("discover-rows", discoverExpandedKeys());
  discoverPanel.setSelectedIndex("discover-rows", discoverState.index);
}

function openDiscoverDialog(): void {
  discoverState = {
    machineIndex: 0,
    scanning: false,
    scanToken: null,
    rows: null,
    note: "",
    index: 0,
    expanded: new Set<string>(),
    filter: { value: "", cursor: 0 },
    grouping: "project",
    scans: null,
  };
  mountDiscoverPanel();
  discoverPanel!.setFocusKey("discover-scan");
  loadDiscoverCache();
}

function mountDiscoverPanel(): void {
  discoverPanel = new FloatingWidgetPanel();
  discoverPanel.mount(buildDiscoverSpec(), {
    widthPct: DISCOVER_WIDTH_PCT,
    heightPct: DISCOVER_HEIGHT_PCT,
    focusMarker: true,
    labelAlign: "right",
    title: editor.t("discover.title"),
    closable: true,
    mode: DISCOVER_MODE,
  });
  // Widen the panel's layer to the whole frame so it is centred on the
  // screen. Otherwise a centred panel is clipped to the area beside the dock
  // and centred there. The panel keeps its own size.
  editor.floatingPanelControl(discoverPanel.id(), "fullscreen", 1);
}

// `+ Add machine`: set the dialog aside for Add Machine and come back to it,
// on the new machine when one was saved.
function addMachineFromDiscover(): void {
  const h = host();
  const st = discoverState;
  if (!h || !st) return;
  if (st.scanning) {
    discoverStop?.();
    discoverStop = null;
    st.scanning = false;
    st.scanToken = null;
  }
  discoverPanel?.unmount();
  discoverPanel = null;
  h.addMachine((savedKey) => {
    if (discoverState !== st) return;
    mountDiscoverPanel();
    const at = savedKey === null
      ? -1
      : scanTargets().findIndex((t) => t.key === `machine:${savedKey}`);
    if (at >= 0) {
      st.machineIndex = at;
      st.note = "";
    }
    discoverPanel!.setFocusKey(at >= 0 ? "discover-scan" : "discover-add-machine");
    loadDiscoverCache();
  });
}

function closeDiscoverDialog(): void {
  // The scan is the only thing still holding the machine open.
  discoverStop?.();
  discoverStop = null;
  if (discoverPanel) {
    discoverPanel.unmount();
    discoverPanel = null;
  }
  discoverState = null;
}

// Scan the selected machine through the `agent-sessions` hub. A machine with
// an open window is read through it; one without is dialled and hung up after.
/** Each machine's latest answer, by machine key — from the dialog's scans and
 *  from `scan()` on the plugin API alike, so a session found either way is
 *  in `detectedSessions()`. */
const latestScans = new Map<string, { label: string; scan: ScanResult; at: number }>();

/** Scan `members` in parallel, each on its own connection and budget, and
 *  record each machine's answer. A machine that fails becomes a problem line
 *  for that machine, not a rejection that throws away every other answer.
 *  `stops` collects a stop per scan that starts. */
async function scanMembers(
  api: NonNullable<ReturnType<typeof hub>>,
  members: DiscoverTarget[],
  stops: (() => void)[],
): Promise<DiscoverScan[]> {
  const answers = await Promise.all(
    members.map(async (m): Promise<DiscoverScan> => {
      try {
        const scan = await api.scan(m.spec, {
          onStarted: (stop) => stops.push(stop),
          // A connection we dialled ourselves runs no commands, so asking
          // would only produce a refusal per scanner. Transcripts are still
          // found; only the live listing (tmux, zellij) is lost.
          allowCommands: !m.connects,
        });
        return { key: m.key, label: m.label, scan };
      } catch (err) {
        return {
          key: m.key,
          label: m.label,
          scan: {
            machine: m.label,
            sessions: [],
            links: [],
            tools: [],
            problems: [editor.t("discover.failed", { error: String(err) })],
          },
        };
      }
    }),
  );
  const at = Date.now();
  for (const a of answers) latestScans.set(a.key, { label: a.label, scan: a.scan, at });
  return answers;
}

async function runDiscoverScan(): Promise<void> {
  const st = discoverState;
  if (!st || st.scanning) return;
  const target = scanTargets()[st.machineIndex] ?? null;
  if (!target) return;

  const members = target.all ? discoverAllMembers() : [target];
  if (members.length === 0 || members.some((m) => m.spec === null)) {
    // Only when the machine list emptied between opening and pressing Scan.
    st.note = editor.t("discover.not_attached", { machine: target.label });
    st.rows = [];
    refreshDiscoverDialog();
    return;
  }

  const api = hub();
  if (!api) {
    // A missing hub must read as a failed scan, not an empty machine.
    st.note = editor.t("discover.failed", {
      error: "the agent-sessions plugin is not loaded",
    });
    st.rows = [];
    refreshDiscoverDialog();
    return;
  }

  st.scanning = true;
  const token = {};
  st.scanToken = token;
  st.note = "";
  // Enter on the open machine list starts the scan with the list still open;
  // moving focus to Scan closes it. After the re-render, so focus lands on
  // the new spec.
  refreshDiscoverDialog();
  discoverPanel?.setFocusKey("discover-scan");
  // Machines are scanned in parallel, each on its own connection and budget.
  const stops: (() => void)[] = [];
  discoverStop = () => {
    for (const stop of stops) stop();
  };
  try {
    const answers = await scanMembers(api, members, stops);
    // An abandoned scan still settles. Write nothing unless this is still the
    // current scan, or a stale answer would be shown under another machine's
    // name.
    if (discoverState !== st || st.scanToken !== token) return;
    st.scanning = false;
    st.scanToken = null;
    discoverStop = null;
    st.scans = answers;
    discoverCache.set(target.key, { scans: answers, at: Date.now() });
    st.rows = discoverRowsFrom(answers, { filter: st.filter.value, grouping: st.grouping }, resumeArgv, t);
    st.index = 0;
    st.expanded.clear();
    st.note = "";
  } catch (err) {
    if (discoverState !== st || st.scanToken !== token) return;
    st.scanning = false;
    st.scanToken = null;
    discoverStop = null;
    st.rows = [];
    st.note = editor.t("discover.failed", { error: String(err) });
  }
  refreshDiscoverDialog();
  // Focus the results. `setFocusKey` does not run the tree's focus hook, so
  // the selection is pinned too or a tree that lost focus once shows no row.
  if (st.rows !== null && st.rows.length > 0) {
    discoverPanel?.setFocusKey("discover-rows");
    discoverPanel?.setSelectedIndex("discover-rows", st.index);
  }
}

/** Hand a discovered session to the New Workspace form, filled in. The form
 *  rather than a silent launch: it shows what will run and where, and dials
 *  an unattached machine with the usual trust decision in front of it.
 *
 *  Returns null once the form is open, else why it could not be.
 *  `beforeOpen` runs just before the form opens (the dialog closes there). */
function importDiscovered(
  session: CollectedSession,
  verb: DiscoverVerb,
  machineKey: string | undefined,
  machineLabel: string | undefined,
  beforeOpen?: () => void,
): string | null {
  if (verb.kind === "none") return verb.why;
  const quoted = verb.argv.map(quoteForAgentCmd);
  const bad = quoted.indexOf(null);
  if (bad >= 0) return editor.t("discover.unquotable", { arg: verb.argv[bad] });
  // The session's machine, not the picker's: under "All machines" the picker
  // is not a machine, and it can change after a scan.
  const target = scanTargets().find((t) => t.key === machineKey) ?? null;
  if (!target?.reach) {
    return editor.t("discover.machine_gone", { machine: machineLabel ?? machineKey ?? "" });
  }
  const reach = target.reach;
  beforeOpen?.();
  host()?.openWorkspaceForm(reach, {
    projectPath: session.cwd ?? "",
    cmd: quoted.join(" "),
    // The workspace takes the session's name, not a generated one.
    ...(session.title ? { label: session.title } : {}),
  });
  // An inexact resume rejoins the newest session in the directory, which may
  // not be this one. Said after the form opens so its status does not overwrite it.
  if (verb.kind === "resume" && !verb.exact) {
    editor.setStatus(
      editor.t("discover.status_prefix", {
        msg: editor.t("discover.inexact_resume", {
          agent: verb.argv[0] ?? "",
          cmd: quoted.join(" "),
        }),
      }),
    );
  }
  return null;
}

/** The dialog's Enter on a session row: import it, or say why not. */
function openWorkspaceForDiscovered(
  session: CollectedSession,
  verb: DiscoverVerb,
  machineKey: string | undefined,
): void {
  const st = discoverState;
  if (!st || verb.kind === "none") return;
  const machine = st.scans?.find((s) => s.key === machineKey)?.label;
  const why = importDiscovered(session, verb, machineKey, machine, closeDiscoverDialog);
  if (why !== null) {
    st.note = why;
    refreshDiscoverDialog();
  }
}

function openAgentDiscovery(): void {
  openDiscoverDialog();
}

/** Enter on a row: a heading folds, a session is resumed or attached, and a
 *  session with no verb says why. */
function enterDiscoverRow(index: number): void {
  const st = discoverState;
  if (!st || st.rows === null) return;
  const row = st.rows[index];
  if (!row) return;
  // Enter from the filter field acts on the tree's own selection, which
  // `select` may not have reported yet.
  st.index = index;
  if (discoverIsGroup(row)) {
    // Every group is open while the filter is on; nothing to flip.
    if (st.filter.value !== "") return;
    if (st.expanded.has(row.key)) st.expanded.delete(row.key);
    else st.expanded.add(row.key);
    refreshDiscoverDialog();
    return;
  }
  // A problem line has nothing to do.
  if (!row.session) return;
  const verb = row.verb ?? { kind: "none", why: "" };
  if (verb.kind === "none") {
    st.note = verb.why;
    refreshDiscoverDialog();
    return;
  }
  openWorkspaceForDiscovered(row.session, verb, row.machineKey);
}

function handleDiscoverEvent(e: WidgetEvt): void {
  const st = discoverState!;
  if (e.event_type === "cancel") {
    discoverPanel = null;
    closeDiscoverDialog();
    return;
  }
  // A dropdown reports `change` with the index in `payload`, not `select`.
  if (e.event_type === "change" && e.widget_key === "discover-machine") {
    const idx = ((e.payload ?? {}) as Record<string, unknown>).index;
    if (typeof idx === "number" && idx !== st.machineIndex) {
      // Stop and disown a scan in flight; it was for the machine being left.
      if (st.scanning) {
        discoverStop?.();
        discoverStop = null;
        st.scanning = false;
        st.scanToken = null;
      }
      st.machineIndex = idx;
      st.note = "";
      loadDiscoverCache();
    }
    return;
  }
  if (e.event_type === "change" && e.widget_key === "discover-filter") {
    const value = ((e.payload ?? {}) as Record<string, unknown>).value;
    const cursor = ((e.payload ?? {}) as Record<string, unknown>).cursorByte;
    if (typeof value === "string") {
      st.filter = { value, cursor: typeof cursor === "number" ? cursor : value.length };
      reflowDiscoverRows();
    }
    return;
  }
  if (e.event_type === "change" && e.widget_key === "discover-grouping") {
    const idx = ((e.payload ?? {}) as Record<string, unknown>).index;
    const next: DiscoverGrouping =
      (typeof idx === "number" ? DISCOVER_GROUPINGS[idx]?.value : undefined) ?? "project";
    if (next !== st.grouping) {
      st.grouping = next;
      // The folds are keyed by heading, and the headings just changed.
      st.expanded.clear();
      reflowDiscoverRows();
    }
    return;
  }
  // A press on a row's Import button. The host has already moved the
  // selection onto that row, so this is exactly what Enter would have done
  // — one press instead of two.
  if (e.event_type === "action" && e.widget_key === "discover-rows") {
    const idx = ((e.payload ?? {}) as Record<string, unknown>).index;
    if (typeof idx === "number") enterDiscoverRow(idx);
    return;
  }
  // A tree reports its cursor as `select` and its folds as `expand`. The
  // fold must be mirrored, or the next refresh's `setExpandedKeys` undoes it.
  if (
    (e.event_type === "select" || e.event_type === "expand") &&
    e.widget_key === "discover-rows"
  ) {
    const payload = (e.payload ?? {}) as Record<string, unknown>;
    const idx = payload.index;
    if (typeof idx === "number") st.index = idx;
    if (e.event_type === "expand") {
      // Every group is open while the filter is on, and the reader's own
      // folds are kept for when it clears: a click on a heading must not
      // change them. Re-render so the host's flip is undone.
      if (st.filter.value !== "") {
        refreshDiscoverDialog();
        return;
      }
      const key = payload.key;
      if (typeof key === "string" && key !== "") {
        if (payload.expanded === true) st.expanded.add(key);
        else st.expanded.delete(key);
        refreshDiscoverDialog();
      }
    }
    return;
  }
  if (e.event_type === "activate") {
    // Enter on the tree, or in the filter field (forwarded to the tree).
    if (e.widget_key === "discover-rows") {
      const idx = ((e.payload ?? {}) as Record<string, unknown>).index;
      if (typeof idx === "number") enterDiscoverRow(idx);
      return;
    }
    if (e.widget_key === "discover-scan") {
      void runDiscoverScan();
      return;
    }
    if (e.widget_key === "discover-add-machine") {
      addMachineFromDiscover();
      return;
    }
    if (e.widget_key === "discover-close") {
      closeDiscoverDialog();
      return;
    }
  }
}

// ── Wiring ────────────────────────────────────────────────────────

editor.defineMode(DISCOVER_MODE, [], true, true);

editor.on("widget_event", (e) => {
  if (discoverPanel && discoverState && e.panel_id === discoverPanel.id()) {
    handleDiscoverEvent(e);
  }
});

// The results area is sized off the terminal, so a resize re-derives it; the
// host re-fits the panel itself but only the spec knows the row count.
editor.on("resize", () => {
  refreshDiscoverDialog();
});

registerHandler("agent_discovery_open", openAgentDiscovery);
editor.registerCommand("%cmd.import_sessions", "%cmd.import_sessions_desc", "agent_discovery_open", null, {
  terminalBypass: true,
});

// A scan of every reachable machine started through the API; a second call
// while it runs joins it rather than starting another.
let apiScan: Promise<void> | null = null;

function scanAllMachines(): Promise<void> {
  if (apiScan) return apiScan;
  const api = hub();
  const members = discoverAllMembers();
  if (!api || members.length === 0) return Promise.resolve();
  apiScan = scanMembers(api, members, [])
    .then(() => undefined)
    .finally(() => {
      apiScan = null;
    });
  return apiScan;
}

editor.exportPluginApi("agent-discovery", {
  open: openAgentDiscovery,
  detectedSessions: (): DetectedSession[] =>
    [...latestScans].flatMap(([machineKey, m]) =>
      m.scan.sessions.map((session) => ({ machineKey, machineLabel: m.label, session, scannedAt: m.at }))
    ),
  scan: scanAllMachines,
  importSession: (machineKey: string, sessionId: string, tool?: string): string | null => {
    const m = latestScans.get(machineKey);
    const session = m?.scan.sessions.find((x) => x.id === sessionId && (tool === undefined || x.tool === tool));
    if (!m || !session) return editor.t("discover.machine_gone", { machine: m?.label ?? machineKey });
    return importDiscovered(session, discoverVerbFor(session, resumeArgv, t), machineKey, m.label);
  },
} satisfies AgentDiscoveryApi);

editor.debug("agent-discovery: Import sessions dialog registered");
