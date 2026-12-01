/**
 * Workboard's panel, as a widget spec. Pure — it only builds descriptions —
 * so its structure is unit-tested (`tests/workboard_view.test.ts`).
 *
 * The host owns everything interactive here (see
 * `docs/internal/widget-controls-own-interaction.md`): selection, scrolling,
 * folding, focus moving between Board columns, and every size. Nothing in
 * this file measures text or the screen — the panel is mounted with the
 * `"fill"` control, so the trees left to size themselves fill its height:
 *
 *   * the list lenses are one `tree` drawn as a table — group headings span
 *     the row, cards are cells the host fits to the panel;
 *   * the Board is a `row` of columns (a heading over a tree) that split the width
 *     between them, its cards bordered as the dock draws them;
 *   * the lens switch is a row of buttons, the counts a styled label.
 */

import {
  button,
  col,
  divider,
  flexSpacer,
  hintBar,
  label,
  labeledSection,
  popup,
  row,
  spacer,
  styledRow,
  tree,
  treeNode,
  type TreeNode,
  type WidgetSpec,
} from "../lib/widgets.ts";
import {
  type AgentState,
  type Card,
  type ColumnId,
  COLUMNS,
  effectiveState,
  type FolderLike,
  cardAge,
  formatAge,
  type Group,
  groupsFor,
  inEditor,
  LENSES,
  type LensId,
  projectOf,
} from "./model.ts";

/** The glyph and colour for each state — the Orchestrator dock's own, so a
 *  workspace reads the same on both. */
export const STATE_MARK: Record<AgentState, { glyph: string; fg: string }> = {
  blocked: { glyph: "●", fg: "diagnostic.error_fg" },
  done: { glyph: "✓", fg: "ui.file_status_added_fg" },
  working: { glyph: "*", fg: "diagnostic.warning_fg" },
  idle: { glyph: "·", fg: "ui.menu_disabled_fg" },
  unknown: { glyph: "?", fg: "ui.menu_disabled_fg" },
};

const DIM = "ui.menu_disabled_fg";
const ACCENT = "ui.help_key_fg";
/** Hairlines: the rule under the header and under each column's name. */
const RULE = "ui.popup_border_fg";

/** The icons the board draws, in two sets: Nerd Font glyphs when the user
 *  turned `editor.nerd_font_icons` on, plain Unicode otherwise. Every glyph
 *  is one cell wide in both, so the two lay out alike. Empty strings are
 *  icons the plain set goes without — a word follows them anyway. */
export interface Icons {
  state: Record<AgentState, string>;
  lens: Record<LensId, string>;
  column: Record<ColumnId, string>;
  project: string;
  branch: string;
  pin: string;
  /** The rounded caps around the current lens, as the editor's own tabs
   *  wear them in a theme with `chrome.nerd_font` caps. */
  capLeft: string;
  capRight: string;
}

export const PLAIN_ICONS: Icons = {
  state: {
    blocked: STATE_MARK.blocked.glyph,
    done: STATE_MARK.done.glyph,
    working: STATE_MARK.working.glyph,
    idle: STATE_MARK.idle.glyph,
    unknown: STATE_MARK.unknown.glyph,
  },
  lens: { inbox: "", projects: "", folders: "", board: "" },
  column: { backlog: "", needs: "", working: "", review: "", shipped: "" },
  project: "",
  branch: "",
  pin: "⊙",
  capLeft: " ",
  capRight: " ",
};

export const NERD_ICONS: Icons = {
  state: {
    blocked: "", // nf-fa-question_circle: an agent asking
    done: "", // nf-fa-check_circle
    working: "", // nf-fa-play_circle
    idle: "", // nf-fa-pause_circle_o
    unknown: "", // nf-fa-question_circle_o
  },
  lens: {
    inbox: "", // nf-fa-inbox
    projects: "", // nf-oct-repo
    folders: "", // nf-fa-folder
    board: "", // nf-fa-columns
  },
  column: {
    backlog: "", // nf-fa-archive
    needs: "", // nf-fa-bell
    working: "", // nf-fa-gear
    review: "", // nf-fa-eye
    shipped: "", // nf-fa-rocket
  },
  project: "", // nf-oct-repo
  branch: "", // powerline branch
  pin: "", // nf-oct-pin
  capLeft: "",
  capRight: "",
};

const iconsFor = (input: { nerd?: boolean }): Icons => (input.nerd ? NERD_ICONS : PLAIN_ICONS);

/** A column's colour: the state its cards are in, so the Board's headings
 *  read in the same inks as the cards' marks and the Inbox's sections. */
export const COLUMN_TONE: Record<ColumnId, string> = {
  backlog: DIM,
  needs: STATE_MARK.blocked.fg,
  working: STATE_MARK.working.fg,
  review: "diagnostic.info_fg",
  shipped: STATE_MARK.done.fg,
};

/** `icon text`, or just `text` when the icon set has none for it. */
const withIcon = (icon: string, text: string): string => (icon ? `${icon} ${text}` : text);

/** Widget keys. Each lens has its own list tree, so each keeps its own
 *  selection, scroll and folds. */
export const LIST_KEY_PREFIX = "wb-list:";
export const COLUMN_KEY_PREFIX = "wb-col:";
export const LENS_KEY_PREFIX = "lens:";
export const CARD_PREFIX = "card:";
export const GROUP_PREFIX = "group:";

export const listKey = (lens: LensId) => `${LIST_KEY_PREFIX}${lens}`;
export const columnKey = (id: string) => `${COLUMN_KEY_PREFIX}${id}`;
export const cardItemKey = (cardKey: string) => `${CARD_PREFIX}${cardKey}`;
export const groupItemKey = (groupId: string) => `${GROUP_PREFIX}${groupId}`;

/** The card key an item key names, or `null` for a group heading. */
export function cardKeyOf(itemKey: string): string | null {
  return itemKey.startsWith(CARD_PREFIX) ? itemKey.slice(CARD_PREFIX.length) : null;
}

/** The group id a heading's item key names, or `null` for a card. */
export function groupIdOf(itemKey: string): string | null {
  return itemKey.startsWith(GROUP_PREFIX) ? itemKey.slice(GROUP_PREFIX.length) : null;
}

export interface ViewInput {
  lens: LensId;
  cards: readonly Card[];
  folders: readonly FolderLike[];
  now: number;
  /** The selected card per tree (a tree's widget key → card key): where
   *  each tree's cursor is, as the host last reported it. */
  selected: ReadonlyMap<string, string>;
  /** Group ids the user folded in the list lenses. */
  collapsed: ReadonlySet<string>;
  /** A line for the user (why a card did not open), shown above the key
   *  hints: the board covers the status bar, so a reason sent there alone
   *  went unseen. */
  notice?: string | null;
  /** Draw Nerd Font icons (`editor.nerd_font_icons`). */
  nerd?: boolean;
  /** The notice reports something done (a page opened in the browser)
   *  rather than something that failed: drawn plain, not as an alarm. */
  noticeIsInfo?: boolean;
  /** A card waiting on the user's word before it opens outside the
   *  editor: its name and where it opens (`your browser`). */
  confirm?: { name: string; where: string } | null;
  /** The board's inner size, in cells, to centre the confirmation in:
   *  the board covers the screen, so this is the screen less its frame. */
  inner?: { width: number; height: number };
}

/** Widget keys of the open-outside confirmation. */
export const CONFIRM_KEY = "wb-confirm";
export const CONFIRM_OPEN_KEY = "wb-confirm-open";
export const CONFIRM_CANCEL_KEY = "wb-confirm-cancel";

/** The confirmation a card that opens outside the editor asks first: a
 *  box over the top of the board, the board still behind it. */
export const CONFIRM_WIDTH = 64;
/** Rows the confirmation takes: its frame and three lines. */
export const CONFIRM_HEIGHT = 5;

export function confirmSpec(
  confirm: { name: string; where: string },
  inner?: { width: number; height: number },
): WidgetSpec {
  const box = labeledSection({
    label: "Open outside Fresh?",
    widthCols: CONFIRM_WIDTH,
    child: col(
      label([
        { text: confirm.name, style: { bold: true } },
        { text: ` opens in ${confirm.where}.` },
      ], { wrap: true }),
      label("The board stays open.", { style: { fg: DIM } }),
      row(
        button(`Open in ${confirm.where}`, { key: CONFIRM_OPEN_KEY, intent: "primary" }),
        spacer(2),
        button("Cancel", { key: CONFIRM_CANCEL_KEY }),
      ),
    ),
  });
  // Centred on the board when its size is known, else under the lens bar.
  const anchor: [number, number] | undefined = inner
    ? [
      Math.max(0, Math.floor((inner.height - CONFIRM_HEIGHT) / 2)),
      Math.max(0, Math.floor((inner.width - CONFIRM_WIDTH) / 2)),
    ]
    : undefined;
  return popup(row(box), { key: CONFIRM_KEY, anchor });
}

/** What a card says about itself, one short phrase. */
export function statusText(card: Card): string {
  if (card.question) return card.question;
  if (card.ws.kind === "pending") {
    const p = card.ws.pending;
    if (p?.phase === "error") return `failed: ${p.message}`;
    if (p?.phase === "paused") return "not resumed (retry from the dock)";
    return p?.message || "starting…";
  }
  // A session outside the editor: its agent and where it runs.
  if (!inEditor(card.ws)) {
    const { title, note } = card.ws;
    return note && title && !note.includes(title) ? `${title} · ${note}` : note || title;
  }
  switch (effectiveState(card.ws)) {
    case "done":
      return "finished, not looked at";
    case "unknown":
      return "no agent output";
    default:
      return card.ws.title && !card.ws.name.includes(card.ws.title) ? card.ws.title : "";
  }
}

/** A card whose status line should catch the eye: an agent asking, or a
 *  create that failed. */
function alarming(card: Card): boolean {
  return card.question !== null || card.ws.pending?.phase === "error";
}

/** Branch and working-tree state: `feat/x · 2 changed ↑1`. */
export function gitText(card: Card): string {
  // A create that failed has no checkout of its own yet: what git reports
  // is the placeholder's surroundings, not this workspace.
  if (card.ws.pending?.phase === "error") return "";
  const g = card.ws.git;
  const parts: string[] = [];
  const branch = g?.branch ?? card.ws.branch;
  if (branch) parts.push(branch);
  const changes: string[] = [];
  if ((g?.dirty ?? 0) > 0) changes.push(`${g!.dirty} changed`);
  if ((g?.ahead ?? 0) > 0) changes.push(`↑${g!.ahead}`);
  if ((g?.behind ?? 0) > 0) changes.push(`↓${g!.behind}`);
  if (changes.length > 0) parts.push(changes.join(" "));
  return parts.join(" · ");
}

/** The project a card is filed under in the Projects lens — a create that
 *  failed included: it was being made in that project, and the cell left
 *  blank read as if it belonged to none. */
export function projectName(card: Card): string {
  return projectOf(card.ws);
}

/** Bytes of `s` in UTF-8: the unit a card row's `splitByte` is in. */
function utf8Len(s: string): number {
  let n = 0;
  for (const ch of s) {
    const c = ch.codePointAt(0)!;
    n += c <= 0x7f ? 1 : c <= 0x7ff ? 2 : c <= 0xffff ? 3 : 4;
  }
  return n;
}

/** A card row in two groups, the right one flush against the card's
 *  border: the host knows the card's real width, so it places the gap. A
 *  row too long for the card fades out at the cut rather than ending in
 *  `…`, as the dock's cards do. */
function splitRow(left: StyledSegment[], right: StyledSegment[]): TextPropertyEntry {
  const entry = styledRow([...left, ...right]);
  entry.properties = right.length === 0
    ? { fadeTail: true }
    : { align: "between", splitByte: left.reduce((n, seg) => n + utf8Len(seg.text), 0), fadeTail: true };
  return entry;
}

function mark(card: Card, icons: Icons): { text: string; style: Partial<OverlayOptions> } {
  const st = effectiveState(card.ws);
  return { text: icons.state[st], style: { fg: STATE_MARK[st].fg, bold: true } };
}

/** The working tree's state alone — `2 changed ↑1` — for a card's corner. */
export function changesText(card: Card): string {
  if (card.ws.pending?.phase === "error") return "";
  const g = card.ws.git;
  const out: string[] = [];
  if ((g?.dirty ?? 0) > 0) out.push(`±${g!.dirty}`);
  if ((g?.ahead ?? 0) > 0) out.push(`↑${g!.ahead}`);
  if ((g?.behind ?? 0) > 0) out.push(`↓${g!.behind}`);
  return out.join(" ");
}

/** The branch a card is on, `""` when it has none to say. */
function branchOf(card: Card): string {
  if (card.ws.pending?.phase === "error") return "";
  return card.ws.git?.branch ?? card.ws.branch ?? "";
}

/** The lens switch, drawn the way the editor draws its tabs: the current
 *  lens a filled tab (with rounded caps when the theme's Nerd Font chrome
 *  has them), the others plain words in the inactive-tab ink. Then the
 *  counts of what needs you, flush right. */
export function headerSpec(lens: LensId, cards: readonly Card[], icons: Icons = PLAIN_ICONS): WidgetSpec {
  const capStyle = { fg: "ui.tab_active_bg" };
  // The row starts with a plain cell: a row takes its ground from its
  // first child, and a filled tab there would have painted the whole row.
  const tabs: WidgetSpec[] = [spacer(1)];
  LENSES.forEach((l, i) => {
    const active = l.id === lens;
    const fill = active ? { bg: "ui.tab_active_bg" } : {};
    tabs.push(active ? label(icons.capLeft, { style: capStyle }) : spacer(1));
    // The lens's number key, in the ink the hint bar gives its keys — the
    // shortcut said on the tab it chooses, as `1`–`4` choose them.
    tabs.push(label([{ text: ` ${i + 1}`, style: { fg: ACCENT, bold: true, ...fill } }]));
    tabs.push(
      button(` ${withIcon(icons.lens[l.id], l.label)} `, {
        key: `${LENS_KEY_PREFIX}${l.id}`,
        intent: active ? "primary" : "normal",
        bare: true,
        // Clicked, or chosen with 1–4 / Tab; Tab is the lens switch, so the
        // buttons stay out of the focus ring and focus stays on the cards.
        focusable: false,
        style: active
          ? { fg: "ui.tab_active_fg", bg: "ui.tab_active_bg", bold: true }
          : { fg: "ui.tab_inactive_fg" },
        hoverStyle: active
          ? { fg: "ui.tab_active_fg", bg: "ui.tab_active_bg", bold: true }
          : { fg: "ui.tab_active_fg", bg: "ui.tab_hover_bg" },
      }),
    );
    tabs.push(active ? label(icons.capRight, { style: capStyle }) : spacer(1));
  });
  const counts: StyledSegment[] = [];
  const words: Partial<Record<AgentState, string>> = { blocked: "waiting", done: "to review", working: "working" };
  for (const st of ["blocked", "done", "working"] as AgentState[]) {
    const n = cards.filter((c) => effectiveState(c.ws) === st).length;
    if (n === 0) continue;
    const m = STATE_MARK[st];
    if (counts.length > 0) counts.push({ text: "   " });
    counts.push({ text: `${icons.state[st]} ${n}`, style: { fg: m.fg, bold: true } });
    counts.push({ text: ` ${words[st]}`, style: { fg: DIM } });
  }
  if (counts.length === 0) counts.push({ text: "nothing needs you", style: { fg: DIM } });
  counts.push({ text: " " });
  return row(...tabs, flexSpacer(), label(counts));
}

/** A list lens as one tree drawn as a table: a heading per group, a row
 *  per card. */
export function listSpec(lens: LensId, groups: readonly Group[], input: ViewInput): WidgetSpec {
  const icons = iconsFor(input);
  const nodes: TreeNode[] = [];
  const itemKeys: string[] = [];
  const key = listKey(lens);
  const chosen = input.selected.get(key);
  let selectedIndex = -1;
  // What the lens groups by gets the group's icon: a project, a folder.
  const groupIcon = lens === "projects" ? icons.project : lens === "folders" ? icons.lens.folders : "";
  for (const g of groups) {
    const tone = g.tone ? STATE_MARK[g.tone].fg : ACCENT;
    // The Inbox's groups are sections (NEEDS YOU … DETECTED), set in
    // capitals alike, each led by its state's mark; the other lenses' are
    // names — a project, a folder — and keep their own spelling.
    const heading = lens === "inbox" ? g.label.toUpperCase() : g.label;
    const icon = lens === "inbox" ? (g.tone ? icons.state[g.tone] : "") : groupIcon;
    nodes.push(
      treeNode(
        styledRow([
          { text: withIcon(icon, heading), style: { fg: tone, bold: true } },
          { text: `  ${g.cards.length}`, style: { fg: DIM } },
        ]),
        { hasChildren: true },
      ),
    );
    itemKeys.push(groupItemKey(g.id));
    for (const card of g.cards) {
      if (card.key === chosen) selectedIndex = nodes.length;
      const branch = branchOf(card);
      const changes = changesText(card);
      nodes.push(
        treeNode(styledRow([{ text: card.ws.name }]), {
          depth: 1,
          // Folders is the lens you arrange by hand: drag a card onto
          // another folder (or onto a card in it) to file it there.
          // Only a workspace has a folder to be filed in.
          draggable: lens === "folders" && inEditor(card.ws),
          cells: [
            mark(card, icons),
            { text: card.ws.name, style: card.ws.active ? { bold: true, fg: ACCENT } : { bold: true } },
            { text: statusText(card), style: { fg: alarming(card) ? STATE_MARK.blocked.fg : DIM } },
            { text: withIcon(icons.project, projectName(card)), style: { fg: DIM } },
            {
              text: [branch ? withIcon(icons.branch, branch) : "", changes].filter(Boolean).join("  "),
              style: { fg: DIM },
            },
            { text: formatAge(cardAge(card, input.now)), style: { fg: DIM } },
          ],
        }),
      );
      itemKeys.push(cardItemKey(card.key));
    }
  }
  if (selectedIndex < 0) selectedIndex = itemKeys.findIndex((k) => k.startsWith(CARD_PREFIX));
  return tree({
    key,
    nodes,
    itemKeys,
    selectedIndex,
    expandedKeys: groups.filter((g) => !input.collapsed.has(g.id)).map((g) => groupItemKey(g.id)),
    toggleOnClick: true,
    // A notch moves one row: the board is read row by row, and the
    // editor's three-line notch skipped past what was being followed.
    wheelStep: 1,
    columns: [
      { title: "", maxWidth: 1 },
      { title: "Workspace" },
      { title: "Status" },
      { title: "Project" },
      { title: "Branch" },
      { title: "For", maxWidth: 4 },
    ],
  });
}

/** A Board card's two lines:
 *
 *   ╭───────────────────────────────╮
 *   │ rate-limit                 4m │   state, pin, name       age
 *   │  api   rate-limit       ±2 ↑1 │   project, branch    changes
 *   ╰───────────────────────────────╯
 *
 *  A waiting agent's second line is its question instead, in the alarm ink:
 *  what it asks is what you open the card for. */
export function cardLines(card: Card, input: ViewInput): { primary: TextPropertyEntry; second: TextPropertyEntry } {
  const icons = iconsFor(input);
  const name: StyledSegment = {
    text: card.ws.name,
    style: card.ws.active ? { bold: true, fg: ACCENT } : { bold: true },
  };
  const m = mark(card, icons);
  const left: StyledSegment[] = [
    { text: " " },
    { text: `${m.text} `, style: m.style },
    // The pin mark before the name, not after: a narrow column cuts a
    // long name short, and the mark went with it.
    ...(card.pin ? [{ text: `${icons.pin} `, style: { fg: ACCENT } }] : []),
    name,
  ];
  const age = formatAge(cardAge(card, input.now));
  const primary = splitRow(left, age ? [{ text: `${age} `, style: { fg: DIM } }] : []);

  let second: TextPropertyEntry;
  if (card.question || card.ws.pending?.phase === "error") {
    const alarm = { fg: STATE_MARK.blocked.fg };
    second = splitRow([{ text: "   " }, { text: statusText(card), style: alarm }], []);
  } else {
    const where: StyledSegment[] = [{ text: "   " }];
    const project = projectName(card);
    if (project) where.push({ text: withIcon(icons.project, project), style: { fg: DIM } });
    const detail = inEditor(card.ws) ? branchOf(card) : card.ws.title;
    if (detail) {
      if (where.length > 1) where.push({ text: icons.branch ? "  " : " · ", style: { fg: DIM } });
      where.push({ text: inEditor(card.ws) ? withIcon(icons.branch, detail) : detail, style: { fg: DIM } });
    }
    const changes = inEditor(card.ws) ? changesText(card) : "";
    second = splitRow(where, changes ? [{ text: `${changes} `, style: { fg: STATE_MARK.working.fg } }] : []);
  }
  return { primary, second };
}

/** One Board column: its name and count over a hairline in its own ink,
 *  then a tree of two-line cards. */
export function columnSpec(group: Group, input: ViewInput): WidgetSpec {
  const icons = iconsFor(input);
  const id = group.id as ColumnId;
  const tone = COLUMN_TONE[id] ?? DIM;
  const heading = label([
    { text: " " },
    ...(icons.column[id] ? [{ text: `${icons.column[id]} `, style: { fg: tone } }] : []),
    { text: group.label, style: { bold: true } },
    { text: `  ${group.cards.length}`, style: { fg: DIM } },
  ]);
  const rule = divider({ ch: "─", style: { fg: tone === DIM ? RULE : tone } });
  // An empty column is a heading and a word, not an empty list: a list
  // with no rows takes focus and shows nothing selected, so ←/→ across the
  // board stopped there with the cursor nowhere to be seen. With nothing to
  // focus, the arrow goes on to the next column that has cards.
  if (group.cards.length === 0) {
    return col(heading, rule, label([{ text: " nothing here", style: { fg: DIM, italic: true } }]));
  }
  const key = columnKey(group.id);
  const chosen = input.selected.get(key);
  const nodes = group.cards.map((card) => {
    const { primary, second } = cardLines(card, input);
    return treeNode(primary, { flush: true, extraLines: [second] });
  });
  const index = group.cards.findIndex((c) => c.key === chosen);
  // A heading over the cards, no frame: the cards are the boxes, and a
  // frame around each column on top of them was a border too many.
  return col(
    heading,
    rule,
    tree({
      key,
      nodes,
      itemKeys: group.cards.map((c) => cardItemKey(c.key)),
      selectedIndex: index >= 0 ? index : group.cards.length > 0 ? 0 : -1,
      // Bordered cards, as the dock draws them; the host draws a card's
      // second line only in this mode.
      itemHeight: 2,
      cardBorders: true,
      indentCols: 1,
      // A notch moves one screen row, as in the list lenses.
      wheelStep: 1,
    }),
  );
}

export function boardSpec(groups: readonly Group[], input: ViewInput): WidgetSpec {
  // A gutter between columns stands in for the frames that used to part them.
  return row(...groups.flatMap((g, i) => (i === 0 ? [columnSpec(g, input)] : [spacer(2), columnSpec(g, input)])));
}

export function hints(lens: LensId, confirming = false): HintEntry[] {
  if (confirming) return [{ keys: "Enter", label: "choose" }, { keys: "←/→", label: "button" }, { keys: "Esc", label: "cancel" }];
  const out: HintEntry[] = [
    { keys: "Enter", label: "open" },
    { keys: "n", label: "next waiting" },
    { keys: "Tab/1-4", label: "lens" },
  ];
  if (lens === "board") out.push({ keys: "S-←/→", label: "move" }, { keys: "p", label: "unpin" });
  if (lens === "folders") out.push({ keys: "drag", label: "file in folder" });
  out.push({ keys: "Esc", label: "close" });
  return out;
}

/** The whole panel. */
export function panelSpec(input: ViewInput): WidgetSpec {
  const groups = groupsFor(input.lens, input.cards, input.folders);
  const body = input.cards.length === 0
    ? label(" No workspaces yet. Create one from the Orchestrator dock (+ New).", { style: { fg: DIM } })
    : input.lens === "board"
    ? boardSpec(groups, input)
    : listSpec(input.lens, groups, input);
  // The trees fill the panel's height themselves; only the empty-board
  // message needs a spacer to keep the hints at the bottom.
  const filler = input.cards.length === 0 ? [flexSpacer()] : [];
  const noticeStyle = input.noticeIsInfo ? { fg: ACCENT } : { fg: STATE_MARK.blocked.fg, bold: true };
  const notice = input.notice ? [label(` ${input.notice}`, { style: noticeStyle })] : [];
  const confirm = input.confirm ? [confirmSpec(input.confirm, input.inner)] : [];
  return col(
    headerSpec(input.lens, input.cards, iconsFor(input)),
    divider({ style: { fg: RULE } }),
    ...confirm,
    body,
    ...filler,
    ...notice,
    divider({ style: { fg: RULE } }),
    hintBar(hints(input.lens, !!input.confirm)),
  );
}

/** Every tree in `spec`, by key, with its item keys: what an event's
 *  `index` refers to. */
export function treeItemKeys(spec: WidgetSpec): Map<string, string[]> {
  const out = new Map<string, string[]>();
  const walk = (node: unknown): void => {
    if (node === null || typeof node !== "object") return;
    const n = node as { kind?: string; key?: string | null; itemKeys?: string[]; children?: unknown[]; child?: unknown };
    if (n.kind === "tree" && n.key) out.set(n.key, n.itemKeys ?? []);
    for (const c of n.children ?? []) walk(c);
    if (n.child) walk(n.child);
  };
  walk(spec);
  return out;
}

/** Tree keys of the Board's columns, left to right. */
export const COLUMN_KEYS: readonly string[] = COLUMNS.map((c) => columnKey(c.id));
