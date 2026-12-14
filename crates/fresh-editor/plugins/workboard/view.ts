/**
 * Workboard's panel, as a widget spec. Pure — it only builds descriptions —
 * so its structure is unit-tested (`tests/workboard_view.test.ts`).
 *
 * **One card, whatever it stands for.** A workspace, an agent running
 * outside the editor, a session found in history and a hand-made task are
 * drawn by the same code from the same fields (`WorkboardItem`); what a
 * workspace has to say about itself its backend has already said in them.
 *
 * The host owns everything interactive here (see
 * `docs/internal/widget-controls-own-interaction.md`): selection, scrolling,
 * folding, moving cards, and every size. The panel is mounted with the
 * `"fill"` control, so what sizes itself fills its height:
 *
 *   * the list lenses are one `tree` drawn as a table — group headings span
 *     the row, cards are cells the host fits to the panel;
 *   * the Board is the `board` widget: columns that split the width, each
 *     a heading over its cards, which the host selects, scrolls and drags;
 *   * the header is the board switch, the lens tabs and the counts — the
 *     one thing here that measures the screen, to drop what does not fit;
 *   * editing a card, a board's columns or the board itself is a page that
 *     takes the body's place: the board covers the screen, so a dialog of
 *     its own would have nowhere to go.
 */

import {
  board,
  type BoardColumn,
  button,
  col,
  divider,
  dropdown,
  flexSpacer,
  hintBar,
  label,
  labeledSection,
  row,
  spacer,
  styledRow,
  tabs,
  text,
  textArea,
  toggle,
  tree,
  treeNode,
  type TreeNode,
  type WidgetSpec,
  wrappingRow,
} from "../lib/widgets.ts";
import {
  type AgentState,
  type BoardDef,
  type Card,
  cardAge,
  type ColumnDef,
  dueText,
  formatAge,
  type Group,
  groupsFor,
  isAgentCard,
  LENSES,
  type LensId,
  projectOf,
  type Slot,
  type SourceFolders,
  stateOf,
  type Translate,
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
const ALARM = STATE_MARK.blocked.fg;
/** Hairlines: the rule under the header and under each column's name. */
const RULE = "ui.popup_border_fg";

/** The icons the board draws, in two sets: Nerd Font glyphs when the user
 *  turned `editor.nerd_font_icons` on, plain Unicode otherwise. Every glyph
 *  is one cell wide in both, so the two lay out alike. Empty strings are
 *  icons the plain set goes without — a word follows them anyway. */
export interface Icons {
  state: Record<AgentState, string>;
  /** A plain card's mark (a task: no agent state). */
  task: string;
  lens: Record<LensId, string>;
  column: Record<Slot, string>;
  project: string;
  branch: string;
  pin: string;
  notes: string;
}

export const PLAIN_ICONS: Icons = {
  state: {
    blocked: STATE_MARK.blocked.glyph,
    done: STATE_MARK.done.glyph,
    working: STATE_MARK.working.glyph,
    idle: STATE_MARK.idle.glyph,
    unknown: STATE_MARK.unknown.glyph,
  },
  task: "○",
  lens: { inbox: "", projects: "", folders: "", board: "" },
  column: { backlog: "", needs: "", working: "", review: "", done: "" },
  project: "",
  branch: "",
  pin: "⊙",
  notes: "≡",
};

export const NERD_ICONS: Icons = {
  // Written as escapes: the glyphs are in Unicode's private-use area, and an
  // editor or a tool that does not draw them can drop them unseen.
  state: {
    blocked: "\uf059", // nf-fa-question_circle: an agent asking
    done: "\uf058", // nf-fa-check_circle
    working: "\uf144", // nf-fa-play_circle
    idle: "\uf28c", // nf-fa-pause_circle_o
    unknown: "\uf29c", // nf-fa-question_circle_o
  },
  task: "\uf10c", // nf-fa-circle_o
  lens: {
    inbox: "\uf01c", // nf-fa-inbox
    projects: "\uf401", // nf-oct-repo
    folders: "\uf07b", // nf-fa-folder
    board: "\uf0db", // nf-fa-columns
  },
  column: {
    backlog: "\uf187", // nf-fa-archive
    needs: "\uf0f3", // nf-fa-bell
    working: "\uf013", // nf-fa-gear
    review: "\uf06e", // nf-fa-eye
    done: "\uf135", // nf-fa-rocket
  },
  project: "\uf401", // nf-oct-repo
  branch: "\ue0a0", // powerline branch
  pin: "\uf435", // nf-oct-pin
  notes: "\uf0f6", // nf-fa-file_text_o
};

const iconsFor = (input: { nerd?: boolean }): Icons => (input.nerd ? NERD_ICONS : PLAIN_ICONS);

/** A column's colour, by what it is for: the state its cards are in, so the
 *  Board's headings read in the same inks as the cards' marks and the
 *  Inbox's sections. A column for nothing in particular is quiet. */
export const SLOT_TONE: Record<Slot, string> = {
  backlog: DIM,
  needs: STATE_MARK.blocked.fg,
  working: STATE_MARK.working.fg,
  review: "diagnostic.info_fg",
  done: STATE_MARK.done.fg,
};

/** The inks a label chip can wear: each label always gets the same one. */
const LABEL_INKS = [
  "diagnostic.info_fg",
  "diagnostic.warning_fg",
  "ui.file_status_added_fg",
  "diagnostic.error_fg",
  "ui.help_key_fg",
];

export function labelInk(name: string): string {
  let h = 0;
  for (const ch of name) h = (h * 31 + ch.codePointAt(0)!) >>> 0;
  return LABEL_INKS[h % LABEL_INKS.length];
}

/** `icon text`, or just `text` when the icon set has none for it. */
const withIcon = (icon: string, text: string): string => (icon ? `${icon} ${text}` : text);

/** Widget keys. Each list lens has its own tree, so each keeps its own
 *  selection, scroll and folds; the Board lens is one board widget
 *  (`BOARD_KEY`). */
export const LIST_KEY_PREFIX = "wb-list:";
/** The lens tabs' key: a `select` on it names the lens by its index. */
export const LENS_TABS_KEY = "wb-lenses";
export const CARD_PREFIX = "card:";
export const GROUP_PREFIX = "group:";
export const BOARD_PICK_KEY = "wb-board";
export const ADD_KEY = "wb-add";
export const COLUMNS_KEY = "wb-columns";
export const BOARD_EDIT_KEY = "wb-board-edit";
/** The most columns a board shows. */
export const MAX_COLUMNS = 24;

export const listKey = (lens: LensId) => `${LIST_KEY_PREFIX}${lens}`;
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

// ── Pages: editing in the board's place ─────────────────────────────────────

/** Widget keys of the pages. */
export const PAGE_KEYS = {
  cardTitle: "card-title",
  cardNotes: "card-notes",
  cardLabels: "card-labels",
  cardDue: "card-due",
  cardColumn: "card-column",
  cardSave: "card-save",
  cardCancel: "card-cancel",
  cardDelete: "card-delete",
  colName: "col-name:",
  colUp: "col-up:",
  colDown: "col-down:",
  colDelete: "col-del:",
  colAdd: "col-add",
  colsSave: "cols-save",
  colsCancel: "cols-cancel",
  boardName: "board-name",
  boardSource: "board-src:",
  boardSave: "board-save",
  boardCancel: "board-cancel",
  boardDelete: "board-delete",
} as const;

/** A page as the view draws it: the form's values as the user has them. */
export type PageView =
  | {
    kind: "card";
    isNew: boolean;
    title: string;
    notes: string;
    labels: string;
    due: string;
    columns: string[];
    column: number;
    error: string;
  }
  | { kind: "columns"; board: string; rows: { id: string; name: string }[]; error: string }
  | {
    kind: "board";
    isNew: boolean;
    name: string;
    sources: { id: string; label: string; on: boolean }[];
    canDelete: boolean;
    error: string;
  };

const FORM_LABEL = 8;

function formButtons(...buttons: WidgetSpec[]): WidgetSpec {
  return row(spacer(1), ...buttons.flatMap((b, i) => (i === 0 ? [b] : [spacer(2), b])));
}

function errorLine(error: string): WidgetSpec[] {
  return error ? [row(spacer(1), label(error, { style: { fg: ALARM, bold: true } }))] : [];
}

function heading(text: string): WidgetSpec {
  return label([{ text: ` ${text}`, style: { bold: true, fg: ACCENT } }]);
}

export function pageSpec(page: PageView, t: Translate): WidgetSpec {
  const K = PAGE_KEYS;
  switch (page.kind) {
    case "card":
      return col(
        heading(page.isNew ? t("page.new_card") : t("page.edit_card")),
        spacer(0),
        text({ key: K.cardTitle, label: t("field.title"), labelWidth: FORM_LABEL, value: page.title, fullWidth: true }),
        text({
          key: K.cardLabels,
          label: t("field.labels"),
          labelWidth: FORM_LABEL,
          value: page.labels,
          placeholder: t("field.labels_placeholder"),
          fullWidth: true,
        }),
        text({
          key: K.cardDue,
          label: t("field.due"),
          labelWidth: FORM_LABEL,
          value: page.due,
          placeholder: "YYYY-MM-DD",
          fieldWidth: 12,
        }),
        dropdown(page.columns, { key: K.cardColumn, label: t("field.column"), labelWidth: FORM_LABEL, selectedIndex: page.column }),
        // Framed: an empty multi-line field is otherwise blank rows.
        labeledSection({
          label: t("field.notes"),
          child: textArea({ key: K.cardNotes, value: page.notes, rows: 8, fullWidth: true, placeholder: t("field.notes_placeholder") }),
        }),
        ...errorLine(page.error),
        spacer(0),
        formButtons(
          button(t("button.save"), { key: K.cardSave, intent: "primary" }),
          button(t("button.cancel"), { key: K.cardCancel }),
          ...(page.isNew ? [] : [button(t("button.delete"), { key: K.cardDelete, intent: "danger" })]),
        ),
        flexSpacer(),
      );
    case "columns":
      return col(
        heading(t("page.columns_of", { board: page.board })),
        row(spacer(1), label(t("page.columns_help"), {
          style: { fg: DIM },
          wrap: true,
        })),
        spacer(0),
        ...page.rows.map((r, i) =>
          row(
            spacer(1),
            text({ key: `${K.colName}${r.id}`, value: r.name, fieldWidth: 28, placeholder: t("field.column_name_placeholder") }),
            spacer(1),
            button("↑", { key: `${K.colUp}${r.id}`, disabled: i === 0 }),
            spacer(1),
            button("↓", { key: `${K.colDown}${r.id}`, disabled: i === page.rows.length - 1 }),
            spacer(1),
            button("✕", { key: `${K.colDelete}${r.id}`, disabled: page.rows.length === 1, intent: "danger" }),
          )
        ),
        row(spacer(1), button(t("button.add_column"), { key: K.colAdd, disabled: page.rows.length >= MAX_COLUMNS })),
        ...errorLine(page.error),
        spacer(0),
        formButtons(
          button(t("button.save"), { key: K.colsSave, intent: "primary" }),
          button(t("button.cancel"), { key: K.colsCancel }),
        ),
        flexSpacer(),
      );
    case "board":
      return col(
        heading(page.isNew ? t("page.new_board") : t("page.board_settings")),
        spacer(0),
        text({
          key: K.boardName,
          label: t("field.name"),
          labelWidth: FORM_LABEL,
          value: page.name,
          fieldWidth: 32,
          placeholder: t("field.board_name_placeholder"),
        }),
        spacer(0),
        row(spacer(1), label(t("page.show_cards_from"), { style: { fg: DIM } })),
        ...page.sources.map((s) => row(spacer(2), toggle(s.on, s.label, { key: `${K.boardSource}${s.id}` }))),
        ...errorLine(page.error),
        spacer(0),
        formButtons(
          button(page.isNew ? t("button.create") : t("button.save"), { key: K.boardSave, intent: "primary" }),
          button(t("button.cancel"), { key: K.boardCancel }),
          ...(page.canDelete ? [button(t("button.delete_board"), { key: K.boardDelete, intent: "danger" })] : []),
        ),
        flexSpacer(),
      );
  }
}

export function pageHints(page: PageView, t: Translate): HintEntry[] {
  return [
    { keys: "Tab", label: t("hint.next_field") },
    { keys: "C-s", label: page.kind === "board" && page.isNew ? t("hint.create") : t("hint.save") },
    { keys: "Esc", label: t("hint.back") },
  ];
}

// ── The board ────────────────────────────────────────────────────────────────

export interface ViewInput {
  board: BoardDef;
  /** Every board, for the switch. */
  boards: readonly { id: string; name: string }[];
  /** The lenses this board offers, in order. */
  lenses: readonly LensId[];
  lens: LensId;
  cards: readonly Card[];
  /** The folders of the backends that file their cards. */
  filing: readonly SourceFolders[];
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
  /** The notice reports something done (a page opened in the browser)
   *  rather than something that failed: drawn plain, not as an alarm. */
  noticeIsInfo?: boolean;
  /** Draw Nerd Font icons (`editor.nerd_font_icons`). */
  nerd?: boolean;
  /** A page in the body's place, while one is open. */
  page?: PageView | null;
  /** Whether the board has a backend cards can be made in. */
  canAdd?: boolean;
  /** The card under the cursor, as far as the hints need it. */
  focused?: { deletable: boolean; pinned: boolean } | null;
  /** A confirmation is up over the board: the hints are its keys. */
  asking?: boolean;
  /** The screen's width in cells: the header drops what does not fit
   *  rather than run off the edge. (The hint bar fits itself.) */
  width?: number;
  /** A string's width in cells (`editor.stringWidth`); one per character
   *  where there is no editor to ask. */
  textWidth?: (s: string) => number;
  /** What the user presses for each of the board's commands, as the
   *  editor says it (`editor.getKeybindingLabel`, by command name): a
   *  rebound key shows as bound, and a command with no key says none. */
  keys?: Readonly<Record<string, string>>;
  /** Words every label in the user's language (`editor.t`, as the plugin
   *  hands it in; the unit tests pass the `en` table's). */
  t: Translate;
}

/** The key the user presses for `command`, as the editor names it; ""
 *  when it has none. */
export function keyOf(input: Pick<ViewInput, "keys">, command: string): string {
  return input.keys?.[command] ?? "";
}

/** The board's commands with keys of their own, in the order the editor
 *  binds them (`workboard.ts`'s mode). */
export const LENS_COMMANDS = ["workboard_lens_1", "workboard_lens_2", "workboard_lens_3", "workboard_lens_4"];

/** What a card says about itself, one short phrase: its agent's question,
 *  else what its backend says. */
export function statusText(card: Card): string {
  return card.item.question ?? card.item.status ?? "";
}

/** A card whose status line should catch the eye: an agent asking, or a
 *  create that failed. */
function alarming(card: Card): boolean {
  return card.item.question !== undefined || card.item.alarm === true;
}

/** A card row: what it is, and its end group (`right`) flush against the
 *  card's right side (`styledRow`'s `trailing`) — each client places the
 *  gap at the card's real width. A row too long for the card fades out at
 *  the cut rather than ending in `…`, as the dock's cards do. */
function splitRow(left: StyledSegment[], right: StyledSegment[]): TextPropertyEntry {
  // With nothing on the right, a blank keeps the margin the card's left
  // side has: a long name fades out a column short of the border, not
  // against it.
  return styledRow(left, { properties: { fadeTail: true }, trailing: right.length === 0 ? [{ text: " " }] : right });
}

function mark(card: Card, icons: Icons): { text: string; style: Partial<OverlayOptions> } {
  const st = stateOf(card);
  if (st === null) return { text: icons.task, style: { fg: DIM } };
  return { text: icons.state[st], style: { fg: STATE_MARK[st].fg, bold: true } };
}

/** The quieter detail a card's second line carries: its branch, else what
 *  its backend says, else the agent that runs it. */
function detailOf(card: Card): string {
  return card.item.detail ?? card.item.branch ?? card.item.agent ?? "";
}

/** The board switch, the lens tabs (drawn the way the editor draws its
 *  tabs), the buttons that change the board, then the counts of what needs
 *  you, flush right. */
export function headerSpec(input: ViewInput, icons: Icons = PLAIN_ICONS): WidgetSpec {
  // While a page is open the header is a title, not controls: nothing in
  // it may act on the board behind the form, so nothing in it takes the
  // focus or a click — Tab walks the form's own fields only.
  if (input.page) {
    return row(
      spacer(1),
      label([
        { text: input.board.name, style: { bold: true } },
        { text: `  — ${input.t("header.page_note")}`, style: { fg: DIM } },
      ]),
      flexSpacer(),
    );
  }
  const boardIndex = Math.max(0, input.boards.findIndex((b) => b.id === input.board.id));
  // How much of the header fits: on a narrow screen the chords go first
  // (the hints say them too), then the tabs' icons. A board name is cut to
  // `NAME_MAX`, so one long name does not push everything off the edge.
  const names = [...input.boards.map((b) => clip(b.name, NAME_MAX)), input.t("header.new_board")];
  const fit = headerFit(input, icons, names);
  // The row starts with a plain cell: a row takes its ground from its
  // first child.
  const parts: WidgetSpec[] = [
    spacer(1),
    dropdown(names, { key: BOARD_PICK_KEY, selectedIndex: boardIndex }),
    spacer(1),
  ];
  // One lens needs no switch: a task board is its columns. The lenses are
  // tabs, each saying the key that chooses it; clicked, or chosen
  // with the digits / Tab (Tab is the lens switch, so the tabs stay out of
  // the focus ring and focus stays on cards).
  if (input.lenses.length > 1) {
    parts.push(
      tabs(
        input.lenses.map((id, i) => {
          const hint = fit.chords ? keyOf(input, LENS_COMMANDS[i] ?? "") : "";
          return { label: lensText(id, fit, icons, input.t), ...(hint ? { hint } : {}) };
        }),
        { key: LENS_TABS_KEY, selectedIndex: input.lenses.indexOf(input.lens) },
      ),
      spacer(1),
    );
  }
  // Each tool says its key, as the lens tabs do: the header is where a
  // keyboard user looks for how to reach it.
  const tool = (command: string, text: string, key: string) => {
    const hint = fit.chords ? keyOf(input, command) : "";
    // Two cells between tools: a key sits after its own label, so one
    // cell would read as the next tool's.
    return [
      spacer(2),
      button(text, {
        key,
        bare: true,
        focusable: false,
        ...(hint ? { hint } : {}),
        style: { fg: "ui.tab_inactive_fg" },
        hoverStyle: { fg: "ui.tab_active_fg", bg: "ui.tab_hover_bg" },
      }),
    ];
  };
  // Narrower still, the tools go: their keys stay in the hints.
  if (fit.tools) {
    if (input.canAdd) parts.push(...tool(TOOL_COMMANDS.add, input.t("header.add_card"), ADD_KEY));
    parts.push(
      ...tool(TOOL_COMMANDS.columns, input.t("header.columns"), COLUMNS_KEY),
      ...tool(TOOL_COMMANDS.board, input.t("header.board"), BOARD_EDIT_KEY),
    );
  }
  // The controls wrap as a group where the host lays them out narrower
  // than they are (the browser's panel); the counts stay at the right end.
  const [lead, ...controls] = parts;
  return row(lead, wrappingRow(...controls), spacer(2), flexSpacer(), label(countsOf(input, icons)));
}

/** The counts of what needs you, for the header's right end. */
function countsOf(input: ViewInput, icons: Icons): StyledSegment[] {
  const counts: StyledSegment[] = [];
  const words: Partial<Record<AgentState, string>> = {
    blocked: input.t("count.waiting"),
    done: input.t("count.review"),
    working: input.t("count.working"),
  };
  for (const st of ["blocked", "done", "working"] as AgentState[]) {
    const n = input.cards.filter((c) => stateOf(c) === st).length;
    if (n === 0) continue;
    const m = STATE_MARK[st];
    if (counts.length > 0) counts.push({ text: "   " });
    counts.push({ text: `${icons.state[st]} ${n}`, style: { fg: m.fg, bold: true } });
    counts.push({ text: ` ${words[st]}`, style: { fg: DIM } });
  }
  counts.push({ text: " " });
  return counts;
}

/** What lens `id`'s tab says, as much of the header as fits. */
function lensText(id: LensId, fit: HeaderFit, icons: Icons, t: Translate): string {
  const name = t(`lens.${id}`);
  return fit.icons ? withIcon(icons.lens[id], name) : name;
}

/** The most of a board's name the header's switch shows. */
const NAME_MAX = 24;

function clip(s: string, max: number): string {
  const chars = [...s];
  return chars.length <= max ? s : `${chars.slice(0, max - 1).join("")}…`;
}

/** The header's tools' commands. */
const TOOL_COMMANDS = { add: "workboard_add_card", columns: "workboard_columns", board: "workboard_board_settings" };

/** Every command whose key the view shows (`ViewInput.keys`). */
export const KEYED_COMMANDS = [
  ...LENS_COMMANDS,
  ...Object.values(TOOL_COMMANDS),
  "workboard_delete_card",
  "workboard_unpin",
  "workboard_select_next_waiting",
  "workboard_prev_board",
  "workboard_next_board",
];

/** Which of the header's extras show: the keys on the tabs and the tools,
 *  the lens icons, the tools. */
export type HeaderFit = { chords: boolean; icons: boolean; tools: boolean };

/** The most of the header that fits `input.width`, dropping (in turn) the
 *  chords, the icons and the tools. Unknown width: everything. */
export function headerFit(input: ViewInput, icons: Icons, names: string[]): HeaderFit {
  const cells = input.textWidth ?? ((s: string) => [...s].length);
  const width = input.width ?? 0;
  const fits: HeaderFit[] = [
    { chords: true, icons: true, tools: true },
    { chords: false, icons: true, tools: true },
    { chords: false, icons: false, tools: true },
    { chords: false, icons: false, tools: false },
  ];
  // About what `headerSpec` lays out in the terminal: the switch (its widest
  // name, with its caret), a tab per lens (its caps, padding and chord, and
  // the gap after it), each tool, the counts.
  const measure = (fit: HeaderFit): number => {
    // A key, and the cell after it.
    const key = (command: string): number => {
      const k = fit.chords ? keyOf(input, command) : "";
      return k ? cells(k) + 1 : 0;
    };
    let n = 1 + Math.max(...names.map(cells)) + 4 + 1;
    if (input.lenses.length > 1) {
      // A tab: its caps and the cell inside each, its key, its name; one
      // cell between tabs.
      input.lenses.forEach((id, i) => { n += 4 + key(LENS_COMMANDS[i] ?? "") + cells(lensText(id, fit, icons, input.t)) + 1; });
    }
    if (fit.tools) {
      const tools: Array<[string, string]> = [
        ...(input.canAdd ? [[TOOL_COMMANDS.add, input.t("header.add_card")] as [string, string]] : []),
        [TOOL_COMMANDS.columns, input.t("header.columns")],
        [TOOL_COMMANDS.board, input.t("header.board")],
      ];
      for (const [command, text] of tools) n += 2 + key(command) + cells(text);
    }
    return n + 2 + countsOf(input, icons).reduce((w, seg) => w + cells(seg.text), 0);
  };
  if (width <= 0) return fits[0];
  return fits.find((f) => measure(f) <= width) ?? fits[fits.length - 1];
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
  // What the lens groups by gets the group's icon: a project, a folder
  // (the Inbox's sections, none).
  const groupIcon = lens === "projects" ? icons.project : lens === "folders" ? icons.lens.folders : "";
  for (const g of groups) {
    const tone = g.tone ? STATE_MARK[g.tone].fg : ACCENT;
    // The Inbox's groups are sections (NEEDS YOU … DETECTED), set in
    // capitals alike, in their state's ink (each card under one carries
    // the state's mark itself, so the heading does not repeat it); the
    // other lenses' are names — a project, a folder — and keep their own
    // spelling.
    const head = lens === "inbox" ? g.label.toUpperCase() : g.label;
    nodes.push(
      treeNode(
        styledRow([
          { text: withIcon(groupIcon, head), style: { fg: tone, bold: true } },
          { text: `  ${g.cards.length}`, style: { fg: DIM } },
        ]),
        { hasChildren: true },
      ),
    );
    itemKeys.push(groupItemKey(g.id));
    for (const card of g.cards) {
      if (card.key === chosen) selectedIndex = nodes.length;
      const branch = card.item.branch ?? "";
      const changes = card.item.changes ?? "";
      nodes.push(
        treeNode(styledRow([{ text: card.item.title }]), {
          depth: 1,
          // Folders is the lens you arrange by hand: drag a card onto
          // another folder (or onto a card in it) to file it there. Any
          // card can be picked up, so one its backend does not file (a
          // session found in history) is told why it stays put.
          draggable: lens === "folders",
          cells: [
            mark(card, icons),
            // Plain under its bold heading, so the group reads above its
            // cards; the open card's in the accent.
            { text: card.item.title, style: card.item.active ? { fg: ACCENT } : {} },
            { text: statusText(card), style: { fg: alarming(card) ? ALARM : DIM } },
            { text: withIcon(icons.project, projectOf(card.item, input.t)), style: { fg: DIM } },
            {
              text: [branch ? withIcon(icons.branch, branch) : "", changes].filter(Boolean).join("  "),
              style: { fg: DIM },
            },
            { text: formatAge(cardAge(card, input.now), input.t), style: { fg: DIM } },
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
      { title: input.t("table.name") },
      { title: input.t("table.status") },
      { title: input.t("table.project") },
      { title: input.t("table.branch") },
      { title: input.t("table.for"), maxWidth: 4 },
    ],
  });
}

/** A Board card's two lines, the same for every backend:
 *
 *   ╭───────────────────────────────╮
 *   │ ● rate-limit               4m │   mark, pin, title          age or due
 *   │   api   rate-limit     ±2 ↑1 │   project, detail       corner badge
 *   ╰───────────────────────────────╯
 *
 *  A card that asks something (an agent's question, a failed create) has
 *  that as its second line, in the alarm ink: it is what you open it for.
 *  A card with labels or notes (a task) shows those instead of a project. */
export function cardLines(card: Card, input: ViewInput): { primary: TextPropertyEntry; second: TextPropertyEntry } {
  const icons = iconsFor(input);
  const item = card.item;
  const name: StyledSegment = { text: item.title, style: item.active ? { bold: true, fg: ACCENT } : { bold: true } };
  const m = mark(card, icons);
  const left: StyledSegment[] = [
    { text: " " },
    { text: `${m.text} `, style: m.style },
    // The pin mark before the name, not after: a narrow column cuts a
    // long name short, and the mark went with it.
    ...(card.pin ? [{ text: `${icons.pin} `, style: { fg: ACCENT } }] : []),
    name,
  ];
  // A plain card's age is how long ago it was made or moved: of little
  // use on a to-do list, so it says nothing.
  const age = isAgentCard(card) ? formatAge(cardAge(card, input.now), input.t) : "";
  const primary = splitRow(left, age ? [{ text: `${age} `, style: { fg: DIM } }] : []);

  // The due date leads the second line, so the first is the title's (a
  // column is narrow: `due Dec 5` beside it left a few letters of it) and
  // what runs out of room is the last label, not the date.
  let due: StyledSegment | null = null;
  if (item.due) {
    const d = dueText(item.due, input.now, input.t);
    const fg = d.tone === "overdue" ? ALARM : d.tone === "soon" ? STATE_MARK.working.fg : DIM;
    due = { text: d.text, style: { fg, bold: d.tone !== "later" } };
  }
  let second: TextPropertyEntry;
  if (alarming(card)) {
    second = splitRow([{ text: "   " }, { text: statusText(card), style: { fg: ALARM } }], []);
  } else if (item.labels?.length || item.notes || due) {
    const chips: StyledSegment[] = [{ text: "   " }];
    if (due) chips.push(due, ...(item.labels?.length ? [{ text: "  " }] : []));
    // A dim `·` between labels, so `needs review` reads as one label and
    // `needs · review` as two; and no two neighbours in one ink.
    let prev = "";
    (item.labels ?? []).forEach((l, i) => {
      if (i > 0) chips.push({ text: " · ", style: { fg: DIM } });
      let ink = labelInk(l);
      if (ink === prev) ink = LABEL_INKS[(LABEL_INKS.indexOf(ink) + 1) % LABEL_INKS.length];
      prev = ink;
      chips.push({ text: l, style: { fg: ink, bold: true } });
    });
    if (item.labels?.length) chips.push({ text: " " });
    const notes = item.notes ? [{ text: `${icons.notes} `, style: { fg: DIM } }] : [];
    second = splitRow(chips, notes);
  } else {
    const where: StyledSegment[] = [{ text: "   " }];
    if (isAgentCard(card)) where.push({ text: withIcon(icons.project, projectOf(item, input.t)), style: { fg: DIM } });
    const detail = detailOf(card);
    if (detail) {
      if (where.length > 1) where.push({ text: icons.branch ? "  " : " · ", style: { fg: DIM } });
      where.push({ text: item.branch === detail ? withIcon(icons.branch, detail) : detail, style: { fg: DIM } });
    }
    const changes = item.changes ?? "";
    second = splitRow(where, changes ? [{ text: `${changes} `, style: { fg: STATE_MARK.working.fg } }] : []);
  }
  return { primary, second };
}

/** The Board lens's widget key. */
export const BOARD_KEY = "wb-board-cards";

/** One Board column for the board widget: its name and count as the
 *  heading, its rule in the ink of what the column is for, and a two-line
 *  card per card. Every card can be dragged: a card its backend keeps in a
 *  column of its own is moved there, any other is pinned. */
export function boardColumn(group: Group, def: ColumnDef | undefined, input: ViewInput): BoardColumn {
  const icons = iconsFor(input);
  const tone = def?.slot ? SLOT_TONE[def.slot] : DIM;
  const icon = def?.slot ? icons.column[def.slot] : "";
  return {
    key: group.id,
    heading: styledRow([
      { text: " " },
      ...(icon ? [{ text: `${icon} `, style: { fg: tone } }] : []),
      { text: group.label, style: { bold: true } },
      { text: `  ${group.cards.length}`, style: { fg: DIM } },
    ]),
    accent: tone === DIM ? RULE : tone,
    cards: group.cards.map((card) => {
      const { primary, second } = cardLines(card, input);
      return { key: card.key, lines: [primary, second], draggable: true };
    }),
  };
}

/** The Board lens: the board's columns, side by side, in the board widget
 *  — the host moves the selection, scrolls each column and drags cards
 *  between them. */
export function boardSpec(groups: readonly Group[], input: ViewInput): WidgetSpec {
  const columns = groups.slice(0, MAX_COLUMNS).map((g, i) => boardColumn(g, input.board.columns[i], input));
  const chosen = input.selected.get(BOARD_KEY);
  return board({
    key: BOARD_KEY,
    columns,
    ...(chosen ? { selected: chosen } : {}),
  });
}

export function hints(
  lens: LensId,
  input: Pick<ViewInput, "lenses" | "canAdd" | "focused" | "cards" | "keys" | "t">,
): HintEntry[] {
  const t = input.t;
  const card = input.focused ?? null;
  const any = input.cards.length > 0;
  // Each with how much it is worth keeping on a narrow screen — the bar
  // drops the least first: what a key does to this card goes last, and
  // Esc never.
  const all: HintEntry[] = [];
  const add = (keys: string, label: string, priority?: number) =>
    all.push(priority === undefined ? { keys, label } : { keys, label, priority });
  if (any) add("Enter", t("hint.open"), 9);
  // A command's key, as the editor names it; a command with none is not
  // hinted.
  const key = (command: string, label: string, priority?: number) => {
    const k = keyOf(input, command);
    if (k) add(k, label, priority);
  };
  if (input.canAdd) key(TOOL_COMMANDS.add, t("hint.add"), 8);
  if (card?.deletable) key("workboard_delete_card", t("hint.delete"), 6);
  if (card?.pinned) key("workboard_unpin", t("hint.unpin"), 6);
  if (input.lenses.length > 1) {
    key("workboard_select_next_waiting", t("hint.next_waiting"), 3);
    // Each tab says its own key; Tab steps through them.
    add("Tab", t("hint.lens"), 5);
  }
  // "drag" is a word, not a key: it is translated, the keys are not.
  if (lens === "board" && any) add(`${t("hint.drag")}/Shift+←↑↓→`, t("hint.move"), 4);
  if (lens !== "board" && any) add("←/→", t("hint.fold"), 2);
  if (lens === "folders") add(t("hint.drag"), t("hint.file"), 2);
  // Pairs share an entry, as one key's two halves: the bar is narrow.
  const pair = (a: string, b: string, label: string, priority: number) => {
    const ks = [keyOf(input, a), keyOf(input, b)].filter((k) => k !== "");
    if (ks.length > 0) add(ks.join("/"), label, priority);
  };
  pair(TOOL_COMMANDS.columns, TOOL_COMMANDS.board, t("hint.columns_board"), 5);
  pair("workboard_prev_board", "workboard_next_board", t("hint.boards"), 4);
  add("Esc", t("hint.close"));
  return all;
}

/** The confirmation dialog's keys, while one is up over the board. */
export function askingHints(t: Translate): HintEntry[] {
  return [
    { keys: "Tab/←→", label: t("hint.choose") },
    { keys: "Enter", label: t("hint.confirm") },
    { keys: "Esc", label: t("hint.cancel") },
  ];
}

/** The whole panel. */
export function panelSpec(input: ViewInput): WidgetSpec {
  const icons = iconsFor(input);
  const noticeStyle = input.noticeIsInfo ? { fg: ACCENT } : { fg: ALARM, bold: true };
  const notice = input.notice ? [row(spacer(1), label(input.notice, { style: noticeStyle }))] : [];
  if (input.page) {
    return col(
      headerSpec(input, icons),
      divider({ style: { fg: RULE } }),
      pageSpec(input.page, input.t),
      ...notice,
      divider({ style: { fg: RULE } }),
      hintBar(input.asking ? askingHints(input.t) : pageHints(input.page, input.t)),
    );
  }
  const groups = groupsFor(input.lens, input.cards, input.board, input.filing, input.t);
  // The Board always shows its columns — they are where a first card goes.
  // A list lens with nothing to list says so.
  const empty = input.lens !== "board" && groups.every((g) => g.cards.length === 0);
  const body = empty
    ? row(spacer(1), label(input.t("empty"), { style: { fg: DIM } }))
    : input.lens === "board"
    ? boardSpec(groups, input)
    : listSpec(input.lens, groups, input);
  // The trees fill the panel's height themselves; only the empty message
  // needs a spacer to keep the hints at the bottom.
  const filler = empty ? [flexSpacer()] : [];
  return col(
    headerSpec(input, icons),
    divider({ style: { fg: RULE } }),
    body,
    ...filler,
    ...notice,
    divider({ style: { fg: RULE } }),
    hintBar(input.asking ? askingHints(input.t) : hints(input.lens, input)),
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

/** Every list lens's card tree key. */
export const CARD_TREE_KEYS: readonly string[] = LENSES.map((l) => listKey(l.id));
