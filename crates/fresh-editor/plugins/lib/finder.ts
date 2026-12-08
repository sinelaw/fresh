/// <reference path="./fresh.d.ts" />

/**
 * Unified Finder Abstraction for Fresh Editor Plugins
 *
 * Provides a single API for "find something and navigate to it" workflows.
 * Inspired by VSCode's QuickPick API and Neovim's Telescope.nvim.
 *
 * Key features:
 * - Prompt mode for interactive search (Live Grep, Git Grep, Git Find File)
 * - Panel mode for displaying results (Find References)
 * - Live panel mode for reactive data (Diagnostics)
 * - Built-in fuzzy filtering
 * - Preview-tab browsing of results (the real file, not a snippet)
 * - Automatic debouncing and process cancellation
 *
 * @example
 * ```typescript
 * const finder = new Finder(editor, {
 *   id: "live-grep",
 *   format: (match) => ({
 *     label: `${match.file}:${match.line}`,
 *     description: match.content.trim(),
 *     location: { file: match.file, line: match.line, column: match.column },
 *   }),
 *   preview: true,
 * });
 *
 * finder.prompt({
 *   title: "Search:",
 *   source: { mode: "search", search: runRipgrep, debounceMs: 150 },
 * });
 * ```
 */

import type { Location, RGB } from "./types.ts";
import { byteLength } from "./text.ts";

// ============================================================================
// Core Types
// ============================================================================

/**
 * How a result should be displayed
 */
export interface DisplayEntry {
  /**
   * What this result is, unique among the results: a path, a match's
   * `file:line:column`, a package's name. **Required** — the list keys its
   * rows by it, so a re-rank or an insertion moves the other rows rather
   * than rewriting them, and the selection stays on its result. Not the
   * label: two results may read the same and still be different things.
   */
  id: string;
  /** Primary text (e.g., "src/main.rs:42") */
  label: string;
  /** Secondary text (e.g., code snippet) */
  description?: string;
  /**
   * Styled rendering of the secondary text. When present, these spans are
   * rendered instead of the plain `description` string — e.g. a code-line
   * snippet with the matching word highlighted.
   */
  descriptionSpans?: StyledText[];
  /** Location for preview and navigation */
  location?: Location;
  /** Severity for visual styling */
  severity?: "error" | "warning" | "info" | "hint";
  /**
   * A group's header row rather than a result (Live Grep's "All
   * workspaces" groups). Still selectable — what Enter does on it is the
   * finder's `onSelect` to say — but a fresh result list starts its
   * selection on the first row that is not one.
   */
  heading?: boolean;
  /** False when the file at `location` is not worth previewing — it would
   *  not show what the entry is (the entry is opened all the same). */
  preview?: boolean;
  /** Custom metadata */
  metadata?: unknown;
}

/**
 * Told when a search is no longer wanted — a newer query superseded it, or
 * the prompt closed — so a source can kill the processes it spawned.
 */
export interface SearchCancellation {
  readonly cancelled: boolean;
  /** Run `kill` when the search is cancelled (at once, if it already is). */
  onCancel(kill: () => unknown): void;
}

class Cancellation implements SearchCancellation {
  cancelled = false;
  private kills: Array<() => unknown> = [];

  onCancel(kill: () => unknown): void {
    if (this.cancelled) void kill();
    else this.kills.push(kill);
  }

  /** Cancel, settling once every kill has. */
  cancel(): Promise<unknown> {
    this.cancelled = true;
    const kills = this.kills;
    this.kills = [];
    return Promise.all(kills.map((kill) => kill()));
  }
}

/**
 * Data source for search mode (external command per query)
 */
export interface SearchSource<T> {
  mode: "search";
  /** Function that returns a ProcessHandle or Promise of results. A
   *  ProcessHandle is killed when the search is cancelled; a source that
   *  returns a Promise kills what it spawned through `cancellation`. */
  search: (query: string, cancellation: SearchCancellation) => ProcessHandle<SpawnResult> | Promise<T[]>;
  /** Debounce delay in ms (default: 150) */
  debounceMs?: number;
  /** Minimum query length to trigger search (default: 2) */
  minQueryLength?: number;
}

/**
 * Data source for filter mode (load once, filter client-side)
 */
export interface FilterSource<T> {
  mode: "filter";
  /** Function to load all items */
  load: () => Promise<T[]>;
  /** Optional custom filter function (default: fuzzy match on formatted label) */
  filter?: (items: T[], query: string) => T[];
}

/**
 * Preview configuration
 */
export interface PreviewConfig {
  enabled: boolean;
  /**
   * @deprecated Ignored. A preview is the real file opened as the
   * editor's preview tab, not a slice of it, so there is no context
   * window to size — the user can scroll the whole file.
   */
  contextLines?: number;
}

/**
 * Main Finder configuration
 */
export interface FinderConfig<T> {
  /** Unique identifier (used for prompt_type, panel IDs) */
  id: string;

  /** Transform raw result to display format */
  format: (item: T, index: number) => DisplayEntry;

  /**
   * Preview results as the selection moves (default: auto-enabled when
   * entries carry a location).
   *
   * The result's file is opened in the split the browse is driven from,
   * as the editor's single *preview* tab — the File Explorer's
   * single-click behaviour. Previews replace each other instead of
   * accumulating, and the tab becomes permanent when the user commits to
   * it. Set `false` for finders whose entries are not worth opening as
   * you pass them (a file picker), or that draw their own preview (Live
   * Grep's floating overlay).
   */
  preview?: boolean | PreviewConfig;

  /** Maximum results to display (default: 100) */
  maxResults?: number;

  /** Custom selection handler (default: open file at location) */
  onSelect?: (item: T, entry: DisplayEntry) => void;

  /** Custom selection changed handler  */
  onSelectionChanged?: (item: T, entry: DisplayEntry) => void;

  /** Panel-specific: group results by file */
  groupBy?: "file" | "severity" | "none";

  /** Panel-specific: sync cursor with editor */
  syncWithEditor?: boolean;

  /** Panel-specific: navigate source split when cursor moves (preview without focus change) */
  navigateOnCursorMove?: boolean;

  /**
   * Panel-specific: whether selecting an entry (Enter) closes the
   * panel. Defaults to `true` — the panel dismisses as it jumps, which
   * suits one-shot lists like Find References. Set `false` to keep the
   * panel docked so the user can step through entries (Vim quickfix /
   * VS Code results list). Only consulted by the default selection
   * handler — a custom `onSelect` owns close behaviour itself.
   *
   * Note: leaving the panel open while `navigateOnCursorMove` is also
   * on re-introduces the focus race the close was guarding against
   * (a `focusSplit` queued after the jump can re-grab the panel), so
   * the two shouldn't be combined without care.
   */
  closeOnSelect?: boolean;

  /** Called when the panel or prompt is closed (e.g. via Escape) */
  onClose?: () => void;

  /**
   * Panel-specific: extra key bindings active while the panel buffer
   * is focused, as `[key, command]` pairs (e.g. `["q", "my_close"]`).
   * `command` is dispatched as a plugin action, so it should name a
   * handler registered via `registerHandler`. These augment the
   * built-in `Return` (select) and `Escape` (close) bindings.
   *
   * Without this, keys a plugin advertises in its panel UI (e.g.
   * "q: close") fall through to the read-only text layer and trip
   * "Editing disabled in this buffer" (issue #2125).
   */
  panelKeys?: Array<[string, string]>;

  /**
   * When true, panels created by this Finder are routed into the
   * shared Utility Dock (issue #1796 / Section 2 of
   * `docs/internal/tui-editor-layout-design.md`). The first
   * dock-aware utility creates the dock leaf; subsequent ones swap
   * the dock's active buffer instead of spawning new splits.
   *
   * Defaults to `false` so panels with bespoke layouts (e.g.
   * `theme_editor`'s buffer groups, `pkg`'s side-by-side panes)
   * keep their independent split. Plugins that present a generic
   * "list of locations" UX (Diagnostics, Find References, Live
   * Grep Quickfix) should opt in.
   */
  useUtilityDock?: boolean;
}

/**
 * Options for prompt-based display
 */
export interface PromptOptions<T> {
  title: string;
  source: SearchSource<T> | FilterSource<T>;
  /** Initial query value */
  initialQuery?: string;
  /** Initial selected index in suggestion list (default: 0) */
  initialSelectedIndex?: number;
  /**
   * Render the prompt as a centred floating overlay with an
   * embedded preview pane (issue #1796). When true, the editor
   * draws the input + results + preview inside one floating frame
   * over the editor area; the underlying split tree is not
   * mutated. Defaults to false.
   */
  floatingOverlay?: boolean;
}

/**
 * Options for panel-based display (static data)
 */
export interface PanelOptions<T> {
  title: string;
  items: T[];
  /** Split ratio (default: 0.3) */
  ratio?: number;
}

/**
 * Provider interface for live panel data
 */
export interface FinderProvider<T> {
  /** Get current items */
  getItems(): T[];
  /** Subscribe to changes, returns unsubscribe function */
  subscribe(callback: () => void): () => void;
}

/**
 * Options for live panel display (provider-based)
 */
export interface LivePanelOptions<T> {
  title: string;
  provider: FinderProvider<T>;
  /** Split ratio (default: 0.3) */
  ratio?: number;
}

// ============================================================================
// Colors
// ============================================================================

const colors = {
  selected: [80, 80, 120] as RGB,
  location: [150, 255, 150] as RGB,
  help: [150, 150, 150] as RGB,
  title: [200, 200, 255] as RGB,
  error: [255, 100, 100] as RGB,
  warning: [255, 200, 100] as RGB,
  info: [100, 200, 255] as RGB,
  hint: [150, 150, 150] as RGB,
  fileHeader: [180, 180, 255] as RGB,
  match: [255, 255, 150] as RGB,
  context: [180, 180, 180] as RGB,
  header: [200, 200, 255] as RGB,
  separator: [100, 100, 100] as RGB,
};

// ============================================================================
// Fuzzy Filter
// ============================================================================

/**
 * Score a fuzzy match (higher is better, -1 means no match)
 */
function fuzzyScore(str: string, pattern: string): number {
  if (pattern === "") return 0;

  str = str.toLowerCase();
  pattern = pattern.toLowerCase();

  let score = 0;
  let strIdx = 0;
  let patIdx = 0;
  let consecutiveMatches = 0;
  let lastMatchIdx = -1;

  while (strIdx < str.length && patIdx < pattern.length) {
    if (str[strIdx] === pattern[patIdx]) {
      // Bonus for consecutive matches
      if (lastMatchIdx === strIdx - 1) {
        consecutiveMatches++;
        score += consecutiveMatches * 10;
      } else {
        consecutiveMatches = 1;
        score += 1;
      }

      // Bonus for matching at start of path segments
      if (
        strIdx === 0 ||
        str[strIdx - 1] === "/" ||
        str[strIdx - 1] === "_" ||
        str[strIdx - 1] === "-"
      ) {
        score += 15;
      }

      // Bonus for matching filename (after last /)
      const lastSlash = str.lastIndexOf("/");
      if (strIdx > lastSlash) {
        score += 5;
      }

      lastMatchIdx = strIdx;
      patIdx++;
    }
    strIdx++;
  }

  // Penalty for longer paths
  score -= str.length * 0.1;

  return patIdx >= pattern.length ? score : -1;
}

/**
 * Default fuzzy filter implementation
 */
export function defaultFuzzyFilter<T>(
  items: T[],
  query: string,
  format: (item: T, index: number) => DisplayEntry,
  maxResults: number = 100
): T[] {
  if (query === "" || query.trim() === "") {
    return items.slice(0, maxResults);
  }

  const scored: Array<{ item: T; score: number }> = [];

  for (let i = 0; i < items.length; i++) {
    const entry = format(items[i], i);
    const score = fuzzyScore(entry.label, query);
    if (score > 0) {
      scored.push({ item: items[i], score });
    }

    // Stop early if we have enough high-quality matches
    if (scored.length >= 500) {
      break;
    }
  }

  // Sort by score descending
  scored.sort((a, b) => b.score - a.score);

  return scored.slice(0, maxResults).map((s) => s.item);
}

// ============================================================================
// Parse Utilities
// ============================================================================

/**
 * Parse a grep-style output line.
 *
 * Accepts both `file:line:column:content` (ripgrep, ag, git-grep with
 * `--column`, GNU grep with `--column`) and `file:line:content`
 * (POSIX grep, BSD grep, plenty of custom wrappers that omit the
 * column). When the column is missing it defaults to 1. A tool known to
 * print no column passes `withColumn: false`, so content that starts with
 * digits and a colon (`42: x`) isn't read as one.
 *
 * The file may be a Windows path (`C:\src\a.rs`): its drive's colon is
 * not a separator.
 *
 * Returns null only if the line lacks even a `file:line:` prefix —
 * pure header lines (ripgrep without `--no-heading`, blank lines)
 * are filtered upstream by the caller's `if (!line.trim()) continue`.
 */
const GREP_FOUR_FIELDS = /^((?:[A-Za-z]:[\\/])?[^:]+):(\d+):(\d+):(.*)$/;
const GREP_THREE_FIELDS = /^((?:[A-Za-z]:[\\/])?[^:]+):(\d+):(.*)$/;

export function parseGrepLine(line: string, withColumn: boolean = true): {
  file: string;
  line: number;
  column: number;
  content: string;
} | null {
  // Try the four-field shape first so a content payload that
  // happens to start with digits (e.g. `42 = solve(...)`) doesn't
  // get mistaken for a column number under the three-field path.
  const four = withColumn ? line.match(GREP_FOUR_FIELDS) : null;
  if (four) {
    return {
      file: four[1],
      line: parseInt(four[2], 10),
      column: parseInt(four[3], 10),
      content: four[4],
    };
  }
  const three = line.match(GREP_THREE_FIELDS);
  if (three) {
    return {
      file: three[1],
      line: parseInt(three[2], 10),
      column: 1,
      content: three[3],
    };
  }
  return null;
}

/**
 * Parse ripgrep/grep output into results array
 */
export function parseGrepOutput(
  stdout: string,
  maxResults: number = 100,
  debug?: (msg: string) => void,
  withColumn: boolean = true,
): Array<{ file: string; line: number; column: number; content: string }> {
  const results: Array<{
    file: string;
    line: number;
    column: number;
    content: string;
  }> = [];

  for (const line of stdout.split(/\r?\n/)) {
    if (!line) continue;
    const match = parseGrepLine(line, withColumn);
    if (match) {
      results.push(match);
      if (results.length >= maxResults) {
        break;
      }
    } else if (debug) {
      debug(`[parseGrepOutput] failed to parse line: ${line}`);
    }
  }

  return results;
}

// ============================================================================
// Internal State Types
// ============================================================================

interface PromptState<T> {
  results: T[];
  entries: DisplayEntry[];
  lastQuery: string;
  /** The prompt's input as last typed: a filter source's items, when they
   *  load after typing began, are filtered by it. */
  input: string;
  searchVersion: number;
  currentSearch: Cancellation | null;
  pendingKill: Promise<unknown> | null;
  originalSplitId: number | null;
}

interface PreviewState {
  /** Whether we have previewed anything during this browse — i.e. whether
   *  there is a preview tab of ours for a cancel to drop. */
  active: boolean;
  /** Debounce timer id for the pending preview, if any. */
  pending: number | null;
  /** The location the pending timer will preview. */
  next: { file: string; line: number; column: number } | null;
}

interface PanelState<T> {
  bufferId: number | null;
  splitId: number | null;
  sourceSplitId: number | null;
  items: T[];
  entries: DisplayEntry[];
  cursorLine: number;
  cachedContent: string;
  lineToItemIndex: Map<number, number>;
  unsubscribe: (() => void) | null;
}

// ============================================================================
// Finder Class
// ============================================================================

/**
 * Unified Finder for "find something and navigate to it" workflows
 */
export class Finder<T> {
  private config: FinderConfig<T>;
  private editor: EditorAPI;

  // Prompt mode state
  private promptState: PromptState<T> = {
    results: [],
    entries: [],
    lastQuery: "",
    input: "",
    searchVersion: 0,
    currentSearch: null,
    pendingKill: null,
    originalSplitId: null,
  };
  private initialSelectedIndex: number | undefined;

  // Preview state (shared between prompt and panel modes)
  private previewState: PreviewState = {
    active: false,
    pending: null,
    next: null,
  };

  // Panel mode state
  private panelState: PanelState<T> = {
    bufferId: null,
    splitId: null,
    sourceSplitId: null,
    items: [],
    entries: [],
    cursorLine: 1,
    cachedContent: "",
    lineToItemIndex: new Map(),
    unsubscribe: null,
  };

  /** Rolling parser-stream id for the panel's per-row syntax regions. */
  private regionStreamCounter = 0;

  // Mode flags
  private isPromptMode = false;
  private isPanelMode = false;
  /** True when the active prompt is a centred floating overlay. Search
   *  status then goes to the overlay's own footer (visible inside the frame)
   *  rather than the editor status bar (off at the bottom, easy to miss). */
  private isOverlay = false;

  /** Present a search-status message where the user is actually looking: on
   *  the overlay's input row (right-aligned by the match count) for a
   *  floating overlay, else the editor status bar. */
  private setSearchStatus(message: string): void {
    if (this.isOverlay) {
      this.editor.setPromptStatus(message);
    } else {
      this.editor.setStatus(message);
    }
  }

  /** Report a successful search with `count` matches. In overlay mode the
   *  "N / total" count on the input row already conveys this, so the status
   *  is cleared to avoid duplicating it; the status bar (non-overlay) still
   *  shows "Found N matches". */
  private reportFound(count: number): void {
    if (this.isOverlay) {
      this.editor.setPromptStatus("");
    } else {
      this.editor.setStatus(`Found ${count} matches`);
    }
  }

  // Handler names (for cleanup)
  private handlerPrefix: string;
  private modeName: string;

  // Current source (for prompt mode)
  private currentSource: SearchSource<T> | FilterSource<T> | null = null;
  private allItems: T[] = []; // For filter mode

  constructor(editor: EditorAPI, config: FinderConfig<T>) {
    this.editor = editor;
    this.config = {
      maxResults: 100,
      groupBy: "none",
      syncWithEditor: false,
      navigateOnCursorMove: false,
      ...config,
    };

    this.handlerPrefix = `_finder_${config.id}`;
    this.modeName = `${config.id}-results`;

    // Register handlers
    this.registerPromptHandlers();
    this.registerPanelHandlers();
  }

  // ==========================================================================
  // Public API
  // ==========================================================================

  /**
   * Check if the finder is currently open
   */
  get isOpen(): boolean {
    return this.isPromptMode || this.isPanelMode;
  }

  /**
   * Start interactive prompt mode
   */
  prompt(options: PromptOptions<T>): void {
    this.isPromptMode = true;
    this.isPanelMode = false;
    this.currentSource = options.source;
    this.initialSelectedIndex = options.initialSelectedIndex;

    // Reset state
    this.promptState = {
      results: [],
      entries: [],
      lastQuery: "",
      input: options.initialQuery ?? "",
      searchVersion: 0,
      currentSearch: null,
      pendingKill: null,
      originalSplitId: this.editor.getActiveSplitId(),
    };

    // For filter mode, load items upfront
    if (options.source.mode === "filter") {
      this.loadFilterItems(options.source);
    }

    // Start the prompt
    const overlay = options.floatingOverlay === true;
    this.isOverlay = overlay;
    if (options.initialQuery) {
      this.editor.startPromptWithInitial(
        options.title,
        this.config.id,
        options.initialQuery,
        overlay
      );
    } else {
      this.editor.debug(`[Finder] calling startPrompt with title="${options.title}", id="${this.config.id}", overlay=${overlay}`);
      const result = this.editor.startPrompt(options.title, this.config.id, overlay);
      this.editor.debug(`[Finder] startPrompt returned: ${result}`);
    }
    this.setSearchStatus("Type to search…");
  }

  /**
   * Re-run the current search against `lastQuery`, bypassing the
   * "skip-if-same-query" dedup. Useful when the *backend* has
   * changed (e.g. user cycled Live Grep providers) and the same
   * query needs to produce different results.
   *
   * No-op for filter-mode sources (results are already correct
   * client-side) and when no prompt is open.
   */
  async refresh(): Promise<void> {
    if (!this.isPromptMode || !this.currentSource) return;
    if (this.currentSource.mode !== "search") return;
    const query = this.promptState.lastQuery;
    // Reset dedup so runSearch doesn't short-circuit on the
    // unchanged query.
    this.promptState.lastQuery = "";
    if (query.length === 0) return;
    // The backend (or scope set) changed, so the on-screen results are now
    // stale. Clear them and show progress immediately rather than leaving the
    // previous output up while the (possibly slow) new search runs.
    this.updatePromptResults([]);
    this.setSearchStatus("Searching…");
    await this.runSearch(query, this.currentSource);
  }

  /**
   * Show static results in panel
   */
  async panel(options: PanelOptions<T>): Promise<void> {
    this.isPromptMode = false;
    this.isPanelMode = true;

    // Save source context
    this.panelState.sourceSplitId = this.editor.getActiveSplitId();
    [this.panelState.items, this.panelState.entries] = this.formatUnique(options.items);

    await this.showPanel(options.title, options.ratio ?? 0.3);
  }

  /**
   * Show live-updating results in panel
   */
  async livePanel(options: LivePanelOptions<T>): Promise<void> {
    this.isPromptMode = false;
    this.isPanelMode = true;

    // Save source context
    this.panelState.sourceSplitId = this.editor.getActiveSplitId();

    // Initial load
    [this.panelState.items, this.panelState.entries] = this.formatUnique(
      options.provider.getItems(),
    );

    // Subscribe to updates
    this.panelState.unsubscribe = options.provider.subscribe(() => {
      if (this.isPanelMode && this.panelState.bufferId !== null) {
        [this.panelState.items, this.panelState.entries] = this.formatUnique(
          options.provider.getItems(),
        );
        this.refreshPanel(options.title);
      }
    });

    await this.showPanel(options.title, options.ratio ?? 0.3);
  }

  /**
   * Close the finder (prompt or panel)
   */
  close(): void {
    if (this.isPromptMode) {
      this.closePrompt();
    }
    if (this.isPanelMode) {
      this.closePanel();
    }
  }

  /**
   * Update panel title (for live panels)
   */
  updateTitle(title: string): void {
    if (this.isPanelMode && this.panelState.bufferId !== null) {
      this.refreshPanel(title);
    }
  }

  // ==========================================================================
  // Prompt Mode Implementation
  // ==========================================================================

  private registerPromptHandlers(): void {
    const self = this;
    const id = this.config.id;

    // The debounced preview's timer handler. Timers are host-driven and
    // named, so this lives beside the other handlers rather than as a
    // closure the timer captures.
    (globalThis as Record<string, unknown>)[
      `${this.handlerPrefix}_preview_tick`
    ] = function (): void {
      self.previewTick();
    };

    // Handle prompt input changes
    (globalThis as Record<string, unknown>)[`${this.handlerPrefix}_changed`] =
      function (args: { prompt_type: string; input: string }): boolean {
        if (args.prompt_type !== id) {
          return true;
        }
        self.onPromptChanged(args.input);
        return true;
      };

    // Handle selection changes
    (globalThis as Record<string, unknown>)[
      `${this.handlerPrefix}_selection`
    ] = function (args: {
      prompt_type: string;
      selected_index: number;
    }): boolean {
      if (args.prompt_type !== id) {
        return true;
      }
      self.onPromptSelectionChanged(args.selected_index);
      return true;
    };

    // Handle prompt confirmation
    (globalThis as Record<string, unknown>)[`${this.handlerPrefix}_confirmed`] =
      function (args: {
        prompt_type: string;
        selected_index: number | null;
        input: string;
      }): boolean {
        if (args.prompt_type !== id) {
          return true;
        }
        self.onPromptConfirmed(args.selected_index);
        return true;
      };

    // Handle prompt cancellation
    (globalThis as Record<string, unknown>)[`${this.handlerPrefix}_cancelled`] =
      function (args: { prompt_type: string }): boolean {
        if (args.prompt_type !== id) {
          return true;
        }
        self.onPromptCancelled();
        return true;
      };

    // Register event handlers
    this.editor.on("prompt_changed", `${this.handlerPrefix}_changed`);
    this.editor.on("prompt_selection_changed", `${this.handlerPrefix}_selection`);
    this.editor.on("prompt_confirmed", `${this.handlerPrefix}_confirmed`);
    this.editor.on("prompt_cancelled", `${this.handlerPrefix}_cancelled`);
  }

  private async loadFilterItems(source: FilterSource<T>): Promise<void> {
    try {
      this.allItems = await source.load();
      // Show the suggestions for what is typed (nothing, unless the user
      // typed while the items loaded).
      const filtered = this.filterItems(this.promptState.input, source);
      this.updatePromptResults(filtered);
      this.editor.setStatus(`${this.allItems.length} items available`);
    } catch (e) {
      this.editor.debug(`[Finder] Failed to load items: ${e}`);
      this.editor.setStatus(`Failed to load items: ${e}`);
    }
  }

  private filterItems(query: string, source: FilterSource<T>): T[] {
    if (source.filter) {
      return source.filter(this.allItems, query);
    }
    return defaultFuzzyFilter(
      this.allItems,
      query,
      this.config.format,
      this.config.maxResults
    );
  }

  private async onPromptChanged(input: string): Promise<void> {
    if (!this.currentSource) return;
    this.promptState.input = input;

    if (this.currentSource.mode === "filter") {
      // Filter mode: filter client-side
      const filtered = this.filterItems(input, this.currentSource);
      // Skip duplicate from loadFilterItems (which already sent initial empty-query results)
      if (input === "" && this.promptState.results.length > 0) {
        return;
      }
      this.updatePromptResults(filtered);

      if (filtered.length > 0) {
        this.reportFound(filtered.length);
      } else {
        this.setSearchStatus("No matches");
      }
    } else {
      // Search mode: run external search
      await this.runSearch(input, this.currentSource);
    }
  }

  private async runSearch(
    query: string,
    source: SearchSource<T>
  ): Promise<void> {
    const debounceMs = source.debounceMs ?? 150;
    const minQueryLength = source.minQueryLength ?? 2;
    const thisVersion = ++this.promptState.searchVersion;

    // Kill any existing search
    if (this.promptState.currentSearch) {
      this.promptState.pendingKill = this.promptState.currentSearch.cancel();
      this.promptState.currentSearch = null;
    }

    // Check minimum query length
    if (!query || query.trim().length < minQueryLength) {
      if (this.promptState.pendingKill) {
        await this.promptState.pendingKill;
        this.promptState.pendingKill = null;
      }
      this.editor.setPromptSuggestions([]);
      this.promptState.results = [];
      this.setSearchStatus("");
      return;
    }

    // Debounce
    await this.editor.delay(debounceMs);

    // Wait for pending kill
    if (this.promptState.pendingKill) {
      await this.promptState.pendingKill;
      this.promptState.pendingKill = null;
    }

    // Check if superseded
    if (this.promptState.searchVersion !== thisVersion) {
      return;
    }

    // Skip duplicate queries
    if (query === this.promptState.lastQuery) {
      return;
    }
    this.promptState.lastQuery = query;

    // A search is now actually starting (every query change that gets here —
    // typing, deleting, provider/scope refresh). Show pending status so the
    // user sees the re-scan in progress rather than a stale result count.
    this.setSearchStatus("Searching…");

    const cancellation = new Cancellation();
    this.promptState.currentSearch = cancellation;
    const finished = () => {
      if (this.promptState.currentSearch === cancellation) {
        this.promptState.currentSearch = null;
      }
    };
    try {
      const searchResult = source.search(query, cancellation);

      // Check if it's a ProcessHandle or a Promise
      if ("kill" in searchResult) {
        // ProcessHandle
        cancellation.onCancel(() => searchResult.kill());
        const result = await searchResult;
        finished();

        // Check if cancelled
        if (this.promptState.searchVersion !== thisVersion) {
          return;
        }

        if (result.exit_code === 0) {
          // Parse as grep output by default
          const parsed = parseGrepOutput(
            result.stdout,
            this.config.maxResults,
            (msg) => this.editor.debug(msg)
          ) as unknown as T[];
          this.updatePromptResults(parsed);

          if (parsed.length > 0) {
            this.reportFound(parsed.length);
            // Show preview of first result
            if (this.shouldShowPreview()) {
              this.updatePreview(this.promptState.entries[0]);
            }
          } else {
            this.setSearchStatus("No matches");
          }
        } else if (result.exit_code === 1) {
          // No matches
          this.updatePromptResults([]);
          this.setSearchStatus("No matches");
        } else if (result.exit_code !== -1) {
          // Error (ignore -1 which means killed)
          this.setSearchStatus(`Search error: ${result.stderr}`);
        }
      } else {
        // Promise<T[]>
        const results = await searchResult;
        finished();

        // Check if cancelled
        if (this.promptState.searchVersion !== thisVersion) {
          return;
        }

        this.updatePromptResults(results);

        if (results.length > 0) {
          this.reportFound(results.length);
          if (this.shouldShowPreview()) {
            this.updatePreview(this.promptState.entries[0]);
          }
        } else {
          this.setSearchStatus("No matches");
        }
      }
    } catch (e) {
      finished();
      // A search that was cancelled (its process killed) or superseded
      // failing is expected, not news: the newer search's results replace it.
      if (cancellation.cancelled || this.promptState.searchVersion !== thisVersion) {
        return;
      }
      const errorMsg = String(e);
      // "killed" / "not found" come from the cancellation path (a
      // newer search aborted this one). Suppress those entirely —
      // the user didn't ask for them.
      if (errorMsg.includes("killed") || errorMsg.includes("not found")) {
        return;
      }
      // Render the error inside the overlay's result list itself.
      // The status bar is shared and clobbered by other code paths,
      // so it's not a reliable place to surface a feature-scoped
      // error — the overlay is where the user is looking.
      this.promptState.results = [];
      this.promptState.entries = [];
      const display = errorMsg.replace(/^Error:\s*/, "");
      this.editor.setPromptSuggestions([
        {
          id: "status:error",
          text: `⚠ ${display}`,
          value: "",
          disabled: true,
        },
      ]);
    }
  }

  /**
   * Format `items`, keeping one of any that share an id.
   *
   * **An id names one item**, and the host keys every row by it: two rows
   * with one id are refused. A source can repeat itself — a language
   * server returning a reference twice, a diagnostic published twice — and
   * the repeat is the same item, so it is shown once. Items and entries
   * stay parallel: a row's index is how its item is found.
   */
  private formatUnique(items: T[]): [T[], DisplayEntry[]] {
    const seen = new Set<string>();
    const keptItems: T[] = [];
    const entries: DisplayEntry[] = [];
    items.forEach((item, i) => {
      const entry = this.config.format(item, i);
      if (seen.has(entry.id)) return;
      seen.add(entry.id);
      keptItems.push(item);
      entries.push(entry);
    });
    return [keptItems, entries];
  }

  private updatePromptResults(results: T[]): void {
    [this.promptState.results, this.promptState.entries] = this.formatUnique(results);

    const suggestions: PromptSuggestion[] = this.promptState.entries.map(
      (entry, i) => ({
        id: entry.id,
        text: entry.label,
        description: entry.description,
        description_spans: entry.descriptionSpans,
        // The preview pane uses `value` as the authoritative
        // `path:line:col` for the result. We must not rely on parsing the
        // user-facing label, which may carry source badges (e.g. "[term]")
        // that make the label unparseable as a path.
        value: entry.location && entry.preview !== false
          ? `${entry.location.file}:${entry.location.line}:${
            entry.location.column ?? 1
          }`
          : `${i}`,
        disabled: false,
      })
    );

    // A list that opens on a header starts on its first result instead.
    const firstResult = this.promptState.entries[0]?.heading
      ? this.promptState.entries.findIndex((e) => !e.heading)
      : -1;
    this.editor.setPromptSuggestions(
      suggestions,
      this.initialSelectedIndex ?? (firstResult >= 0 ? firstResult : undefined),
    );
    if (results.length > 0) {
      this.initialSelectedIndex = undefined;
    }
  }

  private async onPromptSelectionChanged(selectedIndex: number): Promise<void> {
    const item = this.promptState.results[selectedIndex];
    const entry = this.promptState.entries[selectedIndex];

    if (this.config.onSelectionChanged) {
      this.config.onSelectionChanged(item, entry);
    }

    if (entry && this.shouldShowPreview()) {
      this.updatePreview(entry);
    }
  }

  private onPromptConfirmed(selectedIndex: number | null): void {
    // Kill any running search
    if (this.promptState.currentSearch) {
      void this.promptState.currentSearch.cancel();
      this.promptState.currentSearch = null;
    }

    // The browse ends in a choice: the open below promotes the preview
    // tab the user is looking at rather than opening a second buffer, so
    // there is nothing to dismiss — only our own claim to drop.
    this.commitPreview();

    // Handle selection
    if (
      selectedIndex !== null &&
      this.promptState.results[selectedIndex] !== undefined
    ) {
      const item = this.promptState.results[selectedIndex];
      const entry = this.promptState.entries[selectedIndex];

      if (this.config.onSelect) {
        this.config.onSelect(item, entry);
      } else if (entry.location) {
        // Default: open file at location
        this.editor.openFile(
          entry.location.file,
          entry.location.line,
          entry.location.column
        );
        this.editor.setStatus(
          `Opened ${entry.location.file}:${entry.location.line}`
        );
      }
    } else {
      this.editor.setStatus("No selection");
    }

    // Clear state
    this.isPromptMode = false;
    this.promptState.results = [];
    this.promptState.entries = [];
    this.promptState.originalSplitId = null;
  }

  private onPromptCancelled(): void {
    // Kill any running search
    if (this.promptState.currentSearch) {
      void this.promptState.currentSearch.cancel();
      this.promptState.currentSearch = null;
    }

    // Close preview
    this.closePreview();

    // Clear state
    this.isPromptMode = false;
    this.promptState.results = [];
    this.promptState.entries = [];
    this.promptState.originalSplitId = null;
    this.editor.setStatus("Cancelled");

    // Notify caller that the prompt was closed
    if (this.config.onClose) {
      this.config.onClose();
    }
  }

  private closePrompt(): void {
    this.onPromptCancelled();
  }

  // ==========================================================================
  // Preview Implementation
  // ==========================================================================

  private shouldShowPreview(): boolean {
    if (this.config.preview === false) {
      return false;
    }
    if (this.config.preview === true) {
      return true;
    }
    if (typeof this.config.preview === "object") {
      return this.config.preview.enabled;
    }
    // Auto-detect: enable if any entry has a location
    return this.promptState.entries.some((e) => e.location);
  }

  /** How long the selection must sit still before its file is previewed.
   *  Every preview is a real buffer open — and, for a language server, a
   *  didOpen/didClose pair — so previewing on each keystroke of a search
   *  would walk a heavy server through dozens of them. A pause this short
   *  is invisible to arrow-key browsing and skips every intermediate
   *  result of fast typing. */
  private static readonly PREVIEW_DEBOUNCE_MS = 90;

  /** Show `entry`'s file in the split the browse started from, as the
   *  editor's single preview tab — what the File Explorer does on a single
   *  click. The host owns the hard parts: the previous preview is replaced
   *  rather than accumulated, a file the user already had open is switched
   *  to and never demoted, and the tab becomes permanent the moment they
   *  commit to it. Nothing is composed here, so the preview is the real
   *  file: syntax colours, gutter, folds, wrap, LSP decoration, and the
   *  rest of the file to scroll through. */
  private updatePreview(entry: DisplayEntry): void {
    if (!entry.location || entry.preview === false) return;
    const splitId = this.previewTargetSplit();
    if (splitId === null) return;

    this.previewState.next = {
      file: entry.location.file,
      line: entry.location.line,
      column: entry.location.column ?? 1,
    };

    if (this.previewState.pending !== null) return;
    this.previewState.pending = this.editor.setTimeout(
      Finder.PREVIEW_DEBOUNCE_MS,
      `${this.handlerPrefix}_preview_tick`
    );
  }

  /** The split a preview lands in: the one the browse is being driven
   *  from. In prompt mode that is the split that was active when the
   *  prompt opened (the prompt itself is chrome, not a split); in panel
   *  mode it is the panel's source split. */
  private previewTargetSplit(): number | null {
    if (this.isPanelMode) return this.panelState.sourceSplitId;
    return this.promptState.originalSplitId;
  }

  /** Fire the debounced preview — only the newest location, whatever
   *  arrived while the timer ran. */
  private previewTick(): void {
    this.previewState.pending = null;
    const next = this.previewState.next;
    const splitId = this.previewTargetSplit();
    if (!next || splitId === null) return;
    this.previewState.next = null;
    this.previewState.active = true;
    this.editor.previewFileInSplit(splitId, next.file, next.line, next.column);
  }

  /** End the browse without a choice: drop the preview tab so the split
   *  goes back to what it was showing. A preview the user edited is kept
   *  (promoted) by the host — their typing was the commitment. */
  private closePreview(): void {
    if (this.previewState.pending !== null) {
      this.editor.clearInterval(this.previewState.pending);
      this.previewState.pending = null;
    }
    this.previewState.next = null;
    if (this.previewState.active) {
      this.previewState.active = false;
      this.editor.dismissPreview();
    }
  }

  /** End the browse *with* a choice: the selected file is about to be
   *  opened for real, which promotes the preview tab showing it. Forget
   *  our claim on it without dismissing anything. */
  private commitPreview(): void {
    if (this.previewState.pending !== null) {
      this.editor.clearInterval(this.previewState.pending);
      this.previewState.pending = null;
    }
    this.previewState.next = null;
    this.previewState.active = false;
  }

  // ==========================================================================
  // Panel Mode Implementation
  // ==========================================================================

  private registerPanelHandlers(): void {
    const self = this;

    // Define panel mode. The built-in Return/Escape bindings are
    // augmented with any caller-supplied `panelKeys` so plugin-specific
    // shortcuts (e.g. Diagnostics' "q: close | a: toggle filter") resolve
    // to their handlers instead of falling through to the read-only text
    // layer (issue #2125).
    this.editor.defineMode(
      this.modeName,
      [
        ["Return", `${this.handlerPrefix}_panel_select`],
        ["Escape", `${this.handlerPrefix}_panel_close`],
        ...(this.config.panelKeys ?? []),
      ],
      true
    );

    // Select handler
    (globalThis as Record<string, unknown>)[
      `${this.handlerPrefix}_panel_select`
    ] = function (): void {
      self.onPanelSelect();
    };

    // Close handler
    (globalThis as Record<string, unknown>)[
      `${this.handlerPrefix}_panel_close`
    ] = function (): void {
      self.closePanel();
    };

    // Cursor movement handler
    (globalThis as Record<string, unknown>)[
      `${this.handlerPrefix}_panel_cursor`
    ] = function (data: {
      buffer_id: number;
      cursor_id: number;
      old_position: number;
      new_position: number;
      line: number;
    }): void {
      if (!self.isPanelMode || self.panelState.bufferId === null) return;
      if (data.buffer_id !== self.panelState.bufferId) return;

      self.panelState.cursorLine = data.line;
      self.applyPanelHighlighting();

      const itemIndex = self.panelState.lineToItemIndex.get(data.line);
      if (itemIndex !== undefined && itemIndex < self.panelState.items.length) {
        self.editor.setStatus(
          `Item ${itemIndex + 1}/${self.panelState.items.length}`
        );

        // Show the item's location in the source split as the cursor
        // moves. This is a browse, not an open: it goes through the
        // preview tab, so stepping down a list of twenty diagnostics
        // leaves one ephemeral tab rather than twenty permanent ones,
        // and it changes no focus — so the panel keeps the keys without
        // the `focusSplit` bounce that used to follow the open (and
        // that, being a split focus change, would have committed each
        // preview on the way past).
        if (self.config.navigateOnCursorMove) {
          const entry = self.panelState.entries[itemIndex];
          if (entry.location && self.panelState.sourceSplitId !== null) {
            self.updatePreview(entry);
          }
        }
      }
    };

    // Register cursor movement handler
    this.editor.on("cursor_moved", `${this.handlerPrefix}_panel_cursor`);

    // Sync with editor handler (if enabled)
    if (this.config.syncWithEditor) {
      (globalThis as Record<string, unknown>)[
        `${this.handlerPrefix}_editor_cursor`
      ] = function (data: {
        buffer_id: number;
        cursor_id: number;
        old_position: number;
        new_position: number;
        line: number;
      }): void {
        if (!self.isPanelMode || self.panelState.bufferId === null) return;
        if (data.buffer_id === self.panelState.bufferId) return;

        const filePath = self.editor.getBufferPath(data.buffer_id);
        if (!filePath) return;

        // Find matching item
        const matchingIndex = self.panelState.entries.findIndex((entry) => {
          if (!entry.location) return false;
          return (
            entry.location.file === filePath &&
            entry.location.line === data.line
          );
        });

        if (matchingIndex >= 0) {
          self.revealItem(matchingIndex);
        }
      };

      this.editor.on("cursor_moved", `${this.handlerPrefix}_editor_cursor`);
    }
  }

  private async showPanel(title: string, ratio: number): Promise<void> {
    const entries = this.buildPanelEntries(title);
    this.panelState.cachedContent = entries.map((e) => e.text).join("");
    this.panelState.cursorLine = this.findFirstItemLine();

    try {
      const result = await this.editor.createVirtualBufferInSplit({
        name: `*${this.config.id.charAt(0).toUpperCase() + this.config.id.slice(1)}*`,
        mode: this.modeName,
        readOnly: true,
        entries,
        ratio,
        direction: "horizontal",
        panelId: this.config.id,
        // Per-finder opt-in via `useUtilityDock` — many Finder
        // consumers (theme_editor's buffer groups, pkg's side-by-
        // side panes, …) need their own independent splits and
        // would break if routed into the shared dock.
        ...(this.config.useUtilityDock ? { role: "utility_dock" } : {}),
        showLineNumbers: false,
        showCursors: true,
        editingDisabled: true,
      });

      if (result.bufferId !== null) {
        this.panelState.bufferId = result.bufferId;
        this.panelState.splitId = result.splitId ?? null;
        this.applyPanelHighlighting();
        this.editor.setSyntaxRegions(
          result.bufferId,
          this.panelSyntaxRegions(entries)
        );

        const count = this.panelState.items.length;
        this.editor.setStatus(`${title}: ${count} item${count !== 1 ? "s" : ""}`);
      } else {
        this.editor.setStatus("Failed to open panel");
      }
    } catch (e) {
      this.editor.setStatus(`Failed to open panel: ${e}`);
      this.editor.debug(`[Finder] Panel error: ${e}`);
    }
  }

  private refreshPanel(title: string): void {
    if (this.panelState.bufferId === null) return;

    const entries = this.buildPanelEntries(title);
    this.panelState.cachedContent = entries.map((e) => e.text).join("");

    // Setting the content clears the buffer's declared regions, so they
    // are re-declared with every write, never once at creation.
    this.editor.setVirtualBufferContent(this.panelState.bufferId, entries);
    this.editor.setSyntaxRegions(
      this.panelState.bufferId,
      this.panelSyntaxRegions(entries)
    );
    this.applyPanelHighlighting();

    const count = this.panelState.items.length;
    this.editor.setStatus(`${title}: ${count} item${count !== 1 ? "s" : ""}`);
  }

  private buildPanelEntries(title: string): TextPropertyEntry[] {
    const entries: TextPropertyEntry[] = [];
    this.panelState.lineToItemIndex.clear();

    let currentLine = 1;

    // Title line
    entries.push({
      text: `${title}\n`,
      properties: { type: "title" },
    });
    currentLine++;

    if (this.panelState.entries.length === 0) {
      entries.push({
        text: "  No results\n",
        properties: { type: "empty" },
      });
      currentLine++;
    } else if (this.config.groupBy === "file") {
      // Group by file
      const byFile = new Map<
        string,
        Array<{ entry: DisplayEntry; index: number }>
      >();

      for (let i = 0; i < this.panelState.entries.length; i++) {
        const entry = this.panelState.entries[i];
        const file = entry.location?.file ?? "(no file)";
        if (!byFile.has(file)) {
          byFile.set(file, []);
        }
        byFile.get(file)!.push({ entry, index: i });
      }

      for (const [file, itemsInFile] of byFile) {
        // File header
        const fileName = file.split("/").pop() ?? file;
        entries.push({
          text: `\n${fileName}:\n`,
          properties: { type: "file-header", file },
        });
        currentLine += 2;

        // Items in this file
        for (const { entry, index } of itemsInFile) {
          entries.push(this.buildItemEntry(entry));
          this.panelState.lineToItemIndex.set(currentLine, index);
          currentLine++;
        }
      }
    } else {
      // Flat list
      for (let i = 0; i < this.panelState.entries.length; i++) {
        const entry = this.panelState.entries[i];
        entries.push(this.buildItemEntry(entry));
        this.panelState.lineToItemIndex.set(currentLine, i);
        currentLine++;
      }
    }

    // Help footer
    entries.push({
      text: "\n",
      properties: { type: "blank" },
    });
    entries.push({
      text: "Enter:select | Esc:close\n",
      properties: { type: "help" },
    });

    return entries;
  }

  private buildItemEntry(entry: DisplayEntry): TextPropertyEntry {
    const severityIcon =
      entry.severity === "error"
        ? "[E]"
        : entry.severity === "warning"
          ? "[W]"
          : entry.severity === "info"
            ? "[I]"
            : entry.severity === "hint"
              ? "[H]"
              : "";

    const prefix = severityIcon ? `${severityIcon} ` : "  ";
    const desc = entry.description ? `  ${entry.description}` : "";

    let line = `${prefix}${entry.label}${desc}`;
    const maxLen = 100;
    if (line.length > maxLen) {
      line = line.slice(0, maxLen - 3) + "...";
    }

    return {
      text: `${line}\n`,
      properties: {
        type: "item",
        location: entry.location,
        severity: entry.severity,
        metadata: entry.metadata,
        // Bytes before the matched line's own text on this row — measured
        // from the pieces actually emitted, not assumed, because the label
        // is a different width on every row. `panelSyntaxRegions` hands it
        // to the host as the region's prefix; see `codeText` for why the
        // description is measured separately from its two-space gap.
        codePrefix: desc ? byteLength(prefix + entry.label + "  ") : null,
      },
    };
  }

  /**
   * Where the panel's rows carry code, for `editor.setSyntaxRegions`.
   *
   * A result list is the one search surface that cannot be a real buffer:
   * its rows are single lines drawn from many files, each sitting behind a
   * `path:line:col` label of its own width. So each row is its own region —
   * its own measured prefix, its own language, and its own parser stream, so
   * that a row is read as a line standing alone rather than as a
   * continuation of the unrelated row above it.
   *
   * Rows that are not code (the title, file headers, the help footer) and
   * rows the truncation ate get no region and keep the styling they have.
   */
  private panelSyntaxRegions(entries: TextPropertyEntry[]): TsSyntaxRegion[] {
    const regions: TsSyntaxRegion[] = [];
    let at = 0;
    for (const entry of entries) {
      const start = at;
      at += byteLength(entry.text);
      const props = entry.properties as
        | { type?: string; location?: Location; codePrefix?: number | null }
        | undefined;
      if (!props || props.type !== "item") continue;
      const file = props.location?.file;
      const prefix = props.codePrefix;
      if (!file || prefix === null || prefix === undefined) continue;
      // A row truncated back into its own label has no code left to colour.
      if (byteLength(entry.text) <= prefix + 1) continue;
      regions.push({
        start,
        end: at,
        language: file,
        prefix,
        // Fresh id per row: an id the host has not parsed under gets a new
        // parser, which is exactly "this line starts clean". Ids rise
        // across refreshes so a redeclaration never inherits the last
        // list's state for the same row number.
        streams: [this.nextRegionStream()],
      });
    }
    return regions;
  }

  /** Next never-before-used parser-stream id (wrapped to u32). */
  private nextRegionStream(): number {
    this.regionStreamCounter = (this.regionStreamCounter + 1) % 0xffffffff;
    return this.regionStreamCounter;
  }

  private findFirstItemLine(): number {
    for (const [line] of this.panelState.lineToItemIndex) {
      return line;
    }
    return 2;
  }

  private onPanelSelect(): void {
    const itemIndex = this.panelState.lineToItemIndex.get(
      this.panelState.cursorLine
    );
    if (itemIndex === undefined) {
      this.editor.setStatus("No item selected");
      return;
    }

    const item = this.panelState.items[itemIndex];
    const entry = this.panelState.entries[itemIndex];

    // A choice: the open below promotes whatever the browse was
    // previewing, so drop the claim rather than dismissing the tab.
    this.commitPreview();

    if (this.config.onSelect) {
      this.config.onSelect(item, entry);
    } else if (entry.location) {
      const loc = entry.location;

      // Close the panel first (unless the consumer opted to keep it
      // docked via `closeOnSelect: false`). Closing is the default
      // because navigateOnCursorMove's focusSplit(panelSplitId) can
      // interfere with the jump — it queues a FocusSplit that runs after
      // OpenFileInSplit and restores the panel as the active split.
      if (this.config.closeOnSelect !== false) {
        this.closePanel();
      }

      // openFile routes away from the dock leaf, so with the panel kept
      // open the file lands in the editor pane and the list stays put.
      this.editor.openFile(loc.file, loc.line, loc.column);
      this.editor.setStatus(`Jumped to ${loc.file}:${loc.line}`);
    }
  }

  private closePanel(): void {
    // The panel is going away without a choice having been made: drop
    // the preview tab the browse left behind, so closing a diagnostics
    // list doesn't leave the last file it walked past open.
    this.closePreview();

    // Unsubscribe from provider
    if (this.panelState.unsubscribe) {
      this.panelState.unsubscribe();
      this.panelState.unsubscribe = null;
    }

    // Close split and buffer
    const splitId = this.panelState.splitId;
    const bufferId = this.panelState.bufferId;
    const sourceSplitId = this.panelState.sourceSplitId;

    // Clear state
    this.isPanelMode = false;
    this.panelState.bufferId = null;
    this.panelState.splitId = null;
    this.panelState.sourceSplitId = null;
    this.panelState.items = [];
    this.panelState.entries = [];
    this.panelState.cachedContent = "";
    this.panelState.cursorLine = 1;
    this.panelState.lineToItemIndex.clear();

    // Close UI
    if (splitId !== null) {
      this.editor.closeSplit(splitId);
    }
    if (bufferId !== null) {
      this.editor.closeBuffer(bufferId);
    }

    // Focus source
    if (sourceSplitId !== null) {
      this.editor.focusSplit(sourceSplitId);
    }

    this.editor.setStatus("Closed");

    // Notify the caller that the panel was closed
    if (this.config.onClose) {
      this.config.onClose();
    }
  }

  private revealItem(index: number): void {
    if (this.panelState.bufferId === null) return;

    // Find the panel line for this item
    for (const [line, idx] of this.panelState.lineToItemIndex) {
      if (idx === index) {
        this.panelState.cursorLine = line;

        // Move cursor to this line
        const byteOffset = this.lineToByteOffset(line);
        this.editor.setBufferCursor(this.panelState.bufferId, byteOffset);
        this.applyPanelHighlighting();
        break;
      }
    }
  }

  private lineToByteOffset(lineNumber: number): number {
    const lines = this.panelState.cachedContent.split("\n");
    let offset = 0;
    for (let i = 0; i < lineNumber - 1 && i < lines.length; i++) {
      offset += lines[i].length + 1;
    }
    return offset;
  }

  private applyPanelHighlighting(): void {
    if (this.panelState.bufferId === null) return;

    const bufferId = this.panelState.bufferId;
    const namespace = this.config.id;
    this.editor.clearNamespace(bufferId, namespace);

    if (!this.panelState.cachedContent) return;

    const lines = this.panelState.cachedContent.split("\n");
    let byteOffset = 0;

    for (let lineIdx = 0; lineIdx < lines.length; lineIdx++) {
      const line = lines[lineIdx];
      const lineStart = byteOffset;
      const lineEnd = byteOffset + line.length;
      const lineNumber = lineIdx + 1;
      const isCurrentLine = lineNumber === this.panelState.cursorLine;
      const isItemLine = this.panelState.lineToItemIndex.has(lineNumber);

      // Highlight current line if it's an item line
      if (isCurrentLine && isItemLine && line.trim() !== "") {
        this.editor.addOverlay(bufferId, namespace, lineStart, lineEnd, {
          fg: colors.selected,
          extendToLineEnd: true,
        });
      }

      // Title line
      if (lineNumber === 1) {
        this.editor.addOverlay(bufferId, namespace, lineStart, lineEnd, {
          fg: colors.title,
          bold: true,
        });
      }

      // File header (ends with : but isn't title)
      if (line.endsWith(":") && lineNumber > 1 && !line.startsWith(" ")) {
        this.editor.addOverlay(bufferId, namespace, lineStart, lineEnd, {
          fg: colors.fileHeader,
          bold: true,
        });
      }

      // Severity icon highlighting
      const iconMatch = line.match(/^\[([EWIH])\]/);
      if (iconMatch) {
        const iconEnd = lineStart + 3;
        let color: RGB;
        switch (iconMatch[1]) {
          case "E":
            color = colors.error;
            break;
          case "W":
            color = colors.warning;
            break;
          case "I":
            color = colors.info;
            break;
          case "H":
            color = colors.hint;
            break;
          default:
            color = colors.hint;
        }

        this.editor.addOverlay(bufferId, namespace, lineStart, iconEnd, {
          fg: color,
          bold: true,
        });
      }

      // Help line (dimmed)
      if (line.startsWith("Enter:") || line.includes("|")) {
        this.editor.addOverlay(bufferId, namespace, lineStart, lineEnd, {
          fg: colors.help,
        });
      }

      byteOffset += line.length + 1;
    }
  }
}

// ============================================================================
// Helper Functions
// ============================================================================

/**
 * Get relative path for display
 */
export function getRelativePath(editor: EditorAPI, filePath: string): string {
  const cwd = editor.getCwd();
  if (filePath.startsWith(cwd)) {
    return filePath.slice(cwd.length + 1);
  }
  return filePath;
}

/**
 * Create a simple live provider from a getter function
 */
export function createLiveProvider<T>(
  getItems: () => T[]
): FinderProvider<T> & { notify: () => void } {
  const listeners: Array<() => void> = [];

  return {
    getItems,
    subscribe(callback: () => void) {
      listeners.push(callback);
      return () => {
        const index = listeners.indexOf(callback);
        if (index >= 0) {
          listeners.splice(index, 1);
        }
      };
    },
    notify() {
      for (const listener of listeners) {
        listener();
      }
    },
  };
}
