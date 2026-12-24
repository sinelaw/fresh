# Fresh — Internal Architecture Documentation

> _AI-generated: describes Fresh's architecture and design rationale, not implementation details; where it disagrees with the source, the source is authoritative._

This directory documents how Fresh works and why: the architecture of each
subsystem, the decisions and trade-offs behind it, the algorithms chosen (and
the ones rejected), and the UX alternatives that were considered. It is written
for contributors who need to understand or change the code, not for end users
(see [user docs](#user-facing-documentation) for that).

## Conventions

- **AI-generated.** These docs are derived from the source and the commit
  history. The source is authoritative; where a doc and the code disagree, the
  code wins.
- **No volatile detail.** Line numbers, exact constants, and source locations
  are omitted on purpose. Subsystems, types, and patterns are named
  conceptually rather than pinned to a file or line, because those drift.
- **IMPLEMENTED vs PLANNED.** Each doc labels what ships today versus what is
  forward-looking design. Several subsystems (k8s storage, orchestrator
  multi-session, parts of the universal search and diff-parity work) are partly
  planned; the docs say so explicitly.
- **Consolidated history.** This set replaces roughly 130 earlier design notes,
  plans, and evaluations that had accumulated here. Their rationale has been
  distilled into the docs below. The originals remain in git history for the
  full record.

Start with [`00-overview.md`](00-overview.md) for the runtime model and a map of
everything else, and keep [`glossary.md`](glossary.md) open for the naming
conventions (daemon / workspace / backend / `Authority`) and core vocabulary the
other docs assume.

## The documents

### Foundations
| Doc | What it covers |
|-----|----------------|
| [00-overview.md](00-overview.md) | The keystone map: the crate workspace and why it's split, cargo feature gating, the entrypoint and event loop, the threading model, the client/server and daemon architecture, async message flow, the `Editor` central object, and the Action-vs-Event split. |
| [glossary.md](glossary.md) | Naming conventions (the retired "session" → daemon/workspace/backend scheme) plus a core architecture vocabulary table. |

### Text & editing core
| Doc | What it covers |
|-----|----------------|
| [text-model.md](text-model.md) | The persistent path-copying piece tree (and why not a rope or gap buffer), lazy loading for multi-GB files, interval-tree markers with gravity, the `Event`/`BulkEdit` model with O(1) `Arc`-snapshot undo, composite buffers, and the encoding/save path. |
| [buffers-splits-undo.md](buffers-splits-undo.md) | App-layer buffer lifecycle and identity, buffer groups, the split/window tree, per-buffer vs per-view state, undo/redo with marker displacement, and hot-exit / crash recovery. |
| [input-keybindings-actions.md](input-keybindings-actions.md) | A keystroke end-to-end: terminal key normalization, the modal dispatch priority stack, the command→action→event pipeline and why it's separated, the unified keybinding resolver, multi-cursor, and mouse hit-testing. |
| [terminal-input-parsing.md](terminal-input-parsing.md) | The stage before that one: raw terminal bytes → events. Why Fresh parses input itself rather than using crossterm's parser, the DEC/ANSI state machine and the "control-sequence bytes are never emitted as text" invariant it protects, standalone-Escape resolution, the three input paths — and a register of the xterm/kitty protocol gaps that remain. |

### Rendering & language intelligence
| Doc | What it covers |
|-----|----------------|
| [rendering-and-layout.md](rendering-and-layout.md) | The text pipeline inside a pane — where it sits in the frame, the token→`ViewLine` pipeline, the line-wrap and visual-row caches that make huge files scroll cheaply, folding/conceal/virtual-text, split-pane layout, and the `Scene` projection shared with the web frontend. The chrome around panes is [retained-mode-ui.md](retained-mode-ui.md). |
| [embedded-language-highlighting.md](embedded-language-highlighting.md) | Mixed/embedded-language files (Markdown fences, HTML+CSS, templating): the composite-snapshot region mechanism in the TextMate engine, and the rule of thumb for grammar-level embedding vs engine-level regions vs `highlight_string`. |
| [syntax-highlighting.md](syntax-highlighting.md) | The engine-selection rule (syntect TextMate grammars by default, tree-sitter for the gaps, and why), the checkpoint/convergence incremental-highlight algorithm, viewport-only scaling, category→theme mapping, and reference/bracket overlays. |
| [lsp.md](lsp.md) | The multi-server LSP client: `(language, feature)` routing, the gate-and-retry concurrency model, async result flow, diagnostics-as-markers, completion-source merging, and feature concessions. |
| [retained-mode-ui.md](retained-mode-ui.md) | Everything on screen that is not the text pipeline: one description built per frame from `Editor` state, reconciled into one `fresh-ui` element tree, laid out once and folded into one display list the terminal paints (the web client does not use it). The as-built record — the three trees, the frame as a pure function, the tree as the whole keyboard, the text pipeline behind permanent `Host` leaves, the widget text projection deleted and a pane panel's buffer derived from the tree's own rows — plus a step-by-step **life of an input event** from terminal bytes to an `Action`, a per-surface ownership map, the shell's class-based stylesheet, and the open-work register (the status bar's hand-written width budget, the keyed geometry index, the per-frame deep clones, the instrumentation still owed). Ends with the decisions that stand and are not re-argued. |
| [workspace-server.md](workspace-server.md) | The workspace server inside `fresh-editor` and its clients: where each part lives, the ways it runs (`fresh --web`, `--workspace-server`, local mode on the server), how documents are shared, and the known gaps. |
| [web-client-plan.md](web-client-plan.md) | The plan the thick web client was built to: each feature ported (run, native, or skipped). |
| [rtl-bidi-support-design.md](rtl-bidi-support-design.md) | **PLANNED.** Research and design for right-to-left (Hebrew, then Arabic) support across buffers, input, chrome and every backend: today's state per layer, why Fresh must do bidi itself (terminal explicit mode, disabling the GUI backend's row bidi), the shared visual-line primitive, the buffer pipeline and `fresh-ui` mirroring changes, Arabic shaping via presentation forms, a test plan, phases and open decisions. |
| [widget-controls-own-interaction.md](widget-controls-own-interaction.md) | The rules that make the shared widget controls own their interaction: the focused control answers a key before the plugin's mode (with declared dialog-wide shortcuts as the exception), the host owns focus and pop-up state, one shared pop-up, the text area's caret visibility, spatial arrow navigation, and sizes from layout — with the plugin workarounds each rule deleted. |
| [export-without-external-tools.md](export-without-external-tools.md) | Why Markdown export makes its own PDFs: the external programs the export ran, the options weighed (Typst in the host, a Rust HTML engine, pdfium, our own layout), measurements, and what was built — the plugin's layout engine over the host's shaping, PDF writing and preview rasterising. |

### Extensibility & environment
| Doc | What it covers |
|-----|----------------|
| [plugins.md](plugins.md) | Sandboxed TypeScript plugins on a QuickJS thread, the `PluginCommand` protocol and one-frame lag, the provider pattern, the declarative widget runtime, parallel package loading, the git-based marketplace, and the sandbox/security trade-offs. |
| [remote-authority-trust.md](remote-authority-trust.md) | The `Authority` backend slot (local / SSH / docker-exec / kubectl-exec), the remote agent and filesystem, heartbeat/reconnect, devcontainers, the k8s transport, Workspace Trust, and the live env provider — with a clear shipped-vs-planned line. |
| [orchestrator-sessions.md](orchestrator-sessions.md) | The Orchestrator/Dock for many concurrent workspaces/agent sessions, session persistence and the Live/Dormant lifecycle, and the dock UX design versus what ships today. |
| [terminal.md](terminal.md) | The integrated terminal: PTY spawning, the embedded `fresh-winterm` VT emulator (and why custom), live/scrollback per-buffer state, mouse/links/OSC52, and restore-on-reconnect. |
| [tmux-native-sessions.md](tmux-native-sessions.md) | What "native tmux support" could mean: the rejoin flow that ships, adopting tmux sessions as dock rows the way discovered worktrees already work, and control mode (`tmux -CC`) — one tmux pane per Fresh terminal — with the terminal-ownership seam it would land on. |

### Configuration, features & quality
| Doc | What it covers |
|-----|----------------|
| [config-themes-settings.md](config-themes-settings.md) | The layered config overlay and resolution, JSONC with comment-preserving writes, schemars schema generation driving the Settings UI, the theme system and live preview, and the keybinding editor. |
| [search-and-diff.md](search-and-diff.md) | In-buffer search/replace, project-wide search and live grep, the diff/review (hunk) viewer and its `Arc::ptr_eq` piece-tree diff, git-log viewing, and the keyboard-macro system. |
| [editor-ux-features.md](editor-ux-features.md) | Smaller shipped features without their own doc: markdown compose/preview, code tour, the input calibration wizard, vi mode, i18n, the menu/command-palette/help/bookmarks cluster, and warning/notification UX. |
| [testing.md](testing.md) | The testing layers, the headless scenario framework (tests as data, replayed against `EditorTestApi`), the ANSI capture backend, the `TimeSource` determinism abstraction, and CI structure. |
| [profiling.md](profiling.md) | The measurement tools in the tree and what each answers: memory, startup time, per-keystroke terminal traffic, pathological-input generation — plus the `profiling` cargo profile they all run against. |
| [memory-profiling.md](memory-profiling.md) | Where the running editor's memory goes: the pty-driven profiling harness (`scripts/memory-profile.py`), the `profiling` cargo profile, how allocation stacks are attributed to subsystems, and a measured baseline. |

### Plans (forward-looking)
| Doc | What it covers |
|-----|----------------|
| [key-vocabulary-unification.md](key-vocabulary-unification.md) | Collapsing the several independent parsers, name tables and spellings that turn a *string* into a key — the config's key/modifier fields and chord arrays, a plugin mode's `C-x C-s` binding strings, the widget wire's `S-Left`, and each widget kind's own literal match arms — into one parser over one table with one compact syntax, in the data layer where the most constrained consumer lives. Carries the survey that motivates it (five parsers, three tables, and three spellings each for Escape and Shift+Tab), the rule that makes it safe (**parsing widens, printing narrows**: accept the union of every spelling that ever worked, emit exactly one), the surface-by-surface compatibility argument for user configs, built-in keymaps, the two public plugin APIs, the write-back path and the generated schema and reference, and an explicit list of what stays *outside* the chokepoint (the terminal decoder, the calibration file's on-disk form, free-form hint-bar labels). Names two live "registers fine, never fires" bugs it settles — a panel plugin's `S-Tab` that no widget has ever matched, and the review mode's `z a` chord that dies whenever a sidebar holds the keyboard because a panel's keymap resolves single keys only — and separates the one that is a parsing fix from the one that needs chord state added to the panel keymap. Six steps; the middle four widen what parses and change nothing else. Planned. |
| [welcome-screen-design.md](welcome-screen-design.md) | Design for an interactive **welcome buffer** replacing the `[No Name]` scratch buffer and the blank-pane hint as the default empty-workspace surface. Structures onboarding as a **ladder** — a scrollable virtual buffer whose first viewport is a zero-anxiety chooser and whose three bannered levels descend from everyday editing through IDE features to agent orchestration, with jump keys, a status-bar depth meter and foldable cards. Every feature is a live demo rather than a bullet, built on shipping primitives (`mountWidgetPanel` into a virtual buffer, `windowEmbed`, markdown `Text` with grammars). Covers the copy rules, the `editor.empty_workspace_screen` setting and its migration, the get-out-of-the-way lifecycle rule, the responsive floor, ASCII wireframes of all six states, and a phased build order. Entirely planned. |
| [finder-preview-highlighting-design.md](finder-preview-highlighting-design.md) | The answer to "why is the search preview plain?" (sinelaw/fresh#3196), the follow-up to the diff highlighting of sinelaw/fresh#3104: stop composing a snippet buffer and preview the real file as an ephemeral **preview tab**, through the File Explorer's own preview code rather than a second copy of it — colours, gutter, wrap, folds and LSP decoration then come for free. Splits `open_file_preview` into the explorer's policy header (its `preview_tabs` key, which the finders do not read, and its choice of split) and the shared preview discipline (replace, promote, deferred hook, suppressed history); targets a named split without a second open path, and without the focus handler that would commit every browse; drops the preview on cancel with no snapshot, because the preview tab is itself the record of what the browse added. Weighs the costs it does buy — LSP churn and the debounce it forces, and a browse that must skip rather than raise the large-file encoding dialog — and keeps `setSyntaxRegions` for the one surface that cannot be a file: the result list, whose rows are single lines from many files. Built, except the preview-session consolidation it sketches. |
| [sidebar-sections-design.md](sidebar-sections-design.md) | Turning the file-explorer sidebar from a single-occupancy column into a column of stacked, collapsible sections sharing one border row per boundary (sinelaw/fresh#3045), each hosting either the file tree or a plugin panel's `Interior` — the same value the dock and floating panels mount. Audits the four panel placements and the one grip mechanism the retained-mode merge left, specifies the section model in the `fresh-ui` shell's own vocabulary (`Frame.sidebar`, `Grip::SectionDivider`, `Slot::Sidebar`), and works the design through on a first consumer: an auto-syncing, clickable, foldable Markdown table-of-contents section that works in source and compose mode alike. Shipped (#3045); the host asks it leaves are listed in `retained-mode-ui.md` under "Residue that belongs to other work". |
| [plugin-window-scope-plan.md](plugin-window-scope-plan.md) | The model behind sinelaw/fresh#3326: one focus announcer, the window on every buffer id a plugin holds, sidebar sections scoped to a window or a buffer with the narrow scope as default, and chrome focus as a signal. |
| [orchestrator-layout-asks.md](orchestrator-layout-asks.md) | Open-work register for the Orchestrator dock and dialogs after they landed on the retained-mode tree: where the plugin measured a width the host already had, and what went wrong when it did — a footer and a popup that kept a stale fit across a resize, a table that padded without truncating, a form built to be counted. Draws the line between the widths the wire format is *designed* to carry and the second layout `retained-mode-ui.md` exists to remove. Most of it is now closed, each item recording what landed and why; the one library ask that survived review is main-axis justification on a wrapping box, and the register says plainly why the container that would reserve its tallest alternative is **not** worth building. What remains open is named at the end, and waits on master's keyed geometry index. |
| [agent-control-plane.md](agent-control-plane.md) | Making one agent drive the whole environment: removing ambient active-window scoping from the plugin dispatch layer in favour of explicit ids, a whole-environment read (`describeEnvironment`, terminal screen/tail), a "needs you" activity state, the Home view — a chat carrying what every agent has said beside the agent list and the selected agent's live terminal — built on the shipped cross-window live-render primitive, and a per-agent mailbox for messaging peer agents of other vendors. Adds no new CLI verbs — everything lands on the existing script channel. Successor to the CLI-exposure plan below. **Planned in full — built on a branch that was closed unmerged, and the widget-v2 rewrite supersedes its host-side plumbing; the design still stands.** |
| [agent-delivery-hooks.md](agent-delivery-hooks.md) | What it takes to hand a message to an agent that is *already running* — waking it if idle, queueing if busy, and never answering a pending permission prompt — across Claude Code, Codex and OpenCode. OpenCode's `prompt_async` is verified end to end including the permission case; Claude Code's cross-session messaging socket is purpose-built but its message frame is undocumented; Codex cannot be reached while idle at all. Records the launch-time change each vendor forces on Fresh (assigned port and session id; inline `--settings`; per-agent `CODEX_HOME` because a linked worktree's own hooks are silently discarded). Planned. |
| [chat-surface-gaps.md](chat-surface-gaps.md) | Punch list for the agent chat (the Home column and the dock section over one transcript): dropping the completion popup's vertical borders, dropping the composer's `to` label and `[ ]` wrappers, re-laying the transcript so the author sits on its own row and the body wraps flush to the full chat width, the narrow-dock layout bug where a wrapped toolbar pushes the composer off the bottom edge, the mouse wheel scrolling the workspace tree wherever the pointer is, and the missing transcript scrollbar. Records which items are host-side widget changes versus plugin-side, and the two shared root causes — the plugin sizes against the dock's *default* width rather than the rendered one, and the transcript is a recomputed slice rather than a scrollable region. Nothing here is implemented. Planned; several items are now answered by widget v2 (`Popup{anchor}`, `full_width`, scroll on the box). |
| [agent-fresh-cli-exposure-plan.md](agent-fresh-cli-exposure-plan.md) | How the Orchestrator launcher could teach a launched coding agent to drive the surrounding editor by shelling out to `fresh` (open a file, split, spawn a workspace) — the `FRESH_SESSION` seam, per-agent system-prompt injection mechanisms, the control-socket gap, and a phased plan. The launcher half (agent presets, resume, Start prompt, Auto mode) ships; the CLI-exposure half is planned. |
| [debian-quickjs-spike.md](debian-quickjs-spike.md) | Running Fresh's plugins on the system QuickJS that Debian ships (Bellard's `libquickjs`) instead of rquickjs's bundled quickjs-ng, so a Debian package needs no new Rust crates for plugins. `fresh-js` is the one crate that names the JS engine; its second backend (`--cfg fresh_js_system`, over `fresh-quickjs-sys` and `fresh-js-macros`) reproduces the parts of rquickjs Fresh uses — memory model, conversion rules and error text, parameter handling, `#[methods]` naming — and where it differs. Also why rquickjs cannot simply be pointed at Debian's library, the spike that compared the two engines on every bundled plugin, the ES2024+ built-ins only quickjs-ng has, and what is not covered yet. Implemented as an alternative backend; rquickjs stays the default. |
| [windows-gui-modernization.md](windows-gui-modernization.md) | The Windows GUI against the 2026 bar set by VS Code, Zed and Windows Terminal: what is in the tree, the integrated title bar (menu row as the caption, Snap Layouts), and the plan for a per-user installer, GUI-aware self-update, signing, shell integration and text/accessibility work. Title bar implemented; rest planned. |
| [packaging-self-update.md](packaging-self-update.md) | A packaging paradigm built on deterministic **install provenance**: every distribution channel (brew, apt, dnf, AUR, winget, scoop, flatpak, npm, cargo, nix, AppImage, raw tarball, …) records at install time exactly how `fresh` was installed — via a packaged/sidecar `install-receipt.toml`, a compile-time channel, or a demoted path heuristic — so `fresh update` can self-update through the *same* mechanism (delegate to the manager, or verified in-place binary swap) across Linux/Windows/macOS. Replaces the current path-guessing update checker. Planned. |

## A note on history

This set replaces roughly 130 older design notes, plans, and evaluations that
had accumulated here. Most documented intent (often aspirational, or already
shipped and drifted) rather than the system as built. The rationale from them
has been consolidated into the docs above. The originals remain in git history
for the full record — for example:

```
git log --all --full-history -- 'docs/internal/orchestrator-sessions-design.md'
git show <commit>:docs/internal/<old-doc>.md
```

## User-facing documentation

See the parent [docs/](../) directory:
- [Architecture](../architecture.md) — user-facing system architecture overview
- [Getting Started](../getting-started/), [Features](../features/)
- [Plugins](../plugins/) and [Plugin Development](../plugins/development/)
