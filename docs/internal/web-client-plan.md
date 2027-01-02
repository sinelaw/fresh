# Porting Fresh's features to the data-server / web-client split

Each feature on getfresh.dev (`docs/features/`) is ported one of three ways:

- **Run** — the editor's bundled plugin runs unchanged in the client's
  plugin runtime; the work is implementing the plugin API it calls.
- **Native** — reimplemented in the client (or as a server data API). Used
  where a plugin is written against the terminal's widget model (floating
  widgets, widget panels, buffer groups, key capture) and a browser-native
  version is less work and better UX than emulating that model.
- **Skip** — out of scope for the proof of concept, with the reason.

## Plugins with UI: a web-native panel API

The terminal's widget plugins are written against its cell-based widget model
(`mountWidgetPanel`, `mountFloatingWidget`, buffer groups, key capture). The
client does not reproduce that API. It gives plugins one designed for the
browser instead (`web/js/ui.js`):

- `ui.panel({id, title, place})` — a panel in the sidebar, the bottom dock,
  beside the editor, or a dialog; returns a handle with `render(tree)`,
  `focus()`, `close()`.
- `h(type, props, children)` (`children` one array) — a declarative tree of real DOM controls:
  `box`/`row`/`col`, `text`, `input`, `button`, `checkbox`, `select`,
  `list` (virtualised, keyboard-navigable, `onActivate`), `tree`, `table`,
  `badge`. Re-rendering keeps focus and caret by element key.
- Events are callbacks on the props; keyboard navigation and focus are the
  browser's.

Features the client has of its own (the editor's built-in ones: search,
the explorer, the language-server panels, keybindings, themes) are client
plugins (`web/plugins/*.js`) on the client's own plugin API (`web/js/host.js`:
buffers, views, decorations, commands, keys, host processes, LSP, and the
panel kit in `web/js/ui.js`).

**The editor's plugins run here, not reimplemented** (one plugin source for
both clients). The server gives them as the editor loads them
(`plugins.list`: the editor's plugin folders, its configuration's enabled
set and order, its compiler, its locale's strings), and
`web/js/editor_plugins.js` runs each in a scope of its own on the editor's
plugin API (`plugins/lib/fresh.d.ts`) over this client. The API comes over
in stages; `RUNS` lists the plugins whose every call it answers, and a
client plugin doing the same is then removed:

| Stage | API | Plugins | Client code removed |
|---|---|---|---|
| 1 (done) | strings, logs, status, commands, actions, hooks (`buffer_activated`, `after_file_open`, `after_file_save`, `buffer_closed`, `focus_gained`, `path_changed`), paths, status bar elements, `runOnTarget`, path watches | `git_statusbar`, `goto_with_selection` | `git.js`'s branch |
| 2 (done) | diff baselines held by the workspace server (`baseline.*`; loading and diffing are one implementation, `services/diff_baseline.rs`, which the editor's own baselines use too), line indicators, scrollbar markers, view state, cursor and line positions, `getBufferSavedDiff` (the editor's unsaved-change marks, drawn natively from `doc.unsaved`), `after_file_revert` | `git_gutter`, `diff_nav` | `git.js`'s gutter, HEAD watching and change navigation |
| 3a (done) | prompts (`startPrompt`, suggestions, status; the hooks `prompt_changed`, `prompt_selection_changed`, `prompt_confirmed`, `prompt_cancelled`), `defineMode` (keys read by the server, `keys.parse`), timers, `openFile` | `git_find_file` (`lib/finder.ts`'s prompt) | — |
| 3b (done) | previews (`previewFileInSplit`, `dismissPreview`), `readFile`, the hooks `lsp_references` and `lsp_implementation` (fired by the client's language-server feature) | `find_references` (`lib/finder.ts`'s preview) | `lsp.js`'s references panel and its own implementation list |
| 3c (done) | virtual buffers in a split (`createVirtualBufferInExistingSplit`, `setVirtualBufferContent`, text properties), virtual lines, splits (`listSplits`, `setSplitBuffer`, `setSplitScroll`), `closeBuffer`, `copyToClipboard` | `git_blame` | `git.js`'s blame |
| 4a (done) | widget panels laid out and run by the workspace server with the editor's own code (`PanelHost`, `widget.*`; the client draws the cells it answers): `mountWidgetPanel`, `updateWidgetPanel`, `unmountWidgetPanel`, `widgetMutate`, `widgetCommand`, `getPanelFocusKey`, prompt toolbars (`setPromptToolbar`, `toggleOverlayToolbarWidget`), `getConfig` (`config.get`), `getKeybindingLabel` | `git_grep` | — (the client had no git grep of its own) |
| 4b (done) | `createVirtualBufferInSplit` (the utility dock, `panelId` panels, splits of the active split or the whole editor area), `closeSplit`, `focusSplit`, overlays (`addOverlay`, `clearNamespace`), `setSyntaxRegions`, `getAllDiagnostics` (the documents open in the client, by the URI their language server names them by: `lsp.diagnostics` carries it), `fileUriToPath` / `pathToFileUri` (the editor's `file_uri`, in the client's WebAssembly module), the hooks `cursor_moved` and `diagnostics_updated`; previews into any split | `diagnostics_panel` (`lib/finder.ts`'s live panel) | `lsp.js`'s diagnostics panel |
| 4c (done) | buffer groups (`createBufferGroup` with new panels, `fixed` ones included; `closeBufferGroup`, `focusBufferGroupPanel`, `setBufferGroupPanelBuffer`; the group's mode in every panel), `runOnTarget`'s `stdoutTo` (`proc.run`'s `stdout_to`, the editor's spawner), `openFileStreaming` / `refreshBufferFromDisk`, `getDataDir` (`plugins.list`'s `data_dir`), `fileExists`, `writeFile`, `getBufferLength`, `getBufferText`, `createVirtualBuffer`, `setLineWrap`, `setIndentationGuide`, `setFoldingRanges`, `setBufferShowCursors(true)`, `setContext` (a command registered in a context is listed while it is set), read-only modes, the hooks `resize` and `buffer_deactivated` | `git_log` | `git.js`'s log and file log |
| 4d (`compare_files` done) | group panels showing a file or buffer of their own (the file's open buffer, else the file opened without a tab), `setBufferGroupTitle` (a panel's unsaved file marked `*`), `compareBuffers` (the server's `doc.compare`: `fresh_core::diff::compare`, which the editor's own handler builds by; versions are log versions), `replaceRange` (conditional on that version, the replica's edits all sequenced), scroll-sync groups (`createScrollSyncGroup`, `setScrollSyncAnchors`, `removeScrollSyncGroup`: two splits linked through `fresh_core::scroll_sync`: a comparison's two sides row for row, their filler rows counted and a pane's top able to sit inside them, as the editor lines them up, the WebAssembly module's `sync_flat_rows` (line for line, its `sync_map`, where a side is wrapped or folded); two splits of one buffer, its source beside its document, lined up in visual rows as the editor lines them up, its `sync_rows`), `addOverlay`'s `fgOnCollisionOnly`, `addVirtualTextStyled`, `removeVirtualTextsByPrefix`, `setLineIndicators`, `findBufferByPath`, `pickFile` (the page's file picker, folder by folder in the prompt, over the server's `fs.list` and `fs.stat`), `exportPluginApi` / `getPluginApi`, `activeWindow` / `diffLaunch` (one window, never a `--diff` launch), the hooks `ready`, `buffer_modified` and `buffer_group_closed` | `compare_files` | `compare.js` (its Compare with Last Commit too: `audit_mode`'s side-by-side diff is the editor's), `diff.js`'s `changeBlocks` and the unused `mapLines` |
| 4e (`code-tour` done) | `readDir` (the server's `plugin.read_dir`: the editor's own `PluginFilesystem`), `getWindowState` / `setWindowState` (the server's `window_state.*`: the workspace file's `session_plugin_state`, where the editor's windows keep theirs, set by the editor's own setter; read as the plugins load), `pickFile`'s `showHidden` and `directory` (where the picker starts, and whether it shows hidden files), `openFileInSplit`, `scrollBufferToLine`, `listBuffers` (its `tab_size` / `use_tabs` from the server's `config.indentation`: the editor's own settings, editorconfig included), `describeWorkspace` (this window's panes; `windows` from the server's workspace list), `utf8ByteLength`, `createVirtualBufferInSplit`'s `showCursors: false` and `scrollable: false`, `setBufferShowCursors(false)`, a mode's `"shortcut"` bindings (ahead of a panel's controls) and `"on:…"` bindings (only while that panel control is focused), `flush` waiting for the commands still being applied (`openFile`, `openFileInSplit`, `focusSplit`, `closeBuffer`, `closeSplit` applied in order), the hooks `plugins_loaded`, `viewport_changed`, and `ready` once the window is restored | `code-tour` | `tours.js` (and `ui.js`'s markdown node, which only it drew) |
| 4f (`markdown_compose` done) | conceals and soft breaks with the editor's cursor activation and `composeOnly` (`addConceal` with `replacementOverlays`, `addSoftBreak` with a prefix, their namespace and range clears), the view pipeline drawing them as the editor does (soft breaks, then conceals, then inline text, then wrapping), virtual lines' `textOverlays` and `composeOnly`, virtual text's `padToColumn`, range clears of overlays, virtual lines and virtual texts, markers (`createMarker`, `queryMarkers`, `deleteMarker`), `setViewMode`, `setLayoutHints`' `composeWidth` and `columnGuides`, `setLineNumbersDefault`, `setFoldIndicators`, `getBufferInfo`, `getViewport`, `stringWidth`, `listWindows` (the server's open workspaces, by their ids), `setScrollbarMarkersInRange`, `refreshLines`, `setPromptInputSync`, `getGlobalState` / `setGlobalState` (the server's `global_state.*`: the editor's data folder, by the editor's own writer), `defineConfigMap` / `getPluginConfig`, `createDir` / `replaceFile` (the server's `plugin.create_dir` / `plugin.replace_file`: the editor's own `PluginFilesystem`), `spawnHostProcess` (on the workspace's host, after the files it reads are written), the hooks `lines_changed` (offered as drawn, run-closed in compose, with the engine's line roles), `after_insert` / `after_delete` and `config_changed`; `createBufferGroup`'s `inTabOf` (its dual mode: the group shown in the file's own tab, the source and the document kept together by a scroll-sync group); refused: the kitty image calls (`captureProgramImage`, `placeProgramImage`, `releaseProgramImage`); document lines (`addDocumentLine`, `clearDocumentLinesInRange`, `clearDocumentLineNamespace`: what each line is in the document, declared by the plugin from its own parse; the terminal editor checks them and keeps nothing), drawn by `doc.js` as a web document (sized headings, setext ones from the plugin's underline declarations, flowing paragraphs, lists at their source indent, quotes, code blocks, HTML tables, section folding) in place of the compose-only conceals, soft breaks, virtual lines and virtual text; no line drawn before the plugins had it; Home/End by the drawn line, Alt+drag blocks by the bytes drawn, the scrollbar by the document's real height, kept block by block (only a block whose drawing changed is measured again; an edit re-offers only the lines it touched) | `markdown_compose` | `markdown.js`'s compose view and its parser (its Contents panel stayed as `markdown_contents.js` until `markdown_toc` ran here, 4g) |
| 4g (`markdown_toc` done) | sidebar sections (`mountSidebarSection`: the body laid out by the workspace server with the editor's own section description, `widget.mount`'s `place: "section"`; its keyboard and close the server's, `widget.focus` / `widget.close`, telling the plugin `focus`, `blur` and `cancel` as the editor does; placed in the sidebar by the client, parked while the buffer it is about is not the active one, closed with it), `updateFloatingWidget`, `unmountFloatingWidget` and `floatingPanelControl` on a section (`focus`, `blur`, `reveal`, `sidebar_rows`; those that move it into a floating panel refused), `defineConfigBoolean` / `defineConfigInteger` / `defineConfigEnum`, `addFold` / `clearFolds`, the hook `chrome_focus_changed`; refused: `mountFloatingWidget` (a centred or docked floating panel: no plugin run here needs one). Composite buffers and pages: not needed by `markdown_toc`, not built | `markdown_toc` | `markdown_contents.js` |
| 4h (`audit_mode`, `live_diff` done) | composite buffers (`createCompositeBuffer`, `closeCompositeBuffer`, `setCompositeCursorLine`, `compositeNextHunk` / `compositePrevHunk`, `getCompositeCursorInfo`, `flushLayout`: the server's `composite.*`, laid out, moved and copied by the editor's `app::composite_nav`, keys resolved in the keymap's composite context; the client draws the frames with the sources' colours), `diffAgainstBaseline` / `getBaselineLines` (`baseline.diff`, `baseline.lines`), `setBufferDiffGutter` (`diff.gutter`: the editor's `DiffGutter`), `scratchCreate` / `scratchPath` / `scratchDiscard` (`scratch.*`: the editor's `OwnedStore`), `setBufferGroupPanelVisible`, `setPanelContent`, `setBufferLanguage`, `setBufferMode`, `setCursorLineOverlay`, `showBuffer`, `updateCompositeAlignment` (`composite.align`), the hook `mouse_click`, and `active_window_changed` when the page switches workspaces (a window: fired by the page loaded, after `plugins_loaded`) | `audit_mode`, `live_diff` | — |

**Decided 2026-12-04:** widget panels move into the browser. Stages 4a, 4d's
`pickFile` and 4g lay panels out on the workspace server and draw its
cells; the browser gets its own widget runtime instead (the plugin's spec
drawn as real controls with `tree`, its state in the page) and the server's
`widget.*` ops are gone (every panel, sections and prompt toolbars
included, is the page's). See `workspace-server.md`, "Plugin panels".

Plugin freshness was checked (`git log` per file, and every `editor.*` call
against `fresh.d.ts`): no shipped plugin calls a removed API. The
`examples/` plugins are not shipped by the editor (its build compiles only
top-level `plugins/*.ts`) and are dropped. `diff_nav`, `tab_actions`,
`goto_with_selection` and the LSP-helper plugins have had no commits in 90
days; where they matter the feature is reimplemented rather than run.

## Plan

| Feature (docs/features) | How | Notes |
|---|---|---|
| **Editing** — multi-cursor, selection, undo/redo | Native | Done: cursors, selection, per-client undo, one step per edit action as the editor's event log has it. To add: Ctrl+D next occurrence, Alt+click/Ctrl+Alt+↑↓ add cursor, all edits at every cursor, word/line selection, duplicate/move line, comment toggle, auto-close brackets, smart indent/dedent |
| Editing — current-line highlight, occurrence highlight, rulers, whitespace indicators, line wrap, read-only, auto-save | Native | Client view options; auto-save is a client timer calling the server's save |
| Editing — code folding | Native | Folding ranges from the language server (server routes `textDocument/foldingRange`), indentation-based otherwise; folds are view state |
| Editing — interrupted saves, hot exit | Adapt | Done: the server keeps every document's unsaved text in the editor's recovery store and brings it back when the workspace opens again; a save writes a temporary file renamed over the old one (`workspace-server.md`, Documents) |
| **Markdown** — compose | Editor plugin | `markdown_compose` runs here (stage 4f): its document lines drawn as a web document (`doc.js`); a buffer without them, its conceals, soft breaks and virtual lines in the monospace view as the editor draws them |
| Markdown — dual source/compose view | Editor plugin | Done: `markdown_compose`'s dual mode, a buffer group in the file's tab (`inTabOf`): the source beside its document, scrolling together |
| Markdown — mermaid/math previews | Skip | Needs external renderers (`mmdc`, `utftex`) on the host; the plugin path exists but is not wired |
| Markdown — contents panel | Native | Outline from the client's text, click to jump |
| **Command palette** — commands, files, buffers, go to line | Native | Done for commands/files/go to line; add buffer switching and `>`/`:`/`@` prefixes |
| **Navigation** — tabs, splits, position history, large files | Native | Done: tabs, splits, huge files. Add back/forward position history |
| Navigation — go to definition / references / symbols | Native | Definition done; references and document symbols through the LSP multiplexer, results in a navigable panel |
| **File explorer** — open, create, rename, delete, copy/cut/paste, follow active, .gitignore, sorting | Native + server | Server file operations (`fs.create/rename/delete/copy`), gitignore-aware listing; client context menu and keys |
| **Search and replace** — in buffer: case, whole word, regex, captures, step, replace one/all | Native + server | The bar is the page's; the matches are the editor's buffer search on the document (`search.begin` with `doc`), whole or huge, and a regex replacement the editor's expansion (`doc.expand`). A plugin's buffer has no document there: find in it is refused |
| Search — project-wide search/replace, live grep | Editor plugin | `search_replace` runs here on the editor's project search (`search.begin`); `live_grep` is not run yet (its key does nothing) |
| **Terminal** — open, multiple, restart, scrollback, keyboard capture | Native | Done with xterm.js over the server's PTY stream. Add restart of an exited terminal |
| Terminal — send selection to terminal, clickable paths | Native | xterm link provider for `path:line:col` |
| **Scripting** — drive the editor from a shell | Skip | Scripts drive an editor UI, which now lives in each client; needs a design for addressing a client |
| **Code tours** | Editor plugin, off for now | `code-tour` ran here (stage 4e): both its formats (`.fresh-tour.json`, CodeTour `.tour`); it now runs on the page's widget runtime, its prose read by `prose.js`, but is left out of `RUNS` until its look is ready |
| **LSP** — diagnostics, hover, completion, definition | Native + server | Done |
| LSP — status in status bar, diagnostics panel, signature help, rename, code actions, formatting, multi-server, root detection | Native + server | Server routes the requests; client panels/popups. Status bar shows server state |
| **Git** — gutter, blame, log, review diff, live diff, change navigation | Native + server | Gutter: `git_gutter` runs unchanged (HEAD against disk, baselines on the server), with the editor's own unsaved-change bars; next/prev change: `diff_nav` runs unchanged (done). Blame: server `git blame --porcelain` → inline annotations. Log: panel of commits, show a commit's diff. Status bar branch: `git_statusbar` runs unchanged (done) |
| Git — review diff mode (`audit_mode`), live diff (`live_diff`) | Editor plugin | Both run here (stage 4h): composite buffers laid out by the server with the editor's own composite code (`composite.*`), the client drawing the frames; Compare with Last Commit is `audit_mode`'s side-by-side diff (Git menu) |
| **Compare files** | Native | Side-by-side split with diff marks on both sides |
| **Themes** | Native + server | Done: the server serves the editor's built-in themes resolved (`theme.list`, `theme.get`); the client maps every theme key onto its CSS colour variables, so each theme styles the whole UI, terminal included. Live-previewing picker; the choice persists. User themes: not yet |
| **Encoding** | Adapt | Server reports a document's detected encoding (done: `encoding` in `doc.info`); status bar shows it. Reload-with-encoding: skip |
| **Remote editing (SSH)** | Adapt | Done (`fresh --web user@host:path`, and SSH workspaces the client opens): files through the editor's remote agent (ranged reads, line counting, walking and searching on the remote side); processes, terminals and language servers through `ssh` with the connection's port, identity and options. Exercised end to end against a local sshd |
| **Devcontainers** | Adapt | Done (container workspaces the client opens): files stay local; processes, terminals and language servers run through `docker exec -w <dir>` in a container whose workspace is bind-mounted at the same path (checked at start). Exercised against a `docker` stand-in; not yet against a real daemon |
| **Daemon mode** | Adapt | The server *is* the daemon: clients come and go, documents and terminals stay; a disconnected client's documents, watches and processes are released. Done in substance |
| **Orchestrator**, agent sessions | Editor plugin | The editor's `orchestrator` runs in the page; the host's gaps are below ("Orchestrator: against the editor's") |
| **Workboard** | Editor plugin | The editor's `workboard` runs in the page |
| **Keybinding editor** | Native | A table of the client's keymap with search; edits saved in the browser |
| **Emacs keymap** | Native | An alternative keymap table for the common movement/editing keys |
| **Vi mode** | Skip | `vi_mode` depends on key capture and modal editor state across ~4k lines; a native vi layer is its own project |
| **Dashboard** | Skip | Widgets (git, disk, weather, PRs) are terminal-panel UI |
| **Workspace trust** | Adapt | Done (the editor's trust for the folder, asked on use as in the terminal editor): undecided or Restricted, a workspace runs what the folder's gate allows (`proc.run`/`proc.pipe`; git in a repository is refused and asks) and refuses language servers (terminals open unless Blocked, as in the terminal editor); Blocked runs nothing; the page asks on `workspace.trust_state`, and trusting starts the servers for open documents |
| **Web UI skins** | Native + server | Done: a skin is a folder (`skin.css` with a header, optional `furniture.html` and `theme.json`, images, fonts) against the client's documented DOM and theme variables; frames (full / bezel with furniture), density (`@scale`, the editor cell re-measured), `@extends`, and an editor theme that is an ordinary theme (`skin/<id>`). Built-in skins embedded (Default, Compact, Winamp Classic, Bridge, Slate, Slate Light), user skins from `~/.config/fresh/web-skins` through the authority; live readouts from the host's `/proc`. Picker with live preview, Ctrl+Alt+T, `?skin=`. Not ported: installing from a URL or files in the browser, `@keys symbols`, `@explorer-side`, live re-apply on save |

## Orchestrator: against the editor's

The page runs the editor's own orchestrator plugin (`plugins/orchestrator.ts`,
in `RUNS`), so the dock, New Workspace, Run Agent, machines, projects,
attention, Archive / Delete / Stop and the Workboard are the editor's. What
differs is the host under it (`web-client/app/js/editor_plugins.js`):
the editor's windows are the server's workspaces, and a page views one.

| Host behaviour | Here | Notes |
|---|---|---|
| `setActiveWindow` | Adapt | The page loads the other workspace once the plugins' work in flight is done (awaited calls, `delay`; timers are not waited on); the dock's open state and keyboard carry over. Each ↑/↓ in the dock is a page load |
| Next / Previous Window | Later | `setWindowCycleOrder` is kept; the page has no window-cycling command |
| `createWindowWithTerminal`, `createTerminal` | Adapt | `cwd` must be the workspace's folder and `env` empty (refused otherwise); `resumeRequires`, `relaunch`, `allowScript` and `title` are not carried (no Fresh CLI token for an agent started from the page) |
| `attachRemoteAgent` | Adapt | SSH, as a window of its own; kubectl and re-pointing the current window: refused |
| `closeWindow` on the viewed workspace | Adapt | Closed as the page leaves it; one holding unsaved documents is refused then (`unsaved`) |
| `openMachine` | Skip | The page reaches files only through its workspace |
| `signalWindow` | Present | `workspace.signal`, the editor's path too. In the editor, a terminal moved to another window stays in its first workspace on the server, so it is signalled with that one |

## Order

1. Editing (multi-cursor, smart editing, view options, auto-save), palette prefixes, position history.
2. Search and replace (buffer and project), file explorer operations.
3. LSP: references, symbols, rename, code actions, formatting, signature help, folding, diagnostics panel.
4. Git: gutter, change navigation, blame, log, commit diff; compare files.
5. Markdown dual view and contents; code tours; themes; keymaps and keybinding editor.
6. Server: done (recovery writes for unsaved documents, authorities for SSH and containers, workspace trust, the encoding report).

## UI audit against the editor

What a user of the editor finds on screen, checked against this client: the
editor's menus (`crates/fresh-editor-core/src/config.rs`, the menu bar's
File / Edit / View / Selection / Go / LSP / Explorer / Help), its default
keymap (`keymaps/default.json`), its status bar and its web UI
(`crates/fresh-editor/web-ui`: menu bar, context menus, sashes, skin picker),
and the user documentation (`docs/features/*.md`, `docs/getting-started`).
Status: **present** (was there), **fixed** (added by this audit), **missing**
(not yet, with why), **skipped** (by design, with why).

| Area | Feature | Status |
|---|---|---|
| Chrome | Menu bar: File, Edit, View, Selection, Go, LSP, Explorer, Help, from the command registry (keys shown, toggles checked, submenus); F10 and Alt+F / E / V / S / G / X / H, arrows, letters, Escape; plugins add rows (`fresh.addMenuItem`); one menu component for the menu bar and every context menu; styled by Winamp (engraved rail, olive plate) and Bridge (coloured segments in the top bar) | fixed |
| Chrome | Status bar items open their action: position → Go to Line, line ending → Set Line Ending, encoding → reopen / save with, language → Set Language (the language server follows), diagnostics → panel, LSP → server status, git branch → log, theme → Select Theme, read-only, cursors, compose; tooltips name the action and its key | fixed |
| Chrome | Skin picker button and Ctrl+Alt+T | present |
| Chrome | Theme picker | present |
| Chrome | Zoom: the editor's and terminals' text larger / smaller / reset (Ctrl+= / Ctrl+- / Ctrl+0, View menu), remembered | fixed |
| Layout | Drag to resize: editor splits (double-click: even) | fixed |
| Layout | Drag to resize: sidebar width, bottom dock and terminal height, right dock width (remembered per workspace; double-click: default) | fixed |
| Layout | Split right / down, close, next / previous split | present |
| Layout | Maximize split (toggle; the others hidden, not closed; focus moves it) | fixed |
| Layout | Scroll sync: View ▸ Scroll Sync (Toggle Scroll Sync) makes the splits showing the same buffer follow the one scrolled (the focused split, or the one the pointer scrolled since), as the editor's same-buffer sync; a comparison's two sides always scroll together, row for row through the filler rows beside the differences, either pane's top able to sit inside them (the editor's scroll-sync groups, `createScrollSyncGroup`, mapped by the editor's own `fresh_core::scroll_sync`) | fixed |
| Layout | Session restore per workspace (in the browser): the splits and ratios, each split's file tabs with cursor and scroll, the active tab, sizes, sidebar and terminal | fixed |
| Tabs | Close with ×, middle-click | present |
| Tabs | Context menu: Close, Close Others, Close to the Right, Close Saved, Close All, Split Right / Down, Copy Path / Relative Path, Reveal in Explorer | fixed |
| Tabs | Drag to reorder; drag onto another split's tabs or text to move it there (cursors, scroll, mode and folds kept; an emptied split closes) | fixed |
| Tabs | Wheel over the tab bar scrolls it | fixed |
| Tabs | Same-name tabs show their folder | present |
| Tabs | Preview (ephemeral) tab, italic: a single click or the arrows in the explorer, and selecting a project-search result or a reference, show the file in the split's preview tab (the keyboard stays in the list), replaced by the next preview; editing it, Enter or a double-click, clicking its tab, splitting, or Keep Open (tab menu, palette) keep it; Edit ▸ Settings ▸ Preview Tabs turns them off; remembered with the layout | fixed |
| Editor | Right-click context menu (Cut / Copy / Paste, Go to Definition, References, Rename, Code Actions, Hover, Format, comment / duplicate / delete line, select all / occurrences, Revert); a right press outside the selection moves the caret | fixed |
| Editor | Scrollbar: drag, click to jump | present |
| Editor | Scrollbar markers: git changes, search matches, diagnostics (in lanes), the cursor's line; for buffers held whole | fixed |
| Editor | Horizontal scrolling of long lines (wrap off): the cursor kept in view, Shift+wheel and sideways wheels | fixed |
| Editor | Line wrap toggle (Alt+Z), line numbers, current line, occurrences, whitespace, rulers | present |
| Editor | Indentation guides, matching-bracket highlight (theme's `bracket_match_fg`, bold), View toggles | fixed |
| Editor | Rainbow brackets (View ▸ Rainbow Brackets, on by default as in the editor): each bracket in its nesting depth's colour (`--bracket-rainbow-1`…`6`, from the themes' `bracket_rainbow_N`), depth counted from the file's start for a buffer held whole, strings and comments left out (the line highlighter's spans: a block comment's inner lines are not known), recounted from cached per-line balances after an edit | fixed |
| Editor | Minimap, breadcrumbs | skipped (the editor has neither) |
| Explorer | Sticky ancestors: the folders of the top visible row stay pinned (any UI-kit tree); a click scrolls back to the folder | fixed |
| Explorer | Drag and drop to move files and folders onto a folder (or the root), confirmed; open files follow | fixed |
| Explorer | New file / new folder / refresh / collapse-all buttons in the header (UI kit: `panel.actions`) | fixed |
| Explorer | Show hidden / gitignored files (hidden by default, as the editor; Explorer menu, checked), remembered | fixed |
| Explorer | Multi-selection: Ctrl+click toggles, Shift+click and Shift+Up/Down extend from the anchor, Ctrl+A all, Escape clears (and a pending cut, drawn dimmed); delete, copy, cut, paste, drag and the right-click menu act on the selection (UI kit: a list's `marked` rows) | fixed |
| Explorer | Open, new file / folder, rename, delete, copy / cut / paste, copy path, follow active file, gitignore dimming, keyboard | present |
| Files | Recent files (File ▸ Open Recent, and the file palette with nothing typed) | fixed |
| Files | Close All, Close Others | fixed |
| Files | Save As (the text written through `fs.write`, then opened; overwrite confirmed) | fixed |
| Files | Set line ending (LF / CRLF / CR), reopen or save with an encoding, set language, revert | fixed (server `doc.set`, `doc.reload` with `encoding`) |
| Files | New untitled buffer (Ctrl+N, File ▸ New File): `Untitled-N`, a server document bound to no file (`doc.new`); Save asks for a name (`doc.save_as`, which Save As uses too: the document moves to the new file); closing one with text asks Save / Discard / Cancel; restored on reload while the server keeps its unsaved text | fixed |
| Palette | Commands, files, buffers, go to line; `path:line:col` | present |
| Palette | Go to symbol in the file: the palette's `@` (Ctrl+Shift+O), previewed as selected, Escape goes back; plugins provide prefixes (`fresh.paletteMode`) | fixed |
| Palette | Go to symbol in the workspace: the palette's `%` (the editor has no such mode, and its `#` is buffers), Go ▸ / LSP ▸ Go to Symbol in Workspace…; `workspace/symbol` asked of every running server (`lsp.call` with a `language`) | fixed |
| Navigation | Back / forward, go to definition / references, matching bracket, paragraphs | present |
| Navigation | Next / previous problem (F8 / Shift+F8), its message in the status bar | fixed |
| Navigation | Bookmarks: Ctrl+Shift+0…9 set / clear, Alt+0…9 jump, Bookmarks: List; a gutter digit that moves with edits | fixed |
| Editing | Multi-cursor, selection, undo / redo, comment, duplicate / move line, fold, auto-close, smart home, kill ring | present |
| Editing | Uppercase / lowercase (Alt+U / Alt+L), sort lines, trim trailing whitespace (Edit ▸ Transform) | fixed |
| Editing | Expand / Shrink Selection (Ctrl+Alt+Right / Left; the editor binds no key): word, a string's inside and the string, each bracket pair's inside and the pair, the line's text and the line, indentation blocks, the document — or the language server's `textDocument/selectionRange` where it answers (pyright does not; the structure then); block selection: Alt+Shift+arrows, Alt+drag or a middle-button drag (a cursor a line, screen columns; the middle button never pastes); Transpose Characters (Ctrl+T) and Transpose Lines; keyboard macros: Record Macro… into a register 0–9, F5 stops, F4 plays the last, Play Macro…, List Macros, `● REC` in the status bar (commands and typed or pasted text; not what is typed into prompts) | fixed |
| Search | Find / replace bar with toggles, project search panel | present |
| Search | Find in Selection (and Find / Replace opened over a selection of several lines; the bar's ⊂ toggle), the range shaded (`--search-scope-bg`) and moved by edits; Find Selection Next / Previous (Ctrl+F3 / Ctrl+Shift+F3, Alt+N / Alt+P); Query Replace (Ctrl+Alt+R, or the replace row's ? toggle): at each match y, n, a or !, q or c, wrapping once; the current match drawn over the selection (decorations: `above`) | fixed |
| LSP | Hover, completion, definition, references, rename, code actions, format, symbols, signature help, diagnostics panel | present |
| LSP | Server status (status bar, `LSP: Show Status`) | fixed |
| LSP | Start/Restart and Stop a server (LSP menu, palette, and per server in Show Status; the status bar reads `LSP (off)` while stopped; server ops `lsp.restart` / `lsp.stop` on the workspace's manager), inlay hints (`textDocument/inlayHint` drawn as inline decorations in the line numbers' colour, asked again as edits settle; LSP ▸ Inlay Hints toggles) | fixed |
| Git | Gutter, blame, log, diff, change navigation, branch in status | present |
| Terminal | Multiple, tabs, toggle, keyboard capture (xterm) | present |
| Terminal | Restart the terminal, send the selection (or line) to it | fixed |
| Help | Welcome, keyboard shortcuts (keybinding editor), show log | present |
| Help | Settings screen | skipped (settings are palette toggles in the browser; a settings UI needs the editor's schema) |
| Workspaces | Orchestrator / multi-session management | present: the editor's orchestrator plugin (dock Alt+O, New Workspace, Run Agent, machines, projects, Import Sessions, Workboard, attention) |

In all: 56 rows — 17 present, 37 fixed by this audit, 2 skipped. The nine
the audit first left missing (preview tabs, explorer multi-selection,
scroll sync, rainbow brackets, untitled buffers, workspace symbols, the
rarer editing and search commands, restarting a language server and inlay
hints) were built after it.

## Review: open findings

An independent review of the server and both clients. Fixed: `agent.open`
is gone (an attached editor's files are `fs.call`s, under the trust gate); a `doc.edit` batch is all or none; each local
workspace has its own trust under `--web`/`serve`; every HTTP request needs
the server's token; the editor reloads a buffer whose edit the server
refused; no 2 MB request limit; a page says when its event stream is lost;
terminal input goes in order, binary input as bytes; a client that never
opens its event stream is dropped, and every editor window's client is
pumped (one with no document open let its events pile up); the ordered
operations are one list, the server's, which `hello` gives the browser; the
page does not start without the editor's settings and keymap (no
defaults), the server refuses a malformed `hello`, a plugin's terminal takes
its `title`, `processId` is refused rather than 0, and the plugins the page
does not run are named in the console; switching workspaces is in place
(each workspace the page shows is a window of its own, held by its id;
a preparing window's id is the server's, `window.mint`, and the workspace
opened for it takes it); no request is stamped with the workspace shown:
each names the one it is about, taken as its operation starts (`rpcIn`), a
missed one refused by the server (`bad_request`); a closed workspace's
window goes with its buffers, which the plugins hear closed
(`buffer_closed`) before the window (`window_closed`), as the editor's;
each window's sidebar and explorer are its own, and its layout memory
records its own. Open, most important first:

| Finding | Where | What |
|---|---|---|
| Remote trust kept per session | `host/orchestrator.rs`, `host/registry.rs` | A workspace's trust is its authority's Workspace Trust, the only gate (undecided is Restricted, asked on use). A local one's is the project's, kept in the editor's `trust.json`; a remote one's is its own for the session, and the registry's `trusted` is what brings it back |
| Remote editor's own language servers | `editor_client.rs` `ServerLongRunningSpawner`, `SharedDocs::language_servers` | An editor attached to a server in another process reaches its files (`fs.call`: each `FileSystem` call made by the workspace's filesystem), one-shot processes (`proc.run`, `proc.pipe`), documents and terminals through the server's requests, under its trust gate; `agent.open` is gone. Left: it starts its own language servers over `proc.pipe` (so a workspace has two sets while it is attached). The in-process editor shares the server's as objects (`Workspace::language_servers` hands its manager the server's `LspHandle`s, and `host/lsp.rs` `Shared::route` hands the answers to the last editor attached). A handle cannot cross a process; sharing them over the protocol, with one seam for both editors, is a protocol of its own, not started: the handle's commands on the wire (about 35 `LspCommand`s, sent to a server-side handle by id), what the server's client reports back (about 35 `AsyncMessage::Lsp*` as events to the client that asked, request ids remapped per client, the shared ones to every client), and the handle's state the editor reads synchronously kept in step (initialized, capabilities, `document_version` for versioned edits, pending restarts polled every tick). `lsp.call` (the browser's) answers in `lsp_shapes`' plain shapes, not the editor client's messages, so the editor speaking it would re-implement its client's answer handling |
| Remote signals | `host/terminal.rs` `Terms::signal` | `killpg` reaches the local `ssh`/`docker` process, not the program on the remote host (with `docker exec`, it keeps running) |
| Editing commands the page still does itself | `editing.js`, `view.js` | Word motions, Select Word, smart Home, Tab/Shift+Tab, Backspace's dedent and pair, Toggle Comment, Sort Lines, Enter (edit rules and auto-indent) and the status bar's wording run the editor's code (fresh-core, through the page's WebAssembly module: `text_ops.js`). Left: Delete/Duplicate/Move Line and Transpose (the editor's build events over its buffer and cursors, with no text-level core to share; its Transpose swaps bytes, the page's clusters); Backspace's single step (a code point in the editor, a cluster here); the occurrence highlight's match scan (`view.js`). Enter in a language with a bundled tree-sitter grammar (Go, JSON(C), TypeScript, JavaScript, Templ) indents by the editor's tiers below tree-sitter, which cannot run in the page's module (asking the server, which holds the document, would make Enter wait on it); a fenced code block indents by the buffer's language, not the block's; plugin-registered edit rules, and the `indent`/`dedent` rules of Tab and Shift+Tab, are not applied; a typed closer is not dedented. `{language}` shows the page's language id, not the editor's display name. Stray bytes: see the next row |
| Bytes that are part of no character | `utf8.js`, `wasm.js`, `text_ops.js`, `clusters.js`, `layout.js`, `doc.js` | Only for a file the editor reads as UTF-8 that holds bytes past its first 8 KB that are part of no character (one inside the first 8 KB detects as a legacy encoding, converted on load), and for binary files; one row is any file. The bytes are kept exactly: the wire sends them as themselves, the page holds each as one byte, draws it `<XX>` and steps over it as one, and edits, undo and saving write them back unchanged. What the user meets: (1) Enter on a line holding one adds a plain new line, without the language's edit rules (no comment continuation, no expansion between brackets); (2) Sort Lines refuses a selection including such a line; (3) copy and cut give each such byte as U+FFFD, and so does pasting them back, in the page too (paste reads the system clipboard), so a pasted copy saves U+FFFD where the byte was; (4) any LF file: a lone CR is drawn as a line break, where the terminal editor draws `<0D>`; (5) a binary file: ESC is not drawn `<1B>`; (6) Markdown compose shows such bytes as stray glyphs, not `<XX>`; (7) bytes an edit joins into a character (deleting the byte between `<C3>` and `<A9>`) stay drawn as separate `<XX>` cells until that part of the file is fetched again (the bytes are right); (8) Toggle Read-Only seems to unlock a binary file, but the server refuses each edit and the buffer goes back to its text. In the terminal editor (before this work): word motions can stop in the wrong place beside such bytes. Why: the page holds a stray byte as a lone surrogate (U+DC00 + byte), which every hand-off must translate (the module reads U+001A for it, `forModule`), so text the module builds from it is not the document's, and a call that forgets the translation fails in the page. The fix that closes the row: one reading of bytes in fresh-core (`utf8_chunks`: a character or a stray byte; the control characters drawn `<XX>`, by the line ending) used by the terminal renderer and motions, the server's windows and the module; module calls that take their text as bytes beside their JSON, never inside it; clusters from the module, compose mode's too; a touched line decoded again after an edit; the editor's clipboard and kill ring keeping bytes, the system's lossy; a binary file's read-only state the server's |
| Hand-kept mirrors of Rust in the page | `types/fresh.d.js`, `js/view_state.js` | The replies' types are generated (`types/wire.d.js`, from `protocol/msg.rs`), and the page's edits are moved by the editor's OT through the WebAssembly module. What the server still builds as JSON (`json!`) the page declares itself: the events (`ServerEvent`, `DocOps`, `LoggedOp`), `hello`'s workspace and a workspace's entry (`WorkspaceHello`, `WorkspaceEntry`). Typing those in `msg.rs` would let them be generated too. Requests are not generated: the page writes them as object literals, and `view_state.set`'s `KeptView` is the part of `SerializedFileState` it sends |
| The page's keybinding editor | `plugins/keybindings.js`, `host/orchestrator.rs` `keymap.bind` | It writes a binding to the configuration's `keybindings` as the editor's keybinding editor does (no browser-local bindings are kept). A menu's or a bookmark's command (an action with args) cannot be bound from it, nor a keymap's own binding removed (the editor writes an `unbind` entry); the server writes `/keybindings` to the layer that defines it (the user's unless the project's does), where the editor always writes the user's |
| Find in a plugin's buffer, in the browser | `app/plugins/search.js` | Find runs on the server's documents; a buffer a plugin made in the page has none, so it cannot be searched |
| `createTerminal` placement | `editor_plugins.js` | `direction`, `ratio`, `focus` and `persistent` are not carried (the terminal opens as a tab) |
| A window's explorer state across a reload | `app/plugins/explorer.js` | Whether the explorer is open is each window's own while the page is open (its tree's `panelOpen`), but not remembered for the next visit, as the editor remembers `file_explorer_visible` with its window: the explorer is a page plugin, and the window's layout memory (`LayoutMemory`, which keeps the sidebar's state) has no place a plugin writes to. Every window's explorer opens when the page loads |
| Rows still strings | lists (`git_grep`'s matches), the dock's and the workboard's card indents, search/replace's matches, live grep, the theme editor, `lib/git_history.ts` | A panel's chrome is structure the page lays out (wrapped and elided labels take a row's leftover in both clients, a spacer is one gap, a titled `Divider` is a heading, a field or a filling button takes its row's room; `fieldWidth`, `widthCols` and a tree's `indentCols` are the terminal's). A table is structure too: a tree's `columns` and each row's `cells` are a grid in the page (its header drawn when a column has a title) and the terminal's table; a row's end group (`trailing`: a card's age, a folder's `git`) is placed by each client, tabs are a `Tabs` widget and a button's key its `hint`. Left: a list is still drawn monospace, since a line in it may still be padded into columns (`git_grep`'s); the dock's and the workboard's rows still lead with spaces for their indent, and the dock's `indicatorColumn` is a blank cell; search/replace, live grep, the theme editor and `lib/git_history.ts` still pad their rows into columns and run in the terminal only |
| The workboard's header | `workboard/view.ts` `headerSpec`, `headerFit` | Its lenses are a `Tabs` widget and its tools buttons, each with its key as the editor names it (`getKeybindingLabel`, so a rebind shows); the page wraps the header when it does not fit. The terminal chooses what to show by counting cells (`headerFit`), an estimate of its own drawing. Dialogs' keys (`Esc`, `Enter`, `Ctrl+Enter`) are written as literals, not asked of the editor |
| A plain rule in a terminal dialog | `view/shell/widgets.rs` `Divider` | A titled rule starts after the focus gutter, as rows do; a plain one starts at the box's edge (the dock's spans the dock), so a dialog's footer rule is two cells longer on the left than its section rules |
| Rejection tracker | `fresh-plugin-runtime` `thread.rs` | Reports a rejection as fatal when it happens rather than when unhandled; plugins work round it (`yieldToCaller`) |
| Browser plugin isolation | `editor_plugins.js` | Plugins run with `new Function` in the page and can call `/api` directly |
| `move()` latency | `editor_plugins.js` | Blocked by `waitForState` delays |
| Workspaces no window is on never sleep | `host/orchestrator.rs` `release` | A workspace is held while a connected client works in it (a request of the client named it; the hold ends when the client goes or the workspace is closed), and while it was opened from the dock (`workspace.open`) or started for its agents. The one rule that puts a workspace to sleep is its last editor window going while nothing holds it. So one no window is on (a page woke it, or its last window went while a client worked in it) stays started after every client has gone, until it is closed: sleeping it when its last client goes would need a grace (a page reload is a new client) and a decision about the terminals and agents running in it |
| Remote client transport | `protocol/client.rs` | A TCP connection per request; requests from the editor's threads (`call_here`: terminal input among them) wait, in order, on the client's queue; watches polled |
| Server ops on the UI thread | `editor_client.rs` | Synchronous calls from the editor's render thread |
