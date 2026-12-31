# Plugins

This directory contains production-ready plugins for the editor. Plugins are written in **TypeScript** and run in a sandboxed QuickJS environment (transpiled via oxc_transformer). They are automatically loaded when the editor starts.

## Available Plugins

### Core Plugins

| Plugin | Description |
|--------|-------------|
| `welcome_screen.ts` | The welcome screen: a scrollable onboarding buffer shown when there is nothing else open |
| `welcome.ts` | Plugin-API demo commands (say hello, insert time) |
| `manual_help.ts` | Manual page and keyboard shortcuts display |
| `diagnostics_panel.ts` | LSP diagnostics panel with navigation |
| `lsp_help.ts` | Install instructions when a language server is missing (all languages whose helper only offers install help) |
| `search_replace.ts` | Search and replace functionality |
| `path_complete.ts` | Path completion in prompts |
| `open_in_default_app.ts` | Open in Default App: opens a file in the app this computer uses for its type, from the file explorer's and tabs' right-click menus and the command palette |
| `open_in_file_manager.ts` | Open in File Manager: shows a file's folder, or a folder, in the system's file manager (Explorer, Finder, or the desktop's own), from the file explorer's and tabs' right-click menus and the command palette |

### Orchestrator

| Plugin | Description |
|--------|-------------|
| `orchestrator.ts` | Parallel workspaces and coding-agent sessions: the dock, new-workspace dialog and lifecycle |
| `workboard.ts` | Every Orchestrator workspace on one full-screen board: an attention inbox, project and folder lenses, a self-sorting kanban, and a status-bar beacon. See [`docs/features/workboard.md`](../../../docs/features/workboard.md) |

`orchestrator.ts` wires the plugin together and is its public API; the dock,
the New Workspace form, creating workspaces and the rest are modules in
`orchestrator/`, which the plugin bundles as it does `lib/` (see the code map
at the top of `orchestrator.ts`). The modules keep no module-level mutable
state: each exports a state type and a `create…()` factory, and the entry
builds them all into one context. `workboard.ts` keeps its model, view and
session sources in `workboard/` the same way; they are pure, so they hold no
state at all. A plugin's own folder is copied with it by
the test harness's `copy_plugin`, and left out of an embedded build once the
plugin is precompiled.

### Git Integration

| Plugin | Description |
|--------|-------------|
| `git_grep.ts` | Interactive search through git-tracked files |
| `git_find_file.ts` | Fuzzy file finder for git repositories |
| `git_blame.ts` | Git blame view with commit navigation |
| `git_log.ts` | Git log viewer with history browsing |

### Code Enhancement

| Plugin | Description |
|--------|-------------|
| `todo_highlighter.ts` | Highlights TODO/FIXME/HACK keywords in comments |
| `color_highlighter.ts` | Highlights color codes with their actual colors |
| `find_references.ts` | Find references across the codebase |
| `clangd_support.ts` | Clangd-specific LSP features (switch header/source) |

### Editing Modes

| Plugin | Description |
|--------|-------------|
| `markdown_compose.ts` | Semi-WYSIWYG markdown editing with soft breaks |
| `markdown_toc.ts` | Markdown table of contents as a sidebar section (headings tree, cursor sync, click to jump) |
| `merge_conflict.ts` | 3-way merge conflict resolution |

### Development/Testing

| Plugin | Description |
|--------|-------------|
| `test_view_marker.ts` | Testing utilities for view markers |

---

## Example Plugins

The `examples/` directory contains educational examples demonstrating specific API features:

| Example | Description |
|---------|-------------|
| `hello_world.ts` | Minimal plugin demonstrating command registration |
| `async_demo.ts` | Async process spawning |
| `buffer_query_demo.ts` | Buffer state querying |
| `virtual_buffer_demo.ts` | Creating virtual buffers with text properties |
| `bookmarks.ts` | Bookmark management example |
| `git_grep.ts` | Git grep implementation example |

---

## Plugin Development

For plugin development guides, see:
- **Getting Started:** [`docs/development/plugin-development.md`](../docs/development/plugin-development.md)
- **API Reference:** [`docs/development/plugin-api.md`](../docs/development/plugin-api.md)
- **Examples:** [`examples/README.md`](examples/README.md)
- **Clangd Plugin:** [`clangd_support.md`](clangd_support.md)

