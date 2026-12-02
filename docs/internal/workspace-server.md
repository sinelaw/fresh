# The workspace server

> **Status: built.** One server, inside `fresh-editor`, holds a workspace's
> documents, files, processes, terminals and language servers. The web client
> is a thick client of it, and the terminal editor is another. Where this
> disagrees with the source, the source is authoritative.

## Where it lives

Everything is in the `fresh-editor` crate; there is no separate server or
protocol crate.

| Path | What |
|---|---|
| `src/workspace_server/host/` | The server: the orchestrator (workspaces, machines, the registry), a workspace's session (documents, terminals, processes, language servers, file watches), the hub that pushes events to clients |
| `src/workspace_server/protocol/` | The protocol: typed messages (`msg.rs`), the OT primitives (`fresh_editor_core::model::ot`, re-exported), and an async Rust client (`client.rs`) that reaches a server over HTTP or in the same process |
| `src/workspace_server/authority.rs` | The terminal editor as a client: an `Authority` whose files, processes, terminals and documents go through a server, and `share_documents` for an editor that keeps its own disk access and shares only its documents |
| `src/workspace_server/http.rs` | The server over HTTP (`web` feature): `POST /api`, `GET /events` (Server-Sent Events), the web client's files and highlighter |
| `src/app/shared_docs.rs` | The editor's side of a shared document: the buffer's edit journal sent to the server one edit at a time, other clients' edits applied to the buffer |
| `web-client/` | The thick web client (`app/`), its Playwright suite (`e2e/`), and the part of `build.rs` that embeds it and builds its highlighter (`fresh-highlight-wasm`) for `wasm32-unknown-unknown` |

## The ways it runs

| Command | What runs |
|---|---|
| `fresh --cmd serve [--port N] [DIR]` | The server alone, over HTTP, with the web client (`web` feature). `--ssh`, `--container` and `--agent` put the workspace on another host |
| `fresh --web [ADDR]` | The session daemon on a server in the same process, serving it over HTTP (Fresh Desktop runs this). Browsers and `fresh -a` terminals share the session's documents. The server runs the language servers the browsers use, and keeps its registry per session (`orchestrator-session-<name>.json`), so the next launch for the directory finds its workspaces whatever port it serves on |
| `fresh --workspace-server ADDR` | The terminal editor as a client of a running server: files and processes through the server's agent pipe, terminals as server terminals, documents shared |
| `FRESH_LOCAL_SERVER=1 fresh` | Local mode on a server in the process, as a library (no port): the editor's documents, saves, disk following, terminals and language servers are the server's. Opt-in until it is the default; the `test local mode on the workspace server` CI job runs the editor's tests this way |

One set of language servers runs per workspace, the server's. An editor in
the same process attaches its language-server manager to it
(`LspManager::attach`): it asks the server for a language's servers, and
the server tells them of its documents' opens, edits, saves and closes, so
the editor sends none of its own for a shared document
(`Window::lsp_synced_by_server`).

## Documents

The server sequences each document's edits. A client sends an edit against
the version it has (`doc.edit {doc, base, ops}`); the server transforms it
over the edits made since and broadcasts the result (`doc.ops`), the sender's
included, which is how a client learns its edit landed. The terminal editor
keeps one edit in flight per document, and applies other clients' edits to
its buffer without recording them for undo, so undo stays the user's own.

## Known gaps

- Files whose text is not UTF-8, and huge files (read as they are viewed),
  are not shared: the editor reads and writes them itself.
- Saving through a server in another process (`--workspace-server`): the
  sudo prompt (in local mode on the server the editor's prompt takes the
  server's refusal as its own).
- No reconnection: a client whose server goes away keeps its buffers but no
  longer shares them.
- The agent behind `--workspace-server` needs `python3` on the server's host.
