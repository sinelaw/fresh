//! The workspace server: the data side of Fresh, shared by its clients.
//!
//! One server per machine holds workspaces — folders on hosts (this
//! machine, an SSH host, a container) — with their files, the unsaved text
//! of open documents and its edit log, terminals, processes and language
//! servers. Clients are thick: the browser client (`web-client/`) and the
//! terminal editor each keep their own buffers, views, undo and plugins, and
//! reach the workspace only through the [`protocol`].
//!
//! - [`host`]: the server itself — workspaces ([`host::orchestrator`]), one
//!   [`host::workspace`] each, documents and their edit log
//!   ([`host::docs`]), terminals, processes, language servers.
//! - [`protocol`]: the messages, typed, and an async client.
//! - [`editor_client`]: the terminal editor as a client — an `Authority` whose
//!   files, processes, language servers and terminals are the server's
//!   (`fresh --workspace-server URL`); `app/shared_docs.rs` keeps its
//!   buffers in step with the server's documents.
//! - `http` (the `web` feature): the server over HTTP, with the web client
//!   (`fresh --web`).

pub mod editor_client;
pub mod editor_fs;
pub mod host;
#[cfg(feature = "web")]
pub mod http;
pub mod protocol;
#[cfg(test)]
mod shared_doc_properties;
