//! The protocol Fresh's clients speak to its workspace server.
//!
//! One server per machine holds workspaces: their files, the unsaved text of
//! open documents with its edit log, processes, terminals and language
//! servers. Clients — the browser client and the terminal editor — are
//! thick: each keeps its own replica of the documents it shows, its own
//! views, undo and plugins, and talks to the server only through this
//! protocol.
//!
//! - [`ot`]: an edit is a sequence of [`ot::Prim`]s made against a document
//!   version; the server orders concurrent edits and transforms late ones,
//!   and every client runs the same transform on its side.
//! - [`msg`]: the requests, replies and events, typed, as they travel as
//!   JSON (`POST /api` with `{op, client, …}`, and Server-Sent Events from
//!   `GET /events?client=ID`, each `{ev, …}`).
//! - `client` (feature `client`): an async client over a plain TCP
//!   connection, with each pipe, terminal and document's events routed to
//!   its own channel.
//!
//! Positions are UTF-8 byte offsets everywhere.

#[cfg(feature = "client")]
pub mod client;
pub mod msg;
pub mod ot;
