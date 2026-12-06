//! The protocol the workspace server's clients speak.
//!
//! - [`msg`]: the requests, replies and events, typed, as they travel as
//!   JSON (`POST /api` with `{op, client, …}`, and Server-Sent Events from
//!   `GET /events?client=ID`, each `{ev, …}`).
//! - [`client`]: an async client over a plain TCP connection, with each
//!   pipe, terminal and document's events routed to its own channel.
//! - [`fs`]: the editor's `FileSystem` as one request (`fs.call`), each of
//!   its methods a call the workspace's filesystem answers.
//! - [`ot`]: an edit is a sequence of [`ot::Prim`]s made against a document
//!   version; the server orders concurrent edits and transforms late ones,
//!   and every client runs the same transform on its side (the browser
//!   through its WebAssembly module, `ot_rebase`).
//!
//! Positions are UTF-8 byte offsets everywhere.

pub mod client;
pub mod fs;
#[cfg(feature = "ts")]
pub mod wire_types;

// `#[derive(TS)]` describes a wire type for the web client's
// (`wire_types`). With the `ts` feature it is ts-rs's derive; without it, a
// no-op stand-in that accepts the same `#[ts(...)]` attributes.
#[cfg(not(feature = "ts"))]
pub(crate) use fresh_plugin_api_macros::TS;
#[cfg(feature = "ts")]
pub(crate) use ts_rs::TS;
pub mod msg;
pub use crate::model::ot;
