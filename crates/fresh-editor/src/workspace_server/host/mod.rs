//! The workspace server: workspaces on hosts, and everything a client
//! shares in them. See the crate's `web-client/README.md` for the protocol
//! and behaviour in full.

// The results the server lets go are an event to a client that may have
// gone (its stream ended: it is forgotten anyway) and best-effort cleanup on
// a host (a process that already ended, a pid file already removed), so the
// crate's rule against dropping a `#[must_use]` value does not hold here.
#![allow(clippy::let_underscore_must_use)]

pub mod assets;
pub mod authority;
pub mod baselines;
pub mod composites;
pub mod detection;
#[macro_use]
pub mod error;
pub mod docs;
#[cfg(all(test, feature = "web"))]
mod e2e;
pub mod explorer;
pub mod fs_calls;
pub mod help;
pub mod hub;
pub mod images;
pub mod languages;
pub mod lsp;
pub mod lsp_edit;
pub mod lsp_shapes;
pub mod orchestrator;
pub mod plugins;
pub mod process;
pub mod recovery;
pub mod registry;
pub mod root;
pub mod scratch;
pub mod search;
pub mod session_config;
pub mod settings;
pub mod settings_ui;
pub mod skins;
pub mod terminal;
pub mod themes;
pub mod typeset;
pub mod view_state;
pub mod workspace;
