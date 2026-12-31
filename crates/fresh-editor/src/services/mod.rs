//! Asynchronous services and external integrations
//!
//! This module contains all code that deals with external processes,
//! I/O, and async operations.

pub mod async_bridge;
pub mod authority;
pub mod clipboard;
pub mod completion;
/// Running code whose panic is an error, not the end of the editor.
pub mod contained_panic;
pub mod disk_change;
pub use fresh_editor_core::counters;
pub mod editorconfig;
pub mod env_provider;
#[cfg(unix)]
pub mod fd_wait;
pub mod file_watcher;
pub mod fs;
/// Git's ignore rules, as git applies them (the explorer, file finding).
pub mod gitignore;
#[cfg(target_os = "linux")]
pub use fresh_input_parser::gpm;
/// Outbound HTTP(S); the only place `ureq`/TLS is used (gated by `http`).
pub mod http;
/// GIF, JPEG, WebP and BMP to pixels: the only place `image` is used.
#[cfg(feature = "image-formats")]
pub mod image_decode;
/// The typesetter "Export…" makes PDFs and previews with.
#[cfg(feature = "pdf-export")]
pub mod typeset;
pub use fresh_editor_core::log_dirs;
pub mod lsp;
pub use fresh_editor_core::packages;
pub mod diff_baseline;
pub mod plugins;
pub mod program_resume;
/// The project's file list, shared by Quick Open and project search.
pub mod project_files;
pub mod project_search;
pub use fresh_editor_core::process_hidden;
// Lives in `fresh-editor-core`: the impl blocks hang off `types::ProcessLimits`,
// which is defined down there.
pub use fresh_editor_core::process_limits;
pub mod recovery;
pub mod release_checker;
pub mod remote;
/// Owning handles to a Tokio runtime (see [`runtime::LiveRuntime`]).
pub mod runtime;
pub mod signal_handler;
pub mod status_log;
pub mod stderr_redirect;
pub mod stdin_spool;
pub mod styled_html;
pub mod telemetry;
pub mod terminal;
pub mod terminal_modes;
pub mod terminal_title;
pub mod time_source;
pub mod tracing_setup;
/// Moving to the trash: the file explorer's removal, in both clients.
#[cfg(feature = "runtime")]
pub mod trash;
#[cfg(all(unix, feature = "runtime"))]
pub mod tty_input;
pub mod warning_log;
pub mod workspace_trust;
