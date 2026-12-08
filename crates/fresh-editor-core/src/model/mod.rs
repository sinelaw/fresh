//! Core data model for documents
//!
//! This module contains pure data structures with minimal external dependencies.

pub mod buffer;
pub mod buffer_position;
pub mod composite_buffer;
pub mod control_event;
pub mod coord_map;
pub mod cursor;
pub mod edit;
pub mod encoding;
pub mod encoding_heuristics;
pub mod event;
pub mod filesystem;
pub mod host_path;
pub mod journal;
/// Operational transform: in fresh-core, so the web client's WebAssembly
/// module transforms with it too.
pub use fresh_core::ot;
pub mod piece_tree;
pub mod piece_tree_diff;
pub mod virtual_space;
