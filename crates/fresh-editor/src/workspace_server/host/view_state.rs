//! A file's view state — its cursors, scroll and folds — kept as the editor
//! keeps it per file (`PersistedFileWorkspace`: `file_states/` in the data
//! folder of the server's machine, the terminal editor's own store), so a
//! client that opens the file again (a reloaded browser) puts it back where
//! it was, and a terminal editor on the same machine reads the same state.
//!
//! The format is the editor's `SerializedFileState`. A client sends its
//! cursors, scroll and folds; what it keeps of a fold is resolved here, by
//! the editor's code, against the document's text: the header line's text is
//! recorded when it is written and checked (the fold moved with it, or
//! dropped) when it is read, as the editor restores a workspace's folds.

use crate::app::workspace::resolve_saved_fold;
use crate::view::folding::fold_header_text;
use crate::workspace::{PersistedFileWorkspace, SerializedFileState, SerializedFoldRange};
use fresh_editor_core::model::buffer::Buffer;
use std::path::Path;

/// The state kept for the file at `path` (none kept, or the file is one of
/// `ephemeral`, the editor's `ephemeral_file_patterns`: none), resolved
/// against its text `buffer`: positions clamped to the text, each fold on
/// the line its header is now on, or dropped.
pub fn read(
    data_dir: &Path,
    ephemeral: &[String],
    path: &Path,
    buffer: &Buffer,
) -> Option<SerializedFileState> {
    let mut state = PersistedFileWorkspace::load_in(data_dir, path, ephemeral)?;
    let len = buffer.len();
    for c in std::iter::once(&mut state.cursor).chain(state.additional_cursors.iter_mut()) {
        c.position = c.position.min(len);
        c.anchor = c.anchor.map(|a| a.min(len));
    }
    state.scroll.top_byte = state.scroll.top_byte.min(len);
    state.folds = state
        .folds
        .iter()
        .filter_map(|f| {
            let (header_line, end_line, _) = resolve_saved_fold(buffer, f)?;
            Some(SerializedFoldRange {
                header_line,
                end_line,
                placeholder: f.placeholder.clone(),
                header_text: f.header_text.clone(),
            })
        })
        .collect();
    Some(state)
}

/// Keep `state` for the file at `path` (an ephemeral one's is not kept),
/// each fold's header text taken from the document's text `buffer`.
pub fn write(
    data_dir: &Path,
    ephemeral: &[String],
    path: &Path,
    buffer: &Buffer,
    mut state: SerializedFileState,
) -> std::io::Result<()> {
    for f in &mut state.folds {
        f.header_text = fold_header_text(buffer, f.header_line);
    }
    PersistedFileWorkspace::save_in(data_dir, path, state, ephemeral)
}
