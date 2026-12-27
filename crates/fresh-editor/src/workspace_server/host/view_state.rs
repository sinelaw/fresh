//! A document's view state — its cursors, scroll and folds — kept as the
//! editor keeps it, so a client that opens the document again (a reloaded
//! browser) puts it back where it was.
//!
//! A file's is kept per machine and file (`PersistedFileWorkspace`: `file_states/` in
//! the data folder of the server's machine, the terminal editor's own
//! store), so a terminal editor on the same machine reads the same state.
//! An untitled document's is kept as the editor keeps an unnamed buffer's
//! for hot exit: by its unsaved text's recovery entry (`__unnamed__<id>`),
//! written once it has one and read when the entry brings the document
//! back ([`super::recovery`]), so it comes back with its text.
//!
//! The format is the editor's `SerializedFileState`. A client sends its
//! cursors, scroll and folds; what it keeps of a fold is resolved here, by
//! the editor's code, against the document's text: the header line's text is
//! recorded when it is written and checked (the fold moved with it, or
//! dropped) when it is read, as the editor restores a workspace's folds.

use crate::app::workspace::resolve_saved_fold;
use crate::services::authority::Machine;
use crate::view::folding::fold_header_text;
use crate::workspace::{PersistedFileWorkspace, SerializedFileState, SerializedFoldRange};
use crate::workspace_server::host::docs::Doc;
use fresh_editor_core::model::buffer::Buffer;
use std::path::Path;

/// The state kept for document `d`, resolved against its text: its file's
/// (none kept, or the file is one of `ephemeral`, the editor's
/// `ephemeral_file_patterns`: none), from the store in `data_dir`; an
/// untitled one's own.
pub fn read(
    data_dir: &Path,
    machine: &Machine,
    ephemeral: &[String],
    d: &Doc,
) -> Option<SerializedFileState> {
    let state = match d.origin.path() {
        Some(path) => PersistedFileWorkspace::load_in(data_dir, machine, path, ephemeral)?,
        None => d.view.clone()?,
    };
    Some(resolve(state, &d.buffer))
}

/// `state` as it applies to the text `buffer`: positions clamped to the
/// text, each fold on the line its header is now on, or dropped.
fn resolve(mut state: SerializedFileState, buffer: &Buffer) -> SerializedFileState {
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
    state
}

/// Keep `state` for document `d`, each fold's header text taken from its
/// text: a file's in the store in `data_dir` (an ephemeral one's is not
/// kept), an untitled one's on the document, for its recovery entry to keep
/// ([`super::recovery::Recovery::keep_view`]).
pub fn write(
    data_dir: &Path,
    machine: &Machine,
    ephemeral: &[String],
    d: &mut Doc,
    mut state: SerializedFileState,
) -> std::io::Result<()> {
    for f in &mut state.folds {
        f.header_text = fold_header_text(&d.buffer, f.header_line);
    }
    match d.origin.path() {
        Some(path) => {
            // A client sends its cursors, scroll and folds; the document's
            // paragraph direction, set in the editor, stays as kept.
            if state.paragraph_direction.is_none() {
                state.paragraph_direction =
                    PersistedFileWorkspace::load_in(data_dir, machine, path, ephemeral)
                        .and_then(|kept| kept.paragraph_direction);
            }
            PersistedFileWorkspace::save_in(data_dir, machine, path, state, ephemeral)
        }
        None => {
            d.view = Some(state);
            Ok(())
        }
    }
}
