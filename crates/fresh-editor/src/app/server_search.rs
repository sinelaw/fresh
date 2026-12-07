//! A plugin's project search (`beginSearch`, `grepProject`), made by the
//! workspace server (`search.begin`): the one project search, which the
//! browser's plugins use too. Its matches come back as `search.found`
//! events, taken each tick into the plugin's handle, each attributed to
//! this window's buffer of the document the server names (0: none here).
//!
//! The server searches the workspace's files and its documents as they are
//! (every edit made here is sent and acknowledged first). A buffer of the
//! editor's own that is no document of it — an unnamed buffer before it is
//! first saved, a plugin's virtual buffer — is in neither, so a project
//! search does not see it, in the browser or here; a search of that buffer
//! alone (`beginSearch` with `bufferId`, `searchBuffer`) does.

use std::sync::atomic::Ordering;
use std::sync::Arc;

use fresh_core::api::{JsCallbackId, SearchHandleState};
use fresh_core::{BufferId, WindowId};

use super::Editor;
use crate::model::filesystem::FileSearchOptions;
use crate::workspace_server::editor_client::SharedDocs;
use crate::workspace_server::protocol::msg::{self, Event};

/// A project search the workspace server is making for a plugin.
pub(crate) struct ServerSearch {
    /// The window it was started in: its buffers are what the matches name.
    window: WindowId,
    docs: Arc<SharedDocs>,
    /// The server's id for it (this client's).
    search: u64,
    events: tokio::sync::mpsc::UnboundedReceiver<Event>,
    /// Where its matches go; its cancel flag stops it.
    handle: Arc<SearchHandleState>,
    /// The server was told to stop it.
    cancel_sent: bool,
    /// `grepProject`: the callback settled with its first `max` matches once
    /// it is done.
    settle: Option<(JsCallbackId, usize)>,
}

impl Editor {
    /// Have the active window's workspace server search the project for
    /// `pattern` (`file_glob` limiting the files), its matches going to
    /// `handle`; `source`'s document, if the buffer is one, is searched
    /// first. With `settle`, the callback gets every match (up to `max`)
    /// once it is done. An error when it cannot start.
    pub(crate) fn begin_server_search(
        &mut self,
        pattern: String,
        opts: FileSearchOptions,
        file_glob: String,
        source: Option<BufferId>,
        handle: Arc<SearchHandleState>,
        settle: Option<(JsCallbackId, usize)>,
    ) -> Result<(), String> {
        let window = self.active_window.clone();
        let docs = self
            .active_window()
            .authority()
            .shared_docs
            .clone()
            .ok_or_else(|| "the workspace is not connected".to_string())?;
        // What the server searches is what this window shows.
        if !self.settle_shared_docs(window.clone()) {
            return Err("the workspace server did not take this window's edits".to_string());
        }
        let source_doc = source
            .and_then(|b| self.active_window().shared_doc_of_buffer(b))
            .map(|(_, doc)| doc);
        self.next_server_search += 1;
        let search = self.next_server_search;
        let events = docs
            .begin_search(msg::SearchBegin {
                search,
                pattern,
                fixed: opts.fixed_string,
                case: opts.case_sensitive,
                whole: opts.whole_word,
                // 0: every match.
                max: if opts.max_matches == usize::MAX {
                    0
                } else {
                    opts.max_matches
                },
                glob: file_glob,
                doc: None,
                source_doc,
            })
            .map_err(|e| format!("{e:#}"))?;
        self.server_searches.push(ServerSearch {
            window,
            docs,
            search,
            events,
            handle,
            cancel_sent: false,
            settle,
        });
        Ok(())
    }

    /// Take what the workspace server found since the last tick into each
    /// search's handle, tell it of the searches cancelled, and settle the
    /// `grepProject`s that are done. Whether any search ended.
    pub(crate) fn process_server_searches(&mut self) -> bool {
        let mut ended = false;
        let mut i = 0;
        while i < self.server_searches.len() {
            let s = &mut self.server_searches[i];
            let cancelled = s.handle.cancel.load(Ordering::Relaxed);
            if cancelled && !s.cancel_sent {
                s.cancel_sent = true;
                s.docs.cancel_search(s.search);
            }
            let mut found = Vec::new();
            let mut done = None;
            while let Ok(ev) = s.events.try_recv() {
                if let Event::SearchFound(f) = ev {
                    found.extend(f.matches);
                    if f.done {
                        done = Some((f.truncated, f.error));
                        break;
                    }
                }
            }
            let window = self.windows.get(&s.window);
            for m in &mut found {
                m.buffer_id = window
                    .and_then(|w| w.buffer_of_shared_doc(m.buffer_id as u64))
                    .map_or(0, |b| b.0);
            }
            {
                let mut state = match s.handle.state.lock() {
                    Ok(state) => state,
                    Err(poisoned) => poisoned.into_inner(),
                };
                state.total_seen += found.len();
                state.pending.extend(found);
                if let Some((truncated, error)) = &done {
                    state.truncated = *truncated;
                    state.error = error.clone();
                    state.done = true;
                }
            }
            let Some((_, error)) = done else {
                i += 1;
                continue;
            };
            let s = self.server_searches.swap_remove(i);
            s.docs.end_search(s.search);
            ended = true;
            if let Some((callback, max)) = s.settle {
                self.settle_grep(callback, &s.handle, max, cancelled, error);
            }
        }
        ended
    }

    /// Settle `grepProject`'s `callback` with `handle`'s matches (the
    /// first `max`). One superseded before it finished settles as an error,
    /// not with the matches it happened to reach.
    fn settle_grep(
        &mut self,
        callback: JsCallbackId,
        handle: &SearchHandleState,
        max: usize,
        cancelled: bool,
        error: Option<String>,
    ) {
        let manager = self.plugin_manager.read().unwrap();
        if cancelled {
            manager.reject_callback(
                callback,
                "grepProject superseded by a newer call from this plugin".to_string(),
            );
            return;
        }
        if let Some(error) = error {
            manager.reject_callback(callback, error);
            return;
        }
        let mut results = match handle.state.lock() {
            Ok(mut s) => std::mem::take(&mut s.pending),
            Err(poisoned) => std::mem::take(&mut poisoned.into_inner().pending),
        };
        results.truncate(max);
        let json = serde_json::to_string(&results).unwrap_or_else(|_| "[]".to_string());
        manager.resolve_callback(callback, json);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::input::keybindings::Action;
    use crate::model::filesystem::Canonical;
    use crate::test_api::EditorTestApi;
    use std::time::{Duration, Instant};

    /// A project search from the editor is the workspace server's: it sees
    /// a file buffer's unsaved edit (sent to the server first), names the
    /// editor's buffer for its matches, and finds what is only on disk.
    #[test]
    fn a_project_search_is_made_by_the_server_on_what_the_editor_shows() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        std::fs::write(root.join("open.txt"), "hello\n").unwrap();
        std::fs::write(root.join("closed.txt"), "NEEDLE on disk\n").unwrap();
        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let mut ed = Editor::for_test(
            fresh_editor_core::config::Config::default(),
            80,
            24,
            Some(root.clone()),
            crate::workspace_server::editor_client::start_server(&dirs.data_dir),
            dirs,
            crate::view::color_support::ColorCapability::TrueColor,
            Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap();
        let buffer = ed.open_file(&root.join("open.txt")).unwrap();
        for c in "NEEDLE ".chars() {
            ed.dispatch(Action::InsertChar(c));
        }

        let handle = Arc::new(SearchHandleState::new());
        ed.begin_server_search(
            "NEEDLE".to_string(),
            FileSearchOptions {
                fixed_string: true,
                case_sensitive: true,
                whole_word: false,
                max_matches: 100,
            },
            String::new(),
            Some(buffer),
            Arc::clone(&handle),
            None,
        )
        .unwrap();
        let end = Instant::now() + Duration::from_secs(15);
        while !handle.state.lock().unwrap().done && Instant::now() < end {
            crate::app::editor_tick(&mut ed, || Ok(())).unwrap();
            std::thread::sleep(Duration::from_millis(10));
        }
        let state = handle.state.lock().unwrap();
        assert!(state.done, "the search ended");
        assert_eq!(state.error, None);
        let mut found: Vec<(String, usize)> = state
            .pending
            .iter()
            .map(|m| {
                let name = std::path::Path::new(&m.file).file_name().unwrap();
                (name.to_string_lossy().into_owned(), m.buffer_id)
            })
            .collect();
        found.sort();
        assert_eq!(
            found,
            [
                ("closed.txt".to_string(), 0),
                ("open.txt".to_string(), buffer.0)
            ]
        );
    }
}
