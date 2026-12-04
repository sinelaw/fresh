//! Off-loop plugin work: the capability-handle side of the plugin command
//! surface.
//!
//! Everything in this module runs on the tokio runtime, never on the editor
//! thread. That is enforced by construction rather than by discipline: the
//! module deliberately does not import `Editor`/`EditorApp`, so a handler
//! written here *cannot* reach editor state, and the only way to affect the
//! UI is to post an [`AsyncMessage`] back to the main loop. Adding a
//! blocking handler to the editor thread is therefore a visible choice —
//! either it lands here with a capability handle, or the frame-budget guard
//! in `plugin_dispatch` names it as the offender.
//!
//! The editor-thread half of each command is limited to bounded state
//! snapshotting (see `prepare_project_search`): collect what only the editor
//! thread can see, hand it to a handler here, return immediately.

use fresh_editor_core::model::host_path::AsHostPath;
use std::path::PathBuf;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::Arc;

use fresh_core::api::{JsCallbackId, PluginAsyncMessage, SearchHandleState};

use crate::services::project_search::{project_search, ProjectSearch};

use crate::model::filesystem::FileSystem;
use crate::services::async_bridge::AsyncMessage;
use crate::services::runtime::LiveRuntime;

/// Capability handle for plugin work that must not run on the editor thread.
///
/// Holds exactly the authority a handler needs — a filesystem and the return
/// path to the main loop. Notably absent: anything that can read or mutate
/// editor state, and — deliberately — the runtime.
///
/// The capability is moved *into* the spawned task, and an owning
/// [`LiveRuntime`] in here would therefore keep the runtime up for as long as
/// the task runs. Nothing cancels off-loop work at teardown (there is no
/// `Drop for Editor`, and nobody trips `grep_project_cancel`), so the editor's
/// runtime being dropped is the only thing that stops an in-flight
/// `grepProject`: keep it here and a project-wide grep would carry on against
/// a filesystem and an `async_bridge` nobody is reading, one request timeout
/// per file, holding a dropped runtime's threads alive.
/// The runtime is passed to the entry points below instead, which is all that
/// is needed to prove it is alive at the moment of spawning.
pub(crate) struct OffLoop {
    pub filesystem: Arc<dyn FileSystem + Send + Sync>,
    pub sender: std::sync::mpsc::Sender<AsyncMessage>,
    /// Set when nobody is waiting for the work any more. It is the machine
    /// handle's flag (`OpenMachine::cancel`), so closing the handle stops the
    /// work. Work with no handle gets a flag nothing ever sets.
    pub cancel: Arc<AtomicBool>,
}

impl OffLoop {
    /// Settle a JS callback from off-loop code. Always call exactly once per
    /// request — a plugin `await`ing the promise hangs forever otherwise.
    fn settle(&self, callback_id: JsCallbackId, result: Result<String, String>) {
        // A send error means the editor is shutting down — nothing left to
        // settle into.
        if self
            .sender
            .send(AsyncMessage::Plugin(PluginAsyncMessage::OffLoopSettled {
                callback_id: callback_id.as_u64(),
                result,
            }))
            .is_err()
        {
            tracing::debug!("off-loop callback dropped: editor gone");
        }
    }
}

/// One `walkTree` request.
pub(crate) struct WalkTreeRequest {
    pub root: PathBuf,
    pub skip_dirs: Vec<String>,
    pub include_hidden: bool,
    pub include_dirs: bool,
    pub max_depth: usize,
    pub max_entries: usize,
    pub callback_id: JsCallbackId,
}

/// Walk a subtree in one call and hand the entries back as JSON. Uses
/// `spawn_blocking` because `FileSystem` is synchronous and a remote one
/// blocks on its transport.
pub(crate) fn walk_tree(runtime: &LiveRuntime, cap: OffLoop, req: WalkTreeRequest) {
    runtime.spawn_blocking(move || {
        let WalkTreeRequest {
            root,
            skip_dirs,
            include_hidden,
            include_dirs,
            max_depth,
            max_entries,
            callback_id,
        } = req;

        let skip: Vec<&str> = skip_dirs.iter().map(String::as_str).collect();
        // One over the cap, so truncation is observed rather than inferred.
        let probe = max_entries.saturating_add(1);
        let opts = crate::model::filesystem::WalkOptions {
            skip_dirs: &skip,
            include_hidden,
            include_dirs,
            max_depth,
            max_entries: probe,
        };

        let cancel = Arc::clone(&cap.cancel);
        let mut entries: Vec<serde_json::Value> = Vec::new();
        let walked = cap
            .filesystem
            .walk(root.as_host(), &opts, &cancel, &mut |entry| {
                entries.push(serde_json::json!({
                    "path": entry.path.to_wire_string(),
                    "rel": entry.rel,
                    "kind": match entry.entry_type {
                        crate::model::filesystem::EntryType::Directory => "dir",
                        crate::model::filesystem::EntryType::Symlink => "symlink",
                        crate::model::filesystem::EntryType::File => "file",
                    },
                    "mtime": entry
                        .metadata
                        .modified
                        .and_then(|t| t.duration_since(std::time::UNIX_EPOCH).ok())
                        .map_or(0, |d| d.as_secs()),
                    "size": entry.metadata.size,
                }));
                true
            });

        let result = match walked {
            Ok(()) => {
                let truncated = entries.len() > max_entries;
                entries.truncate(max_entries);
                serde_json::to_string(&serde_json::json!({
                    "entries": entries,
                    "truncated": truncated,
                }))
                .map_err(|err| format!("could not serialise walk: {err}"))
            }
            Err(err) => Err(format!("{}: {err}", root.display())),
        };
        cap.settle(callback_id, result);
    });
}

/// One `discoverSubRepos` request.
pub(crate) struct DiscoverSubReposRequest {
    pub root: PathBuf,
    pub max_depth: u32,
    pub callback_id: JsCallbackId,
}

/// Find the git repos nested below `root` — the same scan the index watcher
/// uses ([`super::git_index::find_sub_repos`]) — and hand their paths back as
/// a JSON array. A plugin that ran this walk itself, with `readDir` and
/// `fileExists`, held the plugin thread for the whole walk, and every
/// editor-thread request to that thread waited behind it (#3922).
pub(crate) fn discover_sub_repos(
    runtime: &LiveRuntime,
    cap: OffLoop,
    req: DiscoverSubReposRequest,
) {
    runtime.spawn_blocking(move || {
        let DiscoverSubReposRequest {
            root,
            max_depth,
            callback_id,
        } = req;
        let repos: Vec<String> = super::git_index::find_sub_repos(
            cap.filesystem.as_ref(),
            &root,
            max_depth,
            &cap.cancel,
        )
        .into_iter()
        .map(|path| path.to_string_lossy().into_owned())
        .collect();
        // A cancelled scan stopped early: its list would read as complete.
        let result = if cap.cancel.load(Ordering::Relaxed) {
            Err(format!("{}: scan cancelled", root.display()))
        } else {
            serde_json::to_string(&repos).map_err(|err| format!("could not serialise repos: {err}"))
        };
        cap.settle(callback_id, result);
    });
}

/// One `readFilePrefixes` request: many bounded reads in a single call.
pub(crate) struct ReadPrefixesRequest {
    /// `(path, max_bytes)` pairs.
    pub requests: Vec<(PathBuf, usize)>,
    pub callback_id: JsCallbackId,
}

/// Read the first `max_bytes` of each path in one call. A failure is reported
/// per path, so one unreadable file does not lose the batch.
pub(crate) fn read_file_prefixes(runtime: &LiveRuntime, cap: OffLoop, req: ReadPrefixesRequest) {
    runtime.spawn_blocking(move || {
        let ReadPrefixesRequest {
            requests,
            callback_id,
        } = req;

        // Checked between files: each one may be a round trip on a remote machine.
        let results: Vec<serde_json::Value> = requests
            .into_iter()
            .take_while(|_| !cap.cancel.load(Ordering::Relaxed))
            .map(|(path, max_bytes)| {
                // Never ask for more than the file holds: a ranged read may use
                // `read_exact`, which fails on a short file.
                let wanted = cap
                    .filesystem
                    .metadata(path.as_host())
                    .map(|meta| max_bytes.min(meta.size as usize))
                    .unwrap_or(max_bytes);
                let read = if wanted == 0 {
                    Ok(Vec::new())
                } else {
                    cap.filesystem.read_range(path.as_host(), 0, wanted)
                };
                match read {
                    Ok(bytes) => serde_json::json!({
                        "path": path.to_string_lossy(),
                        "text": String::from_utf8_lossy(&bytes),
                    }),
                    Err(err) => serde_json::json!({
                        "path": path.to_string_lossy(),
                        "error": err.to_string(),
                    }),
                }
            })
            .collect();

        cap.settle(
            callback_id,
            serde_json::to_string(&results)
                .map_err(|err| format!("could not serialise reads: {err}")),
        );
    });
}

/// One `runOnTarget` request.
pub(crate) struct RunOnTargetRequest {
    pub program: String,
    pub args: Vec<String>,
    pub cwd: Option<String>,
    /// Stream stdout into this file; `stdout` then resolves empty.
    pub stdout_to: Option<PathBuf>,
    /// Fired by the handle's `kill()`: the child is killed and the run
    /// settles with its killed status.
    pub kill_rx: tokio::sync::oneshot::Receiver<()>,
    pub spawner: Arc<dyn crate::services::remote::ProcessSpawner>,
    pub callback_id: JsCallbackId,
}

/// Run a command through the authority's spawner, so a remote machine runs it
/// there. A non-zero exit is data, not an error, and so is a command that
/// could not be started at all (the program missing, the cwd gone): it
/// settles with code -1 and the reason as its stderr, as `spawnProcess` did,
/// so a caller never has a rejection to forget to catch.
pub(crate) fn run_on_target(runtime: &LiveRuntime, cap: OffLoop, req: RunOnTargetRequest) {
    runtime.spawn(async move {
        let RunOnTargetRequest {
            program,
            args,
            cwd,
            stdout_to,
            kill_rx,
            spawner,
            callback_id,
        } = req;

        let (code, stdout, stderr) = match spawner
            .spawn_cancellable(program.clone(), args, cwd, stdout_to, kill_rx)
            .await
        {
            Ok(out) => (out.exit_code, out.stdout, out.stderr),
            Err(err) => (-1, String::new(), format!("{program}: {err}")),
        };
        let result = serde_json::to_string(&serde_json::json!({
            "code": code,
            "stdout": stdout,
            "stderr": stderr,
        }))
        .map_err(|err| format!("could not serialise command result: {err}"));
        cap.settle(callback_id, result);
    });
}

/// One `machineEnv` request for a machine that has to be asked.
pub(crate) struct RemoteEnvRequest {
    pub names: Vec<String>,
    pub spawner: Arc<dyn crate::services::remote::ProcessSpawner>,
    pub callback_id: JsCallbackId,
}

/// Read environment variables from a remote machine with one `printenv`.
/// A machine without `printenv` reports nothing, the same as an unset name.
pub(crate) fn remote_env(runtime: &LiveRuntime, cap: OffLoop, req: RemoteEnvRequest) {
    runtime.spawn(async move {
        let RemoteEnvRequest {
            names,
            spawner,
            callback_id,
        } = req;

        let result = match spawner
            .spawn("printenv".to_string(), Vec::new(), None)
            .await
        {
            Ok(out) if out.exit_code == 0 => {
                Ok(serde_json::Value::Object(parse_printenv(&out.stdout, &names)).to_string())
            }
            // No `printenv`, or it failed: report nothing rather than guessing.
            Ok(_) | Err(_) => Ok(serde_json::Value::Object(serde_json::Map::new()).to_string()),
        };
        cap.settle(callback_id, result);
    });
}

/// Pick `names` out of `printenv` output. A line without `=` is a newline
/// inside the previous value: `printenv` writes values verbatim.
fn parse_printenv(stdout: &str, names: &[String]) -> serde_json::Map<String, serde_json::Value> {
    let wanted: std::collections::HashSet<&str> = names.iter().map(String::as_str).collect();
    let mut found = serde_json::Map::new();
    // The variable a continuation line belongs to, if we kept it.
    let mut open: Option<String> = None;
    for line in stdout.lines() {
        match line.split_once('=') {
            Some((name, value)) if wanted.contains(name) => {
                found.insert(
                    name.to_string(),
                    serde_json::Value::String(value.to_string()),
                );
                open = Some(name.to_string());
            }
            // Not asked about: its continuation lines are not ours either.
            Some(_) => open = None,
            None => {
                if let Some(name) = open.as_ref() {
                    if let Some(serde_json::Value::String(v)) = found.get_mut(name) {
                        v.push('\n');
                        v.push_str(line);
                    }
                }
            }
        }
    }
    found
}

/// A [`project_search`] whose matches settle one JS callback when it is
/// done: `grepProject`. A search superseded before it finished (its cancel
/// flag set by a newer one from the same plugin) settles as an error rather
/// than with the arbitrary prefix of matches it had reached; one stopped by
/// `max_results` is complete.
pub(crate) fn grep_project(
    runtime: &LiveRuntime,
    cap: OffLoop,
    search: ProjectSearch,
    handle: Arc<SearchHandleState>,
    callback_id: JsCallbackId,
) {
    let max_results = search.max_results;
    let done = project_search(
        runtime,
        Arc::clone(&cap.filesystem),
        search,
        Arc::clone(&handle),
    );
    runtime.spawn(async move {
        // A panicked search still settles, with what it had.
        done.await.ok();
        if handle.cancel.load(Ordering::Relaxed) {
            cap.settle(
                callback_id,
                Err("grepProject superseded by a newer call from this plugin".to_string()),
            );
            return;
        }
        let mut results = match handle.state.lock() {
            Ok(mut s) => std::mem::take(&mut s.pending),
            Err(poisoned) => std::mem::take(&mut poisoned.into_inner().pending),
        };
        results.truncate(max_results);
        let json = serde_json::to_string(&results).unwrap_or_else(|_| "[]".to_string());
        cap.settle(callback_id, Ok(json));
    });
}

// ============================================================================
// Diff-baseline loading
// ============================================================================

/// Editor-thread-collected inputs for loading a diff baseline's content.
/// The spawner and store handle are owned `Arc`s so the load runs entirely
/// off-loop; the editor thread only allocated the id and inserted the
/// placeholder entry.
pub(crate) struct BaselineLoadRequest {
    pub baseline_id: u64,
    pub spec: crate::services::diff_baseline::BaselineSpec,
    pub spawner: Arc<dyn crate::services::remote::ProcessSpawner>,
    pub store: crate::app::diff_baselines::BaselineStore,
    pub callback_id: JsCallbackId,
    /// The buffer's encoding, which the baseline's bytes are decoded with
    /// so a non-UTF-8 file compares equal to its unmodified buffer.
    pub encoding: crate::model::encoding::Encoding,
    /// Registration resolves with the baseline id; a refresh resolves with
    /// null. A failed registration also removes the placeholder entry,
    /// while a failed refresh keeps the previous content serving.
    pub is_registration: bool,
}

/// Load a baseline's reference content (filesystem read or `git show` on
/// the window's authority), install it in the shared store, and settle the
/// plugin's promise. Runs on the tokio runtime.
pub(crate) fn load_diff_baseline(runtime: &LiveRuntime, cap: OffLoop, req: BaselineLoadRequest) {
    use crate::services::diff_baseline::BaselineContent;

    runtime.spawn(async move {
        let text = crate::services::diff_baseline::load_text(
            Arc::clone(&cap.filesystem),
            req.spawner.as_ref(),
            &req.spec,
            req.encoding,
        )
        .await;
        match text {
            Ok(text) => {
                let content = BaselineContent::new(text);
                let installed = match req.store.inner.lock() {
                    Ok(mut inner) => match inner.entries.get_mut(&req.baseline_id) {
                        Some(entry) => {
                            entry.content = Some(content);
                            entry.generation += 1;
                            true
                        }
                        // Released while the load was in flight.
                        None => false,
                    },
                    Err(_) => false,
                };
                if installed {
                    let json = if req.is_registration {
                        req.baseline_id.to_string()
                    } else {
                        "null".to_string()
                    };
                    cap.settle(req.callback_id, Ok(json));
                } else {
                    cap.settle(
                        req.callback_id,
                        Err("baseline released during load".to_string()),
                    );
                }
            }
            Err(e) => {
                if req.is_registration {
                    if let Ok(mut inner) = req.store.inner.lock() {
                        inner.entries.remove(&req.baseline_id);
                    }
                }
                cap.settle(req.callback_id, Err(e));
            }
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::FileSearchOptions;
    use crate::model::filesystem::StdFileSystem;
    use fresh_core::api::GrepMatch;
    use fresh_core::BufferId;
    use std::collections::{HashMap, HashSet};

    fn opts() -> FileSearchOptions {
        FileSearchOptions {
            fixed_string: true,
            case_sensitive: true,
            whole_word: false,
            max_matches: 100,
        }
    }

    fn run_grep(root: PathBuf, cancel: Arc<AtomicBool>) -> Result<String, String> {
        run_grep_ignoring(root, cancel, &[])
    }

    /// A spawner with no `git`, so the grep walks the root rather than
    /// depending on whether the temp dir happens to sit in a repository.
    struct NoGit;

    #[async_trait::async_trait]
    impl crate::services::remote::ProcessSpawner for NoGit {
        async fn spawn_raw(
            &self,
            _command: String,
            _args: Vec<String>,
            _cwd: Option<String>,
        ) -> Result<crate::services::remote::RawSpawnResult, crate::services::remote::SpawnError>
        {
            Err(crate::services::remote::SpawnError::Process(
                "no git in test".to_string(),
            ))
        }
    }

    /// `run_grep` with `custom_ignore_patterns`.
    fn run_grep_ignoring(
        root: PathBuf,
        cancel: Arc<AtomicBool>,
        custom_ignore_patterns: &[&str],
    ) -> Result<String, String> {
        use crate::view::file_tree::ignore::CustomIgnore;

        let patterns: Vec<String> = custom_ignore_patterns
            .iter()
            .map(|p| p.to_string())
            .collect();
        let custom_ignore = CustomIgnore::new(&root, &patterns);
        let runtime = LiveRuntime::multi_thread("offloop-test", 2).unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let handle = Arc::new(SearchHandleState::new());
        if cancel.load(Ordering::Relaxed) {
            handle.cancel.store(true, Ordering::Relaxed);
        }
        grep_project(
            &runtime,
            OffLoop {
                filesystem: Arc::new(StdFileSystem),
                sender: tx,
                cancel,
            },
            ProjectSearch {
                pattern: "NEEDLE".to_string(),
                opts: opts(),
                max_results: 100,
                file_glob: String::new(),
                root,
                spawner: Arc::new(NoGit),
                custom_ignore,
                source_file: None,
                open_paths: HashSet::new(),
                source_result: None,
                open_results: Vec::new(),
                clean_buffers: HashMap::new(),
            },
            handle,
            JsCallbackId::new(1),
        );
        match rx.recv().expect("the request must settle exactly once") {
            AsyncMessage::Plugin(PluginAsyncMessage::OffLoopSettled { result, .. }) => result,
            other => panic!("unexpected message: {other:?}"),
        }
    }

    /// A grep that runs to completion reports its matches.
    #[test]
    fn completed_grep_returns_matches() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("a.txt"), "NEEDLE here\n").unwrap();

        let result = run_grep(dir.path().to_path_buf(), Arc::new(AtomicBool::new(false)))
            .expect("an uncancelled grep should resolve");
        assert!(
            result.contains("a.txt"),
            "the match should be reported: {result}"
        );
    }

    /// Files `custom_ignore_patterns` match, and directories a project walk
    /// never enters, are not searched.
    #[test]
    fn grep_leaves_out_ignored_files() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        std::fs::write(root.join("kept.txt"), "NEEDLE\n").unwrap();
        std::fs::write(root.join("skipped.log"), "NEEDLE\n").unwrap();
        for sub in ["generated", "node_modules"] {
            std::fs::create_dir(root.join(sub)).unwrap();
            std::fs::write(root.join(sub).join("inner.txt"), "NEEDLE\n").unwrap();
        }

        let result = run_grep_ignoring(
            root.to_path_buf(),
            Arc::new(AtomicBool::new(false)),
            &["*.log", "generated/"],
        )
        .expect("an uncancelled grep should resolve");
        let matches: Vec<GrepMatch> = serde_json::from_str(&result).unwrap();
        let files: Vec<&str> = matches.iter().map(|m| m.file.as_str()).collect();
        assert_eq!(files.len(), 1, "only kept.txt should match: {files:?}");
        assert!(files[0].ends_with("kept.txt"), "got {files:?}");
    }

    /// A baseline load settles, and the work it spawned holds no owning
    /// reference to the runtime it spawned onto.
    ///
    /// That second half is the load-bearing one: off-loop work is never
    /// cancelled explicitly — there is no `Drop for Editor` and nothing trips
    /// `grep_project_cancel` at teardown — so the editor's runtime being
    /// dropped is the only thing that stops an in-flight `grepProject`. A
    /// capability that owned its runtime would keep that grep running against
    /// an `async_bridge` nobody is reading, and keep the old runtime's threads
    /// alive across an editor rebuild.
    #[test]
    fn baseline_load_settles_and_leaves_the_runtime_unowned() {
        use crate::app::diff_baselines::{BaselineEntry, BaselineStore};
        use crate::services::diff_baseline::BaselineSpec;
        use crate::services::env_provider::EnvProvider;
        use crate::services::remote::LocalProcessSpawner;
        use crate::services::workspace_trust::WorkspaceTrust;

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("baseline.txt");
        std::fs::write(&path, "reference\n").unwrap();

        let runtime = LiveRuntime::multi_thread("offloop-test", 2).unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let store = BaselineStore::default();
        store.inner.lock().unwrap().entries.insert(
            7,
            BaselineEntry {
                buffer_id: BufferId(1),
                window_id: fresh_core::WindowId(1),
                spec: BaselineSpec::Disk { path: path.clone() },
                generation: 0,
                content: None,
            },
        );

        load_diff_baseline(
            &runtime,
            OffLoop {
                filesystem: Arc::new(StdFileSystem),
                sender: tx,
                cancel: Arc::default(),
            },
            BaselineLoadRequest {
                baseline_id: 7,
                spec: BaselineSpec::Disk { path },
                spawner: Arc::new(LocalProcessSpawner::new(
                    Arc::new(EnvProvider::inactive()),
                    Arc::new(WorkspaceTrust::permissive()),
                )),
                store: store.clone(),
                callback_id: JsCallbackId::new(1),
                encoding: Default::default(),
                is_registration: true,
            },
        );

        assert_eq!(
            runtime.live_clones(),
            1,
            "off-loop work must not hold an owning reference to the runtime: a \
             task outliving the editor's own reference would keep the runtime \
             up and keep working into a bridge nobody is reading"
        );

        let result = match rx.recv().expect("the load must settle exactly once") {
            AsyncMessage::Plugin(PluginAsyncMessage::OffLoopSettled { result, .. }) => result,
            other => panic!("unexpected message: {other:?}"),
        };
        assert_eq!(
            result.expect("a readable baseline file should resolve"),
            "7",
            "registration resolves with the baseline id"
        );
        let inner = store.inner.lock().unwrap();
        let entry = inner
            .entries
            .get(&7)
            .expect("the entry must still be there");
        assert_eq!(
            entry.content.as_ref().map(|c| c.text.as_str()),
            Some("reference\n"),
            "the loaded content should be installed in the store"
        );
        drop(inner);
    }

    /// A disk baseline is decoded with the buffer's encoding, so a Shift-JIS
    /// file's baseline matches its (UTF-8) buffer text. Issue #3246.
    #[test]
    fn disk_baseline_is_decoded_with_the_buffer_encoding() {
        use crate::app::diff_baselines::{BaselineEntry, BaselineStore};
        use crate::model::encoding::Encoding;
        use crate::services::diff_baseline::BaselineSpec;
        use crate::services::env_provider::EnvProvider;
        use crate::services::remote::LocalProcessSpawner;
        use crate::services::workspace_trust::WorkspaceTrust;

        let text = "// コンフィグウィンドウ：ベース\n";
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("baseline.cpp");
        std::fs::write(&path, encoding_rs::SHIFT_JIS.encode(text).0).unwrap();

        let runtime = LiveRuntime::multi_thread("offloop-test", 2).unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let store = BaselineStore::default();
        store.inner.lock().unwrap().entries.insert(
            3,
            BaselineEntry {
                buffer_id: BufferId(1),
                window_id: fresh_core::WindowId(1),
                spec: BaselineSpec::Disk { path: path.clone() },
                generation: 0,
                content: None,
            },
        );
        load_diff_baseline(
            &runtime,
            OffLoop {
                filesystem: Arc::new(StdFileSystem),
                sender: tx,
                cancel: Arc::default(),
            },
            BaselineLoadRequest {
                baseline_id: 3,
                spec: BaselineSpec::Disk { path },
                spawner: Arc::new(LocalProcessSpawner::new(
                    Arc::new(EnvProvider::inactive()),
                    Arc::new(WorkspaceTrust::permissive()),
                )),
                store: store.clone(),
                callback_id: JsCallbackId::new(1),
                encoding: Encoding::ShiftJis,
                is_registration: true,
            },
        );
        match rx.recv().expect("the load must settle exactly once") {
            AsyncMessage::Plugin(PluginAsyncMessage::OffLoopSettled { result, .. }) => {
                result.expect("a readable baseline file should resolve");
            }
            other => panic!("unexpected message: {other:?}"),
        }
        let inner = store.inner.lock().unwrap();
        assert_eq!(
            inner.entries[&3].content.as_ref().map(|c| c.text.as_str()),
            Some(text)
        );
    }

    /// A superseded grep stopped partway, so the matches it happened to collect
    /// are a prefix of the answer, not the answer. Reporting them as success
    /// would be indistinguishable from "this is all there is" — the caller has
    /// to be able to tell, so it settles as an error instead.
    #[test]
    fn superseded_grep_reports_an_error_rather_than_partial_matches() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("a.txt"), "NEEDLE here\n").unwrap();

        let err = run_grep(dir.path().to_path_buf(), Arc::new(AtomicBool::new(true)))
            .expect_err("a superseded grep must not resolve with partial results");
        assert!(
            err.contains("superseded"),
            "the error should say why: {err}"
        );
    }

    use super::parse_printenv;

    fn names(list: &[&str]) -> Vec<String> {
        list.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn only_the_names_asked_for_come_back() {
        let out = parse_printenv(
            "HOME=/root\nCODEX_HOME=/srv/codex\nPATH=/usr/bin\n",
            &names(&["CODEX_HOME", "HOME"]),
        );
        assert_eq!(out.len(), 2);
        assert_eq!(out["CODEX_HOME"], "/srv/codex");
        assert_eq!(out["HOME"], "/root");
    }

    #[test]
    fn a_name_that_is_not_set_is_absent_rather_than_empty() {
        let out = parse_printenv("HOME=/root\n", &names(&["CODEX_HOME"]));
        assert!(out.is_empty(), "an unset variable is not reported at all");
    }

    #[test]
    fn a_value_with_an_equals_sign_keeps_it() {
        let out = parse_printenv("FLAGS=-Dfoo=bar\n", &names(&["FLAGS"]));
        assert_eq!(out["FLAGS"], "-Dfoo=bar", "only the first `=` separates");
    }

    #[test]
    fn a_newline_inside_a_value_is_part_of_it() {
        let out = parse_printenv(
            "SCRIPT=line one\nline two\nHOME=/root\n",
            &names(&["SCRIPT", "HOME"]),
        );
        assert_eq!(out["SCRIPT"], "line one\nline two");
        assert_eq!(out["HOME"], "/root");
    }

    #[test]
    fn a_continuation_of_a_variable_we_skipped_is_not_attached_to_the_last_kept_one() {
        let out = parse_printenv("HOME=/root\nOTHER=first\nstray\n", &names(&["HOME"]));
        assert_eq!(out["HOME"], "/root", "the stray line belongs to OTHER");
    }
}
