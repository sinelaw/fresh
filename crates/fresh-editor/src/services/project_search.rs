//! A project-wide search: the project's files (by Quick Open's rules, see
//! [`crate::services::project_files`]) searched off any editor thread, the
//! open buffers' own matches merged in, streamed into a
//! [`SearchHandleState`] its consumer drains. The workspace server runs it
//! (`search.begin`) for every client's plugin searches (`beginSearch`,
//! `grepProject`): the browser's and the terminal editor's.

use fresh_editor_core::model::host_path::{AsHostPath, HostPathBuf};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Arc;

use fresh_core::api::{GrepMatch, SearchHandleState};
use fresh_core::BufferId;
use tokio::sync::oneshot;

use crate::model::filesystem::{FileSearchOptions, FileSystem};
use crate::services::runtime::LiveRuntime;

/// A match as a project search reports it: in `file`, attributed to
/// `buffer_id` (0 when the file isn't open).
pub fn grep_match(file: &str, buffer_id: usize, m: crate::model::buffer::SearchMatch) -> GrepMatch {
    GrepMatch {
        file: file.to_string(),
        buffer_id,
        byte_offset: m.byte_offset,
        length: m.length,
        line: m.line,
        column: m.column,
        context: m.context,
        context_offset: m.context_offset,
    }
}

/// Return whether a workspace-relative file path is included by a
/// comma-separated set of globs from the search panel (all of them when
/// there are none).
///
/// Patterns with a path separator match the whole relative path (`src/**`),
/// while patterns without one match the basename at any depth (`*.rs`).
/// Whitespace around comma-separated patterns is ignored.
pub fn search_file_glob_matches(file_glob: &str, relative_path: &str) -> bool {
    let relative_path = relative_path.trim_start_matches(['/', '\\']);
    let file_name = relative_path
        .rsplit(['/', '\\'])
        .next()
        .unwrap_or(relative_path);
    let mut has_pattern = false;

    for pattern in file_glob
        .split(',')
        .map(str::trim)
        .filter(|p| !p.is_empty())
    {
        has_pattern = true;
        let pattern = pattern.strip_prefix("./").unwrap_or(pattern);
        let matches = if crate::primitives::glob_match::is_path_pattern(pattern) {
            crate::primitives::glob_match::path_glob_matches(pattern, relative_path)
        } else {
            crate::primitives::glob_match::filename_glob_matches(pattern, file_name)
        };
        if matches {
            return true;
        }
    }

    !has_pattern
}

/// One project search: what the workspace server collected of its open
/// documents for it (`Workspace::begin_search`), for [`project_search`] to
/// finish here.
pub struct ProjectSearch {
    pub pattern: String,
    pub opts: FileSearchOptions,
    pub max_results: usize,
    /// Comma-separated globs a file's relative path must match; empty for
    /// every file.
    pub file_glob: String,
    pub root: PathBuf,
    /// Runs `git ls-files` to list the project's files; the authority's, so a
    /// remote session lists the remote project.
    pub spawner: Arc<dyn crate::services::remote::ProcessSpawner>,
    /// `file_explorer.custom_ignore_patterns`, rooted at `root`.
    pub custom_ignore: crate::view::file_tree::ignore::CustomIgnore,
    /// A clean source file, searched ahead of the walk: the listing can miss
    /// files the user has open (outside the root, hidden, gitignored).
    pub source_file: Option<PathBuf>,
    /// Open, modified buffers, searched as they are on the editor thread
    /// (`OpenBufferSearch`); the walk skips their files. The source buffer's
    /// matches go in as soon as they are found, past `max_results` if need
    /// be; the others' at the end.
    pub open_paths: HashSet<PathBuf>,
    pub source_result: Option<oneshot::Receiver<Vec<GrepMatch>>>,
    pub open_results: Vec<oneshot::Receiver<Vec<GrepMatch>>>,
    /// Open, clean buffers by path — searched on disk, their matches
    /// attributed to the buffer.
    pub clean_buffers: HashMap<PathBuf, BufferId>,
}

/// `path` spelled under the root as the project walk spells it, when it lies
/// under the root's canonical form: `reroot` is `(canonical root, root)`, set
/// only when the two differ (#3720).
fn rerooted(path: PathBuf, reroot: &Option<(PathBuf, PathBuf)>) -> PathBuf {
    match reroot {
        Some((canonical, root)) => match path.strip_prefix(canonical) {
            Ok(rel) => root.join(rel),
            Err(_) => path,
        },
        None => path,
    }
}

/// An open buffer's (canonical) `path` spelled as a project search under
/// `root` names it: a single-buffer search's matches then read like the
/// project search's. Only a path outside `root` as spelled asks `fs` for the
/// root's canonical form, so the usual case costs nothing. Runs on the
/// editor thread: local filesystems only.
pub fn rooted_like_the_walk(path: &Path, root: &Path, fs: &dyn FileSystem) -> PathBuf {
    if path.starts_with(root) {
        return path.to_path_buf();
    }
    let reroot = fs
        .canonicalize(root.as_host())
        .ok()
        .map(HostPathBuf::into_path_buf)
        .filter(|canonical| canonical != root)
        .map(|canonical| (canonical, root.to_path_buf()));
    rerooted(path.to_path_buf(), &reroot)
}

/// The open buffers' matches carry the buffer's canonical path; name their
/// file the way the walk names it, so a buffer's results read like every
/// other file's (project-relative) and group with them.
fn rerooted_matches(
    mut matches: Vec<GrepMatch>,
    reroot: &Option<(PathBuf, PathBuf)>,
) -> Vec<GrepMatch> {
    if reroot.is_some() {
        for m in &mut matches {
            m.file = rerooted(PathBuf::from(&m.file), reroot)
                .to_string_lossy()
                .into_owned();
        }
    }
    matches
}

/// Add `matches` to a search's pending results, up to `max_results` in all.
fn push_capped(
    handle: &SearchHandleState,
    match_count: &AtomicUsize,
    max_results: usize,
    mut matches: Vec<GrepMatch>,
) {
    // Claim room atomically: several files' searches push at once, and a
    // separate check and add would let each see room for its whole batch.
    let wanted = matches.len();
    let Ok(seen) = match_count.fetch_update(Ordering::Relaxed, Ordering::Relaxed, |seen| {
        let room = max_results.saturating_sub(seen);
        (room > 0).then(|| seen + wanted.min(room))
    }) else {
        return;
    };
    matches.truncate(max_results - seen);
    if matches.is_empty() {
        return;
    }
    push_matches(handle, matches);
}

/// Add `matches` to a search's pending results.
fn push_matches(handle: &SearchHandleState, matches: Vec<GrepMatch>) {
    let mut state = match handle.state.lock() {
        Ok(s) => s,
        Err(poisoned) => poisoned.into_inner(),
    };
    state.total_seen += matches.len();
    state.pending.extend(matches);
}

/// Search the project's files (see [`project_files`]) for `search`, entirely
/// off the editor thread, streaming matches into `handle` until
/// `max_results`, its cancel flag, or the end, then mark it done. The
/// returned task finishes with it.
///
/// [`project_files`]: crate::services::project_files
///
/// Concurrency is capped so a plugin looping on a search cannot saturate the
/// runtime, and every stage re-checks the cancel flag so a superseded search
/// stops doing work instead of running to completion.
pub fn project_search(
    runtime: &LiveRuntime,
    filesystem: Arc<dyn FileSystem + Send + Sync>,
    search: ProjectSearch,
    handle: Arc<SearchHandleState>,
) -> tokio::task::JoinHandle<()> {
    runtime.spawn(async move {
        let ProjectSearch {
            pattern,
            opts,
            max_results,
            file_glob,
            root,
            spawner,
            custom_ignore,
            source_file,
            open_paths,
            source_result,
            open_results,
            clean_buffers,
        } = search;
        // Open buffers carry their canonical path; the walk yields
        // `root.join(rel)`. With a root that is not canonical — reached
        // through a symlink, or `C:\…` where buffers say `\\?\C:\…` — the two
        // spellings of one file never compared equal: an open file was
        // searched twice, and Replace All rewrote it twice at offsets the
        // first rewrite had moved (#3720). Put the open buffers' paths in the
        // walk's spelling, so the walk skips them and attributes their
        // matches to the buffer. Off the editor thread: on a remote window
        // this asks the remote host.
        let canonical_root = {
            let (fs, root) = (Arc::clone(&filesystem), root.clone());
            tokio::task::spawn_blocking(move || fs.canonicalize(root.as_host()).ok())
                .await
                .ok()
                .flatten()
        };
        // `(canonical root, root)` when they differ: what re-rooting needs.
        let reroot = Arc::new(
            canonical_root
                .map(HostPathBuf::into_path_buf)
                .filter(|canonical| canonical != &root)
                .map(|canonical| (canonical, root.clone())),
        );
        let (source_file, open_paths, clean_buffers) = {
            let walk_form = |path: PathBuf| rerooted(path, &reroot);
            (
                source_file.map(walk_form),
                open_paths
                    .into_iter()
                    .map(walk_form)
                    .collect::<HashSet<_>>(),
                clean_buffers
                    .into_iter()
                    .map(|(path, id)| (walk_form(path), id))
                    .collect::<HashMap<_, _>>(),
            )
        };
        let cancelled = |handle: &SearchHandleState| handle.cancel.load(Ordering::Relaxed);
        let match_count = Arc::new(AtomicUsize::new(0));
        // The source buffer's matches go in when its search (on the editor
        // thread) is done, while the walk goes on, and past the cap if need
        // be: they are the file the search was started from.
        let source_task = source_result.map(|receiver| {
            let (handle, match_count) = (Arc::clone(&handle), Arc::clone(&match_count));
            let reroot = Arc::clone(&reroot);
            tokio::spawn(async move {
                let matches = rerooted_matches(receiver.await.unwrap_or_default(), &reroot);
                match_count.fetch_add(matches.len(), Ordering::Relaxed);
                push_matches(&handle, matches);
            })
        });

        let (path_tx, mut path_rx) = tokio::sync::mpsc::channel::<PathBuf>(256);
        if let Some(path) = source_file.clone() {
            // The receive loop below is the only consumer and is still
            // alive, so a send error here just means the search was
            // cancelled — discarding the path is correct.
            path_tx.send(path).await.ok();
        }
        let walk_fs = Arc::clone(&filesystem);
        let walk_handle = Arc::clone(&handle);
        let walk_tx = path_tx.clone();
        let walk_reroot = Arc::clone(&reroot);
        tokio::task::spawn_blocking(move || {
            // A symlink git tracks is a second name for its target: searched
            // under both, Replace All rewrote the one file twice, at offsets
            // the first rewrite had moved. Each file goes out once, under its
            // own name: a link's target waits for the end of the walk and
            // goes only if nothing has sent it, so a target the listing
            // leaves out (gitignored, hidden, outside the project) is still
            // searched through its link.
            let mut sent = HashSet::new();
            let mut link_targets = Vec::new();
            let skip =
                |path: &Path| source_file.as_deref() == Some(path) || open_paths.contains(path);
            if let Err(e) = crate::services::project_files::for_each_file_blocking(
                &spawner,
                &*walk_fs,
                &root,
                &custom_ignore,
                &walk_handle.cancel,
                &mut |path, rel, is_link| {
                    if skip(path.as_path()) || !search_file_glob_matches(&file_glob, rel) {
                        // Queued ahead of the walk, searched as open, or
                        // filtered out.
                        return true;
                    }
                    if is_link {
                        // Git lists the index's mode: a link replaced by a
                        // file, not yet staged, resolves to itself.
                        let Ok(resolved) = walk_fs.canonicalize(path) else {
                            return true; // dangling: nothing to search
                        };
                        let target = rerooted(resolved.into_path_buf(), &walk_reroot);
                        if target != path.as_path() {
                            link_targets.push(target);
                            return true;
                        }
                    }
                    sent.insert(path.as_path().to_path_buf());
                    walk_tx.blocking_send(path.as_path().to_path_buf()).is_ok()
                },
            ) {
                tracing::warn!("Project search: listing project files failed: {}", e);
            }
            for target in link_targets {
                if walk_handle.cancel.load(Ordering::Relaxed) {
                    break;
                }
                if !skip(&target)
                    && sent.insert(target.clone())
                    && walk_tx.blocking_send(target).is_err()
                {
                    break;
                }
            }
        });
        // Drop our retained sender so the receive loop terminates once the
        // walker's clone is also dropped.
        drop(path_tx);

        // Bounded fan-out over files.
        let semaphore = Arc::new(tokio::sync::Semaphore::new(8));
        let mut joins: Vec<tokio::task::JoinHandle<()>> = Vec::new();
        while let Some(file_path) = path_rx.recv().await {
            if cancelled(&handle) || match_count.load(Ordering::Relaxed) >= max_results {
                break;
            }
            let Ok(permit) = Arc::clone(&semaphore).acquire_owned().await else {
                break;
            };
            if joins.len() >= 64 {
                joins.retain(|join| !join.is_finished());
            }
            let fs = Arc::clone(&filesystem);
            let (pattern, opts) = (pattern.clone(), opts.clone());
            let (handle, match_count) = (Arc::clone(&handle), Arc::clone(&match_count));
            let buffer_id = clean_buffers.get(&file_path).map_or(0, |b| b.0);
            joins.push(tokio::task::spawn_blocking(move || {
                let _permit = permit;
                let file = file_path.to_string_lossy().into_owned();
                if cancelled(&handle) || match_count.load(Ordering::Relaxed) >= max_results {
                    return;
                }
                match fs.search_file(file_path.as_host(), &pattern, &opts) {
                    Ok(found) => {
                        let found = found.into_iter().map(|m| grep_match(&file, buffer_id, m));
                        push_capped(&handle, &match_count, max_results, found.collect());
                    }
                    Err(e) => tracing::debug!("search_file failed {:?}: {}", file_path, e),
                }
            }));
        }
        for join in joins {
            drop(join.await);
        }
        if let Some(task) = source_task {
            drop(task.await);
        }
        for receiver in open_results {
            let matches = rerooted_matches(receiver.await.unwrap_or_default(), &reroot);
            push_capped(&handle, &match_count, max_results, matches);
        }

        let mut state = match handle.state.lock() {
            Ok(s) => s,
            Err(poisoned) => poisoned.into_inner(),
        };
        if match_count.load(Ordering::Relaxed) >= max_results {
            state.truncated = true;
        }
        state.done = true;
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;

    /// A spawner with no `git`, so the search walks the root rather than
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

    /// The matches of `NEEDLE` under `root`, `custom_ignore_patterns` left
    /// out.
    fn search(root: &Path, custom_ignore_patterns: &[&str]) -> Vec<GrepMatch> {
        let patterns: Vec<String> = custom_ignore_patterns
            .iter()
            .map(|p| p.to_string())
            .collect();
        let custom_ignore = crate::view::file_tree::ignore::CustomIgnore::new(root, &patterns);
        let runtime = LiveRuntime::multi_thread("project-search-test", 2).unwrap();
        let handle = Arc::new(SearchHandleState::new());
        let done = project_search(
            &runtime,
            Arc::new(StdFileSystem),
            ProjectSearch {
                pattern: "NEEDLE".to_string(),
                opts: FileSearchOptions {
                    fixed_string: true,
                    case_sensitive: true,
                    whole_word: false,
                    max_matches: 100,
                },
                max_results: 100,
                file_glob: String::new(),
                root: root.to_path_buf(),
                spawner: Arc::new(NoGit),
                custom_ignore,
                source_file: None,
                open_paths: HashSet::new(),
                source_result: None,
                open_results: Vec::new(),
                clean_buffers: HashMap::new(),
            },
            Arc::clone(&handle),
        );
        runtime.block_on(done).unwrap();
        let mut state = handle.state.lock().unwrap();
        assert!(state.done);
        std::mem::take(&mut state.pending)
    }

    /// A search that runs to completion reports its matches.
    #[test]
    fn a_search_finds_the_matches() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("a.txt"), "NEEDLE here\n").unwrap();
        let found = search(dir.path(), &[]);
        assert_eq!(found.len(), 1);
        assert!(found[0].file.ends_with("a.txt"), "{found:?}");
    }

    /// Files `custom_ignore_patterns` match, and directories a project walk
    /// never enters, are not searched.
    #[test]
    fn a_search_leaves_out_ignored_files() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        std::fs::write(root.join("kept.txt"), "NEEDLE\n").unwrap();
        std::fs::write(root.join("skipped.log"), "NEEDLE\n").unwrap();
        for sub in ["generated", "node_modules"] {
            std::fs::create_dir(root.join(sub)).unwrap();
            std::fs::write(root.join(sub).join("inner.txt"), "NEEDLE\n").unwrap();
        }
        let found = search(root, &["*.log", "generated/"]);
        let files: Vec<&str> = found.iter().map(|m| m.file.as_str()).collect();
        assert_eq!(files.len(), 1, "only kept.txt should match: {files:?}");
        assert!(files[0].ends_with("kept.txt"), "got {files:?}");
    }
}
