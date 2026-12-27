//! Diff baselines: what a buffer is compared against — its last-saved
//! state, the file on disk, or the file at a git revision — loaded once
//! and diffed against cheaply. The terminal editor keeps its baselines
//! itself (`crate::app::diff_baselines`); the workspace server keeps them
//! for a client that asks it to (`baseline.*`). Both load and diff them
//! here, through the workspace's own filesystem and processes. See
//! `docs/internal/host-diff-service-design.md`.

use crate::model::filesystem::FileSystem;
use crate::services::remote::ProcessSpawner;
use fresh_core::api::DiffBaselineResult;
use fresh_editor_core::model::host_path::AsHostPath;
use std::path::PathBuf;
use std::sync::Arc;

/// Fidelity strings for [`DiffBaselineResult`].
pub const FIDELITY_EXACT: &str = "exact";
pub const FIDELITY_BYTE_COARSE: &str = "byteCoarse";

/// What a baseline compares against, resolved to loadable form.
#[derive(Debug, Clone)]
pub enum BaselineSpec {
    /// The buffer's last-saved piece-tree snapshot. No content is stored;
    /// diffs read the saved tree directly (and get the structural-diff
    /// fast paths).
    Saved,
    /// The file as currently on disk, read via the owning window's
    /// filesystem authority.
    Disk { path: PathBuf },
    /// The file at a git revision: `git show <spec>` run in `cwd` on the
    /// owning window's authority. `show_spec` is the full `<rev>:<path>`
    /// (or `:0:<path>` for the index) argument; the repo-relative path is
    /// resolved off-loop at load time.
    Git {
        cwd: PathBuf,
        file_path: PathBuf,
        /// "gitRef" ref name (e.g. "HEAD", a branch, an OID), or None for
        /// the index (stage 0).
        git_ref: Option<String>,
    },
}

impl BaselineSpec {
    /// The baseline a plugin names by `kind` for a buffer whose file is
    /// `path` (none: it has no file): `"saved"`, `"disk"`, `"gitRef"` (at
    /// `git_ref`) or `"gitIndex"`.
    pub fn of(kind: &str, path: Option<PathBuf>, git_ref: Option<String>) -> Result<Self, String> {
        match kind {
            "saved" => Ok(BaselineSpec::Saved),
            "disk" | "gitRef" | "gitIndex" => {
                let path =
                    path.ok_or_else(|| "buffer has no file path to baseline against".to_string())?;
                if kind == "disk" {
                    return Ok(BaselineSpec::Disk { path });
                }
                let git_ref = if kind == "gitRef" {
                    match git_ref {
                        Some(r) if !r.trim().is_empty() => Some(r),
                        _ => return Err("gitRef baseline requires a ref".to_string()),
                    }
                } else {
                    None // the index
                };
                let cwd = path
                    .parent()
                    .map(|p| p.to_path_buf())
                    .unwrap_or_else(|| PathBuf::from("."));
                Ok(BaselineSpec::Git {
                    cwd,
                    file_path: path,
                    git_ref,
                })
            }
            other => Err(format!("unknown baseline kind: {other:?}")),
        }
    }
}

/// Loaded baseline content: the reference text plus precomputed line
/// starts so line slicing is O(1) per line.
pub struct BaselineContent {
    pub text: String,
    /// Byte offset of each line start (split_inclusive('\n') boundaries),
    /// plus one past-the-end entry.
    pub line_starts: Vec<usize>,
}

impl BaselineContent {
    pub fn new(text: String) -> Self {
        let mut line_starts = vec![0usize];
        let mut pos = 0usize;
        for seg in text.split_inclusive('\n') {
            pos += seg.len();
            line_starts.push(pos);
        }
        Self { text, line_starts }
    }

    /// Line `idx` without its trailing newline (`\n` or `\r\n`).
    pub fn line(&self, idx: usize) -> Option<&str> {
        let start = *self.line_starts.get(idx)?;
        let end = *self.line_starts.get(idx + 1)?;
        let mut s = &self.text[start..end];
        if let Some(stripped) = s.strip_suffix('\n') {
            s = stripped;
        }
        if let Some(stripped) = s.strip_suffix('\r') {
            s = stripped;
        }
        Some(s)
    }
}

/// The one line diff every baseline comparison goes through.
///
/// Ignoring line-ending style is unconditional on purpose: live diff and
/// the gutter diff different pairs (buffer vs HEAD, a branch or disk;
/// disk vs HEAD), so a rule that held for some baselines and not others
/// made them contradict each other on the same file — one marking every
/// line, the other nothing. Cost accepted: a change that is only
/// line-ending style is invisible here, though `git status` still calls
/// the file modified.
pub fn diff_texts(old: &str, new: &str) -> Vec<fresh_core::api::LineDiffHunk> {
    fresh_core::diff::compute_line_diff_ignoring_cr(old, new)
}

/// Diff two loaded baseline contents (e.g. disk vs HEAD, the git-gutter
/// comparison).
pub fn diff_contents(old: &BaselineContent, new: &BaselineContent) -> DiffBaselineResult {
    DiffBaselineResult {
        revision: 0,
        fidelity: FIDELITY_EXACT.to_string(),
        hunks: diff_texts(&old.text, &new.text),
    }
}

/// Slice `ranges` of `(start_line, count)` out of loaded content, lines
/// without trailing newlines, grouped per range. Out-of-bounds lines are
/// simply absent from the group (the caller sized ranges from hunks it
/// was just handed, so mismatch means the baseline changed under it —
/// it will re-diff on the refresh notification).
pub fn slice_lines(content: &BaselineContent, ranges: &[(u32, u32)]) -> Vec<Vec<String>> {
    ranges
        .iter()
        .map(|&(start, count)| {
            (start..start.saturating_add(count))
                .filter_map(|i| content.line(i as usize).map(|s| s.to_string()))
                .collect()
        })
        .collect()
}

/// The text of baseline `spec` (`Disk` or `Git`; `Saved` has none to
/// load), read through `fs` or with git run by `spawner`, decoded with
/// `encoding` (the buffer's, so a non-UTF-8 file compares equal to its
/// unmodified buffer).
pub async fn load_text(
    fs: Arc<dyn FileSystem + Send + Sync>,
    spawner: &dyn ProcessSpawner,
    spec: &BaselineSpec,
    encoding: crate::model::encoding::Encoding,
) -> Result<String, String> {
    let decode = |bytes: Vec<u8>| {
        String::from_utf8_lossy(&crate::model::encoding::convert_to_utf8(&bytes, encoding))
            .into_owned()
    };
    let text: Result<String, String> = match spec {
        BaselineSpec::Saved => Err("a saved baseline has no text to load".to_string()),
        BaselineSpec::Disk { path } => {
            let path = path.clone();
            tokio::task::spawn_blocking(move || fs.read_file(path.as_host()))
                .await
                .map_err(|e| format!("baseline read task failed: {e}"))
                .and_then(|r| {
                    r.map(decode)
                        .map_err(|e| format!("failed to read baseline file: {e}"))
                })
        }
        BaselineSpec::Git {
            cwd,
            file_path,
            git_ref,
        } => load_git_baseline(spawner, cwd, file_path, git_ref.as_deref())
            .await
            .map(decode),
    };

    text
}

/// Fetch a file's content at a git revision: resolve the repo-relative
/// path, then `git show`. `git_ref` of `None` means the index (stage 0).
/// Returns the raw bytes; the caller decodes them with the buffer's
/// encoding.
///
/// Not `git cat-file --filters`: that runs the repository's smudge
/// filters, i.e. commands the workspace configures, which opening a file
/// must not execute.
async fn load_git_baseline(
    spawner: &dyn crate::services::remote::ProcessSpawner,
    cwd: &std::path::Path,
    file_path: &std::path::Path,
    git_ref: Option<&str>,
) -> Result<Vec<u8>, String> {
    let cwd_str = cwd.to_string_lossy().to_string();
    // The spawner translates cwd (the file's parent) for a container.
    // An absolute host path in argv would still point outside its worktree.
    let file_name = file_path
        .file_name()
        .ok_or_else(|| "git baseline requires a file name".to_string())?
        .to_string_lossy()
        .into_owned();

    let ls = spawner
        .spawn(
            "git".to_string(),
            vec![
                "--literal-pathspecs".to_string(),
                "ls-files".to_string(),
                "--full-name".to_string(),
                "-z".to_string(),
                "--".to_string(),
                file_name,
            ],
            Some(cwd_str.clone()),
        )
        .await
        .map_err(|e| format!("git ls-files failed to spawn: {e}"))?;
    if ls.exit_code != 0 {
        return Err(format!("git ls-files failed: {}", ls.stderr.trim()));
    }
    let rel_path = ls
        .stdout
        .split('\0')
        .next()
        .filter(|s| !s.is_empty())
        .ok_or_else(|| "file is not tracked in git".to_string())?;

    let show_spec = match git_ref {
        Some(r) => format!("{r}:{rel_path}"),
        None => format!(":0:{rel_path}"),
    };
    let show = spawner
        .spawn_raw(
            "git".to_string(),
            vec!["show".to_string(), show_spec],
            Some(cwd_str),
        )
        .await
        .map_err(|e| format!("git show failed to spawn: {e}"))?;
    if show.exit_code != 0 {
        return Err(format!("git show failed: {}", show.stderr.trim()));
    }
    Ok(show.stdout)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn baseline_content_lines_and_slicing() {
        let c = BaselineContent::new("alpha\nbeta\r\ngamma".to_string());
        assert_eq!(c.line(0), Some("alpha"));
        assert_eq!(c.line(1), Some("beta"));
        assert_eq!(c.line(2), Some("gamma"));
        assert_eq!(c.line(3), None);
        let sliced = slice_lines(&c, &[(0, 2), (2, 5)]);
        assert_eq!(sliced, vec![vec!["alpha", "beta"], vec!["gamma"]]);
    }
}
