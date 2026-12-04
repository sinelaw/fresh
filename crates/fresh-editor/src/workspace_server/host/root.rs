//! A workspace's root: a folder on a host ("authority") that serves its
//! files, directories, processes and terminals.
//!
//! Every file operation goes through the authority's [`FileSystem`] — the
//! editor's own filesystem abstraction — whether the host is this machine
//! (`StdFileSystem`) or another one reached over SSH (`RemoteFileSystem`, the
//! editor's agent-based remote filesystem). Documents read through it lazily,
//! a range at a time, so a 100 MB file over a slow link costs the windows
//! actually viewed. Listing, finding and searching run through it too (on the
//! host's side for a remote one), so there is one code path for every host.
//!
//! Every process is started through the authority too
//! ([`crate::workspace_server::host::authority`]).

use crate::services::gitignore::GitIgnores;
use crate::services::project_files;
use crate::view::file_tree::ignore::CustomIgnore;
use crate::workspace_server::host::authority::Authority;
use anyhow::Result;
use fresh_editor_core::model::buffer::SearchMatch;
use fresh_editor_core::model::filesystem::{EntryType, FileSearchOptions, FileSystem};
use fresh_editor_core::model::host_path::HostPathBuf;
use serde_json::{json, Value};
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::atomic::AtomicBool;
use std::sync::Arc;
use std::time::UNIX_EPOCH;

pub type Fs = Arc<dyn FileSystem + Send + Sync>;

/// Where the server keeps what it keeps on a host, under its home folder
/// `home`.
pub fn data_dir(home: &Path) -> PathBuf {
    home.join(".local/share/fresh/workspace-server")
}

pub struct Root {
    pub root: PathBuf,
    pub authority: Arc<Authority>,
}

pub fn host(p: &Path) -> HostPathBuf {
    HostPathBuf::from_path_buf(p.to_path_buf())
}

fn millis(t: Option<std::time::SystemTime>) -> u64 {
    t.and_then(|t| t.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

/// A path's modification time through `fs`; `None` when it does not exist
/// (or the filesystem keeps none).
pub fn mtime(fs: &Fs, p: &Path) -> Option<std::time::SystemTime> {
    fs.metadata(host(p).as_host_path()).ok()?.modified
}

/// A path's modification signature (size, mtime in ms) through `fs`, or
/// `None` when it does not exist.
pub fn signature(fs: &Fs, p: &Path) -> Option<(u64, u64)> {
    let m = fs.metadata(host(p).as_host_path()).ok()?;
    Some((m.size, millis(m.modified)))
}

impl Root {
    pub fn fs(&self) -> Fs {
        self.authority.fs()
    }

    /// Resolve a client-supplied path: absolute as given, relative to the
    /// root otherwise.
    pub fn resolve(&self, p: &str) -> PathBuf {
        let p = Path::new(p);
        if p.is_absolute() {
            p.to_path_buf()
        } else {
            self.root.join(p)
        }
    }

    /// A folder's entries, folders first, each marked `ignored` by the
    /// workspace's ignore rules (nested `.gitignore` files included).
    pub fn list_dir(&self, path: &Path) -> Result<Vec<Value>> {
        let mut ignores = GitIgnores::new(&self.root, self.fs());
        let mut out: Vec<Value> = self
            .fs()
            .read_dir(host(path).as_host_path())?
            .into_iter()
            .map(|e| {
                let dir = matches!(e.entry_type, EntryType::Directory) || e.symlink_target_is_dir;
                let ignored = ignores.is_ignored(&path.join(&e.name), dir);
                json!({
                    "name": e.name,
                    "path": PathBuf::from(e.path).to_string_lossy(),
                    "dir": dir,
                    "size": e.metadata.as_ref().map(|m| m.size).unwrap_or(0),
                    "ignored": ignored,
                })
            })
            .collect();
        out.sort_by(|a, b| {
            let ad = a["dir"].as_bool().unwrap_or(false);
            let bd = b["dir"].as_bool().unwrap_or(false);
            bd.cmp(&ad).then_with(|| {
                a["name"]
                    .as_str()
                    .unwrap_or("")
                    .to_lowercase()
                    .cmp(&b["name"].as_str().unwrap_or("").to_lowercase())
            })
        });
        Ok(out)
    }

    pub fn stat(&self, path: &Path) -> Value {
        let fs = self.fs();
        let p = host(path);
        match fs.metadata(p.as_host_path()) {
            Ok(m) => json!({
                "exists": true,
                "dir": fs.is_dir(p.as_host_path()).unwrap_or(false),
                "size": m.size,
                "mtime": millis(m.modified),
                "readonly": m.is_readonly,
            }),
            Err(_) => json!({ "exists": false }),
        }
    }

    /// The folder a program run on the server's own computer starts in:
    /// `cwd` when given, else the workspace's folder when it is on this
    /// computer, else the server's own (none).
    pub fn host_cwd(&self, cwd: Option<&str>) -> Option<String> {
        cwd.map(str::to_string).or_else(|| {
            self.root
                .is_dir()
                .then(|| self.root.to_string_lossy().into_owned())
        })
    }

    pub fn read_file(&self, path: &Path, max: u64) -> Result<String> {
        Ok(String::from_utf8_lossy(&self.read_bytes(path, max)?).into_owned())
    }

    /// A file's bytes, when it holds at most `max`.
    pub fn read_bytes(&self, path: &Path, max: u64) -> Result<Vec<u8>> {
        let fs = self.fs();
        let p = host(path);
        if fs.metadata(p.as_host_path())?.size > max {
            fail!(
                TooLarge,
                "file too large to read whole; open it as a document"
            );
        }
        Ok(fs.read_file(p.as_host_path())?)
    }

    pub fn write_file(&self, path: &Path, text: &str) -> Result<()> {
        let fs = self.fs();
        if let Some(parent) = path.parent() {
            fs.create_dir_all(host(parent).as_host_path())?;
        }
        fs.write_file(host(path).as_host_path(), text.as_bytes())?;
        Ok(())
    }

    pub fn exists(&self, p: &Path) -> bool {
        self.fs().exists(host(p).as_host_path())
    }

    pub fn is_dir(&self, p: &Path) -> bool {
        self.fs().is_dir(host(p).as_host_path()).unwrap_or(false)
    }

    /// A new empty file, or a folder (with its parents).
    pub fn create(&self, p: &Path, dir: bool) -> Result<()> {
        let fs = self.fs();
        if dir {
            fs.create_dir_all(host(p).as_host_path())?;
        } else {
            if self.exists(p) {
                fail!(Exists, "{} exists", p.display());
            }
            self.write_file(p, "")?;
        }
        Ok(())
    }

    pub fn rename(&self, from: &Path, to: &Path) -> Result<()> {
        if self.exists(to) {
            fail!(Exists, "{} exists", to.display());
        }
        self.fs()
            .rename(host(from).as_host_path(), host(to).as_host_path())?;
        Ok(())
    }

    /// Delete a file, or a folder and everything in it.
    pub fn remove(&self, p: &Path) -> Result<()> {
        let fs = self.fs();
        if self.is_dir(p) {
            for e in fs.read_dir(host(p).as_host_path())? {
                self.remove(&PathBuf::from(e.path))?;
            }
            fs.remove_dir(host(p).as_host_path())?;
        } else {
            fs.remove_file(host(p).as_host_path())?;
        }
        Ok(())
    }

    /// Copy a file or folder into `to` (a folder: into it), never over an
    /// existing name. Returns where it went.
    pub fn copy(&self, from: &Path, to: &Path) -> Result<PathBuf> {
        let fs = self.fs();
        let mut to = if self.is_dir(to) {
            to.join(from.file_name().unwrap_or_default())
        } else {
            to.to_path_buf()
        };
        while self.exists(&to) {
            let stem = to
                .file_stem()
                .unwrap_or_default()
                .to_string_lossy()
                .into_owned();
            let ext = to
                .extension()
                .map(|e| format!(".{}", e.to_string_lossy()))
                .unwrap_or_default();
            to = to.with_file_name(format!("{stem} copy{ext}"));
        }
        if self.is_dir(from) {
            fs.copy_dir_all(host(from).as_host_path(), host(&to).as_host_path())?;
        } else {
            fs.copy(host(from).as_host_path(), host(&to).as_host_path())?;
        }
        Ok(to)
    }

    /// Where the server keeps a document's recovery data, on the host.
    pub fn recovery_dir(&self) -> PathBuf {
        let fs = self.fs();
        let base: PathBuf = fs
            .home_dir()
            .map(PathBuf::from)
            .unwrap_or_else(|_| self.root.clone());
        let d = data_dir(&base).join("recovery");
        let _ = fs.create_dir_all(host(&d).as_host_path());
        d
    }

    /// The modification signature of a path, for watching it.
    pub fn signature(&self, p: &Path) -> Option<(u64, u64)> {
        signature(&self.fs(), p)
    }

    /// Every project file under the root (or folder `dir`) as (absolute
    /// path, path relative to it), as the editor lists them
    /// ([`project_files::for_each_listed_file_blocking`]: git's listing in a
    /// work tree, else a walk; ignored files, what `custom` matches and,
    /// unless `hidden`, hidden files git does not track left out), at most
    /// `max`.
    fn files(
        &self,
        custom: &CustomIgnore,
        dir: Option<&Path>,
        hidden: bool,
        max: usize,
        mut f: impl FnMut(&Path, &str) -> bool,
    ) -> Result<()> {
        let cancel = AtomicBool::new(false);
        let mut seen = 0usize;
        let spawner = self.authority.editor().process_spawner.clone();
        // The git listing runs `git` on a runtime: the request's own (a
        // server's requests run on its blocking pool), else the host's.
        // Only asked whether one is current, not kept.
        #[allow(clippy::disallowed_types)]
        let _host_runtime = tokio::runtime::Handle::try_current()
            .is_err()
            .then(|| crate::workspace_server::host::authority::runtime().enter());
        let listing = project_files::Listing {
            include_hidden: hidden,
            include_gitignored: false,
            custom_ignore: custom,
        };
        project_files::for_each_listed_file_blocking(
            &spawner,
            &*self.fs(),
            dir.unwrap_or(&self.root),
            listing,
            &cancel,
            &mut |path, rel, _link| {
                seen += 1;
                seen <= max && f(path.as_path(), rel)
            },
        )?;
        Ok(())
    }

    /// Files whose path relative to the root (or to folder `dir`) matches
    /// `query`, best first, by the editor's fuzzy matcher (Quick Open's);
    /// hidden ones git does not track too with `hidden`.
    pub fn find_files(
        &self,
        custom: &CustomIgnore,
        dir: Option<&Path>,
        hidden: bool,
        query: &str,
        limit: usize,
    ) -> Result<Vec<String>> {
        let mut hits: Vec<(i32, usize, String)> = Vec::new();
        self.files(custom, dir, hidden, 500_000, |_, rel| {
            let m = crate::input::fuzzy::fuzzy_match(query, rel);
            if m.matched {
                hits.push((-m.score, rel.len(), rel.to_string()));
            }
            true
        })?;
        hits.sort();
        Ok(hits.into_iter().take(limit).map(|(_, _, r)| r).collect())
    }

    /// Matches of `pattern` across the workspace's files on disk, each
    /// searched by the filesystem (on the host's side for a remote one),
    /// but for the files in `open`, whose matches `open` holds (searched in
    /// their documents, unsaved edits and all): the editor's project search.
    #[allow(clippy::too_many_arguments)]
    pub fn search(
        &self,
        custom: &CustomIgnore,
        pattern: &str,
        is_regex: bool,
        case: bool,
        whole: bool,
        max: usize,
        open: &HashMap<PathBuf, Vec<SearchMatch>>,
    ) -> Result<Value> {
        if is_regex {
            if let Err(e) = regex::Regex::new(pattern) {
                fail!(BadRequest, "{e}");
            }
        }
        let fs = self.fs();
        let mut paths = Vec::new();
        self.files(custom, None, false, 200_000, |abs, rel| {
            paths.push((abs.to_path_buf(), rel.to_string()));
            true
        })?;
        let mut out = Vec::new();
        let mut files = 0usize;
        let mut truncated = false;
        // Files that could not be searched (unreadable, gone meanwhile),
        // with why: reported, not passed over.
        let mut unsearched = Vec::new();
        for (abs, rel) in paths {
            let left = max.saturating_sub(out.len());
            if left == 0 {
                truncated = true;
                break;
            }
            let found = match open.get(&abs) {
                Some(found) => found.iter().take(left).cloned().collect(),
                None => {
                    let opts = FileSearchOptions {
                        fixed_string: !is_regex,
                        case_sensitive: case,
                        whole_word: whole,
                        max_matches: left,
                    };
                    match fs.search_file(host(&abs).as_host_path(), pattern, &opts) {
                        Ok(found) => found,
                        Err(e) => {
                            unsearched.push(json!({"path": rel, "why": e.to_string()}));
                            continue;
                        }
                    }
                }
            };
            if !found.is_empty() {
                files += 1;
            }
            for m in found {
                out.push(json!({
                    "path": rel, "line": m.line.saturating_sub(1), "col": m.column.saturating_sub(1), "len": m.length,
                    "text": m.context,
                }));
            }
        }
        Ok(
            json!({ "matches": out, "files": files, "truncated": truncated, "unsearched": unsearched }),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::workspace_server::host::authority::Authority;

    fn local_ws() -> (tempfile::TempDir, Root) {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonicalize().unwrap();
        let ws = Root {
            root,
            authority: Arc::new(Authority::local()),
        };
        (dir, ws)
    }

    #[test]
    fn file_operations() {
        let (_d, ws) = local_ws();
        let r = &ws.root;
        ws.create(&r.join("a/b"), true).unwrap();
        ws.create(&r.join("a/b/f.txt"), false).unwrap();
        assert!(
            ws.create(&r.join("a/b/f.txt"), false).is_err(),
            "never over a file"
        );
        ws.write_file(&r.join("a/b/f.txt"), "text").unwrap();
        ws.rename(&r.join("a/b/f.txt"), &r.join("a/g.txt")).unwrap();
        assert!(!ws.exists(&r.join("a/b/f.txt")));
        assert_eq!(ws.read_file(&r.join("a/g.txt"), 100).unwrap(), "text");
        assert!(ws.read_file(&r.join("a/g.txt"), 2).is_err(), "over the cap");
        ws.create(&r.join("a/h.txt"), false).unwrap();
        assert!(ws.rename(&r.join("a/g.txt"), &r.join("a/h.txt")).is_err());

        // Copy into a folder, then again: never over an existing name.
        let c1 = ws.copy(&r.join("a/g.txt"), &r.join("a/b")).unwrap();
        assert_eq!(c1, r.join("a/b/g.txt"));
        let c2 = ws.copy(&r.join("a/g.txt"), &r.join("a/b")).unwrap();
        assert_eq!(c2, r.join("a/b/g copy.txt"));
        let c3 = ws.copy(&r.join("a/b"), r).unwrap();
        assert_eq!(c3, r.join("b"));
        assert_eq!(ws.read_file(&r.join("b/g copy.txt"), 100).unwrap(), "text");

        let names: Vec<String> = ws
            .list_dir(&r.join("a"))
            .unwrap()
            .iter()
            .map(|e| e["name"].as_str().unwrap().to_string())
            .collect();
        assert_eq!(
            names,
            ["b", "g.txt", "h.txt"],
            "folders first, then by name"
        );

        ws.remove(&r.join("a")).unwrap();
        assert!(!ws.exists(&r.join("a")));
        assert_eq!(ws.stat(&r.join("b"))["dir"], true);
        assert_eq!(ws.stat(&r.join("a"))["exists"], false);
    }

    /// Make `dir` a git work tree, where a project's files are git's
    /// listing (the editor's, `services::project_files`); false (the test
    /// skipped) without git.
    fn git_init(dir: &Path) -> bool {
        let git = std::process::Command::new("git")
            .args(["init", "-q"])
            .current_dir(dir)
            .status();
        if !git.is_ok_and(|s| s.success()) {
            eprintln!("git is not available: skipped");
            return false;
        }
        true
    }

    #[test]
    fn nested_gitignore_files_apply_below_their_folder() {
        let (_d, ws) = local_ws();
        let r = &ws.root;
        if !git_init(r) {
            return;
        }
        for (p, t) in [
            (".gitignore", "*.tmp\n"),
            ("app/.gitignore", "dist/\n/local.rs\n!keep.tmp\n"),
            ("app/src/main.rs", "needle\n"),
            ("app/local.rs", "needle\n"),
            ("app/sub/local.rs", "needle\n"),
            ("app/dist/out.rs", "needle\n"),
            ("app/keep.tmp", "needle\n"),
            ("app/drop.tmp", "needle\n"),
            ("other/x.tmp", "needle\n"),
            ("other/dist/kept.rs", "needle\n"),
            // An ignored folder's own rules are never read.
            ("app/dist/.gitignore", "!*\n"),
        ] {
            ws.write_file(&r.join(p), t).unwrap();
        }
        // Git's listing, as the editor's Quick Open (whether it reports
        // the untracked .gitignore files themselves is git's affair: they
        // are left out of the comparison).
        let mut found = ws
            .find_files(&CustomIgnore::default(), None, false, "", 100)
            .unwrap();
        found.retain(|f| !f.rsplit('/').next().is_some_and(|n| n.starts_with('.')));
        found.sort();
        assert_eq!(
            found,
            [
                "app/keep.tmp",
                "app/src/main.rs",
                "app/sub/local.rs",
                "other/dist/kept.rs"
            ]
        );
        let res = ws
            .search(
                &CustomIgnore::default(),
                "needle",
                false,
                false,
                false,
                100,
                &HashMap::new(),
            )
            .unwrap();
        let mut hits: Vec<&str> = res["matches"]
            .as_array()
            .unwrap()
            .iter()
            .map(|m| m["path"].as_str().unwrap())
            .collect();
        hits.sort();
        assert_eq!(hits, found);

        let listed: Vec<(String, bool)> = ws
            .list_dir(&r.join("app"))
            .unwrap()
            .iter()
            .map(|e| {
                (
                    e["name"].as_str().unwrap().to_string(),
                    e["ignored"].as_bool().unwrap(),
                )
            })
            .collect();
        assert_eq!(
            listed,
            [
                ("dist".to_string(), true),
                ("src".to_string(), false),
                ("sub".to_string(), false),
                (".gitignore".to_string(), false),
                ("drop.tmp".to_string(), true),
                ("keep.tmp".to_string(), false),
                ("local.rs".to_string(), true),
            ]
        );
    }

    #[test]
    fn find_and_search_follow_ignore_rules() {
        let (_d, ws) = local_ws();
        let r = &ws.root;
        if !git_init(r) {
            return;
        }
        for (p, t) in [
            (".gitignore", "build/\n*.log\n!keep.log\n"),
            (".git/info/exclude", "secret.txt\n"),
            ("src/main.rs", "fn main() { needle(); }\n"),
            ("src/lib.rs", "pub fn needle() {}\nconst NEEDLES: u8 = 0;\n"),
            ("build/out.rs", "needle\n"),
            ("debug.log", "needle\n"),
            ("keep.log", "needle\n"),
            ("secret.txt", "needle\n"),
            (".hidden/x.rs", "needle\n"),
            ("target/y.rs", "needle\n"),
        ] {
            ws.write_file(&r.join(p), t).unwrap();
        }
        // As the editor's Quick Open lists them: git's listing, where an
        // untracked file inside a hidden folder, or under `target/` that
        // no ignore rule names, is a project file.
        let mut rs = ws
            .find_files(&CustomIgnore::default(), None, false, "rs", 10)
            .unwrap();
        rs.sort();
        assert_eq!(
            rs,
            [".hidden/x.rs", "src/lib.rs", "src/main.rs", "target/y.rs"]
        );
        assert_eq!(
            ws.find_files(&CustomIgnore::default(), None, false, "smn", 10)
                .unwrap(),
            ["src/main.rs"]
        );
        // Under another folder (a plugin's `pickFile` anchored there): its
        // files, relative to it.
        let mut under = ws
            .find_files(
                &CustomIgnore::default(),
                Some(&r.join("src")),
                false,
                "rs",
                10,
            )
            .unwrap();
        under.sort();
        assert_eq!(under, ["lib.rs", "main.rs"]);

        let res = ws
            .search(
                &CustomIgnore::default(),
                "needle",
                false,
                false,
                false,
                100,
                &HashMap::new(),
            )
            .unwrap();
        let mut hits: Vec<(String, u64)> = res["matches"]
            .as_array()
            .unwrap()
            .iter()
            .map(|m| {
                (
                    m["path"].as_str().unwrap().to_string(),
                    m["line"].as_u64().unwrap(),
                )
            })
            .collect();
        hits.sort();
        assert_eq!(
            hits,
            [
                (".hidden/x.rs".to_string(), 0),
                ("keep.log".to_string(), 0),
                ("src/lib.rs".to_string(), 0),
                ("src/lib.rs".to_string(), 1),
                ("src/main.rs".to_string(), 0),
                ("target/y.rs".to_string(), 0),
            ]
        );
        assert_eq!(res["files"], 5);
        let whole = ws
            .search(
                &CustomIgnore::default(),
                "needle",
                false,
                false,
                true,
                100,
                &HashMap::new(),
            )
            .unwrap();
        assert_eq!(whole["matches"].as_array().unwrap().len(), 5);
        let case = ws
            .search(
                &CustomIgnore::default(),
                "NEEDLE",
                false,
                true,
                false,
                100,
                &HashMap::new(),
            )
            .unwrap();
        assert_eq!(case["matches"].as_array().unwrap().len(), 1);
        let re = ws
            .search(
                &CustomIgnore::default(),
                r"fn \w+\(",
                true,
                false,
                false,
                100,
                &HashMap::new(),
            )
            .unwrap();
        assert_eq!(re["matches"].as_array().unwrap().len(), 2);
        assert!(ws
            .search(
                &CustomIgnore::default(),
                "(",
                true,
                false,
                false,
                100,
                &HashMap::new()
            )
            .is_err());
        let capped = ws
            .search(
                &CustomIgnore::default(),
                "needle",
                false,
                false,
                false,
                2,
                &HashMap::new(),
            )
            .unwrap();
        assert_eq!(capped["matches"].as_array().unwrap().len(), 2);
        assert_eq!(capped["truncated"], true);
    }
}
