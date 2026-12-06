//! Git's ignore rules, applied as git applies them.
//!
//! - `.git/info/exclude` applies to the whole repository, below every
//!   `.gitignore`.
//! - Each folder's `.gitignore` applies to what is inside the folder (not to
//!   the folder itself), a deeper file deciding over a shallower one: the
//!   last rule that matches a path, in the deepest file that has one,
//!   decides, so a `!pattern` re-includes what a shallower file excluded.
//! - Everything inside an ignored folder is ignored, whatever rules lie
//!   inside it: git never reads them.
//!
//! [`GitIgnoreRules`] holds rules already read and answers from them; the
//! file explorer installs each folder's `.gitignore` as it expands it.
//! [`GitIgnores`] reads them itself, through a [`FileSystem`] (so through the
//! authority, on any host), the first time a path under a folder is asked
//! about, and remembers which folders are ignored: what a walk over a whole
//! tree (file finding, project search) wants.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use fresh_editor_core::model::host_path::AsHostPath;
use ignore::gitignore::{Gitignore, GitignoreBuilder};
use ignore::Match;

use crate::model::filesystem::FileSystem;

/// Rules parsed from `contents`, a `.gitignore`-format file at `source`,
/// whose patterns are relative to `base`. A malformed line is skipped, as
/// git skips it.
fn parse(base: &Path, source: &Path, contents: &[u8]) -> Option<Gitignore> {
    let mut builder = GitignoreBuilder::new(base);
    for line in contents.split(|&b| b == b'\n') {
        let line = String::from_utf8_lossy(line);
        if let Err(e) = builder.add_line(Some(source.to_path_buf()), &line) {
            tracing::debug!("skipping a malformed line of {}: {e}", source.display());
        }
    }
    builder
        .build()
        .map_err(|e| tracing::warn!("cannot read the rules of {}: {e}", source.display()))
        .ok()
}

/// What `rules`, rooted at `base`, say of `path`: ignored, re-included, or
/// nothing.
fn matched(rules: &Gitignore, base: &Path, path: &Path, is_dir: bool) -> Option<bool> {
    // Relative, so the matcher never sees a root it does not have.
    let rel = path.strip_prefix(base).ok()?;
    if rel.as_os_str().is_empty() {
        return None;
    }
    match rules.matched(rel, is_dir) {
        Match::Ignore(_) => Some(true),
        Match::Whitelist(_) => Some(false),
        Match::None => None,
    }
}

/// The ignore rules of a tree, as read so far.
#[derive(Debug, Default)]
pub struct GitIgnoreRules {
    /// Each folder's `.gitignore`.
    folders: HashMap<PathBuf, Gitignore>,
    /// The repository's `.git/info/exclude`, with the repository's root.
    exclude: Option<(PathBuf, Gitignore)>,
}

impl GitIgnoreRules {
    pub fn new() -> Self {
        Self::default()
    }

    /// Install `dir`'s `.gitignore`, from its contents. Replaces what `dir`
    /// had; false when it could not be read as rules.
    pub fn set_folder(&mut self, dir: &Path, contents: &[u8]) -> bool {
        match parse(dir, &dir.join(".gitignore"), contents) {
            Some(rules) => {
                self.folders.insert(dir.to_path_buf(), rules);
                true
            }
            None => false,
        }
    }

    /// Forget `dir`'s `.gitignore`.
    pub fn remove_folder(&mut self, dir: &Path) {
        self.folders.remove(dir);
    }

    /// The folders whose `.gitignore` is installed.
    pub fn folders(&self) -> impl Iterator<Item = &Path> {
        self.folders.keys().map(PathBuf::as_path)
    }

    /// Install the repository at `root`'s `.git/info/exclude`, from its
    /// contents.
    pub fn set_exclude(&mut self, root: &Path, contents: &[u8]) {
        let source = root.join(".git").join("info").join("exclude");
        self.exclude = parse(root, &source, contents).map(|rules| (root.to_path_buf(), rules));
    }

    /// What the rules of the folders holding `path` (and the repository's
    /// exclude file) say of `path` itself, the deepest deciding: ignored,
    /// re-included, or nothing. Says nothing of the folders above it: see
    /// [`Self::is_ignored`].
    pub fn verdict(&self, path: &Path, is_dir: bool) -> Option<bool> {
        let mut verdict = self
            .exclude
            .as_ref()
            .and_then(|(root, rules)| matched(rules, root, path, is_dir));
        // The folders above `path`, shallowest first.
        let mut folders: Vec<&Path> = path.ancestors().skip(1).collect();
        folders.reverse();
        for dir in folders {
            if let Some(rules) = self.folders.get(dir) {
                if let Some(v) = matched(rules, dir, path, is_dir) {
                    verdict = Some(v);
                }
            }
        }
        verdict
    }

    /// Whether `path` is ignored: inside an ignored folder, or by its own
    /// [`Self::verdict`].
    pub fn is_ignored(&self, path: &Path, is_dir: bool) -> bool {
        let mut above: Vec<&Path> = path.ancestors().skip(1).collect();
        above.reverse();
        above
            .into_iter()
            .any(|dir| self.verdict(dir, true) == Some(true))
            || self.verdict(path, is_dir) == Some(true)
    }
}

/// The ignore rules of the tree under `root`, read through its filesystem as
/// they are needed.
pub struct GitIgnores {
    root: PathBuf,
    fs: Arc<dyn FileSystem + Send + Sync>,
    rules: GitIgnoreRules,
    /// Folders whose `.gitignore` was read (or found missing).
    read: HashSet<PathBuf>,
    /// Whether each folder asked about is ignored.
    folders: HashMap<PathBuf, bool>,
}

impl GitIgnores {
    /// The rules of the tree under `root`; reads its `.git/info/exclude`.
    pub fn new(root: &Path, fs: Arc<dyn FileSystem + Send + Sync>) -> Self {
        let mut rules = GitIgnoreRules::new();
        let exclude = fs.at(root.as_host()).join_rel(".git/info/exclude");
        if let Ok(contents) = fs.read_file(exclude.as_host_path()) {
            rules.set_exclude(root, &contents);
        }
        Self {
            root: root.to_path_buf(),
            fs,
            rules,
            read: HashSet::new(),
            folders: HashMap::new(),
        }
    }

    /// Read `dir`'s `.gitignore`, once.
    fn read(&mut self, dir: &Path) {
        if !self.read.insert(dir.to_path_buf()) {
            return;
        }
        let file = self
            .fs
            .at(dir.as_host())
            .join_name(std::ffi::OsStr::new(".gitignore"));
        if let Ok(contents) = self.fs.read_file(file.as_host_path()) {
            self.rules.set_folder(dir, &contents);
        }
    }

    /// Whether `path` (under the root; anything else is not) is ignored;
    /// `is_dir` when it is a folder.
    pub fn is_ignored(&mut self, path: &Path, is_dir: bool) -> bool {
        if path == self.root || !path.starts_with(&self.root) {
            return false;
        }
        let Some(parent) = path.parent() else {
            return false;
        };
        if parent != self.root && self.folder_ignored(parent) {
            return true;
        }
        // Every folder from the root down to `parent` has had its rules
        // read: `folder_ignored` read the ones above `parent`.
        let mut down: Vec<&Path> = parent
            .ancestors()
            .take_while(|d| d.starts_with(&self.root))
            .collect();
        down.reverse();
        let down: Vec<PathBuf> = down.into_iter().map(Path::to_path_buf).collect();
        for dir in &down {
            self.read(dir);
        }
        self.rules.verdict(path, is_dir) == Some(true)
    }

    /// Whether the folder `dir` is ignored, remembered.
    fn folder_ignored(&mut self, dir: &Path) -> bool {
        if let Some(&ignored) = self.folders.get(dir) {
            return ignored;
        }
        let ignored = self.is_ignored(dir, true);
        self.folders.insert(dir.to_path_buf(), ignored);
        ignored
    }

    /// The rules read so far.
    pub fn rules(&self) -> &GitIgnoreRules {
        &self.rules
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;

    fn rules(files: &[(&str, &str)]) -> GitIgnoreRules {
        let mut r = GitIgnoreRules::new();
        for (dir, contents) in files {
            r.set_folder(Path::new(dir), contents.as_bytes());
        }
        r
    }

    #[test]
    fn a_deeper_file_re_includes_what_a_shallower_one_ignored() {
        let r = rules(&[("/r", "*.log\n"), ("/r/keep", "!*.log\n")]);
        assert!(r.is_ignored(Path::new("/r/a.log"), false));
        assert!(!r.is_ignored(Path::new("/r/keep/a.log"), false));
        // The last matching rule of one file decides too.
        let r = rules(&[("/r", "*.log\n!important.log\n")]);
        assert!(r.is_ignored(Path::new("/r/x.log"), false));
        assert!(!r.is_ignored(Path::new("/r/important.log"), false));
    }

    #[test]
    fn everything_in_an_ignored_folder_is_ignored() {
        let r = rules(&[("/r", "build/\n"), ("/r/build", "!*\n")]);
        assert!(r.is_ignored(Path::new("/r/build"), true));
        assert!(r.is_ignored(Path::new("/r/build/out.txt"), false));
        assert!(r.is_ignored(Path::new("/r/build/deep/x"), false));
    }

    #[test]
    fn a_folders_rules_do_not_apply_to_the_folder_itself() {
        let r = rules(&[("/r/build", "*\n")]);
        assert!(!r.is_ignored(Path::new("/r/build"), true));
        assert!(r.is_ignored(Path::new("/r/build/x"), false));
    }

    #[test]
    fn the_exclude_file_applies_below_every_gitignore() {
        let mut r = rules(&[("/r/src", "!local.txt\n")]);
        r.set_exclude(Path::new("/r"), b"local.txt\n");
        assert!(r.is_ignored(Path::new("/r/local.txt"), false));
        assert!(!r.is_ignored(Path::new("/r/src/local.txt"), false));
    }

    #[test]
    fn rules_are_read_through_the_filesystem_as_they_are_needed() {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path();
        std::fs::create_dir_all(root.join(".git/info")).unwrap();
        std::fs::write(root.join(".git/info/exclude"), "secret\n").unwrap();
        std::fs::write(root.join(".gitignore"), "target/\n*.log\n").unwrap();
        std::fs::create_dir_all(root.join("src/keep")).unwrap();
        std::fs::write(root.join("src/keep/.gitignore"), "!*.log\n").unwrap();
        std::fs::create_dir_all(root.join("target/sub")).unwrap();
        std::fs::write(root.join("target/sub/.gitignore"), "!*\n").unwrap();

        let mut g = GitIgnores::new(root, Arc::new(StdFileSystem));
        assert!(g.is_ignored(&root.join("secret"), false));
        assert!(g.is_ignored(&root.join("a.log"), false));
        assert!(!g.is_ignored(&root.join("src/keep/a.log"), false));
        assert!(!g.is_ignored(&root.join("src/main.rs"), false));
        assert!(g.is_ignored(&root.join("target"), true));
        assert!(g.is_ignored(&root.join("target/sub/x"), false));
        assert!(!g.is_ignored(root, true));
        assert!(!g.is_ignored(Path::new("/elsewhere/a.log"), false));
        // Nothing inside the ignored folder was read.
        assert!(!g
            .rules()
            .folders()
            .any(|d| d.starts_with(root.join("target"))));
    }
}
