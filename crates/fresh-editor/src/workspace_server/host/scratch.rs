//! Plugin staging directories (`scratch.create`, `scratch.discard`,
//! `scratch.fetch`, `scratch.install`) for a client that runs the editor's
//! plugins: the plugin API's `scratchCreate`, `scratchPath`,
//! `scratchDiscard`, `installScratch`, and `httpFetch` into one. They are made and removed by the
//! editor's own store ([`OwnedStore`]), in the editor's configuration
//! folder, so a plugin names one by its token and never by a path. A token
//! is its client's: another client's discard removes nothing, and a
//! client's directories go when it does.

use crate::config_io::DirectoryContext;
use crate::services::plugins::owned_store::OwnedStore;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use std::collections::HashMap;
use std::sync::{Mutex, OnceLock};

#[derive(Default)]
pub struct Scratch {
    /// Made the first time a directory is asked for, in the editor's
    /// folders as the server finds them then.
    store: OnceLock<OwnedStore>,
    /// Each live token's client.
    owners: Mutex<HashMap<String, u64>>,
}

impl Scratch {
    fn store(&self, dirs: impl FnOnce() -> Option<DirectoryContext>) -> Result<&OwnedStore> {
        if let Some(s) = self.store.get() {
            return Ok(s);
        }
        let Some(d) = dirs() else {
            return Err(err(
                Code::Failed,
                "the editor's configuration folder cannot be found".to_string(),
            ));
        };
        Ok(self
            .store
            .get_or_init(|| OwnedStore::new(d.config_dir, d.data_dir)))
    }

    /// A staging directory labelled `label`: its token and path (none: it
    /// could not be made, as `scratchCreate` returns `null`).
    pub fn create(
        &self,
        client: u64,
        label: &str,
        dirs: impl FnOnce() -> Option<DirectoryContext>,
    ) -> Result<msg::ScratchToken> {
        let store = self.store(dirs)?;
        let Some(token) = store.scratch_create(label) else {
            return Ok(msg::ScratchToken {
                token: None,
                path: None,
            });
        };
        let path = store
            .scratch_path(&token)
            .map(|p| p.to_string_lossy().into_owned());
        self.owners.lock().unwrap().insert(token.clone(), client);
        Ok(msg::ScratchToken {
            token: Some(token),
            path,
        })
    }

    /// Client `client`'s directory `token` removed: false for a token that
    /// names none of its own.
    pub fn discard(&self, client: u64, token: &str) -> bool {
        let mut owners = self.owners.lock().unwrap();
        if owners.get(token) != Some(&client) {
            return false;
        }
        owners.remove(token);
        drop(owners);
        self.store.get().is_some_and(|s| s.scratch_discard(token))
    }

    /// Client `client`'s directory `token`, when it is one of its own.
    fn own_dir(&self, client: u64, token: &str) -> Option<std::path::PathBuf> {
        if self.owners.lock().unwrap().get(token) != Some(&client) {
            return None;
        }
        self.store.get()?.scratch_path(token)
    }

    /// `r.url` fetched into the client's directory `r.token`, at `r.path`
    /// inside it (plain names only: nothing outside it can be written).
    pub fn fetch(&self, client: u64, r: &msg::ScratchFetch) -> Result<msg::Fetched> {
        let Some(dir) = self.own_dir(client, &r.token) else {
            return Err(err(
                Code::BadRequest,
                "scratch.fetch: not a staging directory of this client".to_string(),
            ));
        };
        let Some(target) = inside(&dir, &r.path) else {
            return Err(err(
                Code::BadRequest,
                format!("scratch.fetch: {:?} is not a path in the directory", r.path),
            ));
        };
        if let Some(parent) = target.parent() {
            std::fs::create_dir_all(parent).map_err(|e| err(Code::Failed, e.to_string()))?;
        }
        Ok(
            match crate::services::http::download_to_file(&r.url, &target, &r.headers) {
                Ok(status) => msg::Fetched {
                    status: Some(status),
                    error: None,
                },
                Err(e) => msg::Fetched {
                    status: None,
                    error: Some(e),
                },
            },
        )
    }

    /// The client's directory `r.token` installed as the editor installs a
    /// package (false: not its own, or refused); the whole tree installed
    /// spends the token.
    pub fn install(&self, client: u64, r: &msg::ScratchInstall) -> bool {
        if self.own_dir(client, &r.token).is_none() {
            return false;
        }
        let installed = self
            .store
            .get()
            .is_some_and(|s| s.install_scratch(&r.token, &r.kind, &r.name, &r.subpath));
        // The whole tree installed spends the token; a subpath leaves it
        // live (and still the client's), so the rest can be discarded.
        if installed && r.subpath.is_empty() {
            self.owners.lock().unwrap().remove(&r.token);
        }
        installed
    }

    /// A client's event stream ended: its directories go.
    pub fn drop_client(&self, client: u64) {
        let gone: Vec<String> = {
            let mut owners = self.owners.lock().unwrap();
            let gone = owners
                .iter()
                .filter(|(_, c)| **c == client)
                .map(|(t, _)| t.clone())
                .collect();
            owners.retain(|_, c| *c != client);
            gone
        };
        if let Some(s) = self.store.get() {
            for token in gone {
                s.scratch_discard(&token);
            }
        }
    }
}

/// `rel` under `dir`, when every part of it is a plain name (no root, no
/// `..`, no `.`, nothing empty) and none that is there already is a
/// symbolic link (which would lead the write out of `dir`).
fn inside(dir: &std::path::Path, rel: &str) -> Option<std::path::PathBuf> {
    use std::path::Component;
    let path = std::path::Path::new(rel);
    let mut parts = path.components().peekable();
    parts.peek()?;
    let mut out = dir.to_path_buf();
    for part in parts {
        match part {
            Component::Normal(name) => out.push(name),
            _ => return None,
        }
        if std::fs::symlink_metadata(&out).is_ok_and(|m| m.file_type().is_symlink()) {
            return None;
        }
    }
    Some(out)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    fn dirs(root: &std::path::Path) -> impl FnOnce() -> Option<DirectoryContext> {
        let root = root.to_path_buf();
        move || Some(DirectoryContext::for_testing(&root))
    }

    #[test]
    fn a_directory_is_made_named_by_a_token_and_discarded_by_its_client() {
        let tmp = tempfile::tempdir().unwrap();
        let s = Scratch::default();
        let made = s.create(1, "patch", dirs(tmp.path())).unwrap();
        let token = made.token.unwrap();
        let path = PathBuf::from(made.path.unwrap());
        assert!(path.is_dir());
        assert!(path.starts_with(tmp.path()));
        // Another client's discard removes nothing.
        assert!(!s.discard(2, &token));
        assert!(path.is_dir());
        assert!(s.discard(1, &token));
        assert!(!path.exists());
        // A spent token names nothing.
        assert!(!s.discard(1, &token));
    }

    #[test]
    fn a_clients_directories_go_with_it() {
        let tmp = tempfile::tempdir().unwrap();
        let s = Scratch::default();
        let mine = PathBuf::from(s.create(1, "a", dirs(tmp.path())).unwrap().path.unwrap());
        let theirs = PathBuf::from(s.create(2, "b", dirs(tmp.path())).unwrap().path.unwrap());
        s.drop_client(1);
        assert!(!mine.exists());
        assert!(theirs.is_dir());
    }

    #[test]
    fn a_fetch_writes_only_inside_its_clients_directory() {
        let tmp = tempfile::tempdir().unwrap();
        let s = Scratch::default();
        let token = s
            .create(1, "font", dirs(tmp.path()))
            .unwrap()
            .token
            .unwrap();
        let fetch = |client, path: &str| {
            s.fetch(
                client,
                &msg::ScratchFetch {
                    token: token.clone(),
                    path: path.to_string(),
                    // Nothing listens here: the fetch fails, but is made.
                    url: "http://127.0.0.1:9/".to_string(),
                    headers: Vec::new(),
                },
            )
        };
        // Another client's directory, and paths that leave it, are refused.
        assert!(fetch(2, "a.ttf").is_err());
        for bad in ["../a.ttf", "/etc/a", "", "./a", "x/../../a"] {
            assert!(fetch(1, bad).is_err(), "{bad:?}");
        }
        let made = fetch(1, "sub/a.ttf").unwrap();
        assert_eq!(made.status, None);
        assert!(made.error.is_some());
    }

    #[test]
    fn a_directory_is_installed_only_by_its_client() {
        let tmp = tempfile::tempdir().unwrap();
        let s = Scratch::default();
        let made = s.create(1, "font", dirs(tmp.path())).unwrap();
        let token = made.token.unwrap();
        std::fs::write(PathBuf::from(made.path.unwrap()).join("a.ttf"), b"x").unwrap();
        let install = |client| {
            s.install(
                client,
                &msg::ScratchInstall {
                    token: token.clone(),
                    kind: "font".to_string(),
                    name: "a-font".to_string(),
                    subpath: String::new(),
                },
            )
        };
        assert!(!install(2));
        assert!(install(1));
        // Spent: it names nothing now.
        assert!(!install(1));
        assert!(!s.discard(1, &token));
    }

    #[test]
    fn a_subpath_installed_leaves_the_rest_its_clients_to_discard() {
        let tmp = tempfile::tempdir().unwrap();
        let s = Scratch::default();
        let made = s.create(1, "pkg", dirs(tmp.path())).unwrap();
        let token = made.token.unwrap();
        let path = PathBuf::from(made.path.unwrap());
        std::fs::create_dir_all(path.join("packages/thing")).unwrap();
        std::fs::write(path.join("packages/thing/plugin.ts"), b"x").unwrap();
        assert!(s.install(
            1,
            &msg::ScratchInstall {
                token: token.clone(),
                kind: "plugin".to_string(),
                name: "thing".to_string(),
                subpath: "packages/thing".to_string(),
            },
        ));
        assert!(s.discard(1, &token));
        assert!(!path.exists());
    }

    #[cfg(unix)]
    #[test]
    fn a_fetch_does_not_follow_a_link_out_of_its_directory() {
        let tmp = tempfile::tempdir().unwrap();
        let outside = tempfile::tempdir().unwrap();
        let s = Scratch::default();
        let made = s.create(1, "font", dirs(tmp.path())).unwrap();
        let token = made.token.unwrap();
        let path = PathBuf::from(made.path.unwrap());
        std::os::unix::fs::symlink(outside.path(), path.join("away")).unwrap();
        std::os::unix::fs::symlink(outside.path().join("f"), path.join("file")).unwrap();
        for bad in ["away/x.ttf", "file"] {
            let r = s.fetch(
                1,
                &msg::ScratchFetch {
                    token: token.clone(),
                    path: bad.to_string(),
                    url: "http://127.0.0.1:9/".to_string(),
                    headers: Vec::new(),
                },
            );
            assert!(r.is_err(), "{bad:?}");
        }
    }

    #[test]
    fn without_a_configuration_folder_a_directory_is_refused() {
        let s = Scratch::default();
        assert!(s.create(1, "x", || None).is_err());
    }
}
