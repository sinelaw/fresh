//! Diff baselines kept for a client that asks the server to keep them
//! (`baseline.register`, `baseline.refresh`, `baseline.release`,
//! `baseline.pair`): the web client, which runs the editor's plugins on the
//! editor's plugin API (`registerDiffBaseline`, `diffBaselinePair`, …). They
//! are loaded and diffed as the terminal editor loads and diffs its own
//! ([`crate::services::diff_baseline`]), through the workspace's filesystem
//! and processes. A client's baselines go when it does.

use crate::model::encoding::Encoding;
use crate::services::diff_baseline::{diff_contents, load_text, BaselineContent, BaselineSpec};
use crate::workspace_server::host::authority::runtime;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::root::Root;
use anyhow::Result;
use fresh_core::api::DiffBaselineResult;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::Mutex;

struct Baseline {
    client: u64,
    spec: BaselineSpec,
    encoding: Encoding,
    content: BaselineContent,
}

#[derive(Default)]
pub struct Baselines {
    next: AtomicU64,
    held: Mutex<HashMap<u64, Baseline>>,
}

/// The text of `spec`, loaded through the workspace (git runs only in a
/// trusted one) and decoded with `encoding`.
fn load(
    ws: &Root,
    trusted: bool,
    spec: &BaselineSpec,
    encoding: Encoding,
) -> Result<BaselineContent> {
    if matches!(spec, BaselineSpec::Git { .. }) && !trusted {
        return Err(err(
            Code::Untrusted,
            "workspace is restricted: trust it to run git".to_string(),
        ));
    }
    let a = ws.authority.editor();
    let text = runtime()
        .block_on(load_text(
            a.filesystem.clone(),
            a.process_spawner.as_ref(),
            spec,
            encoding,
        ))
        .map_err(|e| err(Code::Failed, e))?;
    Ok(BaselineContent::new(text))
}

impl Baselines {
    /// Baseline `kind` (`disk`, `gitRef` at `git_ref`, `gitIndex`) of the
    /// file at `path`, loaded and decoded with `encoding` (its document's):
    /// its id.
    #[allow(clippy::too_many_arguments)]
    pub fn register(
        &self,
        ws: &Root,
        trusted: bool,
        client: u64,
        path: PathBuf,
        kind: &str,
        git_ref: Option<String>,
        encoding: Encoding,
    ) -> Result<u64> {
        if kind == "saved" {
            return Err(err(
                Code::BadRequest,
                "a saved baseline is the client's own buffer's".to_string(),
            ));
        }
        let spec =
            BaselineSpec::of(kind, Some(path), git_ref).map_err(|e| err(Code::BadRequest, e))?;
        let content = load(ws, trusted, &spec, encoding)?;
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        self.held.lock().unwrap().insert(
            id,
            Baseline {
                client,
                spec,
                encoding,
                content,
            },
        );
        Ok(id)
    }

    /// Baseline `id`'s text loaded again (its file changed, or HEAD moved).
    pub fn refresh(&self, ws: &Root, trusted: bool, client: u64, id: u64) -> Result<()> {
        let (spec, encoding) = self.with(client, id, |b| (b.spec.clone(), b.encoding))?;
        let content = load(ws, trusted, &spec, encoding)?;
        if let Some(b) = self.held.lock().unwrap().get_mut(&id) {
            b.content = content;
        }
        Ok(())
    }

    pub fn release(&self, client: u64, id: u64) {
        let mut held = self.held.lock().unwrap();
        if held.get(&id).is_some_and(|b| b.client == client) {
            held.remove(&id);
        }
    }

    /// Baselines `old` and `new` diffed (the file at HEAD against the file
    /// on disk: the git gutter's comparison).
    pub fn pair(&self, client: u64, old: u64, new: u64) -> Result<DiffBaselineResult> {
        let held = self.held.lock().unwrap();
        let get = |id: u64| {
            held.get(&id)
                .filter(|b| b.client == client)
                .ok_or_else(|| err(Code::NotFound, format!("unknown baseline id {id}")))
        };
        Ok(diff_contents(&get(old)?.content, &get(new)?.content))
    }

    /// A client's event stream ended: its baselines go.
    pub fn drop_client(&self, client: u64) {
        self.held.lock().unwrap().retain(|_, b| b.client != client);
    }

    fn with<T>(&self, client: u64, id: u64, f: impl FnOnce(&Baseline) -> T) -> Result<T> {
        let held = self.held.lock().unwrap();
        held.get(&id)
            .filter(|b| b.client == client)
            .map(f)
            .ok_or_else(|| err(Code::NotFound, format!("unknown baseline id {id}")))
    }
}
