//! Diff baselines kept for a client that asks the server to keep them
//! (`baseline.register`, `baseline.refresh`, `baseline.release`,
//! `baseline.pair`, `baseline.diff`, `baseline.lines`): the web client,
//! which runs the editor's plugins on the editor's plugin API
//! (`registerDiffBaseline`, `diffAgainstBaseline`, …). They
//! are loaded and diffed as the terminal editor loads and diffs its own
//! ([`crate::services::diff_baseline`]), through the workspace's filesystem
//! and processes. A client's baselines go when it does.

use crate::model::encoding::Encoding;
use crate::services::diff_baseline::{
    diff_contents, diff_texts, load_text, slice_lines, BaselineContent, BaselineSpec,
    FIDELITY_EXACT,
};
use crate::services::workspace_trust::TrustLevel;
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

/// The text of `spec`, loaded through the workspace (git runs only where the
/// file's project is trusted) and decoded with `encoding`.
fn load(ws: &Root, spec: &BaselineSpec, encoding: Encoding) -> Result<BaselineContent> {
    let a = ws.authority.editor();
    if let BaselineSpec::Git { cwd, .. } = spec {
        if a.workspace_trust.of_known(cwd).level != TrustLevel::Trusted {
            return Err(err(
                Code::Untrusted,
                "workspace is restricted: trust it to run git".to_string(),
            ));
        }
    }
    let text = runtime()
        .block_on(load_text(
            a.filesystem.clone(),
            a.programs().process_spawner.as_ref(),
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
        let content = load(ws, &spec, encoding)?;
        Ok(self.hold(Baseline {
            client,
            spec,
            encoding,
            content,
        }))
    }

    /// A loaded baseline kept: its id.
    fn hold(&self, b: Baseline) -> u64 {
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        self.held.lock().unwrap().insert(id, b);
        id
    }

    /// Baseline `id`'s text loaded again (its file changed, or HEAD moved).
    pub fn refresh(&self, ws: &Root, client: u64, id: u64) -> Result<()> {
        let (spec, encoding) = self.with(client, id, |b| (b.spec.clone(), b.encoding))?;
        let content = load(ws, &spec, encoding)?;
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

    /// Baseline `id` diffed against `text`, a document's text at version
    /// `revision` (the editor's diff of a buffer against a baseline).
    pub fn diff(
        &self,
        client: u64,
        id: u64,
        text: &str,
        revision: u64,
    ) -> Result<DiffBaselineResult> {
        self.with(client, id, |b| DiffBaselineResult {
            revision,
            fidelity: FIDELITY_EXACT.to_string(),
            hunks: diff_texts(&b.content.text, text),
        })
    }

    /// Lines of baseline `id`: each `(start, count)` range, without line
    /// breaks.
    pub fn lines(&self, client: u64, id: u64, ranges: &[(u32, u32)]) -> Result<Vec<Vec<String>>> {
        self.with(client, id, |b| slice_lines(&b.content, ranges))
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

#[cfg(test)]
mod tests {
    use super::*;

    fn held(b: &Baselines, client: u64, text: &str) -> u64 {
        b.hold(Baseline {
            client,
            spec: BaselineSpec::of("disk", Some(PathBuf::from("/f.txt")), None).unwrap(),
            encoding: Encoding::Utf8,
            content: BaselineContent::new(text.to_string()),
        })
    }

    #[test]
    fn a_document_is_diffed_against_a_baseline_as_the_editor_diffs_a_buffer() {
        let b = Baselines::default();
        let id = held(&b, 3, "a\nb\nc\n");
        let r = b.diff(3, id, "a\nB\nc\nd\n", 9).unwrap();
        assert_eq!(r.revision, 9);
        assert_eq!(r.fidelity, FIDELITY_EXACT);
        assert_eq!(r.hunks, diff_texts("a\nb\nc\n", "a\nB\nc\nd\n"));
        assert!(!r.hunks.is_empty());
        // Another client's baseline is not found.
        assert!(b.diff(4, id, "", 1).is_err());
    }

    #[test]
    fn a_baselines_lines_are_sliced_by_range() {
        let b = Baselines::default();
        let id = held(&b, 3, "one\ntwo\nthree\n");
        let lines = b.lines(3, id, &[(1, 2), (0, 1), (5, 1)]).unwrap();
        assert_eq!(
            lines,
            vec![
                vec!["two".to_string(), "three".to_string()],
                vec!["one".to_string()],
                Vec::<String>::new(),
            ]
        );
    }
}
