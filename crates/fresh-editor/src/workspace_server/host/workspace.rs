//! An open workspace ("session"): a root on a host, and everything the
//! server holds for it — its documents and their edit logs, terminals,
//! processes, watches and language servers, and whether it is trusted.
//!
//! Every session is independent: its clients (the browser tabs viewing it)
//! see only its events, and closing it stops what it started on its host.
//! The orchestrator (`src/orchestrator.rs`) keeps the sessions and routes
//! each client's operations to the one it views.
//!
//! A session also reports its **status**, for the orchestrator's overview:
//! open and unsaved documents, terminals and what each is doing (and the
//! agent state they decide, `agent`: one reading, every client's), processes,
//! diagnostics, the git branch, how many clients view it, and whether it
//! needs the user's attention — a terminal rang the bell, or an agent
//! session stopped working (it finished, exited, or waits on a question).
//! Attention stays until a client viewing the workspace has seen it
//! (`workspace.seen`).

use super::{lsp, lsp_edit, lsp_shapes, process, terminal};
use crate::model::ot;
use crate::workspace_server::host::docs::{self, Docs};
use crate::workspace_server::host::error::{self, err, Code};
use crate::workspace_server::host::hub::{Hub, Room};
use crate::workspace_server::host::languages;
use crate::workspace_server::host::orchestrator::{now_ms, Meta, Record};
use crate::workspace_server::host::recovery::Recovery;
use crate::workspace_server::host::root::{self, Root};
use crate::workspace_server::host::view_state;
use crate::workspace_server::protocol::msg::{self, Request as _};
use anyhow::Result;
use base64::Engine;
use fresh_core::file_uri::{file_uri_to_path, path_to_file_uri};
use serde_json::{json, Value};
use std::collections::HashMap;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::Duration;

/// How often a session's status is looked at.
const STATUS_EVERY: Duration = Duration::from_millis(1000);

/// How often the terminals' state is looked at.
const TERMS_EVERY: Duration = Duration::from_millis(250);

/// How long a document's text rests after an edit before its diagnostics
/// are pulled from a server that is asked for them.
const PULL_AFTER: Duration = Duration::from_millis(400);

/// A session's language servers, as an attached editor's manager takes
/// them.
struct SessionServers(std::sync::Weak<Workspace>);

impl crate::services::lsp::manager::SharedServers for SessionServers {
    fn servers_for(
        &self,
        language: &str,
        file_path: Option<&Path>,
        manual: bool,
    ) -> Vec<crate::services::lsp::manager::ServerHandle> {
        match self.0.upgrade() {
            // Started by itself, it is up to the trust of the file's project
            // (`Lsp::server_found`).
            Some(s) if !manual || s.trusted() => s.lsp.handles_for(language, file_path, manual),
            _ => Vec::new(),
        }
    }

    fn configure(&self, language: &str, configs: Vec<crate::types::LspServerConfig>) {
        if let Some(s) = self.0.upgrade() {
            s.lsp.configure(language, configs);
        }
    }

    fn crashed(&self, language: &str, server_name: &str) -> String {
        match self.0.upgrade() {
            Some(s) => s.lsp.crashed(language, server_name),
            None => String::new(),
        }
    }

    fn process_pending_restarts(&self) -> Vec<(String, bool, String)> {
        match self.0.upgrade() {
            Some(s) => s.lsp.process_pending_restarts(),
            None => Vec::new(),
        }
    }

    fn restart(&self, language: &str, file_path: Option<&Path>) {
        if let Some(s) = self.0.upgrade() {
            if let Err(e) = s.lsp_restart(language, file_path) {
                tracing::warn!("workspace server: {language} not restarted: {e}");
            }
        }
    }

    fn shutdown(&self, language: &str) {
        if let Some(s) = self.0.upgrade() {
            s.lsp_stop(language);
        }
    }
}

/// `t` as milliseconds since the epoch, as the protocol carries times.
pub fn epoch_ms(t: std::time::SystemTime) -> u64 {
    t.duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

/// A request's arguments, as its protocol type (`msg`) has them: what the
/// client sends is what is read here.
pub fn args<T: serde::de::DeserializeOwned>(op: &str, m: &Value) -> Result<T> {
    serde_json::from_value(m.clone()).map_err(|e| err(Code::BadRequest, format!("{op}: {e}")))
}

/// Each document's latest diagnostics report: its counts (errors,
/// warnings), for the workspace's status, and the `lsp.diagnostics` event
/// sent for it, for a client that joins the document later.
type DiagCounts = Arc<Mutex<HashMap<u64, DiagReport>>>;

struct DiagReport {
    errors: usize,
    warnings: usize,
    /// The event as sent, anchored at the version it describes.
    event: Value,
}

/// What the status looked at last time: each terminal's state and bells
/// (to see what changed), and the status last sent.
#[derive(Default)]
struct Seen {
    /// Each terminal's state and bells when last looked at.
    terms: HashMap<u64, (terminal::State, u64)>,
    sent: Option<Value>,
}

pub struct Workspace {
    /// Its identity: its `stable_id`, the editor window's and the
    /// registry's, which every request about it names (`workspace`).
    pub id: fresh_core::WindowId,
    /// Where it is listed among the server's workspaces (the order they
    /// were listed in): not an identity.
    pub seq: u64,
    /// Itself, for the work it hands to other threads.
    me: std::sync::Weak<Workspace>,
    pub ws: Arc<Root>,
    hub: Arc<Hub>,
    room: Room,
    docs: Arc<Mutex<Docs>>,
    terms: terminal::Terms,
    procs: process::Procs,
    /// The files and walks clients' `fs.call`s have open.
    fs_calls: crate::workspace_server::host::fs_calls::FsCalls,
    watches: process::Watches,
    /// Diff baselines kept for clients that ask (`baseline.*`).
    baselines: crate::workspace_server::host::baselines::Baselines,
    /// Project searches clients started (`search.begin`).
    searches: crate::workspace_server::host::search::Searches,
    lsp: lsp::Lsp,
    diags: DiagCounts,
    /// Why the workspace needs the user, until a viewer has seen it.
    attention: Mutex<Option<String>>,
    seen: Mutex<Seen>,
    /// What the user gave it (name, folder, pin), its host, when it was
    /// made and last worked in, its worktree.
    meta: Mutex<Meta>,
    /// The agents kept for it that are not started yet: a container's, until
    /// its programs run in one again, or the user has them run here
    /// ([`Self::run_programs`]).
    waiting_agents: Mutex<Vec<String>>,
    /// Its host's CPU counters at the last `host.stats` (none before the
    /// first), which the next one's CPU use is measured from.
    cpu: crate::workspace_server::host::skins::CpuSample,
    /// The clients pacing the look at the documents' files (`disk.pace`,
    /// `disk.check`: an editor, on its own poll's clock and interval):
    /// while there is one, the server's own follower stands aside.
    disk_pacers: Mutex<std::collections::HashSet<u64>>,
    /// Its documents' unsaved text kept in the recovery store
    /// ([`super::recovery`]); none when recovery is off or the server keeps
    /// no store.
    recovery: std::sync::OnceLock<Recovery>,
    /// The clients writing the documents' recovery on their own clock
    /// (`recovery.write`: an editor): while there is one, the server's own
    /// writer stands aside.
    recovery_pacers: Mutex<HashMap<u64, Option<fresh_core::WindowId>>>,
    /// The user's patterns for files a project listing leaves out (the
    /// editor's `file_explorer.custom_ignore_patterns`).
    custom_ignore: crate::view::file_tree::ignore::CustomIgnore,
    /// Wakes [`Self::follow_disk`] when a file-backed document opens or the
    /// last disk-pacing client leaves, and closes it when the workspace drops.
    disk_gate: Arc<super::hub::IdleGate>,
    /// Wakes [`Self::follow_status`] when a terminal opens or HTTP serving
    /// starts, and closes it when the workspace drops.
    status_gate: Arc<super::hub::IdleGate>,
}

impl Drop for Workspace {
    fn drop(&mut self) {
        self.disk_gate.close();
        self.status_gate.close();
    }
}

impl Workspace {
    pub fn new(
        seq: u64,
        ws: Arc<Root>,
        meta: Meta,
        hub: Arc<Hub>,
        config: &crate::config::Config,
        detection: Arc<crate::workspace_server::host::detection::Detection>,
        term_ids: terminal::TermIds,
    ) -> Arc<Workspace> {
        let id = meta.stable_id.clone();
        let room = Room::new(hub.clone(), &id);
        let docs = Arc::new(Mutex::new(Docs::with_threshold(
            config.editor.large_file_threshold_bytes as usize,
        )));
        let diags: DiagCounts = Arc::default();
        let session = Arc::new_cyclic(|weak: &std::sync::Weak<Workspace>| {
            let on_notify: lsp::OnNotify = {
                let room = room.clone();
                let docs = docs.clone();
                let diags = diags.clone();
                let weak = weak.clone();
                Arc::new(move |lang, event| match event {
                    lsp::ServerEvent::Notification("textDocument/publishDiagnostics", params) => {
                        publish_diagnostics(&room, &docs, &diags, params)
                    }
                    lsp::ServerEvent::Notification(..) => {}
                    // Every client keeps every file's, open or not (the
                    // editor's `getAllDiagnostics`).
                    lsp::ServerEvent::Published(uri, items) => room.broadcast(&json!({
                        "ev": "lsp.published", "uri": uri, "items": items,
                    })),
                    // Every client learns what it can ask of it; documents
                    // opened before it could be asked for their
                    // diagnostics are.
                    lsp::ServerEvent::Offers => {
                        if let Some(s) = weak.upgrade() {
                            s.lsp_changed();
                            s.pull_language(lang);
                        }
                    }
                    // Its copy of a document has diverged: send it again,
                    // whole, while the document is still open here.
                    lsp::ServerEvent::Desynced(uri) => {
                        if let Some(s) = weak.upgrade() {
                            s.lsp_resync(lang, uri);
                        }
                    }
                    // Its viewers stop asking it (it stays failed until
                    // restarted; `lsp.status` says why).
                    lsp::ServerEvent::Ended => room.broadcast(&json!({
                        "ev": "lsp.ended", "language": lang,
                        "why": format!("the {lang} language server ended"),
                    })),
                })
            };
            let on_request: lsp::OnRequest = {
                let weak = weak.clone();
                Arc::new(move |lang, method, params| match weak.upgrade() {
                    Some(s) => s.server_request(lang, method, params),
                    None => Value::Null,
                })
            };
            Workspace {
                id: id.clone(),
                seq,
                me: weak.clone(),
                lsp: lsp::Lsp::new(&id, ws.clone(), config, on_notify, on_request),
                ws: ws.clone(),
                hub,
                room: room.clone(),
                docs,
                terms: terminal::Terms::new(detection, term_ids),
                procs: process::Procs::default(),
                fs_calls: Default::default(),
                watches: process::Watches::default(),
                baselines: Default::default(),
                searches: Default::default(),
                diags,
                attention: Mutex::new(None),
                seen: Mutex::default(),
                meta: Mutex::new(meta),
                waiting_agents: Mutex::default(),
                cpu: crate::workspace_server::host::skins::CpuSample::default(),
                disk_pacers: Mutex::default(),
                recovery: std::sync::OnceLock::new(),
                recovery_pacers: Mutex::default(),
                custom_ignore: crate::view::file_tree::ignore::CustomIgnore::new(
                    &ws.root,
                    &config.file_explorer.custom_ignore_patterns,
                ),
                disk_gate: Arc::new(super::hub::IdleGate::default()),
                status_gate: Arc::new(super::hub::IdleGate::default()),
            }
        });
        session.hub.on_served(&session.status_gate);
        // Its trust, the folder's record, is the one gate: what it allows
        // runs, whichever client asks. Every client hears when it changes
        // or something wants it, and asks the person then.
        //
        // A change of the level gets the same answer whoever made it (a
        // browser, the terminal editor sharing the trust, a recorded
        // decision read again): trusted, its documents get their language
        // servers; lowered, the servers and the project's environment stop.
        //
        // The answer runs on a thread of its own, one at a time, and goes to
        // the level as it is then: an observer is called on the thread that
        // changed the trust, which may hold this workspace's locks (a
        // language server asking for trust from inside `lsp_open`), and a
        // quick change and back is one answer, not two racing.
        {
            let me = Arc::downgrade(&session);
            // The level last answered, and the trust's count of level
            // changes then: a count that moved is a change to answer, also
            // where the level is what it was (a change and back).
            let trust = session.trust();
            let state = |trust: &crate::services::workspace_trust::WorkspaceTrust| {
                (
                    trust.level(),
                    trust.level_changes(),
                    trust.project_changes(),
                )
            };
            let seen = Arc::new(Mutex::new(state(trust)));
            session.trust().on_change(move |trust| match me.upgrade() {
                Some(s) => {
                    // The level first, then what follows from it.
                    s.room.broadcast(&s.trust_state());
                    let answered = match seen.try_lock() {
                        Ok(seen) => *seen == state(trust),
                        // An answer is running: this one goes after it.
                        Err(_) => false,
                    };
                    if !answered {
                        let seen = seen.clone();
                        let spawned = std::thread::Builder::new()
                            .name("workspace-trust".into())
                            .spawn(move || {
                                let mut seen = seen.lock().unwrap();
                                let now = state(s.trust());
                                let was = std::mem::replace(&mut *seen, now);
                                if was.1 != now.1 {
                                    s.trust_level_changed(was.0, now.0);
                                } else if was.2 != now.2 {
                                    s.project_trust_changed(was.2 .1 != now.2 .1);
                                }
                            });
                        if let Err(e) = spawned {
                            tracing::warn!("workspace trust: cannot answer a change: {e}");
                        }
                    }
                    true
                }
                None => false,
            });
        }
        session.watches.start(room, ws);
        Workspace::follow_disk(&session);
        Workspace::follow_status(&session);
        session
    }

    /// What a change of the trust's level does here, whoever changed it.
    /// Trusted: documents opened while it was not get their language
    /// servers, and every client hears which languages it has
    /// (`workspace.trusted`). Below Trusted: the language servers stop, and
    /// a project environment that was active (direnv, a venv) is cleared,
    /// so nothing the project chose keeps running or keeps shaping what
    /// runs.
    fn trust_level_changed(
        &self,
        was: crate::services::workspace_trust::TrustLevel,
        now: crate::services::workspace_trust::TrustLevel,
    ) {
        use crate::services::workspace_trust::TrustLevel;
        // The same level after changes in between: what the one in between
        // did is answered too (a Trusted between two Restricted may have
        // started servers and an environment).
        let was = match (was == now, now) {
            (true, TrustLevel::Trusted) => TrustLevel::Restricted,
            (true, _) => TrustLevel::Trusted,
            (false, _) => was,
        };
        if (was == TrustLevel::Trusted) != (now == TrustLevel::Trusted) {
            self.follow_repo_config();
        }
        if now == TrustLevel::Trusted {
            self.lsp_reopen();
        } else if was == TrustLevel::Trusted {
            self.lsp.stop_all();
            let env = &self.ws.authority.editor().env_provider;
            if env.is_active() {
                env.clear();
            }
        }
        // Every client's list says so now, not at the next look.
        self.publish_status();
    }

    /// The project's own settings count only while the project is trusted,
    /// and that just changed: its language servers
    /// are configured again, and every client reads its settings again.
    fn follow_repo_config(&self) {
        let Some(dirs) = self.trust().directories() else {
            return;
        };
        let root = &self.ws.root;
        let resolver = crate::config_io::ConfigResolver::new(dirs.clone(), root.clone());
        if !resolver.repo_has_settings() {
            return;
        }
        let config = crate::workspace_server::host::languages::config_at(&dirs, root);
        for language in resolver.repo_lsp_languages() {
            let servers = config.lsp.get(&language);
            let servers = servers.map_or_else(Vec::new, |c| c.as_slice().to_vec());
            self.lsp.configure(&language, servers);
        }
        self.room.broadcast(&json!({"ev": "settings.changed"}));
    }

    /// The documents open here, opened again on the language servers that
    /// may now have them, and every client told which languages have one.
    fn lsp_reopen(&self) {
        let mut docs = self.docs.lock().unwrap();
        let ids: Vec<u64> = docs.docs.keys().copied().collect();
        for id in ids {
            if let Ok(d) = docs.get(id) {
                // Closed first where a server has it already (a client
                // opened it as the trust changed): it is told of the
                // document once, not twice.
                self.lsp_close(d);
                if let Err(e) = self.lsp_open(d) {
                    tracing::warn!("language server for a trusted workspace: {e}");
                }
            }
        }
        drop(docs);
        self.room
            .broadcast(&json!({"ev": "workspace.trusted", "lsp": self.lsp.languages()}));
    }

    /// The workspace's programs run as `programs` from now on, for every
    /// client. Its documents stay as they are: they are files, which this
    /// does not touch. Its language servers start again there, and so do the
    /// agents that waited for a container. Its terminals and processes run on
    /// where they are: whoever opened them moves them.
    pub fn run_programs(&self, programs: crate::services::authority::Programs) {
        let authority = self.ws.authority.editor();
        authority.set_programs(programs);
        self.edit_meta(|m| m.host = authority.session_spec());
        self.lsp.programs_moved();
        self.start_waiting_agents();
        self.publish_status();
        // Looking for the servers there asks a container, which takes a
        // while: not on the caller's thread, an editor's.
        let me = self.me.clone();
        let spawned = std::thread::Builder::new()
            .name("lsp-reopen".into())
            .spawn(move || {
                if let Some(s) = me.upgrade() {
                    s.lsp_reopen();
                }
            });
        if let Err(e) = spawned {
            tracing::warn!("workspace {}: no language servers: {e}", self.id);
        }
    }

    /// Take up the agents kept for the workspace, `kept` to run on `host`:
    /// now, or, a container's, once its programs run in one.
    pub fn resume_agents(
        &self,
        host: &crate::services::authority::SessionAuthoritySpec,
        kept: Vec<String>,
    ) {
        *self.waiting_agents.lock().unwrap() = kept;
        if host.plugin().is_none() || self.ws.authority.editor().programs().plugin.is_some() {
            self.start_waiting_agents();
        }
    }

    /// Start the agents that wait where they left off, where terminals may
    /// run: in a Blocked workspace they are kept. One that cannot be started
    /// (the container's client is not installed) waits on.
    fn start_waiting_agents(&self) {
        if !self.runs_host_programs() {
            return;
        }
        let agents = std::mem::take(&mut *self.waiting_agents.lock().unwrap());
        for cmd in agents {
            if let Err(e) =
                self.open_terminal(msg::pty_size(120, 30, 0, 0), None, Some(&cmd), Some(&cmd))
            {
                eprintln!("workspace {}: {cmd}: {e}", self.id);
                self.waiting_agents.lock().unwrap().push(cmd);
            }
        }
    }

    /// The trust of another project files were opened from changed: its
    /// files get their language servers, or (`lowered`) lose them.
    fn project_trust_changed(&self, lowered: bool) {
        if lowered {
            self.lsp.stop_all();
        }
        self.lsp_reopen();
    }

    /// The workspace's trust: its authority's Workspace Trust, the one the
    /// editor keeps for the project (a window's own, when an editor brings
    /// the workspace), which every program it runs is gated by. A folder
    /// nobody has decided about is Restricted, and asks when something
    /// needs more ([`Self::trust_state`]).
    fn trust(&self) -> &crate::services::workspace_trust::WorkspaceTrust {
        &self.ws.authority.editor().workspace_trust
    }

    /// The trust as its clients show it (`workspace.trust_state`): the
    /// level, whether a person chose it, and what was refused for want of a
    /// decision (`wanted`; empty once decided or put off). A client asks
    /// the person while `wanted` is not empty.
    pub fn trust_state(&self) -> Value {
        let trust = self.trust();
        json!({
            "ev": "workspace.trust_state",
            "level": trust.level().as_str(),
            "chosen": trust.is_chosen(),
            "wanted": trust.wanted(),
            "projects": self.trust_projects(),
        })
    }

    /// The other projects files were opened from, their trust, and what
    /// waits for the person to decide about each.
    fn trust_projects(&self) -> Vec<Value> {
        let questions = self.trust().questions();
        let wanted = |folder: &str| {
            questions
                .iter()
                .find(|q| !q.own && q.folder.to_string_lossy() == folder)
                .map(|q| q.programs.clone())
                .unwrap_or_default()
        };
        self.trust()
            .other_projects()
            .into_iter()
            .map(|p| {
                json!({
                    "wanted": wanted(&p.folder),
                    "folder": p.folder,
                    "level": p.level,
                    "chosen": p.chosen,
                })
            })
            .collect()
    }

    /// Whether the workspace may run things of its own: it is trusted.
    pub fn trusted(&self) -> bool {
        self.trust().level() == crate::services::workspace_trust::TrustLevel::Trusted
    }

    /// Whether the project of the file at `path` is trusted.
    fn runs_for(&self, path: &Path) -> bool {
        let trust = self.trust();
        path.parent()
            .map_or(trust.level(), |dir| trust.of_known(dir).level)
            == crate::services::workspace_trust::TrustLevel::Trusted
    }

    /// Whether another project a file was opened from is trusted.
    fn trusts_some_project(&self) -> bool {
        let projects = self.trust().other_projects();
        projects.iter().any(|p| p.level == "trusted")
    }

    /// Whether a program may run on the server's own computer for this
    /// workspace (`proc.run` with `host`, `image.capture`), and a terminal
    /// start: unless it is Blocked; under Restricted the trust decides for
    /// each command, as for the editor's `spawnHostProcess`, and the user's
    /// own shell runs (see `services::workspace_trust`).
    pub fn runs_host_programs(&self) -> bool {
        self.trust().level() != crate::services::workspace_trust::TrustLevel::Blocked
    }

    fn runs_terminals(&self) -> bool {
        self.runs_host_programs()
    }

    /// The workspace's name: its root folder's.
    pub fn name(&self) -> String {
        self.ws
            .root
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_else(|| self.ws.root.to_string_lossy().into_owned())
    }

    pub fn meta(&self) -> Meta {
        self.meta.lock().unwrap().clone()
    }

    /// The plugin's payload its programs run by; for a container's workspace
    /// a window took up again, from before its plugin has attached it.
    pub fn plugin(&self) -> Option<crate::services::authority::AuthorityPayload> {
        self.meta().host.plugin().cloned()
    }

    pub fn edit_meta(&self, f: impl FnOnce(&mut Meta)) {
        f(&mut self.meta.lock().unwrap());
    }

    /// The workspace as the registry keeps it, with how to take up again
    /// the agents running in it now.
    pub fn record(&self) -> Record {
        let mut meta = self.meta();
        meta.resume = self
            .terms
            .list()
            .iter()
            .filter(|t| t["state"] != "exited")
            .filter_map(|t| t["resume"].as_str().map(str::to_string))
            .chain(self.waiting_agents.lock().unwrap().iter().cloned())
            .collect();
        Record {
            seq: self.seq,
            root: self.ws.root.to_string_lossy().into_owned(),
            trusted: self.runs_host_programs(),
            meta,
        }
    }

    /// The workspace as the orchestrator lists it: `name` is its folder's,
    /// `label` the user's name for it.
    pub fn entry(&self) -> Value {
        let m = self.meta();
        json!({
            "id": m.stable_id, "name": self.name(), "label": m.name,
            "root": self.ws.root.to_string_lossy(),
            "host": crate::workspace_server::host::authority::HostSpec::of(&m.host),
            // On another machine: how the editor's `listWindows` names it
            // (`remote`), connected while it is open here.
            "remote": m.host.remote_backend_info(true),
            "folder": m.folder, "pinned": m.pinned,
            "created": m.created, "worktree": m.worktree, "status": self.status(), "error": null,
        })
    }

    /// What a client working in the workspace starts from
    /// (`workspace.hello`).
    pub fn hello(&self) -> Value {
        let trusted = self.trusted();
        json!({
            "id": self.id, "name": self.name(), "root": self.ws.root.to_string_lossy(),
            "host": crate::workspace_server::host::authority::HostSpec::of(&self.meta().host),
            // Its host as the editor's window names it (`getAuthorityLabel`;
            // `""` for this computer).
            "authority_label": self.ws.authority.editor().programs().display_label,
            // Whether a terminal of this workspace runs on another machine
            // than the one serving it (`editor.terminalsRunElsewhere`): such a
            // terminal is told nothing of the editor's own socket or binary.
            "terminals_run_elsewhere": !self.ws.authority.editor().terminals_run_here(),
            "trusted": trusted,
            // The level as the editor's plugins read it
            // (`workspaceTrustLevel`), and whether a person chose it
            // (`workspaceTrustChosen`): Markdown code-block tools wait for
            // that, not for a folder Fresh trusted by itself.
            "trust_level": self.trust().level().as_str(),
            "trust_chosen": self.trust().is_chosen(),
            // What waits for a decision: a client asks the person about it
            // (as `workspace.trust_state` tells it later).
            "trust_wanted": self.trust().wanted(),
            "trust_projects": self.trust_projects(),
            "terminals": self.terms.list(),
            // Finding the servers runs a probe on the host: only once
            // trusted (then sent with `workspace.trusted`).
            "lsp": if trusted || self.trusts_some_project() { self.lsp.languages() } else { vec![] },
            // Those started so far, as `lsp.status` reports them.
            "servers": self.lsp.status(),
            // Every file's diagnostics so far (`lsp.published` after).
            "published": self.lsp.published(),
        })
    }

    /// Unsaved documents.
    pub fn modified(&self) -> usize {
        self.docs
            .lock()
            .unwrap()
            .docs
            .values()
            .filter(|d| d.buffer.is_modified())
            .count()
    }

    /// The workspace's live status (see the module's documentation).
    pub fn status(&self) -> Value {
        let terms = self.terms.snapshots();
        let (open, modified, ids): (usize, usize, Vec<u64>) = {
            let docs = self.docs.lock().unwrap();
            (
                docs.docs.len(),
                docs.docs
                    .values()
                    .filter(|d| d.buffer.is_modified())
                    .count(),
                docs.docs.keys().copied().collect(),
            )
        };
        let (errors, warnings) = {
            let mut diags = self.diags.lock().unwrap();
            diags.retain(|id, _| ids.contains(id));
            diags
                .values()
                .fold((0, 0), |(e, w), r| (e + r.errors, w + r.warnings))
        };
        json!({
            "trusted": self.trusted(),
            "docs": open, "modified": modified,
            "terminals": terms.iter().map(terminal::Snapshot::json).collect::<Vec<_>>(),
            "agent": agent_state(&terms),
            "procs": self.procs.count(),
            "errors": errors, "warnings": warnings,
            "branch": git_branch(&self.ws),
            "viewers": self.room.viewers(),
            "worked": self.meta.lock().unwrap().worked,
            "attention": *self.attention.lock().unwrap(),
        })
    }

    /// Look at the status: raise attention for what changed in the
    /// terminals, and tell every client (`workspace.status`) when the status
    /// differs from the last one sent.
    pub fn publish_status(&self) {
        let mut seen = self.seen.lock().unwrap();
        let terms = self.terms.snapshots();
        for t in &terms {
            let name = &t.name;
            let reason = match seen.terms.get(&t.id).copied() {
                Some((_, b)) if t.bells > b => Some(format!("{name} rang the bell")),
                // An agent stopped working: it asks, it finished work, or
                // it ended.
                Some((s, _)) if t.agent() && s != t.state => match t.state {
                    terminal::State::Waiting => Some(format!("{name} is waiting for you")),
                    terminal::State::Done => Some(format!("{name} finished")),
                    terminal::State::Exited => Some(format!("{name} exited")),
                    terminal::State::Working | terminal::State::Idle | terminal::State::Unknown => {
                        None
                    }
                },
                _ => None,
            };
            if let Some(r) = reason {
                *self.attention.lock().unwrap() = Some(r);
            }
            seen.terms.insert(t.id, (t.state, t.bells));
        }
        seen.terms.retain(|id, _| terms.iter().any(|t| t.id == *id));
        let status = self.status();
        if seen.sent.as_ref() != Some(&status) {
            self.hub.broadcast(
                &json!({"ev": "workspace.status", "workspace": &self.id, "status": status}),
            );
            seen.sent = Some(status);
        }
    }

    /// Send `signal` to everything its terminals run: how many process
    /// groups it reached.
    pub fn signal(&self, signal: &str) -> Result<usize> {
        self.terms.signal(signal)
    }

    /// A viewer has seen what needed attention.
    pub fn seen(&self) {
        *self.attention.lock().unwrap() = None;
        self.terms.seen();
        self.publish_status();
    }

    /// Look at the terminals every [`TERMS_EVERY`] while the session
    /// lives, and the status when they changed (a terminal goes quiet with
    /// no event to tell it): every client shows their state. The whole
    /// status (its branch read off the host's disk among it) is looked at
    /// every [`STATUS_EVERY`] too while the server is served over HTTP: the
    /// clients that list workspaces connect over HTTP.
    fn follow_status(session: &Arc<Workspace>) {
        let weak = Arc::downgrade(session);
        let gate = session.status_gate.clone();
        std::thread::spawn(move || {
            crate::services::set_background_thread_qos();
            let mut last: Vec<Value> = Vec::new();
            let mut whole = std::time::Instant::now();
            loop {
                let seen = gate.gen();
                let (terms, served) = {
                    let Some(s) = weak.upgrade() else { return };
                    let terms = s.terms.list();
                    let served = s.hub.served();
                    let due = served && whole.elapsed() >= STATUS_EVERY;
                    if terms != last || due {
                        whole = std::time::Instant::now();
                        last = terms.clone();
                        s.publish_status();
                    }
                    (terms, served)
                };
                if terms.is_empty() && !served {
                    if !gate.wait_if_unchanged(seen) {
                        return;
                    }
                } else if !gate.wait_interval(TERMS_EVERY) {
                    return;
                }
            }
        });
    }

    // ---- documents ------------------------------------------------------
    //
    // What each document request does ([`Op`]), for every client alike.

    /// A new untitled document, held by `client`.
    fn doc_new(&self, client: u64) -> docs::DocInfo {
        let mut docs = self.docs.lock().unwrap();
        let kept = self.recovery.get().map(|r| r.untitled_numbers());
        let id = docs.create(client, &kept.unwrap_or_default(), self.ws.fs());
        docs.get(id)
            .map(|d| d.info())
            .unwrap_or_else(|_| unreachable!())
    }

    /// Join the untitled document number `n`, kept for its unsaved text.
    fn doc_join_untitled(&self, client: u64, n: u64) -> Result<docs::DocInfo> {
        let mut docs = self.docs.lock().unwrap();
        if let (Some(recovery), false) = (self.recovery.get(), docs.has_untitled(n)) {
            recovery.restore_untitled(&mut docs, &self.ws.fs(), n);
        }
        let id = docs.join_untitled(client, n)?;
        let d = docs.get(id)?;
        self.send_diagnostics(client, d);
        Ok(d.info())
    }

    /// Open (or join) the document of the file at `path` (relative: to the
    /// workspace's root) for `client`.
    fn doc_open(
        &self,
        client: u64,
        path: &str,
        read: docs::ReadAs,
        followed: bool,
    ) -> Result<docs::DocInfo> {
        let path = self.ws.resolve(path);
        self.trust_opened(&path, followed);
        let mut docs = self.docs.lock().unwrap();
        let (id, new) = docs.load_with(&path, self.ws.fs(), read)?;
        if new {
            // Its unsaved text kept, before the client holds it: it reads
            // it with the rest.
            if let Some(recovery) = self.recovery.get() {
                recovery.restore_file(&mut docs, &self.ws.fs(), id, &mut |_, _| Ok(()));
            }
        }
        docs.open(client, &path, self.ws.fs())?;
        self.disk_gate.notify();
        let d = docs.get(id)?;
        if new {
            self.lsp_open(d)?;
        }
        if !new || !self.trusted() {
            self.send_diagnostics(client, d);
        }
        Ok(d.info())
    }

    /// The file at `path` is opened here: its project's trust counts from
    /// now on.
    fn trust_opened(&self, path: &Path, followed: bool) {
        if let Some(dir) = path.parent() {
            // An editor sharing this trust has said by now how it opens it.
            let known = self.trust().of_known(dir).other.is_some();
            let fs = self.ws.authority.fs();
            self.trust().opened(fs.as_ref(), dir, !followed && !known);
        }
    }

    /// `client` lets document `doc` go; `discard` gives up its unsaved
    /// edits, unless other clients still hold it.
    fn doc_close(&self, client: u64, doc: u64, discard: bool) -> msg::Closed {
        let mut docs = self.docs.lock().unwrap();
        match docs.close(client, doc, discard) {
            Some(mut d) => {
                self.lsp_close(&d);
                self.forget_recovery(&mut d);
                msg::Closed {
                    dropped: true,
                    others: 0,
                }
            }
            None => msg::Closed {
                dropped: false,
                others: docs.get(doc).map(|d| d.clients.len()).unwrap_or(0),
            },
        }
    }

    /// Give up every client's unsaved edits for the file as it is on disk
    /// now; with `encoding`, read in that encoding instead of the detected
    /// one.
    fn doc_reload(&self, doc: u64, encoding: Option<&str>) -> Result<docs::DocInfo> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        let fs = self.ws.fs();
        let Some(path) = d.origin.path().map(Path::to_path_buf) else {
            fail!(NotFound, "{} has no file", d.display());
        };
        let (now, len) = root::mtime_and_len(&fs, &path);
        if now.is_none() {
            fail!(NotFound, "{} is not on disk", path.display());
        }
        let fresh = match encoding {
            Some(name) => {
                let Some(enc) = docs::encoding_named(name) else {
                    fail!(BadRequest, "no encoding {name}");
                };
                if d.buffer.is_large_file() {
                    fail!(BadRequest, "{} is a large file, read as it is viewed; it is read in the detected encoding", path.display());
                }
                docs::Buffer::load_from_file_with_encoding(
                    &path,
                    enc,
                    fs,
                    docs::BufferConfig::default(),
                )?
            }
            None => docs::Buffer::load_from_file_for_editing(&path, d.large_file_threshold, fs)?,
        };
        if fresh.is_binary() {
            fail!(Binary, "{} is now a binary file", path.display());
        }
        self.reload_with(d, fresh, now, len)?;
        Ok(d.info())
    }

    /// What document `doc` is now.
    fn doc_info(&self, doc: u64) -> Result<docs::DocInfo> {
        Ok(self.docs.lock().unwrap().get(doc)?.info())
    }

    /// `f` of document `doc`'s file (none while untitled) and its text, the
    /// documents held still meanwhile.
    pub fn with_doc<R>(
        &self,
        doc: u64,
        f: impl FnOnce(Option<&Path>, &docs::Buffer) -> R,
    ) -> Result<R> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        Ok(f(d.origin.path(), &d.buffer))
    }

    /// `f` of document `doc`'s text, which it may read in (a large file's
    /// is read as it is looked at), the documents held still meanwhile.
    pub fn with_doc_mut(&self, doc: u64, f: &mut dyn FnMut(&mut docs::Buffer)) -> Result<()> {
        let mut docs = self.docs.lock().unwrap();
        f(&mut docs.get(doc)?.buffer);
        Ok(())
    }

    /// The text between byte offsets `start` and `end`, and its version.
    fn doc_text(&self, doc: u64, start: usize, end: usize) -> Result<msg::Text> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        Ok(msg::Text {
            text: d.bytes(start, end)?.into(),
            version: d.version,
        })
    }

    /// `client`'s edit against version `base`: sequenced, told to the
    /// language server and broadcast (`doc.ops`, the sender's
    /// acknowledgement). The version it made.
    fn doc_edit(&self, client: u64, doc: u64, base: u64, prims: Vec<ot::Prim>) -> Result<u64> {
        self.worked();
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        let ops = self.sequence(d, base, prims)?;
        self.broadcast_ops(d, client, ops);
        Ok(d.version)
    }

    /// Write document `doc` to its file. Refused when the file changed on
    /// disk since it was read or last saved, unless `force`.
    fn doc_save(&self, doc: u64, force: bool) -> Result<docs::DocInfo> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        let change = if d.disk.is_some() {
            lsp::FileChange::Changed
        } else {
            lsp::FileChange::Created
        };
        d.save(&self.recovery_dir(), force)?;
        self.forget_recovery(d);
        if let Some(p) = d.origin.path() {
            self.files_changed(&[(p.to_path_buf(), change)]);
        }
        let info = d.info();
        if let Some((server, uri)) = self.lsp_of(d) {
            // With the text saved, as the editor sends it (a server that
            // asked for it with `includeText` reads it).
            let text = if d.buffer.is_large_file() {
                None
            } else {
                d.full_text().ok()
            };
            server.notify(
                "textDocument/didSave",
                json!({"textDocument": {"uri": uri}, "text": text}),
            );
        }
        let ev = json!({"ev": "doc.saved", "doc": d.id, "info": info});
        for c in &d.clients {
            self.room.send(*c, &ev);
        }
        Ok(info)
    }

    /// Whether a change of its file on disk replaces document `doc`'s text
    /// while it has no unsaved edits (else the change is reported).
    fn doc_set_auto_revert(&self, doc: u64, on: bool) -> Result<()> {
        self.docs.lock().unwrap().get(doc)?.auto_revert = on;
        Ok(())
    }

    /// The file's mtime when it changed on disk since document `doc` was
    /// loaded or last saved, by the editor's rule
    /// ([`crate::services::disk_change::changed_since`]); none when it has
    /// not (or is gone, or has no file).
    fn doc_changed_on_disk(&self, doc: u64) -> Result<Option<std::time::SystemTime>> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        let now = d.disk_now(&self.ws.fs());
        Ok(match (now, d.disk) {
            (Some(now), recorded) if Some(now) != recorded => Some(now),
            _ => None,
        })
    }

    /// Document `doc`'s file was written by a client itself (an editor
    /// saving with sudo) with the document's text: it is saved, as of the
    /// file now.
    fn doc_saved_externally(&self, doc: u64) -> Result<docs::DocInfo> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        if let Some(p) = d.origin.path() {
            (d.disk, d.disk_len) = root::mtime_and_len(&self.ws.fs(), p);
        }
        d.reported = None;
        d.buffer.set_modified(false);
        self.forget_recovery(d);
        let info = d.info();
        let ev = json!({"ev": "doc.saved", "doc": d.id, "info": info});
        for c in &d.clients {
            self.room.send(*c, &ev);
        }
        Ok(info)
    }

    /// `search.begin`: the editor's project search (`beginSearch`), its
    /// matches sent to `client` as they come. As the editor's: an open
    /// document with unsaved edits is searched as it is (the source one's
    /// matches first), a clean one on disk with its matches attributed to
    /// it; with `doc`, only that document. A search that cannot start (a
    /// bad pattern) ends at once with the error.
    fn begin_search(&self, client: u64, r: msg::SearchBegin) {
        use crate::services::project_search::{
            grep_match, project_search, rooted_like_the_walk, search_file_glob_matches,
            ProjectSearch,
        };
        use crate::workspace_server::host::authority::runtime;
        use fresh_core::api::{GrepMatch, SearchHandleState};
        use fresh_editor_core::model::host_path::AsHostPath;
        let handle = Arc::new(SearchHandleState::new());
        let finish = |error: Option<String>| {
            let mut state = handle.state.lock().unwrap();
            state.done = true;
            state.error = error;
        };
        let max = if r.max == 0 { usize::MAX } else { r.max };
        let opts = crate::model::filesystem::FileSearchOptions {
            fixed_string: r.fixed,
            case_sensitive: r.case,
            whole_word: r.whole,
            max_matches: max,
        };
        let root = self.ws.root.clone();
        let fs = self.ws.fs();
        match opts.query(&r.pattern) {
            _ if r.pattern.is_empty() => finish(None),
            Err(e) => finish(Some(format!("Invalid regex: {e}"))),
            Ok(query) => {
                // A document's name in the matches: as the walk names it.
                let file_of = |d: &docs::Doc| {
                    d.origin.path().map_or("[No Name]".to_string(), |p| {
                        rooted_like_the_walk(p, &root, &*fs)
                            .to_string_lossy()
                            .into_owned()
                    })
                };
                // Its matches as it is now (one more than kept: a capped
                // search is told from one that found exactly `limit`).
                let found_in = |d: &mut docs::Doc, limit: usize| -> Vec<GrepMatch> {
                    let file = file_of(d);
                    let mut search = crate::model::buffer::BufferSearch::new(
                        query.clone(),
                        None,
                        true,
                        limit,
                        &d.buffer,
                    );
                    if let Err(e) = search.run(&mut d.buffer, None) {
                        tracing::warn!("Project search of {file} failed: {e}");
                    }
                    let id = d.id as usize;
                    search
                        .into_found()
                        .into_iter()
                        .map(|m| grep_match(&file, id, m))
                        .collect()
                };
                let mut docs = self.docs.lock().unwrap();
                if let Some(id) = r.doc {
                    match docs.get(id) {
                        Ok(d) => {
                            let mut found = found_in(d, max.saturating_add(1));
                            let mut state = handle.state.lock().unwrap();
                            state.truncated = found.len() > max;
                            found.truncate(max);
                            state.total_seen += found.len();
                            state.pending.extend(found);
                            state.done = true;
                        }
                        Err(e) => finish(Some(e.to_string())),
                    }
                } else {
                    let style = fs.style();
                    let shown =
                        |path: &Path| match path.as_host().under(style).rel_to(root.as_host()) {
                            Some(rel) => rel,
                            None => path.to_string_lossy().into_owned(),
                        };
                    let mut open_paths = std::collections::HashSet::new();
                    let mut clean_buffers = HashMap::new();
                    let (mut source_result, mut source_file, mut open_results) =
                        (None, None, Vec::new());
                    let ids: Vec<u64> = docs.docs.keys().copied().collect();
                    for id in ids {
                        let Ok(d) = docs.get(id) else { continue };
                        let is_source = r.source_doc == Some(id);
                        let path = d.origin.path().map(Path::to_path_buf);
                        let name = path.as_deref().map_or("[No Name]".to_string(), &shown);
                        if !search_file_glob_matches(&r.glob, &name) {
                            continue;
                        }
                        match &path {
                            Some(path) if !d.buffer.is_modified() => {
                                clean_buffers
                                    .insert(path.clone(), fresh_core::BufferId(id as usize));
                                if is_source {
                                    source_file = Some(path.clone());
                                }
                                continue;
                            }
                            None if !is_source => continue,
                            _ => {}
                        }
                        let (reply, receiver) = tokio::sync::oneshot::channel();
                        drop(reply.send(found_in(d, max)));
                        if is_source {
                            source_result = Some(receiver);
                        } else {
                            open_results.push(receiver);
                        }
                        if let Some(path) = path {
                            open_paths.insert(path);
                        }
                    }
                    drop(docs);
                    project_search(
                        runtime(),
                        Arc::clone(&fs),
                        ProjectSearch {
                            pattern: r.pattern.clone(),
                            opts,
                            max_results: max,
                            file_glob: r.glob.clone(),
                            root: root.clone(),
                            spawner: self
                                .ws
                                .authority
                                .editor()
                                .programs()
                                .process_spawner
                                .clone(),
                            custom_ignore: self.custom_ignore.clone(),
                            source_file,
                            open_paths,
                            source_result,
                            open_results,
                            clean_buffers,
                        },
                        Arc::clone(&handle),
                    );
                }
            }
        }
        self.searches
            .forward(self.room.clone(), client, r.search, handle);
    }

    /// `doc.expand`: each match's replacement, its template expanded
    /// against the document's text by the editor's own expansion.
    fn expand(&self, r: msg::DocExpand) -> Result<msg::Expanded> {
        let opts = crate::model::filesystem::FileSearchOptions {
            fixed_string: false,
            case_sensitive: r.case,
            whole_word: r.whole,
            max_matches: usize::MAX,
        };
        let re = opts
            .query(&r.pattern)
            .map_err(|e| err(Code::BadRequest, format!("Invalid regex: {e}")))?
            .regex;
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(r.doc)?;
        if d.version != r.version {
            fail!(
                BadRequest,
                "document {} moved past version {}: search it again",
                r.doc,
                r.version
            );
        }
        let texts = r
            .matches
            .iter()
            .map(|&(offset, len)| {
                d.buffer
                    .expand_replacement(&re, offset, len, &r.replacement)
            })
            .collect::<anyhow::Result<Vec<String>>>()?;
        Ok(msg::Expanded { texts })
    }

    // ---- language servers: for an editor in this process ---------------

    /// The workspace's language servers for an editor in this process,
    /// whose client's messages for it go to `bridge`: one set per
    /// workspace, shared with the server's other clients.
    pub fn language_servers(
        self: &Arc<Self>,
        bridge: crate::services::async_bridge::AsyncBridge,
    ) -> Arc<dyn crate::services::lsp::manager::SharedServers> {
        self.lsp.attach_editor(bridge);
        Arc::new(SessionServers(Arc::downgrade(self)))
    }

    // ---- terminals ------------------------------------------------------

    /// Size terminal `id`.
    fn term_resize(&self, id: u64, size: portable_pty::PtySize) -> Result<()> {
        let size = portable_pty::PtySize {
            cols: size.cols.max(2),
            rows: size.rows.max(2),
            ..size
        };
        self.terms.resize(&self.room, id, size)
    }

    /// Request `R`, its arguments read from `m`, carried out for `client`
    /// ([`Op`]); its reply as JSON.
    fn serve<R: Op>(&self, client: u64, m: &Value) -> Result<Value>
    where
        R::Reply: serde::Serialize,
    {
        Ok(serde_json::to_value(
            args::<R>(R::OP, m)?.run(self, client)?,
        )?)
    }

    pub fn dispatch(&self, client: u64, op: &str, m: &Value) -> Result<Value> {
        let ws = &self.ws;
        // The workspace's trust decides what runs, as the editor's does: a
        // trusted one runs everything, a blocked one nothing. Under
        // Restricted a process goes to the spawner, whose gate decides for
        // each command (a program on `PATH` runs; git in a repository, the
        // project's own executables do not) and asks for trust when it
        // refuses; a language server goes by its file's project. What only acts on a
        // process already started (its input, killing it) needs none.
        let allowed = match self.trust().level() {
            crate::services::workspace_trust::TrustLevel::Trusted => true,
            crate::services::workspace_trust::TrustLevel::Blocked => false,
            crate::services::workspace_trust::TrustLevel::Restricted => {
                // A language server runs where its file's project is
                // trusted, as its manager's gate decides; git, for a
                // baseline, as the spawner's.
                matches!(
                    op,
                    msg::ProcRun::OP
                        | msg::ProcPipe::OP
                        | msg::LspCall::OP
                        | msg::LspStatus::OP
                        | msg::LspRestart::OP
                        | msg::LspStop::OP
                )
            }
        };
        // Files are read and written whatever the trust (`fs.*`, and every
        // `fs.call` but `sudo_write`, which runs `sudo`: refused in its
        // `Op`).
        if !allowed && msg::operation(op).is_some_and(|o| o.runs) {
            if self.trust().level() == crate::services::workspace_trust::TrustLevel::Blocked {
                fail!(
                    Untrusted,
                    "workspace trust is Blocked: nothing runs in it until it is trusted"
                );
            }
            fail!(
                Untrusted,
                "workspace is restricted: trust it to run language servers and the project's own programs"
            );
        }
        Ok(match op {
            msg::WorkspaceTrust::OP => {
                use crate::services::workspace_trust::TrustLevel;
                let r: msg::WorkspaceTrust = args(op, m)?;
                let level = match r.level.as_deref() {
                    None | Some("trusted") => TrustLevel::Trusted,
                    Some("restricted") => TrustLevel::Restricted,
                    Some("blocked") => TrustLevel::Blocked,
                    Some(other) => fail!(BadRequest, "no trust level {other}"),
                };
                // The project's trust, kept where the editor keeps it, recorded
                // as the person's choice: what waits for one (Markdown
                // code-block tools) may run now, and the asking stops. What
                // the change does here (language servers, the project's
                // environment) follows from the trust itself, as for a
                // change made anywhere else.
                if r.unless_chosen && self.trust().is_chosen() {
                    return Ok(json!(msg::Empty {}));
                }
                let folder = r.folder.as_deref().map(Path::new);
                let level_now =
                    |trust: &crate::services::workspace_trust::WorkspaceTrust| match folder {
                        Some(folder) => trust.of_known(folder).level,
                        None => trust.level(),
                    };
                if r.everywhere && self.trust().save_default(level) {
                    // Done, unless the project was decided otherwise before.
                    if level_now(self.trust()) == level {
                        return Ok(json!(msg::Empty {}));
                    }
                }
                if folder.is_some_and(|f| self.trust().of_known(f).other.is_some()) {
                    if !self.trust().answer(folder, level) {
                        fail!(Failed, "the decision could not be saved");
                    }
                    return Ok(json!(msg::Empty {}));
                }
                if self.trust().level() != level || !self.trust().is_chosen() {
                    self.trust().set_level(level);
                }
                json!(msg::Empty {})
            }
            msg::WorkspaceTrustLater::OP => {
                // The person put the question off: the project stays as it
                // is, undecided, and is not asked about again this session.
                let r: msg::WorkspaceTrustLater = args(op, m)?;
                let folder = r.folder.as_deref().map(Path::new);
                if folder.is_some_and(|f| self.trust().of_known(f).other.is_some()) {
                    self.trust().put_off(folder);
                } else if !self.trust().is_chosen() {
                    self.trust().not_now();
                }
                json!(msg::Empty {})
            }
            msg::WorkspaceTrustAsk::OP => {
                let r: msg::WorkspaceTrustAsk = args(op, m)?;
                let path = r.path.map(|p| ws.resolve(&p));
                let fs = self.ws.authority.fs();
                let level = self
                    .trust()
                    .ask_to_run(fs.as_ref(), path.as_deref(), &r.program);
                json!(msg::WorkspaceTrustAsked {
                    level: level.as_str().to_string()
                })
            }
            msg::WorkspaceSeen::OP => {
                self.seen();
                json!(msg::Empty {})
            }
            msg::HostStats::OP => crate::workspace_server::host::skins::host_stats(ws, &self.cpu),
            msg::FsList::OP => {
                let r: msg::FsList = args(op, m)?;
                let p = r.path.map(|p| ws.resolve(&p)).unwrap_or(ws.root.clone());
                json!(msg::Entries {
                    entries: ws.list_dir(&p)?
                })
            }
            msg::FsStat::OP => {
                let r: msg::FsStat = args(op, m)?;
                ws.stat(&ws.resolve(&r.path))
            }
            msg::FsRead::OP => {
                let r: msg::FsRead = args(op, m)?;
                json!(msg::FileText {
                    text: ws.read_file(&ws.resolve(&r.path), 16 << 20)?
                })
            }
            msg::FsReadBytes::OP => {
                let r: msg::FsReadBytes = args(op, m)?;
                json!(msg::FileBytes {
                    data64: base64::engine::general_purpose::STANDARD
                        .encode(ws.read_bytes(&ws.resolve(&r.path), 16 << 20)?)
                })
            }
            msg::FsWrite::OP => {
                let r: msg::FsWrite = args(op, m)?;
                let p = ws.resolve(&r.path);
                let change = self.change_to(&p);
                ws.write_file(&p, &r.text)?;
                self.files_changed(&[(p, change)]);
                json!(msg::Empty {})
            }
            msg::PluginReadDir::OP => {
                use fresh_core::services::PluginFilesystem;
                let r: msg::PluginReadDir = args(op, m)?;
                let fs = crate::services::plugins::bridge::RoutedFilesystem::fixed(ws.fs());
                json!(msg::DirEntries {
                    entries: fs.read_dir(&ws.resolve(&r.path))
                })
            }
            msg::PluginCreateDir::OP => {
                use fresh_core::services::PluginFilesystem;
                let r: msg::PluginCreateDir = args(op, m)?;
                let fs = crate::services::plugins::bridge::RoutedFilesystem::fixed(ws.fs());
                json!(msg::PluginDone {
                    ok: fs.create_dir_all(&ws.resolve(&r.path))
                })
            }
            msg::PluginReplaceFile::OP => {
                use fresh_core::services::PluginFilesystem;
                let r: msg::PluginReplaceFile = args(op, m)?;
                // `data64`: bytes that need not be text.
                let bytes = match r.data64 {
                    Some(b) => base64::engine::general_purpose::STANDARD
                        .decode(b)
                        .map_err(|e| err(Code::BadRequest, format!("data64: {e}")))?,
                    None => r.text.into_bytes(),
                };
                let p = ws.resolve(&r.path);
                let change = self.change_to(&p);
                let fs = crate::services::plugins::bridge::RoutedFilesystem::fixed(ws.fs());
                let ok = fs.replace_file(&p, &bytes);
                if ok {
                    self.files_changed(&[(p, change)]);
                }
                json!(msg::PluginDone { ok })
            }
            msg::FsFind::OP => {
                let r: msg::FsFind = args(op, m)?;
                json!(msg::Files {
                    files: ws.find_files(&self.custom_ignore, &r.query, 100)?
                })
            }
            msg::FsSubRepos::OP => {
                use crate::app::git_index::{find_sub_repos, MONOREPO_MAX_DEPTH};
                let r: msg::FsSubRepos = args(op, m)?;
                let never = std::sync::atomic::AtomicBool::new(false);
                let fs = ws.fs();
                let depth = r.max_depth.unwrap_or(MONOREPO_MAX_DEPTH);
                let repos = find_sub_repos(fs.as_ref(), &ws.resolve(&r.root), depth, &never);
                json!(msg::Files {
                    files: repos
                        .into_iter()
                        .map(|p| p.to_string_lossy().into_owned())
                        .collect()
                })
            }
            msg::FsCreate::OP => self.serve::<msg::FsCreate>(client, m)?,
            msg::FsRename::OP => self.serve::<msg::FsRename>(client, m)?,
            msg::FsDelete::OP => self.serve::<msg::FsDelete>(client, m)?,
            msg::FsCopy::OP => self.serve::<msg::FsCopy>(client, m)?,
            msg::FsCall::OP => self.serve::<msg::FsCall>(client, m)?,
            msg::SearchBegin::OP => self.serve::<msg::SearchBegin>(client, m)?,
            msg::SearchCancel::OP => self.serve::<msg::SearchCancel>(client, m)?,
            msg::DocExpand::OP => {
                let r: msg::DocExpand = args(op, m)?;
                json!(self.expand(r)?)
            }
            msg::FsWatch::OP => self.serve::<msg::FsWatch>(client, m)?,
            msg::FsUnwatch::OP => self.serve::<msg::FsUnwatch>(client, m)?,
            msg::BaselineRegister::OP => {
                let r: msg::BaselineRegister = args(op, m)?;
                let path = ws.resolve(&r.path);
                // Decoded as its document is, when it is open.
                let encoding = {
                    let mut docs = self.docs.lock().unwrap();
                    match docs.by_path(&path) {
                        Some(d) => docs.get(d)?.buffer.encoding(),
                        None => Default::default(),
                    }
                };
                json!(msg::BaselineId {
                    baseline: self
                        .baselines
                        .register(ws, client, path, &r.kind, r.git_ref, encoding)?
                })
            }
            msg::BaselineRefresh::OP => {
                let r: msg::BaselineRefresh = args(op, m)?;
                self.baselines.refresh(ws, client, r.baseline)?;
                json!(msg::Empty {})
            }
            msg::BaselineRelease::OP => {
                let r: msg::BaselineRelease = args(op, m)?;
                self.baselines.release(client, r.baseline);
                json!(msg::Empty {})
            }
            msg::BaselinePair::OP => {
                let r: msg::BaselinePair = args(op, m)?;
                serde_json::to_value(self.baselines.pair(client, r.old, r.new)?)?
            }
            msg::BaselineDiff::OP => {
                let r: msg::BaselineDiff = args(op, m)?;
                // The text is copied under the lock; the diff runs after it
                // is let go.
                let (text, version) = {
                    let mut docs = self.docs.lock().unwrap();
                    let d = docs.get(r.doc)?;
                    let name = d.display();
                    match d.buffer.text_to_compare(&name) {
                        Ok(bytes) => (String::from_utf8_lossy(&bytes).into_owned(), d.version),
                        Err(e) => fail!(BadRequest, "{e}"),
                    }
                };
                serde_json::to_value(self.baselines.diff(client, r.baseline, &text, version)?)?
            }
            msg::BaselineLines::OP => {
                let r: msg::BaselineLines = args(op, m)?;
                json!(msg::Lines {
                    lines: self.baselines.lines(client, r.baseline, &r.ranges)?
                })
            }

            msg::DocNew::OP => self.serve::<msg::DocNew>(client, m)?,
            msg::DocOpen::OP => self.serve::<msg::DocOpen>(client, m)?,
            msg::DocClose::OP => self.serve::<msg::DocClose>(client, m)?,
            msg::DocReload::OP => self.serve::<msg::DocReload>(client, m)?,
            msg::DocInfoGet::OP => self.serve::<msg::DocInfoGet>(client, m)?,
            msg::DocFormats::OP => {
                let _: msg::DocFormats = args(op, m)?;
                json!(msg::Formats {
                    languages: languages::catalog(),
                    encodings: docs::Encoding::all()
                        .iter()
                        .map(|e| msg::EncodingName {
                            name: e.display_name().to_string(),
                            description: e.description().to_string(),
                        })
                        .collect(),
                    line_endings: docs::LINE_ENDINGS
                        .iter()
                        .map(|l| l.display_name().to_string())
                        .collect(),
                })
            }
            msg::DocSet::OP => self.serve::<msg::DocSet>(client, m)?,
            msg::DocWindow::OP => {
                // Lines before and after `around` in one read, so both halves
                // are of one version, at most `bytes` on either side.
                let r: msg::DocWindow = args(op, m)?;
                let mut docs = self.docs.lock().unwrap();
                let d = docs.get(r.doc)?;
                // A huge file's lines are counted once a client views it a
                // window at a time (one that holds its text, as the editor's
                // buffer does, counts them itself as it needs them): reading
                // the whole file for it is not done unasked.
                if d.buffer.line_count().is_none() && !d.indexing {
                    d.indexing = true;
                    index_lines(self.docs.clone(), self.room.clone(), r.doc);
                }
                // No cap asked for: as much as one read returns.
                let bytes = r.bytes.unwrap_or(u64::MAX);
                serde_json::to_value(d.window(
                    r.around,
                    r.before,
                    r.after,
                    usize::try_from(bytes).unwrap_or(usize::MAX),
                )?)?
            }
            msg::DocText::OP => self.serve::<msg::DocText>(client, m)?,
            msg::DocLineStart::OP => {
                let r: msg::DocLineStart = args(op, m)?;
                let mut docs = self.docs.lock().unwrap();
                let d = docs.get(r.doc)?;
                // Reads the one chunk holding the line when it is not loaded.
                json!(msg::Found {
                    pos: d.buffer.resolve_line_byte_offset(r.line)
                })
            }
            msg::DocUnshown::OP => self.serve::<msg::DocUnshown>(client, m)?,
            msg::DocUnnamed::OP => self.serve::<msg::DocUnnamed>(client, m)?,
            msg::DocRecoverUnnamed::OP => self.serve::<msg::DocRecoverUnnamed>(client, m)?,
            msg::DocRecover::OP => self.serve::<msg::DocRecover>(client, m)?,
            msg::DocUnsaved::OP => {
                let r: msg::DocUnsaved = args(op, m)?;
                let mut docs = self.docs.lock().unwrap();
                let d = docs.get(r.doc)?;
                let diff = d.buffer.diff_since_saved();
                json!(msg::Unsaved {
                    version: d.version,
                    ranges: diff.byte_ranges.iter().map(|x| [x.start, x.end]).collect(),
                })
            }
            msg::DocCompare::OP => {
                let r: msg::DocCompare = args(op, m)?;
                // The texts are copied under the lock; the diff runs after it
                // is let go, so other requests don't wait on it.
                let (left, right) = {
                    let mut docs = self.docs.lock().unwrap();
                    let mut read = |id: u64| -> Result<(Vec<u8>, u64)> {
                        let d = docs.get(id)?;
                        let name = d.display();
                        match d.buffer.text_to_compare(&name) {
                            Ok(bytes) => Ok((bytes, d.version)),
                            Err(e) => fail!(BadRequest, "{e}"),
                        }
                    };
                    (read(r.left)?, read(r.right)?)
                };
                json!(fresh_core::diff::compare(
                    &left.0, &right.0, left.1, right.1
                ))
            }
            msg::DocEdit::OP => self.serve::<msg::DocEdit>(client, m)?,
            msg::DocSave::OP => self.serve::<msg::DocSave>(client, m)?,
            msg::DocSaveAs::OP => self.serve::<msg::DocSaveAs>(client, m)?,
            msg::DocSetAutoRevert::OP => self.serve::<msg::DocSetAutoRevert>(client, m)?,
            msg::DocChangedOnDisk::OP => self.serve::<msg::DocChangedOnDisk>(client, m)?,
            msg::DocSavedExternally::OP => self.serve::<msg::DocSavedExternally>(client, m)?,
            msg::DocTornWrite::OP => self.serve::<msg::DocTornWrite>(client, m)?,
            msg::DocBeginExternalSave::OP => self.serve::<msg::DocBeginExternalSave>(client, m)?,
            msg::DocAbandonExternalSave::OP => {
                self.serve::<msg::DocAbandonExternalSave>(client, m)?
            }
            msg::DocChanges::OP => self.serve::<msg::DocChanges>(client, m)?,
            msg::DiskPace::OP => self.serve::<msg::DiskPace>(client, m)?,
            msg::DiskCheck::OP => self.serve::<msg::DiskCheck>(client, m)?,
            msg::RecoveryWrite::OP => self.serve::<msg::RecoveryWrite>(client, m)?,

            msg::TermOpen::OP => {
                let r: msg::TermOpen = args(op, m)?;
                let nonblank = |c: Option<String>| c.filter(|c| !c.trim().is_empty());
                let (command, resume) = (nonblank(r.command), nonblank(r.resume));
                let size = msg::pty_size(r.cols, r.rows, r.px_width, r.px_height);
                let term = match r.argv.filter(|a| !a.is_empty()) {
                    Some(argv) => {
                        // A client (`docker exec`, `ssh`) where the editor
                        // said its shell runs elsewhere.
                        let place = match &r.place {
                            Some(place) => {
                                crate::services::terminal::ShellPlace::of(true, &argv[0], place)
                            }
                            None => crate::services::terminal::ShellPlace::Here,
                        };
                        let mut builder = portable_pty::CommandBuilder::from_argv(
                            argv.into_iter().map(Into::into).collect(),
                        );
                        builder.cwd(match r.cwd {
                            Some(cwd) => ws.resolve(&cwd),
                            None => ws.root.clone(),
                        });
                        for k in &r.env_remove {
                            builder.env_remove(k);
                        }
                        for (k, v) in &r.env {
                            builder.env(k, v);
                        }
                        self.open_terminal_as(
                            builder,
                            place,
                            size,
                            r.name.as_deref(),
                            command.as_deref(),
                            resume.as_deref(),
                        )?
                    }
                    None => self.open_terminal(
                        size,
                        r.name.as_deref(),
                        command.as_deref(),
                        resume.as_deref(),
                    )?,
                };
                json!(msg::TermOpened {
                    term,
                    colors: self.terms.colors(term)?,
                })
            }
            msg::TermProcessesGet::OP => self.serve::<msg::TermProcessesGet>(client, m)?,
            msg::TermInput::OP => {
                self.worked();
                let r: msg::TermInput = args(op, m)?;
                // `data64`: bytes that need not be text.
                let bytes = match r.data64 {
                    Some(b) => base64::engine::general_purpose::STANDARD
                        .decode(b)
                        .map_err(|e| err(Code::BadRequest, format!("data64: {e}")))?,
                    None => r.data.into_bytes(),
                };
                self.terms.input(r.term, &bytes)?;
                // Typing in it: this client is the one in use.
                self.terms.in_use(&self.room, client);
                json!(msg::Empty {})
            }
            msg::TermResize::OP => {
                let r: msg::TermResize = args(op, m)?;
                self.term_resize(
                    r.term,
                    msg::pty_size(r.cols, r.rows, r.px_width, r.px_height),
                )?;
                json!(msg::Empty {})
            }
            msg::TermColorsSet::OP => {
                let r: msg::TermColorsSet = args(op, m)?;
                self.terms.set_colors(&self.room, client, r.pane());
                json!(msg::Empty {})
            }
            msg::TermFocus::OP => {
                self.terms.in_use(&self.room, client);
                json!(msg::Empty {})
            }
            msg::TermAttach::OP => {
                let r: msg::TermAttach = args(op, m)?;
                self.terms.attach(r.term)?
            }
            msg::TermClose::OP => {
                let r: msg::TermClose = args(op, m)?;
                self.terms.close(r.term);
                json!(msg::Empty {})
            }

            msg::ProcRun::OP => {
                let r: msg::ProcRun = args(op, m)?;
                let proc = if r.host {
                    if r.stdout_to.is_some() {
                        fail!(BadRequest, "proc.run: `stdout_to` is not taken with `host`");
                    }
                    self.procs.run_on_host(
                        self.room.clone(),
                        ws,
                        client,
                        &r.program,
                        &r.args,
                        r.cwd.as_deref(),
                    )
                } else {
                    self.procs.run(
                        self.room.clone(),
                        ws,
                        client,
                        &r.program,
                        &r.args,
                        r.cwd.as_deref(),
                        r.stdout_to.as_deref(),
                    )?
                };
                json!(msg::PipeOpened { proc })
            }
            msg::ProcKill::OP => {
                let r: msg::ProcKill = args(op, m)?;
                json!(msg::Killed {
                    killed: self.procs.kill(r.proc)
                })
            }
            msg::ProcPipe::OP => {
                let r: msg::ProcPipe = args(op, m)?;
                json!(msg::PipeOpened {
                    proc: self.procs.pipe(
                        self.room.clone(),
                        ws,
                        client,
                        &r.program,
                        &r.args,
                        r.env,
                        r.cwd.as_deref(),
                        None
                    )?
                })
            }
            msg::ProcWrite::OP => {
                let r: msg::ProcWrite = args(op, m)?;
                let data = base64::engine::general_purpose::STANDARD
                    .decode(&r.data)
                    .map_err(|e| err(Code::BadRequest, format!("data: {e}")))?;
                self.procs.write(r.proc, &data)?;
                json!(msg::Empty {})
            }
            msg::ProcCloseStdin::OP => {
                let r: msg::ProcCloseStdin = args(op, m)?;
                self.procs.close_stdin(r.proc)?;
                json!(msg::Empty {})
            }

            msg::LspCall::OP => self.lsp_call(args(op, m)?)?,
            msg::LspStatus::OP => {
                let _: msg::LspStatus = args(op, m)?;
                self.lsp.status()
            }
            msg::LspRestart::OP => {
                let r: msg::LspRestart = args(op, m)?;
                // For a file whose project may have it, where there is one.
                let path = {
                    let docs = self.docs.lock().unwrap();
                    let paths: Vec<PathBuf> = docs
                        .docs
                        .values()
                        .filter(|d| d.language_id() == Some(r.language.as_str()))
                        .filter_map(|d| d.origin.path().map(Path::to_path_buf))
                        .collect();
                    paths.into_iter().find(|p| self.runs_for(p))
                };
                self.lsp_restart(&r.language, path.as_deref())?
            }
            msg::LspStop::OP => {
                let r: msg::LspStop = args(op, m)?;
                self.lsp_stop(&r.language)
            }

            _ => fail!(UnknownOp, "unknown op {op}"),
        })
    }

    /// Tell the language servers that watch files (`workspace/
    /// didChangeWatchedFiles`) of `changes` the workspace made to them or saw
    /// on disk. Changes made outside the editor to files that are not open
    /// are not seen: the host is not watched.
    fn files_changed(&self, changes: &[(PathBuf, lsp::FileChange)]) {
        if changes.is_empty() || !self.runs_host_programs() {
            return;
        }
        for server in self.lsp.all_running() {
            server.files_changed(changes);
        }
    }

    /// What writing `p` is to it: a change, or its creation.
    fn change_to(&self, p: &Path) -> lsp::FileChange {
        if self.ws.signature(p).is_some() {
            lsp::FileChange::Changed
        } else {
            lsp::FileChange::Created
        }
    }

    /// The user typed into one of its files or terminals.
    fn worked(&self) {
        self.meta.lock().unwrap().worked = now_ms();
    }

    /// A terminal in the workspace: the user's shell, or `command` in it
    /// (an agent session). Refused while the workspace is not trusted
    /// ([`Self::runs_terminals`]).
    pub fn open_terminal(
        &self,
        size: portable_pty::PtySize,
        name: Option<&str>,
        command: Option<&str>,
        resume: Option<&str>,
    ) -> Result<u64> {
        let (builder, place) = self.ws.authority.terminal(&self.ws.root, command);
        self.open_terminal_as(builder, place, size, name, command, resume)
    }

    /// A terminal running `builder` (its program, arguments, folder and
    /// environment), its shell at `place`; `command` and `resume` as
    /// [`Self::open_terminal`] records them. Refused while the workspace is
    /// not trusted ([`Self::runs_terminals`]).
    fn open_terminal_as(
        &self,
        builder: portable_pty::CommandBuilder,
        place: crate::services::terminal::ShellPlace,
        size: portable_pty::PtySize,
        name: Option<&str>,
        command: Option<&str>,
        resume: Option<&str>,
    ) -> Result<u64> {
        if !self.runs_terminals() {
            fail!(
                Untrusted,
                "workspace is not trusted: no terminals run in it"
            );
        }
        let id = self.terms.open_command(
            self.room.clone(),
            builder,
            place,
            size,
            name,
            command,
            resume,
        )?;
        self.status_gate.notify();
        self.publish_status();
        Ok(id)
    }

    /// Sequence an edit against log version `base` and tell the language
    /// server; returns the primitives as applied, for [`Self::broadcast_ops`].
    fn sequence(&self, d: &mut docs::Doc, base: u64, prims: Vec<ot::Prim>) -> Result<Vec<Value>> {
        let server = (!d.buffer.is_large_file())
            .then(|| self.lsp_of(d))
            .flatten();
        let applied = d.edit(base, prims, server.is_some())?;
        if let Some((server, uri)) = server {
            let changes: Vec<Value> = applied
                .iter()
                .filter_map(|a| a.lsp.as_ref())
                .map(|((sl, sc), (el, ec), text)| {
                    json!({"range": {"start": {"line": sl, "character": sc}, "end": {"line": el, "character": ec}}, "text": text})
                })
                .collect();
            // Assembled only for a server that needs the whole document
            // (one that asked for full sync, or one to be resynced): the
            // common incremental case pays nothing (#3970).
            let full_text = server
                .needs_full_text(&uri)
                .then(|| d.full_text().ok())
                .flatten();
            server.notify_change(
                json!({"textDocument": {"uri": uri, "version": d.version}, "contentChanges": changes}),
                full_text,
            );
            if server.offers_method("textDocument/diagnostic") {
                self.pull_soon(d.id, d.version);
            }
        }
        Ok(applied
            .iter()
            .map(|a| {
                let mut v = serde_json::to_value(&a.prim).unwrap_or(Value::Null);
                v["nl"] = json!(a.newlines);
                v
            })
            .collect())
    }

    /// Edit `d`, which a client holds, for the server (unsaved text a
    /// restore brings back): sequenced, then sent to every client holding
    /// it as an edit from the server. The document is then unsaved.
    fn edit_held(&self, d: &mut docs::Doc, prims: Vec<ot::Prim>) -> Result<()> {
        let ops = if prims.is_empty() {
            Vec::new()
        } else {
            self.sequence(d, d.version, prims)?
        };
        d.buffer.set_modified(true);
        if !ops.is_empty() {
            self.broadcast_ops(d, 0, ops);
        }
        Ok(())
    }

    /// `doc.recover`: the unsaved text kept for the files of `docs`, which
    /// clients hold, that nobody holds now (another editor that had a file
    /// open let it go) comes back into each, as an edit from the server, or
    /// beside it as an untitled copy, which nobody holds yet, when it holds
    /// unsaved text of its own or its file changed on disk since. Returns
    /// the documents it went to, and the copies beside those files that
    /// nobody holds, brought back as they were opened.
    fn doc_recover(&self, r: msg::DocRecover) -> Result<msg::Recovered> {
        let Some(recovery) = self.recovery.get() else {
            return Ok(msg::Recovered { docs: vec![] });
        };
        let mut docs = self.docs.lock().unwrap();
        let mut out = vec![];
        for id in r.docs {
            let path = docs.get(id)?.origin.path().map(Path::to_path_buf);
            let to = recovery.restore_file(&mut docs, &self.ws.fs(), id, &mut |d, prims| {
                self.edit_held(d, prims)
            });
            let copies = docs.docs.values().filter(|d| {
                d.unshown && d.clients.is_empty() && d.copy_of.is_some() && d.copy_of == path
            });
            let mut found: Vec<msg::UnshownDoc> = copies.map(unshown_doc).collect();
            if to.contains(&id) {
                found.push(unshown_doc(docs.get(id)?));
            }
            found.sort_by_key(|d| d.doc);
            out.extend(found);
        }
        Ok(msg::Recovered { docs: out })
    }

    /// The latest log entry to the document's clients, as made by `client`
    /// (0: the server itself, following the file on disk). Sent under the
    /// documents lock, so every client sees every document's log in order.
    /// The editing client takes the event about its own edit as the
    /// acknowledgement.
    fn broadcast_ops(&self, d: &docs::Doc, client: u64, ops: Vec<Value>) {
        let ev = json!({
            "ev": "doc.ops", "doc": d.id, "version": d.version, "client": client,
            "ops": ops, "len": d.len(), "lines": d.buffer.line_count(), "modified": d.buffer.is_modified(),
        });
        for c in &d.clients {
            self.room.send(*c, &ev);
        }
    }

    /// Follow every open document's file on disk: its mtime is
    /// polled through the workspace's filesystem, and a change the editor
    /// did not make itself (its own saves record what they leave) is
    /// handled by [`Self::disk_changed`]. Stops when the session goes.
    fn follow_disk(session: &Arc<Workspace>) {
        let weak = Arc::downgrade(session);
        let gate = session.disk_gate.clone();
        std::thread::spawn(move || {
            crate::services::set_utility_thread_qos();
            loop {
                let seen = gate.gen();
                let active = {
                    let Some(session) = weak.upgrade() else {
                        return;
                    };
                    session.disk_pacers.lock().unwrap().is_empty()
                        && session
                            .docs
                            .lock()
                            .unwrap()
                            .docs
                            .values()
                            .any(|d| d.origin.path().is_some())
                };
                if !active {
                    if !gate.wait_if_unchanged(seen) {
                        return;
                    }
                    continue;
                }
                if !gate.wait_interval(Duration::from_millis(500)) {
                    return;
                }
                let Some(session) = weak.upgrade() else {
                    return;
                };
                if session.disk_pacers.lock().unwrap().is_empty() {
                    session.check_disk();
                }
            }
        });
    }

    /// `client` paces the look at the documents' files from now on, while
    /// it is connected (`disk.pace`, `disk.check`, on its own poll's clock
    /// and interval): the server's own follower stands aside from the
    /// moment an editor joins, not from its first look, so a change does
    /// not arrive sooner than the editor's interval says.
    fn pace_disk(&self, client: u64) {
        self.disk_pacers.lock().unwrap().insert(client);
    }

    // ---- recovery ---------------------------------------------------------

    /// Keep the documents' unsaved text in the recovery store in the
    /// editor's data folder `data_dir` (`recovery/`), configured by `config`:
    /// from now on write what changes, every interval while no editor paces
    /// it. What is there comes back as it is opened, or shown
    /// ([`Self::unshown_docs`]). Once, right after
    /// the workspace is made and before any client opens a document.
    pub fn start_recovery(self: &Arc<Self>, data_dir: &Path, config: &crate::config::Config) {
        let machine = self.ws.authority.editor().machine.clone();
        let workspace = self.meta().stable_id;
        let Some(recovery) = Recovery::open(data_dir, config, workspace, &self.ws.root, machine)
        else {
            return;
        };
        let interval = recovery.interval;
        if self.recovery.set(recovery).is_err() {
            return;
        }
        let weak = Arc::downgrade(self);
        std::thread::spawn(move || {
            crate::services::set_utility_thread_qos();
            loop {
                std::thread::sleep(interval);
                let Some(session) = weak.upgrade() else {
                    return;
                };
                if session.recovery_pacers.lock().unwrap().is_empty() {
                    session.write_recovery();
                }
            }
        });
    }

    /// Write the documents' unsaved text now, for `client`, whose own
    /// recovery clock paces it (`recovery.write`): the server's own writer
    /// stands aside while it is connected. That of the documents it holds is
    /// the work of `window`, when it is a window of a workspace of its own
    /// ([`Recovery::take_for`]).
    fn write_recovery_for(&self, client: u64, window: Option<fresh_core::WindowId>) {
        self.recovery_pacers
            .lock()
            .unwrap()
            .insert(client, window.clone());
        if let (Some(recovery), Some(window)) = (self.recovery.get(), &window) {
            recovery.take_for(&mut self.docs.lock().unwrap(), client, window);
        }
        self.write_recovery();
    }

    fn write_recovery(&self) {
        if let Some(recovery) = self.recovery.get() {
            recovery.write(&mut self.docs.lock().unwrap());
        }
    }

    /// Whether its documents' unsaved text is kept in the recovery store:
    /// closed, the workspace leaves it there for whoever opens it next.
    pub fn keeps_unsaved(&self) -> bool {
        self.recovery.get().is_some()
    }

    /// The workspace is closed with its unsaved text given up: the
    /// documents' recovery entries go, so it does not come back.
    pub fn discard_recovery(&self) {
        if let Some(recovery) = self.recovery.get() {
            recovery.discard(&mut self.docs.lock().unwrap());
        }
    }

    /// The view state kept for document `doc` ([`view_state::read`]): its
    /// file's from the editor's per-file store in `data_dir` (none for a
    /// file of `ephemeral`), an untitled one's its own.
    pub fn view_state(
        &self,
        doc: u64,
        data_dir: &Path,
        ephemeral: &[String],
    ) -> Result<Option<crate::workspace::SerializedFileState>> {
        let mut docs = self.docs.lock().unwrap();
        Ok(view_state::read(
            data_dir,
            &self.ws.authority.editor().machine,
            ephemeral,
            docs.get(doc)?,
        ))
    }

    /// Keep `state` as document `doc`'s view state ([`view_state::write`]):
    /// a file's in the per-file store in `data_dir`, an untitled one's by
    /// its recovery entry, so it comes back with its unsaved text.
    pub fn keep_view_state(
        &self,
        doc: u64,
        data_dir: &Path,
        ephemeral: &[String],
        state: crate::workspace::SerializedFileState,
    ) -> Result<()> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        view_state::write(
            data_dir,
            &self.ws.authority.editor().machine,
            ephemeral,
            d,
            state,
        )
        .and_then(|()| match self.recovery.get() {
            Some(recovery) => recovery.keep_view(d),
            None => Ok(()),
        })
        .map_err(|e| {
            err(
                Code::Failed,
                format!("{}: view state not kept: {e}", d.display()),
            )
        })
    }

    /// Document `d` has no unsaved text to keep: its recovery entry goes.
    fn forget_recovery(&self, d: &mut docs::Doc) {
        if let Some(recovery) = self.recovery.get() {
            recovery.forget(d);
        }
    }

    /// Where a save stages what it writes in place: the recovery store,
    /// where the editor looks for a write that was interrupted, when the
    /// server keeps one and the files are this machine's; else the host's
    /// own folder for it.
    fn recovery_dir(&self) -> PathBuf {
        match self.recovery.get() {
            Some(recovery) if self.ws.fs().remote_connection_info().is_none() => {
                recovery.dir().to_path_buf()
            }
            _ => self.ws.recovery_dir(),
        }
    }

    /// The documents holding unsaved text no client shows (restored from
    /// recovery, or left by the last client to let them go), for a client
    /// to show them: those of the workspace it asks for (`r`). What the
    /// recovery store has of it that nobody holds comes back first.
    fn unshown_docs(&self, r: msg::DocUnshown) -> Vec<msg::UnshownDoc> {
        let mut docs = self.docs.lock().unwrap();
        let asking = self
            .recovery
            .get()
            .map(|recovery| recovery.asking(r.window, r.everyones));
        if let (Some(recovery), Some(asking)) = (self.recovery.get(), &asking) {
            let restored = recovery.restore(&mut docs, &self.ws.fs(), asking, &mut |d, prims| {
                self.edit_held(d, prims)
            });
            if !restored.is_empty() {
                self.disk_gate.notify();
            }
            // Edited for the user, as a language server's edit of an
            // unopened file is: its language server hears of it now.
            for id in restored {
                if let Ok(d) = docs.get(id) {
                    if let Err(e) = self.lsp_open(d) {
                        tracing::warn!("{}: not opened for its language server: {e}", d.display());
                    }
                }
            }
        }
        let mut out: Vec<msg::UnshownDoc> = docs
            .docs
            .values_mut()
            .filter(|d| d.unshown && d.clients.is_empty())
            .filter_map(|d| {
                let shown = asking.as_ref().is_none_or(|asking| asking.show(d));
                shown.then_some(&*d)
            })
            .map(unshown_doc)
            .collect();
        out.sort_by_key(|d| d.doc);
        out
    }

    /// `doc.unnamed`: the unsaved text of unnamed buffers and untitled
    /// documents nobody holds, any workspace's.
    fn unnamed(&self) -> Vec<msg::UnnamedText> {
        let kept = self.recovery.get().map(|recovery| recovery.list_unnamed());
        kept.unwrap_or_default()
            .into_iter()
            .map(|u| msg::UnnamedText {
                id: u.entry.id,
                text: u.text,
                place: u.place,
            })
            .collect()
    }

    /// `doc.recover_unnamed`: one of [`Self::unnamed`] comes back as an
    /// untitled document of this workspace, which no client shows yet.
    fn recover_unnamed(&self, id: &str) -> Result<msg::UnshownDoc> {
        let mut docs = self.docs.lock().unwrap();
        let recovery = self.recovery.get();
        let doc = recovery.and_then(|r| r.restore_unnamed(&mut docs, &self.ws.fs(), id));
        match doc {
            Some(doc) => Ok(unshown_doc(docs.get(doc)?)),
            None => fail!(NotFound, "that unsaved text cannot be brought back"),
        }
    }

    /// A client is about to write document `doc`'s text, `size` bytes, to
    /// its file at `path` itself (an editor saving with sudo): its recovery
    /// entry records the save first, as the document's own save does, so a
    /// crash on either side of the write is settled at the next start.
    /// Returns whether it was recorded; [`Self::doc_saved_externally`]
    /// follows the write, [`Self::doc_abandon_external_save`] a failed one.
    fn doc_begin_external_save(&self, doc: u64, path: &Path, size: u64) -> Result<bool> {
        let mut docs = self.docs.lock().unwrap();
        Ok(docs.get(doc)?.buffer.begin_external_save(path, size))
    }

    /// The write [`Self::doc_begin_external_save`] recorded (`journaled`)
    /// failed: document `doc`'s recovery entry is its unsaved text again.
    fn doc_abandon_external_save(&self, doc: u64, journaled: bool) -> Result<()> {
        let mut docs = self.docs.lock().unwrap();
        docs.get(doc)?.buffer.abandon_external_save(journaled);
        Ok(())
    }

    /// A large document's unsaved changes to its file, as recovery keeps
    /// them, and the version they are of: what a client that reads the file
    /// itself (the editor) replays over it to hold the document's text.
    fn doc_changes(&self, doc: u64) -> Result<msg::Changes> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(doc)?;
        Ok(msg::Changes {
            version: d.version,
            chunks: d
                .buffer
                .get_recovery_chunks()?
                .into_iter()
                .map(|c| msg::Chunk {
                    offset: c.offset,
                    original_len: c.original_len,
                    content: c.content.into(),
                })
                .collect(),
        })
    }

    /// The editor's own save of document `doc` (with sudo) failed part-way
    /// through writing its file, leaving it at `mtime`: that is no one
    /// else's change.
    fn doc_torn_write(&self, doc: u64, path: PathBuf, mtime: std::time::SystemTime) -> Result<()> {
        self.docs
            .lock()
            .unwrap()
            .get(doc)?
            .buffer
            .record_torn_write(path, mtime);
        Ok(())
    }

    /// One look at every open document's file.
    fn check_disk(&self) {
        let threshold = self.docs.lock().unwrap().threshold();
        // Read without the lock: a remote host's answers take time.
        // In id order, so documents are followed in the order they opened.
        let mut seen: Vec<_> = {
            let docs = self.docs.lock().unwrap();
            docs.docs
                .values()
                .filter_map(|d| {
                    Some((
                        d.id,
                        d.origin.path()?.to_path_buf(),
                        (d.disk, d.disk_len),
                        d.buffer.is_large_file() || !d.buffer.is_modified(),
                    ))
                })
                .collect()
        };
        seen.sort_by_key(|x| x.0);
        let fs = self.ws.fs();
        for (id, path, (disk, disk_len), would_reload) in seen {
            let (actual, len) = root::mtime_and_len(&fs, &path);
            // Written again within its mtime's tick, as a file still being
            // written is: only its length moved.
            let resized = actual == disk && disk_len.is_some() && len.is_some() && len != disk_len;
            if actual == disk && !resized {
                continue;
            }
            // Whether it changed, by the editor's rule: that may hash the
            // file against what the document saved, so it is asked of the
            // document (under the lock) only when the mtime moved.
            let now = {
                let mut docs = self.docs.lock().unwrap();
                let Ok(d) = docs.get(id) else { continue };
                // Renamed or saved meanwhile: look again next time.
                if d.origin.path() != Some(path.as_path())
                    || d.disk != disk
                    || d.disk_len != disk_len
                {
                    continue;
                }
                if resized {
                    actual
                } else {
                    let now = d.disk_now(&fs);
                    if now == disk {
                        // Only the timestamp moved on what it saved: take the
                        // new one, so it is not hashed again. (Its own torn
                        // save keeps the mtime it is known by.)
                        if let Some(a) = actual {
                            if !crate::services::disk_change::torn_by_own_write(
                                &[&d.buffer],
                                &path,
                                a,
                            ) {
                                d.disk = Some(a);
                            }
                        }
                        continue;
                    }
                    now
                }
            };
            if now.is_none() && !root::is_gone(&fs, &path) {
                continue;
            }
            // The new text, when it may replace the document's.
            let fresh = (now.is_some() && would_reload)
                .then(|| docs::Buffer::load_from_file_for_editing(&path, threshold, fs.clone()));
            let mut docs = self.docs.lock().unwrap();
            let Ok(d) = docs.get(id) else { continue };
            if d.origin.path() != Some(path.as_path()) || d.disk != disk || d.disk_len != disk_len {
                continue;
            }
            self.disk_changed(d, now, len, fresh);
        }
    }

    /// The file of `d` changed on disk, to mtime `now` and length `len`:
    /// - gone: the document keeps its text, unsaved (`doc.deleted`);
    /// - a huge document reads its unedited text from the file, so it is
    ///   reloaded whatever it holds (`doc.reloaded`, with `lost` when it had
    ///   unsaved edits);
    /// - with no unsaved edits: the change is applied as an edit from the
    ///   server, a minimal diff through the log, so every replica, cursor
    ///   and undo entry carries through it;
    /// - with unsaved edits: its clients are told once (`doc.changed_on_disk`)
    ///   and choose to reload (`doc.reload`) or keep theirs (a forced save).
    fn disk_changed(
        &self,
        d: &mut docs::Doc,
        now: Option<std::time::SystemTime>,
        len: Option<u64>,
        fresh: Option<Result<docs::Buffer>>,
    ) {
        if let Some(p) = d.origin.path() {
            let change = if now.is_some() {
                lsp::FileChange::Changed
            } else {
                lsp::FileChange::Deleted
            };
            self.files_changed(&[(p.to_path_buf(), change)]);
        }
        if now.is_none() {
            d.disk = None;
            d.disk_len = None;
            d.reported = None;
            d.buffer.set_modified(true);
            self.send_to(
                d,
                &json!({"ev": "doc.deleted", "doc": d.id, "info": d.info()}),
            );
            return;
        }
        let modified = d.buffer.is_modified();
        match fresh {
            Some(Ok(b))
                if !b.is_binary() && (d.buffer.is_large_file() || (!modified && d.auto_revert)) =>
            {
                if let Err(e) = self.reload_with(d, b, now, len) {
                    eprintln!("{}: not followed: {e}", d.display());
                }
            }
            _ if d.reported != Some(now) => {
                d.reported = Some(now);
                self.send_to(
                    d,
                    &json!({"ev": "doc.changed_on_disk", "doc": d.id, "info": d.info()}),
                );
            }
            _ => {}
        }
    }

    /// Make `d` hold `fresh`, the file as it is now with mtime `now` and
    /// length `len` (looked at before it was read).
    fn reload_with(
        &self,
        d: &mut docs::Doc,
        mut fresh: docs::Buffer,
        now: Option<std::time::SystemTime>,
        len: Option<u64>,
    ) -> Result<()> {
        if d.buffer.is_large_file() || fresh.is_large_file() || d.buffer.is_binary() {
            // A huge file, or a binary one, which takes no edits, now read as
            // text: a new buffer and a new log; clients fetch their windows
            // again.
            let lost = d.buffer.is_modified();
            self.lsp_close(d);
            self.forget_recovery(d);
            d.buffer = fresh;
            d.version += 1;
            d.log.clear();
            d.disk = now;
            d.disk_len = len;
            d.reported = None;
            self.lsp_open(d)?;
            // Counted again when a client next views it (`doc.window`).
            d.indexing = false;
            self.send_to(
                d,
                &json!({"ev": "doc.reloaded", "doc": d.id, "lost": lost, "info": d.info()}),
            );
            return Ok(());
        }
        let n = fresh.len();
        let new = fresh.get_text_range_mut(0, n)?;
        let old = d.full_bytes()?;
        let prims = docs::diff_bytes(&old, &new);
        let ops = if prims.is_empty() {
            Vec::new()
        } else {
            self.sequence(d, d.version, prims)?
        };
        // The file's format as read now (another encoding asked for, or the
        // file's own changed).
        d.buffer.set_default_encoding(fresh.encoding());
        d.buffer.set_default_line_ending(fresh.line_ending());
        d.buffer.set_modified(false);
        self.forget_recovery(d);
        d.disk = now;
        d.disk_len = len;
        d.reported = None;
        if !ops.is_empty() {
            self.broadcast_ops(d, 0, ops);
        }
        let ev = json!({"ev": "doc.saved", "doc": d.id, "info": d.info()});
        self.send_to(d, &ev);
        Ok(())
    }

    /// Change what a document is, not its text: its `language` (the
    /// language server of the old one gets `didClose`, the new one's
    /// `didOpen`), and the `line_ending` and `encoding` the next save
    /// writes (the document is then modified). Every client holding it gets
    /// `doc.info`.
    fn doc_set(&self, r: msg::DocSet) -> Result<docs::DocInfo> {
        let mut docs = self.docs.lock().unwrap();
        let d = docs.get(r.doc)?;
        if let Some(name) = r.line_ending.as_deref() {
            let Some(le) = docs::line_ending_named(name) else {
                fail!(BadRequest, "no line ending {name}");
            };
            if le != d.buffer.line_ending() {
                // The text follows at once, as an edit from the server, so
                // every client's copy is what the next save writes (a CR
                // file's line breaks are `\n` in the text). A huge file's
                // text is converted as it is saved.
                let mut converted = false;
                if !d.buffer.is_large_file() {
                    let old = d.full_bytes()?;
                    let lf = replace_bytes(&old, b"\r\n", b"\n");
                    let new = if le == docs::LineEnding::CRLF {
                        replace_bytes(&lf, b"\n", b"\r\n")
                    } else {
                        lf
                    };
                    let prims = docs::diff_bytes(&old, &new);
                    if !prims.is_empty() {
                        let ops = self.sequence(d, d.version, prims)?;
                        self.broadcast_ops(d, 0, ops);
                        converted = true;
                    }
                }
                if converted {
                    // The text holds the new line breaks already: the save
                    // writes it as it is (a CR document's `\n` still saved
                    // as `\r`), not converted a second time.
                    d.buffer.set_default_line_ending(le);
                } else {
                    d.buffer.set_line_ending(le);
                }
            }
        }
        if let Some(name) = r.encoding.as_deref() {
            let Some(enc) = docs::encoding_named(name) else {
                fail!(BadRequest, "no encoding {name}");
            };
            if enc != d.buffer.encoding() {
                d.buffer.set_encoding(enc);
            }
        }
        if let Some(lang) = &r.language {
            let lang = lang
                .as_deref()
                .map(|id| {
                    languages::by_id(id, d.origin.path())
                        .ok_or_else(|| err(Code::BadRequest, format!("no language {id}")))
                })
                .transpose()?;
            if lang != d.language {
                self.lsp_close(d);
                d.language = lang;
                self.lsp_open(d)?;
            }
        }
        let info = d.info();
        self.send_to(d, &json!({"ev": "doc.info", "doc": d.id, "info": info}));
        Ok(info)
    }

    /// Save a document as a file and bind it there (`doc.save_as {doc,
    /// path, overwrite}`): an untitled document gets its file, a file's
    /// document moves to the new one (the old file stays as last saved).
    /// The language server sees the old URI closed and the new one opened;
    /// the document's clients get `doc.renamed` (`from`: the old path, or
    /// null) and `doc.saved`.
    fn save_as(&self, r: msg::DocSaveAs) -> Result<docs::DocInfo> {
        let path = self.ws.resolve(&r.path);
        let overwrite = r.overwrite;
        let id = r.doc;
        let mut docs = self.docs.lock().unwrap();
        if docs.get(id)?.origin.path() == Some(path.as_path()) {
            fail!(
                BadRequest,
                "{} is the document's own file: save it",
                path.display()
            );
        }
        self.lsp_close(docs.get(id)?);
        let change = self.change_to(&path);
        let saved = docs.save_as(id, &path, &self.recovery_dir(), overwrite);
        if saved.is_ok() {
            self.disk_gate.notify();
            self.files_changed(&[(path.clone(), change)]);
        }
        let d = docs.get(id)?;
        if saved.is_ok() {
            d.copy_of = None;
            self.forget_recovery(d);
        }
        self.lsp_open(d)?;
        let from = saved?;
        let info = d.info();
        self.send_to(d, &json!({"ev": "doc.renamed", "doc": id, "from": from.map(|p| p.to_string_lossy().into_owned()), "info": info}));
        self.send_to(d, &json!({"ev": "doc.saved", "doc": id, "info": info}));
        Ok(info)
    }

    /// Send `client`, which has just joined document `d`, the document's
    /// latest diagnostics, as its other clients had them. Only a report of
    /// the version the document is at: an older one is anchored at a text
    /// the client never held, and the report the edits since ask for
    /// replaces it.
    fn send_diagnostics(&self, client: u64, d: &docs::Doc) {
        let diags = self.diags.lock().unwrap();
        if let Some(r) = diags.get(&d.id) {
            if r.event["version"] == json!(d.version) {
                self.room.send(client, &r.event);
            }
        }
    }

    fn send_to(&self, d: &docs::Doc, ev: &Value) {
        for c in &d.clients {
            self.room.send(*c, ev);
        }
    }

    /// `fs.create`: a folder, or an empty file; the language servers told.
    fn fs_create(&self, path: &Path, dir: bool) -> Result<()> {
        self.ws.create(path, dir)?;
        self.files_changed(&[(path.to_path_buf(), lsp::FileChange::Created)]);
        Ok(())
    }

    /// `fs.copy`: `from` copied to `to` (into it, when a folder), never over
    /// an existing name; where it went.
    fn fs_copy(&self, from: &Path, to: &Path) -> Result<PathBuf> {
        let to = self.ws.copy(from, to)?;
        self.files_changed(&[(to.clone(), lsp::FileChange::Created)]);
        Ok(to)
    }

    /// `fs.rename`: move a file or folder. Documents open on it (or in it)
    /// follow: their path and language change, their language servers are
    /// told (`didClose` of the old name, `didOpen` of the new), and their
    /// clients get `doc.renamed`. Held under the documents lock, so no
    /// document opens or saves meanwhile.
    fn rename(&self, from: &Path, to: &Path) -> Result<()> {
        let mut docs = self.docs.lock().unwrap();
        Self::refuse_lazy(&mut docs, from, "moved")?;
        if !docs.under(to).is_empty() {
            fail!(Exists, "{} is open as an unsaved document", to.display());
        }
        self.ws.rename(from, to)?;
        let mut changes = vec![
            (from.to_path_buf(), lsp::FileChange::Deleted),
            (to.to_path_buf(), lsp::FileChange::Created),
        ];
        for moved in docs.renamed(from, to) {
            let d = docs.get(moved.id)?;
            if moved.path != from {
                changes.push((moved.path.clone(), lsp::FileChange::Deleted));
                changes.extend(
                    d.origin
                        .path()
                        .map(|p| (p.to_path_buf(), lsp::FileChange::Created)),
                );
            }
            let server = moved.language.as_deref().and_then(|l| self.lsp.running(l));
            if let Some((server, uri)) = server.zip(path_to_file_uri(&moved.path)) {
                server.notify(
                    "textDocument/didClose",
                    json!({"textDocument": {"uri": uri}}),
                );
            }
            self.lsp_open(d)?;
            let ev = json!({"ev": "doc.renamed", "doc": d.id, "from": moved.path.to_string_lossy(), "info": d.info()});
            for c in &d.clients {
                self.room.send(*c, &ev);
            }
        }
        self.files_changed(&changes);
        Ok(())
    }

    /// Delete a file or folder. A document open on a deleted file keeps
    /// its text, unsaved (saving writes the file again); its clients get
    /// `doc.deleted`. Documents are updated by what is gone, even when the
    /// deletion stopped part-way.
    fn delete(&self, path: &Path) -> Result<()> {
        let mut docs = self.docs.lock().unwrap();
        Self::refuse_lazy(&mut docs, path, "deleted")?;
        let removed = self.ws.trash(path);
        let mut changes: Vec<_> = removed
            .is_ok()
            .then(|| (path.to_path_buf(), lsp::FileChange::Deleted))
            .into_iter()
            .collect();
        for id in docs.deleted(path) {
            let d = docs.get(id)?;
            changes.extend(
                d.origin
                    .path()
                    .filter(|p| *p != path)
                    .map(|p| (p.to_path_buf(), lsp::FileChange::Deleted)),
            );
            let ev = json!({"ev": "doc.deleted", "doc": id, "info": d.info()});
            for c in &d.clients {
                self.room.send(*c, &ev);
            }
        }
        self.files_changed(&changes);
        removed
    }

    /// A huge file's document reads its text from the file as it is
    /// viewed, so the file cannot go while the document is open.
    fn refuse_lazy(docs: &mut Docs, path: &Path, what: &str) -> Result<()> {
        for id in docs.under(path) {
            let d = docs.get(id)?;
            if d.buffer.is_large_file() {
                fail!(
                    InUse,
                    "{} is open as a large file, read from disk as it is viewed; close it before it is {what}",
                    d.display()
                );
            }
        }
        Ok(())
    }

    /// Hand a newly opened text document of an ordinary size to its
    /// language's server, starting the server if it is installed and the
    /// document's project is trusted.
    fn lsp_open(&self, d: &mut docs::Doc) -> Result<()> {
        if d.buffer.is_large_file() || d.buffer.is_binary() {
            return Ok(());
        }
        let (Some(lang), Some(uri)) = (d.language_id().map(String::from), d.uri()) else {
            return Ok(());
        };
        // Started for this file: its workspace root is found from it.
        if let Some(server) = self.lsp.server_at(&lang, d.origin.path()) {
            let text = d.full_text()?;
            server.notify(
                "textDocument/didOpen",
                json!({"textDocument": {
                    "uri": uri, "languageId": lang,
                    "version": d.version, "text": text,
                }}),
            );
            self.pull_from(server, uri, d.version);
        }
        Ok(())
    }

    /// Send `language`'s servers the whole text of the document at `path`
    /// again, for the ones whose copy of it has diverged
    /// ([`lsp::ServerEvent::Desynced`]).
    ///
    /// A document that is no longer open here has nothing to send: the
    /// client's own repair closes it on the server instead.
    fn lsp_resync(&self, language: &str, uri: &str) {
        let Some(server) = self.lsp.running(language) else {
            return;
        };
        let mut docs = self.docs.lock().unwrap();
        // By the URI, which is how the document is named here: the server's
        // own name for it is neither an OS path on every platform nor this
        // host's path for a remote workspace.
        let Some(id) = docs.by_uri(uri) else {
            return;
        };
        let Ok(d) = docs.get(id) else {
            return;
        };
        if d.buffer.is_large_file() || d.buffer.is_binary() {
            return;
        }
        let (Some(uri), Ok(text)) = (d.uri(), d.full_text()) else {
            return;
        };
        tracing::info!(
            "Sending the whole text of {} to the {} language server again: its copy diverged",
            uri,
            language
        );
        server.resync(
            json!({"textDocument": {"uri": uri, "version": d.version}, "contentChanges": []}),
            text,
        );
    }

    fn lsp_close(&self, d: &docs::Doc) {
        if let Some((server, uri)) = self.lsp_of(d) {
            server.notify(
                "textDocument/didClose",
                json!({"textDocument": {"uri": uri}}),
            );
        }
    }

    /// The running language server of `d`'s language and the URI it knows
    /// `d` by.
    fn lsp_of(&self, d: &docs::Doc) -> Option<(Arc<lsp::Server>, String)> {
        let server = d
            .language_id()
            .and_then(|l| self.lsp.running_for(l, d.origin.path()))?;
        Some((server, d.uri()?))
    }

    /// Start `language`'s server again (`lsp.restart`): the running one is
    /// stopped, a new one starts and is handed every open document of the
    /// language. Every client gets `lsp.status`.
    fn lsp_restart(&self, language: &str, file_path: Option<&Path>) -> Result<Value> {
        if !self.lsp.available(language) {
            fail!(
                NoLanguageServer,
                "no {language} language server on the workspace's host"
            );
        }
        let started = self.lsp.restart(language, file_path).is_some();
        {
            let mut docs = self.docs.lock().unwrap();
            let ids: Vec<u64> = docs
                .docs
                .values()
                .filter(|d| d.language_id() == Some(language))
                .map(|d| d.id)
                .collect();
            for id in ids {
                self.lsp_open(docs.get(id)?)?;
            }
        }
        if !started {
            fail!(
                LanguageServer,
                "the {language} language server did not start"
            );
        }
        self.lsp_changed();
        Ok(self.lsp.status())
    }

    /// Stop `language`'s server (`lsp.stop`) until it is restarted: its
    /// documents' diagnostics are cleared, and every client gets
    /// `lsp.status`.
    fn lsp_stop(&self, language: &str) -> Value {
        self.lsp.stop(language);
        {
            let docs = self.docs.lock().unwrap();
            let mut diags = self.diags.lock().unwrap();
            for d in docs.docs.values() {
                if d.language_id() == Some(language) {
                    diags.remove(&d.id);
                    self.send_to(
                        d,
                        &json!({"ev": "lsp.diagnostics", "doc": d.id, "uri": d.uri(), "version": d.version, "items": []}),
                    );
                }
            }
        }
        self.lsp_changed();
        self.lsp.status()
    }

    /// Which servers run, or what one offers, changed: every client is
    /// told, and the workspace's status follows (its diagnostics).
    fn lsp_changed(&self) {
        self.room
            .broadcast(&json!({"ev": "lsp.status", "status": self.lsp.status()}));
        self.publish_status();
    }

    /// What `language`'s server asks of the workspace, answered: an edit to
    /// apply (`workspace/applyEdit`); to ask again what it said of the open
    /// documents — their diagnostics, pulled here again, or their inlay
    /// hints, semantic tokens or code lenses, which every client asks again
    /// (`lsp.refresh`). Anything else is acknowledged.
    fn server_request(&self, language: &str, method: &str, params: &Value) -> Value {
        match method {
            "workspace/applyEdit" => match self.apply_edit(params) {
                Ok(()) => json!({"applied": true}),
                Err(e) => json!({"applied": false, "failureReason": e.to_string()}),
            },
            "workspace/diagnostic/refresh" => {
                self.pull_language(language);
                Value::Null
            }
            "workspace/inlayHint/refresh"
            | "workspace/semanticTokens/refresh"
            | "workspace/codeLens/refresh" => {
                let what = match method {
                    "workspace/inlayHint/refresh" => "inlayHint",
                    "workspace/semanticTokens/refresh" => "semanticTokens",
                    _ => "codeLens",
                };
                self.room
                    .broadcast(&json!({"ev": "lsp.refresh", "language": language, "what": what}));
                Value::Null
            }
            _ => Value::Null,
        }
    }

    /// Pull the diagnostics of `language`'s open documents (see
    /// [`Self::pull`]).
    fn pull_language(&self, language: &str) {
        let ids: Vec<u64> = {
            let docs = self.docs.lock().unwrap();
            docs.docs
                .values()
                .filter(|d| d.language_id() == Some(language))
                .map(|d| d.id)
                .collect()
        };
        for id in ids {
            self.pull(id);
        }
    }

    /// Ask document `id`'s server for its diagnostics
    /// (`textDocument/diagnostic`), when it is one that is asked for them
    /// rather than (or as well as) publishing them; a full report is
    /// handled as a published one, tagged with the version asked about.
    /// Asked on its own thread; nothing to do for a server that does not
    /// offer it.
    fn pull(&self, id: u64) {
        let asked = {
            let mut docs = self.docs.lock().unwrap();
            docs.get(id)
                .ok()
                .and_then(|d| Some((self.lsp_of(d)?, d.version)))
        };
        if let Some(((server, uri), version)) = asked {
            self.pull_from(server, uri, version);
        }
    }

    /// Pull the diagnostics of `uri`, at `version`, from `server` (see
    /// [`Self::pull`]).
    fn pull_from(&self, server: Arc<lsp::Server>, uri: String, version: u64) {
        if !server.offers_method("textDocument/diagnostic") {
            return;
        }
        let me = self.me.clone();
        std::thread::spawn(move || {
            let params = json!({"textDocument": {"uri": uri}});
            let Ok(report) =
                server.request("textDocument/diagnostic", params, Duration::from_secs(20))
            else {
                return;
            };
            let Some(s) = me.upgrade() else { return };
            // An unchanged report keeps the last one; related documents
            // carry no version (they are not the one asked about).
            let mut reports = vec![(json!(uri), json!(version), &report)];
            for (other, r) in report["relatedDocuments"].as_object().into_iter().flatten() {
                reports.push((json!(other), Value::Null, r));
            }
            for (uri, version, r) in reports {
                if r["kind"] == "full" {
                    if let Some(uri) = uri.as_str() {
                        server.pulled(uri, &r["items"]);
                    }
                    let params = json!({"uri": uri, "version": version, "diagnostics": r["items"]});
                    publish_diagnostics(&s.room, &s.docs, &s.diags, &params);
                }
            }
        });
    }

    /// Pull document `id`'s diagnostics once its text has rested at
    /// `version` for [`PULL_AFTER`] (a later edit pulls them instead).
    fn pull_soon(&self, id: u64, version: u64) {
        let me = self.me.clone();
        std::thread::spawn(move || {
            std::thread::sleep(PULL_AFTER);
            let Some(s) = me.upgrade() else { return };
            let rested = s
                .docs
                .lock()
                .unwrap()
                .get(id)
                .is_ok_and(|d| d.version == version);
            if rested {
                s.pull(id);
            }
        });
    }

    /// Apply a language server's `WorkspaceEdit` (`{label, edit}`), read as
    /// every client reads one ([`lsp_edit::steps`]; a delete refuses it
    /// whole), step by step: the files it creates or renames, by
    /// `fs.create` and `fs.rename`, and the edits of the documents between
    /// them, each run of them all or none: every file's edits are resolved
    /// (a stale version, a huge file refuse the run) before any is made. An
    /// open document is edited through its log, as an edit from the server,
    /// so every client sees it; a file not open is opened for it, held by
    /// no client, and left unsaved, as the terminal editor opens it in a
    /// buffer. A step that fails stops the edit there. Every client is told
    /// (`lsp.edited`) what was made, with the files opened for it, which it
    /// shows.
    fn apply_edit(&self, params: &Value) -> Result<()> {
        let steps = lsp_edit::steps(&params["edit"])
            .map_err(|why| err(Code::BadRequest, why.to_string()))?;
        let path = |uri: &str| match file_uri_to_path(uri) {
            Some(p) => Ok(p.to_string_lossy().into_owned()),
            None => fail!(NotFound, "{uri} is not a file"),
        };
        let mut opened = vec![];
        let mut changes = 0;
        let mut rest = steps.as_slice();
        let made = (|| -> Result<()> {
            while let Some(step) = rest.first() {
                let n = match step {
                    lsp_edit::Step::Create {
                        uri,
                        ignore_if_exists,
                    } => {
                        let done = msg::FsCreate {
                            path: path(uri)?,
                            dir: false,
                            ignore_existing: *ignore_if_exists,
                        }
                        .run(self, 0)?;
                        changes += usize::from(done.made);
                        1
                    }
                    lsp_edit::Step::Rename {
                        from,
                        to,
                        ignore_if_exists,
                    } => {
                        let done = msg::FsRename {
                            from: path(from)?,
                            to: path(to)?,
                            ignore_existing: *ignore_if_exists,
                        }
                        .run(self, 0)?;
                        changes += usize::from(done.made);
                        1
                    }
                    lsp_edit::Step::Edit(_) => {
                        let files: Vec<&lsp_edit::FileEdit> = rest
                            .iter()
                            .map_while(|s| match s {
                                lsp_edit::Step::Edit(f) => Some(f),
                                _ => None,
                            })
                            .collect();
                        changes += self.apply_file_edits(&files, &mut opened)?;
                        files.len()
                    }
                };
                rest = &rest[n..];
            }
            Ok(())
        })();
        if changes > 0 || !opened.is_empty() {
            self.room.broadcast(&json!({
                "ev": "lsp.edited", "label": params["label"].as_str(), "changes": changes, "opened": opened,
            }));
        }
        made
    }

    /// Edit the documents of `files`, all or none (see [`Self::apply_edit`]),
    /// adding the files opened for it to `opened`; how many edits were made.
    fn apply_file_edits(
        &self,
        files: &[&lsp_edit::FileEdit],
        opened: &mut Vec<String>,
    ) -> Result<usize> {
        let mut docs = self.docs.lock().unwrap();
        // The documents loaded for it: released if it is not made.
        let mut loaded = vec![];
        let resolved: Result<Vec<(u64, Vec<ot::Prim>)>> = files
            .iter()
            .map(|f| {
                let id = match docs.by_uri(&f.uri) {
                    Some(id) => id,
                    None => {
                        let Some(path) = file_uri_to_path(&f.uri) else {
                            fail!(NotFound, "{} is not a file", f.uri);
                        };
                        let (id, new) = docs.load(&path, self.ws.fs())?;
                        if new {
                            loaded.push(id);
                        }
                        id
                    }
                };
                let d = docs.get(id)?;
                if d.buffer.is_large_file() {
                    fail!(
                        BadRequest,
                        "{} is open as a large file, which language servers do not see",
                        d.display()
                    );
                }
                if f.version
                    .is_some_and(|v| loaded.contains(&id) || v != d.version)
                {
                    fail!(
                        BadRequest,
                        "{} changed since the language server computed its edit",
                        d.display()
                    );
                }
                let prims = lsp_edit::prims(&f.edits, |(l, c)| d.buffer.lsp_position_to_byte(l, c));
                Ok((id, prims))
            })
            .collect();
        let resolved = resolved.inspect_err(|_| {
            for id in &loaded {
                docs.release(*id);
            }
        })?;
        for (id, prims) in resolved {
            let d = docs.get(id)?;
            if loaded.contains(&id) {
                self.lsp_open(d)?;
                opened.extend(d.origin.path().map(|p| p.to_string_lossy().into_owned()));
            }
            if !prims.is_empty() {
                let ops = self.sequence(d, d.version, prims)?;
                self.broadcast_ops(d, 0, ops);
            }
        }
        if !loaded.is_empty() {
            self.disk_gate.notify();
        }
        Ok(files.iter().map(|f| f.edits.len()).sum())
    }

    /// Any request about a document, by method: the server fills in the
    /// document (and the position, given `pos` as a byte offset) and returns
    /// the language server's result as it came. Positions in it are the
    /// server's (line, UTF-16 column); the client converts them with its copy
    /// of the text. A request about the workspace (`workspace/symbol`)
    /// names a `language` instead of a document, and goes to that
    /// language's running server.
    fn lsp_call(&self, r: msg::LspCall) -> Result<Value> {
        let method = r.method;
        let mut params = r.params.unwrap_or(json!({}));
        let Some(doc) = r.doc else {
            let Some(language) = r.language.as_deref() else {
                fail!(BadRequest, "lsp.call: a doc or a language");
            };
            let server = self.lsp.running(language).ok_or_else(|| {
                err(
                    Code::NoLanguageServer,
                    format!("no running {language} language server"),
                )
            })?;
            let r = server.request(&method, params, Duration::from_secs(20))?;
            return plain(&server, &method, r);
        };
        let server = {
            let mut docs = self.docs.lock().unwrap();
            let d = docs.get(doc)?;
            let (server, uri) = self.lsp_of(d).ok_or_else(|| {
                err(
                    Code::NoLanguageServer,
                    "no language server for this document",
                )
            })?;
            params["textDocument"] = json!({"uri": uri});
            if let Some(p) = r.pos {
                let (l, c) = d.buffer.position_to_lsp_position(p);
                params["position"] = json!({"line": l, "character": c});
            }
            server
        };
        let r = server.request(&method, params, Duration::from_secs(20))?;
        plain(&server, &method, r)
    }

    /// The workspace is closed, or the server is exiting: stop every
    /// process, terminal and language server it started on the host.
    pub fn shutdown(&self) {
        // What it stops reports so to no one: a workspace started under
        // the same id after it is another's.
        self.room.close();
        self.procs.stop_all();
        self.terms.close_all();
        self.lsp.stop_all();
        if let Some(recovery) = self.recovery.get() {
            recovery.end(&mut self.docs.lock().unwrap());
        }
    }

    /// A client's event stream ended: what it opened is released.
    pub fn drop_client(&self, client: u64) {
        self.searches.drop_client(client);
        self.watches.drop_client(client);
        self.baselines.drop_client(client);
        self.procs.drop_client(client);
        self.terms.drop_client(client);
        self.fs_calls.drop_client(client);
        let removed_disk_pacer = self.disk_pacers.lock().unwrap().remove(&client);
        if removed_disk_pacer {
            self.disk_gate.notify();
        }
        let window = self.recovery_pacers.lock().unwrap().remove(&client);
        let mut docs = self.docs.lock().unwrap();
        let held: Vec<u64> = docs
            .docs
            .values()
            .filter(|d| d.clients.contains(&client))
            .map(|d| d.id)
            .collect();
        let closed = docs.drop_client(client);
        let let_go = self
            .recovery
            .get()
            .filter(|_| window.flatten().is_some())
            .map(|recovery| recovery.let_go(&mut docs, &held))
            .unwrap_or_default();
        drop(docs);
        for d in &let_go {
            self.lsp_close(d);
        }
        for mut d in closed {
            self.lsp_close(&d);
            self.forget_recovery(&mut d);
        }
    }
}

/// Document `d`, for a client to show.
fn unshown_doc(d: &docs::Doc) -> msg::UnshownDoc {
    msg::UnshownDoc {
        doc: d.id,
        path: d.origin.path().map(|p| p.to_string_lossy().into_owned()),
        untitled: d.origin.untitled(),
        copy_of: d.copy_of.as_ref().map(|p| p.to_string_lossy().into_owned()),
    }
}

/// `server`'s answer `r` to `method`, in its one shape (`lsp_shapes`):
/// semantic tokens are read with the server's legend.
fn plain(server: &lsp::Server, method: &str, r: Value) -> Result<Value> {
    match method {
        "textDocument/semanticTokens/full" => Ok(lsp_shapes::semantic_tokens(&r, &server.legend())),
        _ => lsp_shapes::plain(method, r).map_err(|e| err(Code::Failed, format!("{method}: {e}"))),
    }
}

/// The git branch the workspace's root is on, read from `.git/HEAD`
/// through the workspace's filesystem (in a worktree, `.git` is a file
/// naming the git folder); a detached head is its short hash. `None` outside
/// a repository.
/// The workspace's agent state: the state its agent terminals (all of its
/// terminals, when none runs an agent) decide in [`terminal::State::RANK`]
/// order, and the terminal that decided it (`idle`, none, with no
/// terminal).
fn agent_state(terms: &[terminal::Snapshot]) -> Value {
    let agents = terms.iter().any(terminal::Snapshot::agent);
    let pool: Vec<&terminal::Snapshot> = terms.iter().filter(|t| !agents || t.agent()).collect();
    terminal::State::RANK
        .iter()
        .find_map(|s| pool.iter().find(|t| t.state == *s))
        .map_or_else(
            || json!({"state": "idle", "terminal": null}),
            |t| json!({"state": t.state.as_str(), "terminal": t.id}),
        )
}

fn git_branch(ws: &Root) -> Option<String> {
    let fs = ws.fs();
    let read = |p: &Path| {
        fs.read_file(root::host(p).as_host_path())
            .ok()
            .map(|b| String::from_utf8_lossy(&b).trim().to_string())
    };
    let dot = ws.root.join(".git");
    let head = read(&dot.join("HEAD")).or_else(|| {
        let link = read(&dot)?;
        let gitdir = ws.root.join(link.strip_prefix("gitdir:")?.trim());
        read(&gitdir.join("HEAD"))
    })?;
    Some(match head.strip_prefix("ref: refs/heads/") {
        Some(branch) => branch.to_string(),
        None => head.chars().take(7).collect(),
    })
}

/// Diagnostics as data, in byte offsets, tagged with the version they
/// describe and the URI the language server named the document by (what the
/// editor's plugin API keys diagnostics by); a report for an older version
/// than the document's is dropped (the server will send a fresh one).
/// Their counts are kept for the workspace's status.
fn publish_diagnostics(room: &Room, docs: &Mutex<Docs>, diags: &DiagCounts, params: &Value) {
    let Some(uri) = params["uri"].as_str() else {
        return;
    };
    let mut docs = docs.lock().unwrap();
    let Some(id) = docs.by_uri(uri) else {
        return;
    };
    let Ok(d) = docs.get(id) else { return };
    if let Some(v) = params["version"].as_u64() {
        if v != d.version {
            return;
        }
    }
    let items: Vec<Value> = params["diagnostics"]
        .as_array()
        .cloned()
        .unwrap_or_default()
        .iter()
        .map(|g| {
            let p = |k: &str| {
                let l = g["range"][k]["line"].as_u64().unwrap_or(0) as usize;
                let c = g["range"][k]["character"].as_u64().unwrap_or(0) as usize;
                d.buffer.lsp_position_to_byte(l, c)
            };
            json!({
                "start": p("start"), "end": p("end"),
                "severity": g["severity"].as_u64().unwrap_or(1),
                "message": g["message"], "source": g["source"],
            })
        })
        .collect();
    let count = |sev: u64| items.iter().filter(|i| i["severity"] == sev).count();
    let (errors, warnings) = (count(1), count(2));
    let ev = json!({"ev": "lsp.diagnostics", "doc": id, "uri": uri, "version": d.version, "items": items});
    for c in &d.clients {
        room.send(*c, &ev);
    }
    diags.lock().unwrap().insert(
        id,
        DiagReport {
            errors,
            warnings,
            event: ev,
        },
    );
}

/// Build a document's line index in the background: every document gets
/// one; a huge file's is counted here, a chunk at a time, through its
/// filesystem (a remote one counts on the remote side, so the bytes never
/// cross the link). Counts are kept by file range, which edits made meanwhile
/// cannot change; regions edited meanwhile are in memory and counted there.
fn index_lines(docs: Arc<Mutex<Docs>>, room: Room, id: u64) {
    std::thread::spawn(move || build_line_index(&docs, &room, id));
}

pub(crate) fn build_line_index(docs: &Mutex<Docs>, room: &Room, id: u64) {
    if let Err(e) = count_lines(docs, room, id) {
        // Its lines stay without numbers: its viewers are told why.
        let clients: Vec<u64> = match docs.lock().unwrap().get(id) {
            Ok(d) => d.clients.iter().copied().collect(),
            Err(_) => Vec::new(), // closed meanwhile: no one to tell
        };
        let ev = json!({"ev": "doc.index_failed", "doc": id, "why": e.to_string()});
        for c in clients {
            room.send(c, &ev);
        }
    }
}

/// Count document `id`'s lines and tell its viewers (nothing to do when it
/// was closed meanwhile).
fn count_lines(docs: &Mutex<Docs>, room: &Room, id: u64) -> Result<()> {
    let (fs, work, total) = {
        let mut g = docs.lock().unwrap();
        let Ok(d) = g.get(id) else { return Ok(()) };
        let (chunks, total) = d.buffer.prepare_line_scan();
        let leaves = d.buffer.piece_tree_leaves();
        let work: Vec<(PathBuf, u64, usize)> = chunks
            .iter()
            .filter(|c| !c.already_known)
            .filter_map(|c| d.buffer.leaf_io_params(&leaves[c.leaf_index]))
            .collect();
        (d.buffer.filesystem().clone(), work, total)
    };
    let mut counts = std::collections::HashMap::new();
    let mut done = 0usize;
    let mut last = std::time::Instant::now();
    for (path, off, len) in work {
        let n = fs
            .count_line_feeds_in_range(root::host(&path).as_host_path(), off, len)
            .map_err(|e| anyhow::anyhow!("{}: {e}", path.display()))?;
        counts.insert((path, off, len), n);
        done += len;
        if last.elapsed() > Duration::from_millis(250) {
            last = std::time::Instant::now();
            room.broadcast(&json!({"ev": "doc.indexing", "doc": id, "done": done, "total": total}));
        }
    }
    let mut g = docs.lock().unwrap();
    let Ok(d) = g.get(id) else { return Ok(()) };
    let (chunks, _) = d.buffer.prepare_line_scan();
    let leaves = d.buffer.piece_tree_leaves();
    let mut updates = Vec::new();
    for c in chunks.iter().filter(|c| !c.already_known) {
        let leaf = &leaves[c.leaf_index];
        let n = match d.buffer.leaf_io_params(leaf) {
            Some(k) => match counts.get(&k) {
                Some(n) => *n,
                None => fs
                    .count_line_feeds_in_range(root::host(&k.0).as_host_path(), k.1, k.2)
                    .map_err(|e| anyhow::anyhow!("{}: {e}", k.0.display()))?,
            },
            None => d.buffer.scan_leaf(leaf)?,
        };
        updates.push((c.leaf_index, n));
    }
    d.buffer.apply_scan_updates(&updates);
    let ev = json!({"ev": "doc.indexed", "doc": id, "lines": d.buffer.line_count(), "version": d.version});
    for c in &d.clients {
        room.send(*c, &ev);
    }
    Ok(())
}

/// `text` with every `from` replaced by `to`.
fn replace_bytes(text: &[u8], from: &[u8], to: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(text.len());
    let mut i = 0;
    while i < text.len() {
        if text[i..].starts_with(from) {
            out.extend_from_slice(to);
            i += from.len();
        } else {
            out.push(text[i]);
            i += 1;
        }
    }
    out
}

/// A request a client makes of its workspace, typed: its arguments are read
/// from what the client sent ([`Workspace::dispatch`]), over HTTP or from a
/// client in this process alike.
pub trait Op: msg::Request + serde::de::DeserializeOwned {
    /// Carry it out for `client`.
    fn run(self, w: &Workspace, client: u64) -> Result<Self::Reply>;
}

impl Op for msg::DocNew {
    fn run(self, w: &Workspace, client: u64) -> Result<docs::DocInfo> {
        Ok(w.doc_new(client))
    }
}

impl Op for msg::DocOpen {
    fn run(self, w: &Workspace, client: u64) -> Result<docs::DocInfo> {
        match (self.untitled, self.path) {
            // An untitled document kept for its unsaved text.
            (Some(n), _) => w.doc_join_untitled(client, n),
            (None, Some(path)) => {
                let read = match self.encoding {
                    Some(name) => match docs::encoding_named(&name) {
                        Some(encoding) => docs::ReadAs::In(encoding),
                        None => fail!(BadRequest, "no encoding {name}"),
                    },
                    None if self.full_load => docs::ReadAs::DetectedWhole,
                    None => docs::ReadAs::Detected,
                };
                w.doc_open(client, &path, read, self.followed)
            }
            (None, None) => fail!(BadRequest, "doc.open: a path or an untitled number"),
        }
    }
}

impl Op for msg::DocClose {
    /// `discard`: give up unsaved changes, unless other clients still hold
    /// the document (`others` says how many).
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Closed> {
        Ok(w.doc_close(client, self.doc, self.discard))
    }
}

impl Op for msg::DocReload {
    fn run(self, w: &Workspace, _: u64) -> Result<docs::DocInfo> {
        w.doc_reload(self.doc, self.encoding.as_deref())
    }
}

impl Op for msg::DocInfoGet {
    fn run(self, w: &Workspace, _: u64) -> Result<docs::DocInfo> {
        w.doc_info(self.doc)
    }
}

impl Op for msg::DocSet {
    fn run(self, w: &Workspace, _: u64) -> Result<docs::DocInfo> {
        w.doc_set(self)
    }
}

impl Op for msg::DocText {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Text> {
        w.doc_text(self.doc, self.start, self.end)
    }
}

impl Op for msg::DocUnshown {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Unshown> {
        Ok(msg::Unshown {
            docs: w.unshown_docs(self),
        })
    }
}

impl Op for msg::DocEdit {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Edited> {
        Ok(msg::Edited {
            version: w.doc_edit(client, self.doc, self.base, self.ops)?,
        })
    }
}

impl Op for msg::DocSave {
    fn run(self, w: &Workspace, _: u64) -> Result<docs::DocInfo> {
        w.doc_save(self.doc, self.force)
            .map_err(|e| error::sudo_save(e, self.sudo))
    }
}

impl Op for msg::DocSaveAs {
    fn run(self, w: &Workspace, _: u64) -> Result<docs::DocInfo> {
        let sudo = self.sudo;
        w.save_as(self).map_err(|e| error::sudo_save(e, sudo))
    }
}

impl Op for msg::DocSetAutoRevert {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Empty> {
        w.doc_set_auto_revert(self.doc, self.on)?;
        Ok(msg::Empty {})
    }
}

impl Op for msg::DocChangedOnDisk {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::ChangedOnDisk> {
        Ok(msg::ChangedOnDisk {
            mtime_ms: w.doc_changed_on_disk(self.doc)?.map(epoch_ms),
        })
    }
}

impl Op for msg::DocSavedExternally {
    fn run(self, w: &Workspace, _: u64) -> Result<docs::DocInfo> {
        w.doc_saved_externally(self.doc)
    }
}

impl Op for msg::DocTornWrite {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Empty> {
        let mtime = std::time::UNIX_EPOCH + Duration::from_nanos(self.mtime_ns);
        w.doc_torn_write(self.doc, w.ws.resolve(&self.path), mtime)?;
        Ok(msg::Empty {})
    }
}

impl Op for msg::DocBeginExternalSave {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::ExternalSave> {
        Ok(msg::ExternalSave {
            journaled: w.doc_begin_external_save(self.doc, &w.ws.resolve(&self.path), self.size)?,
        })
    }
}

impl Op for msg::DocAbandonExternalSave {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Empty> {
        w.doc_abandon_external_save(self.doc, self.journaled)?;
        Ok(msg::Empty {})
    }
}

impl Op for msg::DocChanges {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Changes> {
        w.doc_changes(self.doc)
    }
}

impl Op for msg::DiskPace {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Empty> {
        w.pace_disk(client);
        Ok(msg::Empty {})
    }
}

impl Op for msg::DiskCheck {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Empty> {
        w.pace_disk(client);
        w.check_disk();
        Ok(msg::Empty {})
    }
}

impl Op for msg::RecoveryWrite {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Empty> {
        w.write_recovery_for(client, self.window);
        Ok(msg::Empty {})
    }
}

impl Op for msg::TermProcessesGet {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::TermProcesses> {
        let p = w.terms.processes(self.term)?;
        #[cfg_attr(not(unix), allow(unused_mut))]
        let mut out = msg::TermProcesses {
            process: std::process::id(),
            pid: p.pid,
            ..Default::default()
        };
        #[cfg(unix)]
        {
            out.foreground = p.foreground;
            out.tty = p.tty.map(|t| t.to_string_lossy().into_owned());
            out.master_fd = p.master_fd;
        }
        Ok(out)
    }
}

impl Op for msg::FsCreate {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Made> {
        let path = w.ws.resolve(&self.path);
        let made = !(self.ignore_existing && w.ws.exists(&path));
        if made {
            w.fs_create(&path, self.dir)?;
        }
        Ok(msg::Made { made })
    }
}

impl Op for msg::FsRename {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Made> {
        let to = w.ws.resolve(&self.to);
        let made = !(self.ignore_existing && w.ws.exists(&to));
        if made {
            w.rename(&w.ws.resolve(&self.from), &to)?;
        }
        Ok(msg::Made { made })
    }
}

impl Op for msg::FsDelete {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Empty> {
        w.delete(&w.ws.resolve(&self.path))?;
        Ok(msg::Empty {})
    }
}

impl Op for msg::FsWatch {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Watching> {
        let path = w.ws.resolve(&self.path);
        Ok(msg::Watching {
            watch: w.watches.add(&w.ws, client, path),
        })
    }
}

impl Op for msg::FsUnwatch {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Empty> {
        w.watches.remove(self.watch);
        Ok(msg::Empty {})
    }
}

impl Op for msg::DocUnnamed {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Unnamed> {
        Ok(msg::Unnamed { kept: w.unnamed() })
    }
}

impl Op for msg::DocRecoverUnnamed {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::UnshownDoc> {
        w.recover_unnamed(&self.id)
    }
}

impl Op for msg::DocRecover {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Recovered> {
        w.doc_recover(self)
    }
}

impl Op for msg::SearchBegin {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Empty> {
        w.begin_search(client, self);
        Ok(msg::Empty {})
    }
}

impl Op for msg::SearchCancel {
    fn run(self, w: &Workspace, client: u64) -> Result<msg::Empty> {
        w.searches.cancel(client, self.search);
        Ok(msg::Empty {})
    }
}

impl Op for msg::FsCopy {
    fn run(self, w: &Workspace, _: u64) -> Result<msg::Copied> {
        let to = w.fs_copy(&w.ws.resolve(&self.from), &w.ws.resolve(&self.to))?;
        Ok(msg::Copied {
            path: to.to_string_lossy().into_owned(),
        })
    }
}

impl Op for msg::FsCall {
    /// The workspace's own filesystem makes the call; one that runs a
    /// program (`sudo_write`) only while the workspace is trusted, as
    /// `proc.*` do.
    fn run(
        self,
        w: &Workspace,
        client: u64,
    ) -> Result<crate::workspace_server::protocol::fs::Outcome> {
        if self.call.runs_a_program() && !w.trusted() {
            fail!(
                Untrusted,
                "workspace is restricted: trust it to write with sudo"
            );
        }
        Ok(w.fs_calls.call(&w.ws.fs(), client, self.call))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::Canonical;
    use crate::workspace_server::host::error::code_of;
    use crate::workspace_server::host::orchestrator::tests::C;
    use crate::workspace_server::host::orchestrator::{self, Orchestrator};
    use docs::Docs;
    use fresh_editor_core::model::filesystem::StdFileSystem;
    use std::time::Instant;

    /// A server with one local workspace in a new folder.
    fn app(trusted: bool) -> (tempfile::TempDir, Orchestrator, Arc<Workspace>) {
        let dir = tempfile::tempdir().unwrap();
        let orch = Orchestrator::new(None);
        let s = orchestrator::tests::open(&orch, dir.path(), trusted);
        (dir, orch, s)
    }

    /// A client of the first workspace with its event stream open, as after
    /// `GET /events`; its requests name that workspace.
    pub fn client(
        orch: &Orchestrator,
    ) -> (
        C,
        tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>,
    ) {
        let first = fresh_core::WindowId::from_string(orch.list()[0]["id"].as_str().unwrap());
        orchestrator::tests::client(orch, &first)
    }

    pub fn event(
        rx: &mut tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>,
        ev: &str,
        within: Duration,
    ) -> Option<Value> {
        let end = Instant::now() + within;
        while Instant::now() < end {
            match rx.try_recv() {
                Ok(m) => {
                    if m["ev"] == ev {
                        return Some(Value::clone(&m));
                    }
                }
                Err(_) => std::thread::sleep(Duration::from_millis(10)),
            }
        }
        None
    }

    /// The first `ev` among the events already queued for a client, the
    /// others before it dropped; none when none is queued. For a test whose
    /// every event is sent by a call it made, which has returned: nothing
    /// is waited for, as nothing more can come.
    fn queued(
        rx: &mut tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>,
        ev: &str,
    ) -> Option<Value> {
        while let Ok(m) = rx.try_recv() {
            if m["ev"] == ev {
                return Some(Value::clone(&m));
            }
        }
        None
    }

    /// A client's event stream, keeping what a wait for one kind of event
    /// passes over, for a later look.
    struct Events {
        rx: tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>,
        passed: Vec<Value>,
    }

    impl Events {
        fn new(
            rx: tokio::sync::mpsc::UnboundedReceiver<crate::workspace_server::host::hub::Message>,
        ) -> Self {
            Events {
                rx,
                passed: Vec::new(),
            }
        }

        /// The first event, passed over or still to come, that `want` takes.
        fn find(&mut self, mut want: impl FnMut(&Value) -> bool) -> Option<Value> {
            if let Some(i) = self.passed.iter().position(&mut want) {
                return Some(self.passed.remove(i));
            }
            let end = Instant::now() + Duration::from_secs(10);
            while Instant::now() < end {
                match self.rx.try_recv() {
                    Ok(m) if want(&m) => return Some(Value::clone(&m)),
                    Ok(m) => self.passed.push(Value::clone(&m)),
                    Err(_) => std::thread::sleep(Duration::from_millis(10)),
                }
            }
            None
        }

        /// The `workspace.trust_state` event whose `wanted` is `wanted`.
        fn trust_wanting(&mut self, wanted: Value) -> Option<Value> {
            self.find(|e| e["ev"] == "workspace.trust_state" && e["wanted"] == wanted)
        }
    }

    /// The exit of the process `proc.run` started with `m`.
    fn run_to_exit(orch: &Orchestrator, c: &C, events: &mut Events, m: &Value) -> Value {
        let p = orch.ask(c, "proc.run", m).unwrap()["proc"].clone();
        events
            .find(|e| e["ev"] == "proc.exit" && e["proc"] == p)
            .expect("it ends")
    }

    /// A folder nobody has decided about runs what is safe in any folder,
    /// for every client as for the editor: a program on `PATH`, files, a
    /// terminal. What needs more (git in a repository, a language server
    /// that would start by itself) is refused quietly; what the user did
    /// that needs it (`workspace.trust_ask`) is asked for: every client
    /// hears what is wanted, a client joining later too, and asks.
    #[test]
    fn an_undecided_workspace_runs_what_is_safe_and_asks_for_what_the_user_did() {
        let (dir, orch, s) = app(false);
        assert!(std::process::Command::new("git")
            .args(["init", "-q"])
            .current_dir(dir.path())
            .status()
            .unwrap()
            .success());
        std::fs::write(dir.path().join("a.py"), "x = 1\n").unwrap();
        s.lsp.configure(
            "python",
            vec![crate::types::LspServerConfig {
                command: "false".into(), // installed, and no server
                enabled: true,
                auto_start: true,
                ..Default::default()
            }],
        );
        let (c, rx) = client(&orch);
        let mut rx = Events::new(rx);
        let hello = orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert_eq!(
            (
                hello["trusted"].clone(),
                hello["trust_level"].clone(),
                hello["trust_chosen"].clone(),
                hello["trust_wanted"].clone()
            ),
            (json!(false), json!("restricted"), json!(false), json!([]))
        );
        assert_eq!(hello["lsp"], json!([]), "no probe while restricted");

        let echo = json!({"program": "sh", "args": ["-c", "echo ran"]});
        assert_eq!(
            run_to_exit(&orch, &c, &mut rx, &echo)["stdout"],
            json!("ran\n"),
            "a program on PATH runs"
        );
        let git = json!({"program": "git", "args": ["status"]});
        let refused = run_to_exit(&orch, &c, &mut rx, &git);
        assert_eq!(refused["code"], Value::Null, "{refused}");
        assert!(
            refused["stderr"].as_str().unwrap().contains("trust"),
            "{refused}"
        );
        let wanted =
            || orch.ask(&c, "workspace.hello", &json!({})).unwrap()["trust_wanted"].clone();
        assert_eq!(wanted(), json!([]), "a refusal asks nothing");
        let ask = json!({"program": "git"});
        let asked = orch.ask(&c, "workspace.trust_ask", &ask).unwrap();
        assert_eq!(asked["level"], json!("restricted"));
        let state = rx.trust_wanting(json!(["git"])).expect("git is asked for");
        assert_eq!(
            (state["level"].clone(), state["chosen"].clone()),
            (json!("restricted"), json!(false))
        );
        // A terminal opens, as in the terminal editor: only Blocked keeps
        // them shut.
        let term = orch
            .ask(&c, "term.open", &json!({"argv": ["sh", "-c", "sleep 30"]}))
            .unwrap();
        orch.ask(&c, "term.close", &json!({"term": term["term"]}))
            .unwrap();

        // A document of a language whose server would start by itself opens
        // without it and without a question; nothing is probed or started.
        orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap();
        assert_eq!(wanted(), json!(["git"]));
        assert!(!s.lsp.probed(), "nothing was run for it");
        assert_eq!(
            orch.ask(&c, "lsp.status", &json!({})).unwrap(),
            json!({}),
            "no server started"
        );
        let sudo = json!({"call": {"method": "sudo_write", "path": "/nonexistent/x", "data": "", "mode": null, "owner": null}});
        let e = orch.ask(&c, "fs.call", &sudo).unwrap_err();
        assert_eq!(code_of(&e), Code::Untrusted, "{e}");
        // A client joining now is asked too.
        let (later, _later_rx) = client(&orch);
        let hello = orch.ask(&later, "workspace.hello", &json!({})).unwrap();
        assert_eq!(hello["trust_wanted"], json!(["git"]));

        // Trusting runs what was refused.
        orch.ask(&c, "workspace.trust", &json!({})).unwrap();
        let state = rx.trust_wanting(json!([])).unwrap();
        assert_eq!(
            (state["level"].clone(), state["chosen"].clone()),
            (json!("trusted"), json!(true))
        );
        assert!(rx.find(|e| e["ev"] == "workspace.trusted").is_some());
        let ran = run_to_exit(&orch, &c, &mut rx, &git);
        assert_eq!(ran["code"], json!(0), "{ran}");
    }

    /// "Not now" puts the question off for everyone in the workspace, and
    /// "Keep Restricted" is an answer: either way the refusals go on and
    /// the asking stops.
    #[test]
    fn putting_the_question_off_or_keeping_restricted_stops_the_asking() {
        let (dir, orch, _s) = app(false);
        std::fs::create_dir(dir.path().join(".git")).unwrap();
        let (c, rx) = client(&orch);
        let mut rx = Events::new(rx);
        let git = json!({"program": "git", "args": ["status"]});
        let ask = || {
            orch.ask(&c, "workspace.trust_ask", &json!({"program": "git"}))
                .unwrap()
        };
        ask();
        assert!(rx.trust_wanting(json!(["git"])).is_some());

        orch.ask(&c, "workspace.trust_later", &json!({})).unwrap();
        let state = rx.trust_wanting(json!([])).unwrap();
        assert_eq!(state["chosen"], json!(false), "still undecided");
        assert_eq!(ask()["level"], json!("restricted"));
        let hello = orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert_eq!(hello["trust_wanted"], json!([]), "not asked again");

        orch.ask(&c, "workspace.trust", &json!({"level": "restricted"}))
            .unwrap();
        let hello = orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert_eq!(
            (hello["trust_level"].clone(), hello["trust_chosen"].clone()),
            (json!("restricted"), json!(true))
        );
        let refused = run_to_exit(&orch, &c, &mut rx, &git);
        assert_eq!(refused["code"], Value::Null, "{refused}");
        let bad = orch
            .ask(&c, "workspace.trust", &json!({"level": "sort of"}))
            .unwrap_err();
        assert_eq!(code_of(&bad), Code::BadRequest);
    }

    /// Lowering a workspace's trust, from any client, stops what the
    /// project chose from shaping what runs: its environment (direnv, a
    /// venv) is cleared, as the terminal editor clears it.
    #[test]
    fn lowering_the_trust_clears_the_project_environment() {
        let (_dir, orch, s) = app(true);
        let env = s.ws.authority.editor().env_provider.clone();
        env.set("export FROM_THE_PROJECT=1".into(), None);
        assert!(env.is_active());
        let (c, rx) = client(&orch);
        let mut rx = Events::new(rx);
        orch.ask(&c, "workspace.trust", &json!({"level": "restricted"}))
            .unwrap();
        assert!(rx
            .find(|e| e["ev"] == "workspace.trust_state" && e["level"] == "restricted")
            .is_some());
        let end = Instant::now() + Duration::from_secs(10);
        while env.is_active() && Instant::now() < end {
            std::thread::sleep(Duration::from_millis(10));
        }
        assert!(!env.is_active(), "the project's environment is cleared");
    }

    /// Changes quicker than their answers are all answered: trusted, an
    /// environment activated, and restricted again before the answer to
    /// the first change ran, still ends with the environment cleared.
    #[test]
    fn a_quick_change_and_back_is_answered() {
        use crate::services::workspace_trust::TrustLevel;
        let (_dir, _orch, s) = app(false);
        let env = s.ws.authority.editor().env_provider.clone();
        for round in 0..20 {
            s.trust().set_level(TrustLevel::Trusted);
            env.set("export FROM_THE_PROJECT=1".into(), None);
            s.trust().set_level(TrustLevel::Restricted);
            let end = Instant::now() + Duration::from_secs(10);
            while env.is_active() && Instant::now() < end {
                std::thread::sleep(Duration::from_millis(5));
            }
            assert!(
                !env.is_active(),
                "round {round}: the environment is cleared"
            );
        }
    }

    /// A change of the trust made outside any client's request (the
    /// terminal editor sharing it, a decision read again) gets the answer a
    /// client's `workspace.trust` gets: the level first, then the language
    /// servers.
    #[test]
    fn a_trust_change_made_elsewhere_starts_the_language_servers() {
        let (_dir, orch, s) = app(false);
        let (c, rx) = client(&orch);
        let mut rx = Events::new(rx);
        // A client hears a workspace's events once it has asked about it.
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        s.trust()
            .set_level(crate::services::workspace_trust::TrustLevel::Trusted);
        let trusted = rx.find(|e| e["ev"] == "workspace.trusted").unwrap();
        assert!(trusted["lsp"].is_array(), "{trusted}");
        assert!(
            rx.passed
                .iter()
                .any(|e| e["ev"] == "workspace.trust_state" && e["level"] == "trusted"),
            "the level came first: {:?}",
            rx.passed
        );
    }

    /// An editor that trusted its own window asks the server's workspace
    /// to be trusted only where nobody decided: a folder a person blocked
    /// stays blocked.
    #[test]
    fn a_trust_unless_chosen_keeps_a_decision() {
        let (_dir, orch, s) = app(false);
        let (c, _rx) = client(&orch);
        let level = || s.trust().level().as_str();
        orch.ask(&c, "workspace.trust", &json!({"unless_chosen": true}))
            .unwrap();
        assert_eq!(level(), "trusted", "nobody had decided");
        orch.ask(&c, "workspace.trust", &json!({"level": "blocked"}))
            .unwrap();
        orch.ask(&c, "workspace.trust", &json!({"unless_chosen": true}))
            .unwrap();
        assert_eq!(level(), "blocked", "the person's decision stands");
    }

    /// A Blocked workspace runs nothing of its own, not even a terminal,
    /// until it is trusted; files and documents work as ever.
    #[test]
    fn a_blocked_workspace_runs_nothing_until_trusted() {
        let (dir, orch, s) = app(false);
        std::fs::write(dir.path().join("a.py"), "x = 1\n").unwrap();
        let (c, rx) = client(&orch);
        let mut rx = Events::new(rx);
        orch.ask(&c, "workspace.trust", &json!({"level": "blocked"}))
            .unwrap();
        let hello = orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert_eq!(
            (hello["trusted"].clone(), hello["trust_level"].clone()),
            (json!(false), json!("blocked"))
        );

        let run = json!({"program": "sh", "args": ["-c", "echo ran"]});
        for (op, m) in [
            ("proc.run", run.clone()),
            ("proc.pipe", run.clone()),
            (
                "fs.call",
                json!({"call": {"method": "sudo_write", "path": "/nonexistent/x", "data": "", "mode": null, "owner": null}}),
            ),
            ("term.open", json!({})),
            ("lsp.status", json!({})),
            (
                "lsp.call",
                json!({"doc": 1, "method": "textDocument/hover"}),
            ),
        ] {
            let e = orch.ask(&c, op, &m).unwrap_err();
            assert_eq!(code_of(&e), Code::Untrusted, "{op}: {e}");
        }
        // What acts only on a process already started needs no trust: there
        // is none here to act on.
        assert_eq!(
            orch.ask(&c, "proc.kill", &json!({"proc": 1})).unwrap(),
            json!({"killed": false})
        );
        // Files and documents work as ever, without a language server: the
        // editor's filesystem calls too, but for the one running `sudo`.
        orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap();
        let b = dir.path().join("b.txt").to_string_lossy().into_owned();
        let call = |call: crate::workspace_server::protocol::fs::Call| {
            let r = orch
                .ask(&c, "fs.call", &json!(msg::FsCall { call }))
                .unwrap();
            serde_json::from_value::<crate::workspace_server::protocol::fs::Outcome>(r).unwrap()
        };
        {
            use crate::workspace_server::protocol::fs::{Answer, Bytes, Call};
            let path = || {
                fresh_editor_core::model::host_path::HostPathBuf::from_path_buf(b.clone().into())
            };
            call(Call::WriteFile {
                path: path(),
                data: Bytes(b"written\n".to_vec()),
            })
            .unwrap();
            match call(Call::ReadFile { path: path() }) {
                Ok(Answer::Bytes(got)) => assert_eq!(got.0, b"written\n"),
                other => panic!("{other:?}"),
            }
            assert!(matches!(
                call(Call::Metadata { path: path() }),
                Ok(Answer::Metadata(m)) if m.size == 8
            ));
        }
        assert!(!s.lsp.probed());
        assert!(s.terms.list().is_empty());

        orch.ask(&c, "workspace.trust", &json!({})).unwrap();
        let ev = rx.find(|e| e["ev"] == "workspace.trusted").unwrap();
        assert!(ev["lsp"].is_array());
        assert_eq!(
            run_to_exit(&orch, &c, &mut rx, &run)["stdout"],
            json!("ran\n")
        );
    }

    /// A folder nobody has decided about opens Restricted and not chosen,
    /// however plain it is; `workspace.trust` records the person's choice,
    /// and `workspace.hello` says which, as the web client's plugins ask.
    #[test]
    fn an_undecided_folder_is_untrusted_until_a_person_trusts_it() {
        let (_dir, orch, s) = app(true);
        // As a workspace with no recorded decision stands.
        s.trust()
            .set_level_transient(crate::services::workspace_trust::TrustLevel::Restricted);
        let hello = s.hello();
        assert_eq!(
            (hello["trusted"].clone(), hello["trust_level"].clone()),
            (json!(false), json!("restricted"))
        );
        assert_eq!(hello["trust_chosen"], false);

        let (c, _rx) = client(&orch);
        orch.ask(&c, "workspace.trust", &json!({})).unwrap();
        let hello = s.hello();
        assert_eq!(
            (hello["trusted"].clone(), hello["trust_chosen"].clone()),
            (json!(true), json!(true))
        );
    }

    #[test]
    fn a_process_output_can_go_to_a_file() {
        let (dir, orch, _s) = app(true);
        let (c, mut rx) = client(&orch);
        let p = orch
            .ask(&c,
                "proc.run",
                &json!({"program": "sh", "args": ["-c", "echo to-file"], "stdout_to": "out/run.txt"}),
            )
            .unwrap()["proc"]
            .clone();
        let exit = event(&mut rx, "proc.exit", Duration::from_secs(10)).unwrap();
        assert_eq!(
            (
                exit["proc"].clone(),
                exit["code"].clone(),
                exit["stdout"].clone()
            ),
            (p, json!(0), json!(""))
        );
        assert_eq!(
            std::fs::read_to_string(dir.path().join("out/run.txt")).unwrap(),
            "to-file\n"
        );
    }

    /// `host` runs on this computer, in the workspace's folder when it is
    /// one here (`spawnHostProcess`); a file for its output is refused.
    #[test]
    fn a_host_process_runs_on_this_computer() {
        let (dir, orch, _s) = app(true);
        let (c, mut rx) = client(&orch);
        let p = orch
            .ask(
                &c,
                "proc.run",
                &json!({"program": "sh", "args": ["-c", "echo > here; exit 3"], "host": true}),
            )
            .unwrap()["proc"]
            .clone();
        let exit = event(&mut rx, "proc.exit", Duration::from_secs(10)).unwrap();
        assert_eq!((exit["proc"].clone(), exit["code"].clone()), (p, json!(3)));
        // In the workspace's folder: a file it makes by a relative name
        // lands there.
        assert!(dir.path().join("here").is_file());
        let e = orch
            .ask(
                &c,
                "proc.run",
                &json!({"program": "true", "host": true, "stdout_to": "x"}),
            )
            .unwrap_err();
        assert_eq!(code_of(&e), Code::BadRequest, "{e}");
    }

    #[test]
    fn a_process_can_be_killed() {
        let (_dir, orch, _s) = app(true);
        let (c, mut rx) = client(&orch);
        let p = orch
            .ask(&c, "proc.run", &json!({"program": "sleep", "args": ["30"]}))
            .unwrap()["proc"]
            .clone();
        let kill = |p: &Value| orch.ask(&c, "proc.kill", &json!({ "proc": p })).unwrap();
        assert_eq!(kill(&p), json!({"killed": true}));
        // It ends with no code: a signal ended it.
        let exit = event(&mut rx, "proc.exit", Duration::from_secs(10)).unwrap();
        assert_eq!(
            (exit["proc"].clone(), exit["code"].clone()),
            (p.clone(), Value::Null)
        );
        // Killed again, or one never started: it was not running.
        assert_eq!(kill(&p), json!({"killed": false}));
        assert_eq!(kill(&json!(999)), json!({"killed": false}));
    }

    #[test]
    fn a_documents_line_ending_encoding_and_language_can_be_set() {
        let (dir, orch, _s) = app(false);
        std::fs::write(dir.path().join("a.txt"), "a\r\nb\r\n").unwrap();
        let (c, mut rx) = client(&orch);
        let info = orch.ask(&c, "doc.open", &json!({"path": "a.txt"})).unwrap();
        assert_eq!(info["line_ending"], "CRLF");
        let doc = info["doc"].as_u64().unwrap();
        let set = |m: Value| {
            let mut m = m;
            m["doc"] = json!(doc);
            orch.ask(&c, "doc.set", &m)
        };
        let info = set(json!({"line_ending": "LF", "language": "python"})).unwrap();
        assert_eq!(info["line_ending"], "LF");
        assert_eq!(info["language"], "python");
        assert_eq!(info["modified"], true, "the next save converts the file");
        let ev = event(&mut rx, "doc.info", Duration::from_secs(1)).expect("doc.info");
        assert_eq!(ev["info"]["line_ending"], "LF");
        orch.ask(&c, "doc.save", &json!({"doc": doc})).unwrap();
        assert_eq!(std::fs::read(dir.path().join("a.txt")).unwrap(), b"a\nb\n");

        // Saved in another encoding; reopened in one.
        set(json!({"encoding": "UTF-16 LE"})).unwrap();
        orch.ask(&c, "doc.save", &json!({"doc": doc})).unwrap();
        assert_eq!(
            std::fs::read(dir.path().join("a.txt")).unwrap(),
            b"\xff\xfea\0\n\0b\0\n\0"
        );
        std::fs::write(dir.path().join("a.txt"), b"caf\xe9\n").unwrap();
        let info = orch
            .ask(
                &c,
                "doc.reload",
                &json!({"doc": doc, "encoding": "Latin-1"}),
            )
            .unwrap();
        assert_eq!(info["encoding"], "Latin-1");
        let text = orch
            .ask(&c, "doc.text", &json!({"doc": doc, "start": 0, "end": 6}))
            .unwrap();
        assert_eq!(text["text"], json!(["café\n"]));

        for bad in [json!({"line_ending": "NL"}), json!({"encoding": "EBCDIC"})] {
            let e = set(bad).unwrap_err();
            assert_eq!(code_of(&e), Code::BadRequest, "{e}");
        }
        // A language with no grammar keeps its id, unhighlighted, as the
        // editor's Set Language does.
        let info = set(json!({"language": "cobol"})).unwrap();
        assert_eq!(info["language"], "cobol");
        assert_eq!(info["syntax"], Value::Null);
    }

    #[test]
    fn a_disconnected_client_releases_what_it_opened() {
        let (dir, orch, s) = app(true);
        std::fs::write(dir.path().join("a.txt"), "a\n").unwrap();
        std::fs::write(dir.path().join("b.txt"), "b\n").unwrap();
        let (c, _rx) = client(&orch);
        let (other, _orx) = client(&orch);
        let open = |client, p: &str| {
            orch.ask(client, "doc.open", &json!({ "path": p })).unwrap()["doc"]
                .as_u64()
                .unwrap()
        };
        let a = open(&c, "a.txt");
        let b = open(&c, "b.txt");
        let shared = open(&other, "a.txt");
        assert_eq!(shared, a);
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": b, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["x"]}]}),
        )
        .unwrap();
        orch.ask(&c, "fs.watch", &json!({"path": "a.txt"})).unwrap();
        orch.ask(&c, "proc.run", &json!({"program": "sleep", "args": ["30"]}))
            .unwrap();
        assert_eq!((s.watches.count(), s.procs.count()), (1, 1));

        orch.drop_client(c.id);
        assert_eq!(s.watches.count(), 0);
        let end = Instant::now() + Duration::from_secs(5);
        while s.procs.count() > 0 && Instant::now() < end {
            std::thread::sleep(Duration::from_millis(10));
        }
        assert_eq!(s.procs.count(), 0, "its process was killed");
        {
            let mut docs = s.docs.lock().unwrap();
            // Still open by the other client; unsaved edits are kept.
            assert_eq!(docs.get(a).unwrap().clients, [other.id].into());
            assert!(docs.get(b).unwrap().clients.is_empty());
        }
        let e = orch
            .ask(&c, "doc.open", &json!({"path": "a.txt"}))
            .unwrap_err();
        assert_eq!(code_of(&e), Code::UnknownClient, "{e}");

        orch.drop_client(other.id);
        let mut docs = s.docs.lock().unwrap();
        assert!(docs.get(a).is_err(), "closed by every client: dropped");
        assert!(docs.get(b).is_ok());
    }

    #[test]
    fn a_language_server_is_stopped_until_restarted() {
        let (_dir, orch, s) = app(true);
        let (c, mut rx) = client(&orch);
        let status = orch
            .ask(&c, "lsp.stop", &json!({"language": "python"}))
            .unwrap();
        assert_eq!(status["python"], json!({"kind": "stopped"}));
        let ev = event(&mut rx, "lsp.status", Duration::from_secs(1)).unwrap();
        assert_eq!(ev["status"]["python"], json!({"kind": "stopped"}));
        // Stopped: no file of the language starts it, and requests about
        // the workspace find none.
        assert!(s.lsp.server("python").is_none());
        let e = orch
            .ask(&c,
                "lsp.call",
                &json!({"language": "python", "method": "workspace/symbol", "params": {"query": "x"}}),
            )
            .unwrap_err();
        assert_eq!(code_of(&e), Code::NoLanguageServer);
        // A language with no server on the host cannot be restarted.
        let e = orch
            .ask(&c, "lsp.restart", &json!({"language": "cobol"}))
            .unwrap_err();
        assert_eq!(code_of(&e), Code::NoLanguageServer);
        let e = orch
            .ask(&c, "lsp.call", &json!({"method": "workspace/symbol"}))
            .unwrap_err();
        assert_eq!(code_of(&e), Code::BadRequest, "a document or a language");
    }

    #[test]
    fn an_untitled_document_is_kept_while_unsaved_and_saved_as_a_file() {
        let (dir, orch, _s) = app(true);
        let root = dir.path().canonical().unwrap();
        let (c, rx) = client(&orch);
        let new = |c: &C| orch.ask(c, "doc.new", &json!({})).unwrap();
        let a = new(&c);
        assert_eq!(
            (a["path"].clone(), a["untitled"].clone()),
            (Value::Null, json!(1))
        );
        let b = new(&c);
        assert_eq!(b["untitled"], 2, "the smallest number not taken");
        let (a, b) = (a["doc"].as_u64().unwrap(), b["doc"].as_u64().unwrap());
        let e = orch.ask(&c, "doc.save", &json!({"doc": a})).unwrap_err();
        assert_eq!(code_of(&e), Code::BadRequest, "no file to save to");

        // Closed empty, it goes; its number is free again.
        orch.ask(&c, "doc.close", &json!({"doc": b})).unwrap();
        assert_eq!(new(&c)["untitled"], 2);

        // With text, it outlives its client, and the next one joins it.
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["hello\n"]}]}),
        )
        .unwrap();
        orch.drop_client(c.id);
        drop(rx);
        let (c, mut rx) = client(&orch);
        let info = orch.ask(&c, "doc.open", &json!({"untitled": 1})).unwrap();
        assert_eq!(
            (info["doc"].as_u64(), info["modified"].clone()),
            (Some(a), json!(true))
        );
        let e = orch
            .ask(&c, "doc.open", &json!({"untitled": 9}))
            .unwrap_err();
        assert_eq!(code_of(&e), Code::NotFound);

        // Saved as a file: bound to it, its language detected; a file that
        // is there is overwritten only when asked.
        std::fs::write(root.join("taken.py"), "x\n").unwrap();
        let e = orch
            .ask(&c, "doc.save_as", &json!({"doc": a, "path": "taken.py"}))
            .unwrap_err();
        assert_eq!(code_of(&e), Code::Exists);
        let info = orch
            .ask(&c, "doc.save_as", &json!({"doc": a, "path": "sub/n.py"}))
            .unwrap();
        assert_eq!(info["path"], json!(root.join("sub").join("n.py")));
        assert_eq!(
            (
                info["untitled"].clone(),
                info["language"].clone(),
                info["modified"].clone()
            ),
            (Value::Null, json!("python"), json!(false))
        );
        assert_eq!(
            std::fs::read_to_string(root.join("sub/n.py")).unwrap(),
            "hello\n"
        );
        let ev = event(&mut rx, "doc.renamed", Duration::from_secs(1)).unwrap();
        assert_eq!(ev["from"], Value::Null);
        let again = orch
            .ask(&c, "doc.open", &json!({"path": "sub/n.py"}))
            .unwrap();
        assert_eq!(again["doc"], a, "found by its file now");

        // A file's document saved as another: it moves there, the old file
        // stays as it was last saved.
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 1, "ops": [{"t": "ins", "pos": 0, "text": ["# "]}]}),
        )
        .unwrap();
        orch.ask(
            &c,
            "doc.save_as",
            &json!({"doc": a, "path": "taken.py", "overwrite": true}),
        )
        .unwrap();
        let ev = event(&mut rx, "doc.renamed", Duration::from_secs(1)).unwrap();
        assert_eq!(ev["from"], json!(root.join("sub").join("n.py")));
        assert_eq!(
            std::fs::read_to_string(root.join("taken.py")).unwrap(),
            "# hello\n"
        );
        assert_eq!(
            std::fs::read_to_string(root.join("sub/n.py")).unwrap(),
            "hello\n"
        );
        let other = orch
            .ask(&c, "doc.open", &json!({"path": "sub/n.py"}))
            .unwrap()["doc"]
            .as_u64()
            .unwrap();
        let e = orch
            .ask(
                &c,
                "doc.save_as",
                &json!({"doc": other, "path": "taken.py", "overwrite": true}),
            )
            .unwrap_err();
        assert_eq!(code_of(&e), Code::Exists, "open as another document");
    }

    #[test]
    fn open_documents_follow_a_rename_and_survive_a_delete() {
        let (dir, orch, _s) = app(true);
        let root = dir.path().canonical().unwrap();
        std::fs::create_dir(root.join("src")).unwrap();
        std::fs::write(root.join("src/a.txt"), "a\n").unwrap();
        let (c, mut rx) = client(&orch);
        let a = orch
            .ask(&c, "doc.open", &json!({"path": "src/a.txt"}))
            .unwrap()["doc"]
            .as_u64()
            .unwrap();
        let edit = |doc: u64, base: u64| {
            orch.ask(
                &c,
                "doc.edit",
                &json!({"doc": doc, "base": base, "ops": [{"t": "ins", "pos": 0, "text": ["x"]}]}),
            )
            .unwrap();
        };
        edit(a, 0);

        // A file: the document follows, with the language of its new name.
        orch.ask(
            &c,
            "fs.rename",
            &json!({"from": "src/a.txt", "to": "src/b.py"}),
        )
        .unwrap();
        let ev = event(&mut rx, "doc.renamed", Duration::from_secs(1)).unwrap();
        assert_eq!(ev["doc"], a);
        assert_eq!(ev["from"], json!(root.join("src").join("a.txt")));
        assert_eq!(ev["info"]["path"], json!(root.join("src").join("b.py")));
        assert_eq!(ev["info"]["language"], "python");
        orch.ask(&c, "doc.save", &json!({"doc": a})).unwrap();
        assert_eq!(
            std::fs::read_to_string(root.join("src/b.py")).unwrap(),
            "xa\n"
        );
        assert!(!root.join("src/a.txt").exists(), "the old name stays gone");

        // A folder holding it: the same.
        orch.ask(&c, "fs.rename", &json!({"from": "src", "to": "lib"}))
            .unwrap();
        let ev = event(&mut rx, "doc.renamed", Duration::from_secs(1)).unwrap();
        assert_eq!(ev["info"]["path"], json!(root.join("lib").join("b.py")));
        let again = orch
            .ask(&c, "doc.open", &json!({"path": "lib/b.py"}))
            .unwrap();
        assert_eq!(again["doc"], a, "found under its new path");

        // Never onto a name an unsaved document holds.
        let n = orch
            .ask(&c, "doc.open", &json!({"path": "new.txt"}))
            .unwrap()["doc"]
            .as_u64()
            .unwrap();
        edit(n, 0);
        let e = orch
            .ask(
                &c,
                "fs.rename",
                &json!({"from": "lib/b.py", "to": "new.txt"}),
            )
            .unwrap_err();
        assert_eq!(code_of(&e), Code::Exists);

        // Deleted: the document keeps its text, unsaved; saving writes the
        // file again.
        orch.ask(&c, "fs.delete", &json!({"path": "lib"})).unwrap();
        let ev = event(&mut rx, "doc.deleted", Duration::from_secs(1)).unwrap();
        assert_eq!(
            (ev["doc"].clone(), ev["info"]["modified"].clone()),
            (json!(a), json!(true))
        );
        assert!(!root.join("lib").exists());
        orch.ask(&c, "doc.save", &json!({"doc": a})).unwrap();
        assert_eq!(
            std::fs::read_to_string(root.join("lib/b.py")).unwrap(),
            "xa\n"
        );
    }

    #[test]
    fn open_documents_follow_their_files_on_disk() {
        let (dir, orch, s) = app(true);
        let p = dir.path().join("a.txt");
        std::fs::write(&p, "one\ntwo\nthree\n").unwrap();
        let (c, mut rx) = client(&orch);
        // This test looks at the disk itself (`check_disk`), as an editor
        // paces it: the server's own follower stands aside. Left running,
        // it could look while a write below is half done and send the
        // first half as edits of its own, ahead of the test's look. With
        // it aside, every event comes from a `check_disk` here, which has
        // sent it by the time it returns: what a look sent is already
        // queued, and nothing more is coming.
        orch.ask(&c, "disk.pace", &json!({})).unwrap();
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.txt"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        let text = |s: &Workspace| s.docs.lock().unwrap().get(a).unwrap().full_text().unwrap();

        // The editor's own save is not a change on disk.
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["zero\n"]}]}),
        )
        .unwrap();
        orch.ask(&c, "doc.save", &json!({"doc": a})).unwrap();
        while rx.try_recv().is_ok() {}
        s.check_disk();
        assert!(rx.try_recv().is_err(), "nothing to follow after a save");

        // Unmodified: the change arrives as edits from the server.
        std::fs::write(&p, "zero\none\n2\nthree\nfour\n").unwrap();
        s.check_disk();
        let ev = queued(&mut rx, "doc.ops").expect("doc.ops");
        assert_eq!(
            (ev["client"].clone(), ev["modified"].clone()),
            (json!(0), json!(false))
        );
        assert_eq!(text(&s), "zero\none\n2\nthree\nfour\n");
        s.check_disk();
        assert!(queued(&mut rx, "doc.ops").is_none(), "followed once");

        // Unsaved edits: reported once; a reload takes the disk's text.
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 2, "ops": [{"t": "ins", "pos": 0, "text": ["mine "]}]}),
        )
        .unwrap();
        std::fs::write(&p, "theirs\n").unwrap();
        s.check_disk();
        assert!(queued(&mut rx, "doc.changed_on_disk").is_some());
        s.check_disk();
        assert!(
            queued(&mut rx, "doc.changed_on_disk").is_none(),
            "reported once"
        );
        assert_eq!(text(&s), "mine zero\none\n2\nthree\nfour\n");
        let info = orch.ask(&c, "doc.reload", &json!({"doc": a})).unwrap();
        assert_eq!(info["modified"], false);
        assert_eq!(text(&s), "theirs\n");

        // Deleted outside: kept, unsaved.
        std::fs::remove_file(&p).unwrap();
        s.check_disk();
        let ev = queued(&mut rx, "doc.deleted").expect("doc.deleted");
        assert_eq!(ev["info"]["modified"], true);
    }

    #[test]
    fn a_client_paces_the_look_at_disk_until_it_goes() {
        let (dir, orch, s) = app(false);
        let p = dir.path().join("a.txt");
        std::fs::write(&p, "one\n").unwrap();
        let (c, mut rx) = client(&orch);
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.txt"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        orch.ask(&c, "disk.pace", &json!({})).unwrap();
        assert!(s.disk_pacers.lock().unwrap().contains(&c.id));

        // Its `disk.check` is the look.
        std::fs::write(&p, "two\n").unwrap();
        orch.ask(&c, "disk.check", &json!({})).unwrap();
        let ev = event(&mut rx, "doc.ops", Duration::from_secs(1)).expect("doc.ops");
        assert_eq!(ev["doc"], json!(a));

        // Its recovery writes are asked for the same way; and both clocks
        // are the server's own again once it goes.
        orch.ask(&c, "recovery.write", &json!({})).unwrap();
        assert!(s.recovery_pacers.lock().unwrap().contains_key(&c.id));
        orch.drop_client(c.id);
        assert!(s.disk_pacers.lock().unwrap().is_empty());
        assert!(s.recovery_pacers.lock().unwrap().is_empty());
    }

    #[test]
    fn a_documents_unsaved_changes_are_read_as_chunks_of_its_file() {
        let (dir, orch, _s) = app(false);
        let original = "a\nb\nc\n";
        std::fs::write(dir.path().join("a.txt"), original).unwrap();
        let (c, _rx) = client(&orch);
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.txt"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        let changes = || -> msg::Changes {
            serde_json::from_value(orch.ask(&c, "doc.changes", &json!({ "doc": a })).unwrap())
                .unwrap()
        };
        assert!(changes().chunks.is_empty(), "nothing changed yet");
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 0, "ops": [{"t": "ins", "pos": 2, "text": ["new\n"]}]}),
        )
        .unwrap();
        let got = changes();
        assert_eq!(got.version, 1);
        // Replayed over the file, they are the document's text.
        let mut text = String::new();
        let mut at = 0;
        for ch in &got.chunks {
            text.push_str(&original[at..ch.offset]);
            text.push_str(&ch.content.to_str_lossy());
            at = ch.offset + ch.original_len;
        }
        text.push_str(&original[at..]);
        assert_eq!(text, "a\nnew\nb\nc\n");

        // A sudo save's bookkeeping is the server's too.
        let path = dir.path().join("a.txt").to_string_lossy().into_owned();
        let begun = orch
            .ask(
                &c,
                "doc.begin_external_save",
                &json!({"doc": a, "path": path, "size": 10}),
            )
            .unwrap();
        orch.ask(
            &c,
            "doc.abandon_external_save",
            &json!({"doc": a, "journaled": begun["journaled"]}),
        )
        .unwrap();
        let e = orch
            .ask(&c, "doc.changes", &json!({"doc": 99}))
            .unwrap_err();
        assert_eq!(code_of(&e), Code::NotFound, "{e}");
    }

    #[cfg(unix)]
    #[test]
    fn a_terminal_runs_a_command_in_a_folder_with_its_environment() {
        let (dir, orch, _s) = app(true);
        std::fs::create_dir(dir.path().join("sub")).unwrap();
        let (c, mut rx) = client(&orch);
        let t = orch
            .ask(&c,
                "term.open",
                &json!({
                    "argv": ["sh", "-c", "echo \"in-$(basename \"$PWD\") $GREETING ${HOME:-unset}\"; sleep 30"],
                    "cwd": "sub",
                    "env": [["GREETING", "hello"]],
                    "env_remove": ["HOME"],
                }),
            )
            .unwrap()["term"]
            .clone();
        let mut out = Vec::new();
        let end = Instant::now() + Duration::from_secs(10);
        while !String::from_utf8_lossy(&out).contains("unset") && Instant::now() < end {
            if let Some(ev) = event(&mut rx, "term.data", Duration::from_millis(100)) {
                assert_eq!(ev["term"], t);
                out.extend(
                    base64::engine::general_purpose::STANDARD
                        .decode(ev["data"].as_str().unwrap())
                        .unwrap(),
                );
            }
        }
        let out = String::from_utf8_lossy(&out);
        assert!(out.contains("in-sub hello unset"), "{out:?}");

        // Its processes, for a client in this process to look at.
        let p: msg::TermProcesses = serde_json::from_value(
            orch.ask(&c, "term.processes", &json!({ "term": t }))
                .unwrap(),
        )
        .unwrap();
        assert_eq!(p.process, std::process::id());
        assert!(p.pid.is_some());
        orch.ask(&c, "term.close", &json!({ "term": t })).unwrap();
    }

    /// The fake language server (web-client/testdata/fake-lsp.py), with `caps` over
    /// its capabilities.
    fn fake_lsp(caps: Value) -> Vec<String> {
        vec![
            "python3".into(),
            concat!(
                env!("CARGO_MANIFEST_DIR"),
                "/web-client/testdata/fake-lsp.py"
            )
            .into(),
            caps.to_string(),
        ]
    }

    /// Ask the fake python server to run `command` with `arguments`.
    fn fake_command(orch: &Orchestrator, c: &C, command: &str, arguments: Value) -> Value {
        orch.ask(
            c,
            "lsp.call",
            &json!({"language": "python", "method": "workspace/executeCommand",
                    "params": {"command": command, "arguments": arguments}}),
        )
        .unwrap()
    }

    /// A text edit inserting `text` at the start of a file.
    fn insert_at_start(text: &str) -> Value {
        json!({"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}}, "newText": text})
    }

    #[test]
    fn what_a_language_server_offers_reaches_every_client() {
        let (_dir, orch, s) = app(true);
        let (c, mut rx) = client(&orch);
        // A page working in the workspace (its events reach the clients that
        // named it).
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        let caps = json!({"documentHighlightProvider": null});
        assert!(s.lsp.start("python", &fake_lsp(caps)).is_some());
        let ev = event(&mut rx, "lsp.status", Duration::from_secs(10)).unwrap();
        let offers = &ev["status"]["python"]["offers"];
        assert!(
            offers
                .as_array()
                .unwrap()
                .contains(&json!("completionItem/resolve")),
            "{offers}"
        );
        assert!(
            !offers
                .as_array()
                .unwrap()
                .contains(&json!("textDocument/documentHighlight")),
            "{offers}"
        );
        // A page opened later reads it in `hello`.
        let (later, _later_rx) = client(&orch);
        let hello = orch.ask(&later, "workspace.hello", &json!({})).unwrap();
        assert_eq!(&hello["servers"]["python"]["offers"], offers);
        // Registered later: offered from then on, until unregistered.
        let offered = |rx: &mut tokio::sync::mpsc::UnboundedReceiver<
            crate::workspace_server::host::hub::Message,
        >| {
            let ev = event(rx, "lsp.status", Duration::from_secs(5)).unwrap();
            ev["status"]["python"]["offers"]
                .as_array()
                .unwrap()
                .contains(&json!("textDocument/documentHighlight"))
        };
        let (c, mut rx) = client(&orch);
        let reg =
            json!({"registrations": [{"id": "h", "method": "textDocument/documentHighlight"}]});
        fake_command(
            &orch,
            &c,
            "fake.request",
            json!(["client/registerCapability", reg]),
        );
        assert!(offered(&mut rx));
        let unreg =
            json!({"unregisterations": [{"id": "h", "method": "textDocument/documentHighlight"}]});
        fake_command(
            &orch,
            &c,
            "fake.request",
            json!(["client/unregisterCapability", unreg]),
        );
        assert!(!offered(&mut rx));
    }

    /// #3970: a server that declares `textDocumentSync.change = 1` reads a
    /// change's `text` as the whole new document, so the ranges the edit log
    /// sequences cannot be sent to it — the whole text has to be. It was
    /// being sent neither: the client dropped the ranges as unsendable and
    /// nothing replaced them, leaving the server on the text `didOpen`
    /// carried for the rest of the session.
    #[test]
    fn a_full_sync_server_is_sent_the_whole_document_for_an_edit() {
        let (_dir, orch, s) = app(true);
        let root = s.ws.root.clone();
        std::fs::write(root.join("a.py"), "x = 1\n").unwrap();
        let uri = |f: &str| path_to_file_uri(&root.join(f)).unwrap();
        let caps = json!({"textDocumentSync": {"openClose": true, "change": 1, "save": true}});
        let (c, mut rx) = client(&orch);
        // A page working in the workspace, so its events reach this client.
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert!(s.lsp.start("python", &fake_lsp(caps)).is_some());
        // Its `initialize` answer has been read here once what it offers is
        // known, so the edits below are shaped against the sync kind it
        // declared rather than against the default assumed until then.
        let offers = event(&mut rx, "lsp.status", Duration::from_secs(10)).unwrap();
        assert!(
            !offers["status"]["python"]["offers"]
                .as_array()
                .is_none_or(Vec::is_empty),
            "{offers}"
        );
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap()["doc"]
            .as_u64()
            .unwrap();

        // Two edits, so a server left holding the text of the first would
        // be caught as well as one left holding the opened text. Both are
        // notifications on the one stream the request below travels, so the
        // server has applied them by the time it answers.
        for (base, text) in [(0u64, "# "), (1, "a\n")] {
            orch.ask(
                &c,
                "doc.edit",
                &json!({"doc": a, "base": base, "ops": [{"t": "ins", "pos": 0, "text": [text]}]}),
            )
            .unwrap();
        }
        let held = fake_command(&orch, &c, "fake.text", json!([uri("a.py")]));
        assert_eq!(
            held,
            json!("a\n# x = 1\n"),
            "the server's copy must be the document, not the text it was opened with"
        );
        assert_eq!(
            s.docs.lock().unwrap().get(a).unwrap().full_text().unwrap(),
            "a\n# x = 1\n"
        );
    }

    /// #3970: an edit made before a server's `initialize` answer has been
    /// read here is shaped for the kind it is assumed to take until then —
    /// ranges. A full-sync server's client drops those and records that its
    /// copy has diverged, and the next edit has to replace the whole text, or
    /// the server is left behind for as long as the session lasts. Nothing
    /// waits for the answer here: the edit the user typed is not held up for
    /// a server that may never answer at all.
    #[test]
    fn a_full_sync_server_left_behind_by_an_early_edit_catches_up() {
        let (_dir, orch, s) = app(true);
        let root = s.ws.root.clone();
        std::fs::write(root.join("a.py"), "x = 1\n").unwrap();
        let uri = |f: &str| path_to_file_uri(&root.join(f)).unwrap();
        let caps = json!({"textDocumentSync": {"openClose": true, "change": 1, "save": true}});
        let (c, _rx) = client(&orch);
        assert!(s.lsp.start("python", &fake_lsp(caps)).is_some());
        // Deliberately not waiting for what it offers: this is the edit that
        // goes out before its answer has been read.
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        let edit = |base: u64, text: &str| {
            orch.ask(
                &c,
                "doc.edit",
                &json!({"doc": a, "base": base, "ops": [{"t": "ins", "pos": 0, "text": [text]}]}),
            )
            .unwrap();
        };
        let held = || fake_command(&orch, &c, "fake.text", json!([uri("a.py")]));

        edit(0, "# ");
        // A request travels the same stream as the notifications, so its
        // answer means the server has worked through everything sent before
        // it — including the change its client may have had to drop.
        held();
        edit(1, "a\n");
        assert_eq!(
            held(),
            json!("a\n# x = 1\n"),
            "the server's copy must catch up with the document"
        );
    }

    /// #3038/#3970: the client's queue to a server is bounded, so a server
    /// that stops reading its stdin backs it up until a change cannot be
    /// queued. That change carries ranges, so losing it leaves the server's
    /// copy diverged from the document for the rest of its life — and while
    /// it is diverged the editor discards that server's diagnostics. The
    /// editor's own repair pass covers the servers it holds itself, so a
    /// document shared through a workspace server needs this one: without it
    /// the divergence waits for the next edit, and a user who stops typing
    /// after the burst waits for ever.
    ///
    /// The drop itself is the client's and is covered where that queue is
    /// filled for real (`e2e::lsp_dropped_change_desync`, and
    /// `async_handler`'s own tests); what is under test here is that the
    /// workspace server puts the divergence right on its own, with no
    /// further edit. So the state a drop leaves is set directly: the flag on
    /// the client's handle, and a server that has lost the document.
    #[test]
    fn a_diverged_document_is_sent_again_without_another_edit() {
        let (_dir, orch, s) = app(true);
        let root = s.ws.root.clone();
        std::fs::write(root.join("a.py"), "x = 1\n").unwrap();
        let uri = |f: &str| path_to_file_uri(&root.join(f)).unwrap();
        let (c, mut rx) = client(&orch);
        orch.ask(&c, "workspace.hello", &json!({})).unwrap();
        assert!(s.lsp.start("python", &fake_lsp(json!({}))).is_some());
        assert!(event(&mut rx, "lsp.status", Duration::from_secs(10)).is_some());
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["# "]}]}),
        )
        .unwrap();
        let want = json!("# x = 1\n");
        assert_eq!(
            fake_command(&orch, &c, "fake.text", json!([uri("a.py")])),
            want
        );

        // What a dropped change leaves: the server without the document, and
        // the client holding a note that its copy has to be replaced.
        fake_command(&orch, &c, "fake.forget", json!([uri("a.py")]));
        assert_eq!(
            fake_command(&orch, &c, "fake.text", json!([uri("a.py")])),
            Value::Null
        );
        assert!(s.lsp.mark_desynced("python", &uri("a.py").parse().unwrap()));

        // No further edit, and no save: the repair pass is the only thing
        // that can put this right.
        let deadline = Instant::now() + Duration::from_secs(20);
        loop {
            if fake_command(&orch, &c, "fake.text", json!([uri("a.py")])) == want {
                break;
            }
            assert!(
                Instant::now() < deadline,
                "the server's copy was never sent to it again"
            );
            std::thread::sleep(Duration::from_millis(50));
        }
    }

    #[test]
    fn language_servers_hear_of_the_files_the_workspace_changes() {
        let (_dir, orch, s) = app(true);
        let root = s.ws.root.clone();
        std::fs::write(root.join("a.py"), "x\n").unwrap();
        std::fs::create_dir(root.join("conf")).unwrap();
        assert!(s.lsp.start("python", &fake_lsp(json!({}))).is_some());
        let (c, _rx) = client(&orch);
        let uri = |f: &str| path_to_file_uri(&root.join(f)).unwrap();
        let watchers = json!({"watchers": [
            {"globPattern": "**/*.py"},
            {"globPattern": {"baseUri": uri("conf"), "pattern": "*.toml"}, "kind": 4},
        ]});
        let reg = json!({"registrations": [{"id": "w", "method": "workspace/didChangeWatchedFiles", "registerOptions": watchers}]});
        fake_command(
            &orch,
            &c,
            "fake.request",
            json!(["client/registerCapability", reg]),
        );
        let op = |op: &str, m: Value| orch.ask(&c, op, &m).unwrap();
        op("fs.write", json!({"path": "n.py", "text": "1\n"}));
        op("fs.write", json!({"path": "n.py", "text": "2\n"}));
        op("fs.write", json!({"path": "x.txt", "text": ""}));
        op("fs.write", json!({"path": "conf/a.toml", "text": ""}));
        op("fs.rename", json!({"from": "n.py", "to": "m.py"}));
        op("fs.delete", json!({"path": "conf/a.toml"}));
        let a = op("doc.open", json!({"path": "a.py"}))["doc"].clone();
        op(
            "doc.edit",
            json!({"doc": a, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["y"]}]}),
        );
        op("doc.save", json!({"doc": a}));
        let told = fake_command(
            &orch,
            &c,
            "fake.received",
            json!(["workspace/didChangeWatchedFiles"]),
        );
        let changes: Vec<(String, u64)> = told
            .as_array()
            .unwrap()
            .iter()
            .flat_map(|p| p["changes"].as_array().unwrap().clone())
            .map(|e| {
                (
                    e["uri"].as_str().unwrap().to_string(),
                    e["type"].as_u64().unwrap(),
                )
            })
            .collect();
        assert_eq!(
            changes,
            [
                (uri("n.py"), 1),
                (uri("n.py"), 2),
                (uri("n.py"), 3),
                (uri("m.py"), 1),
                (uri("conf/a.toml"), 3),
                (uri("a.py"), 2),
            ]
        );
    }

    #[test]
    fn diagnostics_are_pulled_from_a_server_that_is_asked_for_them() {
        let (dir, orch, s) = app(true);
        std::fs::write(dir.path().join("a.py"), "x = bad\n").unwrap();
        assert!(s.lsp.start("python", &fake_lsp(json!({}))).is_some());
        let (c, mut rx) = client(&orch);
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        // Waits for a report of `expected` (a report may come twice: asked
        // as the document opened and as the server said it offers pulls).
        let expect = |rx: &mut tokio::sync::mpsc::UnboundedReceiver<
            crate::workspace_server::host::hub::Message,
        >,
                      expected: &[&str]| {
            let end = Instant::now() + Duration::from_secs(10);
            let mut last = vec![];
            while Instant::now() < end {
                let Some(ev) = event(rx, "lsp.diagnostics", end - Instant::now()) else {
                    break;
                };
                assert_eq!(ev["doc"], a);
                last = ev["items"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .map(|i| i["message"].as_str().unwrap().to_string())
                    .collect::<Vec<_>>();
                if last == expected {
                    return;
                }
            }
            panic!("no report of {expected:?}; the last: {last:?}");
        };
        // Pulled once it is open (and the server has started).
        expect(&mut rx, &["bad on line 1"]);
        // Pulled again once an edit rests.
        orch.ask(
            &c,
            "doc.edit",
            &json!({"doc": a, "base": 0, "ops": [{"t": "ins", "pos": 0, "text": ["bad\n"]}]}),
        )
        .unwrap();
        expect(&mut rx, &["bad on line 1", "bad on line 2"]);
        // And when the server asks for it; its inlay hints are the
        // clients' to ask again.
        fake_command(
            &orch,
            &c,
            "fake.request",
            json!(["workspace/diagnostic/refresh"]),
        );
        expect(&mut rx, &["bad on line 1", "bad on line 2"]);
        fake_command(
            &orch,
            &c,
            "fake.request",
            json!(["workspace/inlayHint/refresh"]),
        );
        let ev = event(&mut rx, "lsp.refresh", Duration::from_secs(5)).unwrap();
        assert_eq!(
            (ev["language"].clone(), ev["what"].clone()),
            (json!("python"), json!("inlayHint"))
        );
    }

    /// Diagnostics of a file no one has open reach every client and stay
    /// with the workspace (`getAllDiagnostics`); an empty report drops it.
    #[test]
    fn every_files_diagnostics_are_kept_open_or_not() {
        let (dir, orch, s) = app(true);
        let root = dir.path().canonical().unwrap();
        std::fs::write(root.join("a.py"), "x = 1\n").unwrap();
        std::fs::write(root.join("b.py"), "y = 2\n").unwrap();
        let b = path_to_file_uri(&root.join("b.py")).unwrap();
        assert!(s.lsp.start("python", &fake_lsp(json!({}))).is_some());
        let (c, mut rx) = client(&orch);
        // Started with a document of its language.
        orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap();
        let item = json!({"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 1}},
                          "severity": 2, "message": "unused", "source": "fake"});
        let publish = |items: Value| {
            fake_command(
                &orch,
                &c,
                "fake.notify",
                json!(["textDocument/publishDiagnostics", {"uri": b, "diagnostics": items}]),
            )
        };
        publish(json!([item]));
        let ev = event(&mut rx, "lsp.published", Duration::from_secs(10)).unwrap();
        assert_eq!(
            (ev["uri"].clone(), ev["items"].clone()),
            (json!(b), json!([item]))
        );
        assert_eq!(s.hello()["published"], json!({ b.clone(): [item] }));
        publish(json!([]));
        let ev = event(&mut rx, "lsp.published", Duration::from_secs(10)).unwrap();
        assert_eq!(
            (ev["uri"].clone(), ev["items"].clone()),
            (json!(b), json!([]))
        );
        assert_eq!(s.hello()["published"], json!({}));
        // Pulled (`textDocument/diagnostic`) are kept as published are:
        // the fake server warns of each "bad".
        std::fs::write(root.join("c.py"), "x = bad\n").unwrap();
        let c_uri = path_to_file_uri(&root.join("c.py")).unwrap();
        orch.ask(&c, "doc.open", &json!({"path": "c.py"})).unwrap();
        let ev = event(&mut rx, "lsp.published", Duration::from_secs(10)).unwrap();
        let pulled = json!({"range": {"start": {"line": 0, "character": 4}, "end": {"line": 0, "character": 7}},
                            "severity": 2, "message": "bad on line 1", "source": "fake"});
        assert_eq!(
            (ev["uri"].clone(), ev["items"].clone()),
            (json!(c_uri), json!([pulled]))
        );
        assert_eq!(s.hello()["published"], json!({ c_uri: [pulled] }));
    }

    #[test]
    fn a_language_server_edits_open_and_unopened_files() {
        let (dir, orch, s) = app(true);
        let root = dir.path().canonical().unwrap();
        for (f, t) in [("a.py", "x = 1\n"), ("b.py", "y = 2\n"), ("c.py", "z\n")] {
            std::fs::write(root.join(f), t).unwrap();
        }
        let uri = |f: &str| path_to_file_uri(&root.join(f)).unwrap();
        assert!(s.lsp.start("python", &fake_lsp(json!({}))).is_some());
        let (c, mut rx) = client(&orch);
        let a = orch.ask(&c, "doc.open", &json!({"path": "a.py"})).unwrap()["doc"]
            .as_u64()
            .unwrap();
        let text = |id: u64| s.docs.lock().unwrap().get(id).unwrap().full_text().unwrap();
        let apply = |edit: Value| {
            fake_command(
                &orch,
                &c,
                "fake.apply",
                json!([{"label": "Header", "edit": edit}]),
            )
        };

        // An open document is edited through its log; a file not open is
        // opened for it, unsaved, and the language server is told of both.
        let r = apply(json!({"changes": {
            uri("a.py"): [insert_at_start("# a\n")],
            uri("b.py"): [insert_at_start("# b\n")],
        }}));
        assert_eq!(r, json!({"applied": true}));
        let ops = event(&mut rx, "doc.ops", Duration::from_secs(5)).unwrap();
        assert_eq!(
            (ops["doc"].clone(), ops["client"].clone()),
            (json!(a), json!(0))
        );
        let ev = event(&mut rx, "lsp.edited", Duration::from_secs(5)).unwrap();
        assert_eq!(
            (
                ev["label"].clone(),
                ev["changes"].clone(),
                ev["opened"].clone()
            ),
            (json!("Header"), json!(2), json!([root.join("b.py")]))
        );
        assert_eq!(text(a), "# a\nx = 1\n");
        let b = s.docs.lock().unwrap().by_path(&root.join("b.py")).unwrap();
        {
            let mut docs = s.docs.lock().unwrap();
            let d = docs.get(b).unwrap();
            assert!(d.clients.is_empty() && d.buffer.is_modified());
        }
        assert_eq!(text(b), "# b\ny = 2\n");
        assert_eq!(
            fake_command(&orch, &c, "fake.text", json!([uri("b.py")])),
            json!("# b\ny = 2\n")
        );
        assert_eq!(
            fake_command(&orch, &c, "fake.text", json!([uri("a.py")])),
            json!("# a\nx = 1\n")
        );
        let joined = orch.ask(&c, "doc.open", &json!({"path": "b.py"})).unwrap();
        assert_eq!(
            (joined["doc"].as_u64(), joined["modified"].clone()),
            (Some(b), json!(true))
        );

        // Refused whole: nothing changes, and a file opened for it goes.
        let refused = |edit: Value, why: &str| {
            let r = apply(edit);
            assert_eq!(r["applied"], false, "{r}");
            assert!(r["failureReason"].as_str().unwrap().contains(why), "{r}");
        };
        refused(
            json!({"documentChanges": [
                {"textDocument": {"uri": uri("c.py"), "version": null}, "edits": [insert_at_start("# c\n")]},
                {"textDocument": {"uri": uri("a.py"), "version": 99}, "edits": [insert_at_start("# stale\n")]},
            ]}),
            "changed since",
        );
        let overlap = json!({"range": {"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 3}}, "newText": "q"});
        refused(
            json!({"changes": {uri("a.py"): [overlap.clone(), overlap]}}),
            "overlap",
        );
        refused(
            json!({"documentChanges": [{"kind": "delete", "uri": uri("a.py")}]}),
            "delete",
        );
        assert_eq!(text(a), "# a\nx = 1\n");
        assert!(s.docs.lock().unwrap().by_path(&root.join("c.py")).is_none());
        // A versioned edit of the version the server was sent is made.
        let v = s.docs.lock().unwrap().get(a).unwrap().version;
        let r = apply(json!({"documentChanges": [
            {"textDocument": {"uri": uri("a.py"), "version": v}, "edits": [insert_at_start("#")]},
        ]}));
        assert_eq!(r, json!({"applied": true}));
        assert_eq!(text(a), "## a\nx = 1\n");

        // The files it creates and renames are the workspace's file
        // operations, made in order with the edits between them, never over
        // a file (`ignoreIfExists`: skipped).
        let r = apply(json!({"documentChanges": [
            {"kind": "create", "uri": uri("new.py")},
            {"textDocument": {"uri": uri("new.py"), "version": null}, "edits": [insert_at_start("n = 1\n")]},
            {"kind": "rename", "oldUri": uri("c.py"), "newUri": uri("pkg/c.py")},
            {"kind": "create", "uri": uri("a.py"), "options": {"ignoreIfExists": true}},
        ]}));
        assert_eq!(r, json!({"applied": true}));
        let n = s
            .docs
            .lock()
            .unwrap()
            .by_path(&root.join("new.py"))
            .unwrap();
        assert_eq!(text(n), "n = 1\n");
        assert!(root.join("pkg/c.py").exists() && !root.join("c.py").exists());
        assert_eq!(text(a), "## a\nx = 1\n");
        refused(
            json!({"documentChanges": [{"kind": "create", "uri": uri("b.py")}]}),
            "exists",
        );
        assert_eq!(
            std::fs::read_to_string(root.join("b.py")).unwrap(),
            "y = 2\n"
        );
    }

    #[test]
    fn a_large_file_is_indexed_in_the_background() {
        let dir = tempfile::tempdir().unwrap();
        let p = dir.path().join("big.txt");
        // Fixed-width lines: line i starts at byte 14 * i.
        let n = docs::LARGE_FILE_THRESHOLD / 14 + 50_000;
        let text: String = (0..n).map(|i| format!("line {i:08}\n")).collect();
        std::fs::write(&p, &text).unwrap();
        let docs = Mutex::new(Docs::default());
        let fs: root::Fs = Arc::new(StdFileSystem);
        let (id, _) = docs.lock().unwrap().open(1, &p, fs).unwrap();
        {
            let mut g = docs.lock().unwrap();
            let d = g.get(id).unwrap();
            assert_eq!(d.buffer.line_count(), None);
            // An edit before the index is built: two more lines, mid-file.
            d.edit(
                0,
                vec![ot::Prim::Ins {
                    pos: 14 * 500_000,
                    text: "x\ny\n".into(),
                }],
                false,
            )
            .unwrap();
        }
        build_line_index(
            &docs,
            &Room::new(Arc::default(), &fresh_core::WindowId::from_string("ws-1")),
            id,
        );
        let mut g = docs.lock().unwrap();
        let d = g.get(id).unwrap();
        assert_eq!(d.buffer.line_count(), Some(n + 3));
        let w = d.window(14 * 100 + 3, 0, 1, usize::MAX).unwrap();
        assert_eq!(
            (w.first_line, w.bytes()),
            (Some(100), b"line 00000100\n".to_vec())
        );
        let w = d.window(14 * 700_000 + 4, 0, 1, usize::MAX).unwrap();
        assert_eq!(
            (w.first_line, w.bytes()),
            (Some(700_002), b"line 00700000\n".to_vec())
        );
        assert_eq!(d.info().lines, Some(n + 3));
    }
}
