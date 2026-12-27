//! Hosts ("authorities"): where a workspace's files live and its processes
//! run — this machine, another one over SSH, or a container.
//!
//! A host is the editor's own [`EditorAuthority`], reached the way the editor
//! reaches it — `connect_ssh_authority` for SSH (with its liveness check and
//! reconnect), a container payload's `docker exec` spawners, the remote agent
//! run locally — and held with whatever keeps it alive in the editor's
//! [`Connection`]. Everything the server does on a host goes through it: its
//! filesystem, its one-shot spawner (a client's `proc.run`, git, the probe
//! that finds language servers), its long-running spawner (language
//! servers), and its terminal wrapper (a terminal's shell, or an agent's
//! command in it). Processes are stopped as the editor stops them: the
//! process it started (locally, or through the remote agent) is killed, and a
//! language server or terminal reached through `ssh`/`docker exec` ends with
//! its local client (end of input; a hang-up through the PTY).

use crate::services::authority::{
    connect_kube_authority, connect_ssh_authority, Authority as EditorAuthority, AuthorityPayload,
    CommandWrap, Connection, FilesystemSpec, Machine, RemoteAgentSpec, RemoteTransportSpec,
    SessionAuthoritySpec, SpawnerSpec, TerminalWrapper, TerminalWrapperSpec,
};
use crate::services::env_provider::EnvProvider;
use crate::services::remote::{
    build_ssh_agent_terminal_args, build_ssh_terminal_args, ConnectionParams, SpawnResult,
    StdioChild, SSH_EXEC_LOGIN_SHELL,
};
use crate::services::runtime::LiveRuntime;
use crate::services::workspace_trust::{TrustLevel, WorkspaceTrust};
use crate::workspace_server::host::root::Fs;
use std::path::Path;
use std::sync::{Arc, OnceLock};

/// The runtime the editor's spawners run on, for the whole server.
pub fn runtime() -> &'static LiveRuntime {
    static RT: OnceLock<LiveRuntime> = OnceLock::new();
    RT.get_or_init(|| {
        LiveRuntime::multi_thread("workspace-host", 2).expect("cannot start the host runtime")
    })
}

/// A host: the editor's authority for it, and its name for the user.
pub struct Authority {
    name: String,
    conn: Connection,
}

impl Authority {
    /// An editor window's backend, already reached, as a host: named
    /// `name`, kept alive by `keepalive`.
    pub fn adopted(
        name: String,
        authority: EditorAuthority,
        keepalive: Option<Box<dyn std::any::Any + Send>>,
    ) -> Arc<Self> {
        Arc::new(Self::new(name, authority, keepalive))
    }

    /// `authority`, named `name`, kept alive by `keepalive` (its connection,
    /// runtime and reconnect task, for a remote one).
    fn new(
        name: String,
        authority: EditorAuthority,
        keepalive: Option<Box<dyn std::any::Any + Send>>,
    ) -> Self {
        Authority {
            name,
            conn: Connection {
                authority,
                keepalive: std::sync::Mutex::new(keepalive),
            },
        }
    }

    /// This machine.
    pub fn local() -> Self {
        Self::local_with(&HostEnv::default())
    }

    /// This machine, its programs run with `with`'s trust and environment.
    pub fn local_with(with: &HostEnv) -> Self {
        let mut authority = EditorAuthority::local(with.trust.clone(), with.env.clone());
        if let Some(fs) = &with.filesystem {
            authority.filesystem = fs.clone();
        }
        Self::new("local".into(), authority, None)
    }

    /// The editor's authority this host is.
    pub fn editor(&self) -> &EditorAuthority {
        &self.conn.authority
    }

    /// Whether this is the same host as `other`.
    pub fn is(&self, other: &Authority) -> bool {
        self.editor().is_same_host(other.editor())
    }

    /// A short name for the host, shown to the user.
    pub fn name(&self) -> String {
        self.name.clone()
    }

    /// The host's filesystem.
    pub fn fs(&self) -> Fs {
        self.conn.authority.filesystem.clone()
    }

    /// Run `program` with `args` in `cwd` on the host to its end.
    pub fn run(&self, program: &str, args: &[String], cwd: &Path) -> anyhow::Result<SpawnResult> {
        let spawner = self.conn.authority.programs().process_spawner.clone();
        Ok(runtime().block_on(spawner.spawn(
            program.to_string(),
            args.to_vec(),
            Some(cwd.to_string_lossy().into_owned()),
        ))?)
    }

    /// Start `program` with `args` in `cwd` on the host, its stdio piped: a
    /// language server.
    pub fn spawn_stdio(
        &self,
        program: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: &Path,
    ) -> anyhow::Result<StdioChild> {
        let spawner = self.conn.authority.programs().long_running_spawner.clone();
        Ok(runtime().block_on(spawner.spawn_stdio(program, args, env, Some(cwd), None))?)
    }

    /// The user's shell in `cwd` on the host, to be started on a PTY:
    /// interactive, or running `command` (a shell command line) and ending
    /// with it. The editor's terminal wrapper; over SSH, rooted at `cwd`
    /// (one connection serves every folder on the host). With it, where its
    /// shell runs: a client the builder starts (`docker exec`, `ssh`)
    /// reaches a place the authority's label names.
    pub fn terminal(
        &self,
        cwd: &Path,
        command: Option<&str>,
    ) -> (
        portable_pty::CommandBuilder,
        crate::services::terminal::ShellPlace,
    ) {
        let a = &self.conn.authority;
        let argv: Vec<String> = command
            .map(|c| vec!["sh".into(), "-c".into(), c.into()])
            .unwrap_or_default();
        let w = match &a.programs().command_wrap {
            CommandWrap::Ssh { params, .. } => {
                let dir = cwd.to_string_lossy();
                TerminalWrapper {
                    command: "ssh".into(),
                    args: if argv.is_empty() {
                        build_ssh_terminal_args(params, Some(&dir))
                    } else {
                        build_ssh_agent_terminal_args(params, Some(&dir), &argv)
                    },
                    manages_cwd: true,
                    pty: None,
                }
            }
            // No command: the authority's own shell.
            _ => a.terminal_command(&argv),
        };
        let place =
            crate::services::terminal::ShellPlace::of(w.manages_cwd, &w.command, &a.place_name());
        let mut b = portable_pty::CommandBuilder::new(&w.command);
        b.args(&w.args);
        if !w.manages_cwd {
            b.cwd(cwd);
        }
        b.env("TERM", "xterm-256color");
        b.env("COLORTERM", "truecolor");
        (b, place)
    }
}

/// The trust and environment a host's programs run with: its authority's
/// spawners gate on the trust and take the environment.
///
/// A server of its own trusts everything here (it gates every process on
/// its workspace's own trust, `Workspace::trusted`, before it asks) and runs
/// programs in the host's own environment. An editor hosting the server in
/// its process gives its own: the trust the user decided for the project,
/// and the environment recipe they activated.
#[derive(Clone)]
pub struct HostEnv {
    pub trust: Arc<WorkspaceTrust>,
    pub env: Arc<EnvProvider>,
    /// This machine's filesystem as the editor reaches it (none: the
    /// real one).
    pub filesystem: Option<Fs>,
    /// The editor's directories, from which each workspace here gets its
    /// own trust and environment ([`HostEnv::for_root`]); none: every
    /// workspace runs under `trust` and `env` (a server of its own).
    pub dirs: Option<crate::config_io::DirectoryContext>,
}

impl Default for HostEnv {
    fn default() -> Self {
        HostEnv {
            trust: Arc::new(WorkspaceTrust::permissive()),
            env: Arc::new(EnvProvider::inactive()),
            filesystem: None,
            dirs: None,
        }
    }
}

impl HostEnv {
    /// This environment with a trust of its own at the same level, for one
    /// workspace (at `root`, when known): trusting or blocking it is not
    /// another workspace's.
    pub fn own_trust(&self, root: Option<&Path>) -> HostEnv {
        HostEnv {
            trust: Arc::new(WorkspaceTrust::new(
                root.map(Path::to_path_buf),
                self.trust.level(),
            )),
            ..self.clone()
        }
    }

    /// This environment with a trust of its own for the folder at `root`
    /// that nobody has decided about, kept in memory (a server without the
    /// editor's directories records no decision): Restricted, asking when
    /// something needs more, as every folder does. Blocked when this
    /// environment's own trust is.
    pub fn undecided(&self, root: &Path) -> HostEnv {
        let trust = WorkspaceTrust::new(Some(root.to_path_buf()), TrustLevel::Restricted);
        if self.trust.level() == TrustLevel::Blocked {
            trust.set_level(TrustLevel::Blocked);
        } else {
            trust.set_level_transient(TrustLevel::Restricted);
        }
        HostEnv {
            trust: Arc::new(trust),
            ..self.clone()
        }
    }

    /// This environment for reaching another machine: a trust of its own
    /// that nobody has decided about and no folder yet (Restricted, git
    /// refused, as on any remote folder), its folder found there and its
    /// decision read after (`Orchestrator::anchor_remote_trust`); and an
    /// environment of its own, inactive: this machine's activated recipe,
    /// or another workspace's, is never a remote folder's. Blocked when
    /// this environment's own trust is.
    pub fn undecided_anywhere(&self) -> HostEnv {
        let trust = WorkspaceTrust::new(None, TrustLevel::Restricted);
        trust.set_remote(true);
        if self.trust.level() == TrustLevel::Blocked {
            trust.set_level(TrustLevel::Blocked);
        } else {
            trust.set_level_transient(TrustLevel::Restricted);
        }
        HostEnv {
            trust: Arc::new(trust),
            env: Arc::new(EnvProvider::inactive()),
            ..self.clone()
        }
    }

    /// This environment with the trust the editor records for the folder at
    /// `root` in its data directory `data_dir` (that of the repository a
    /// worktree is of): for a server that knows only the editor's data
    /// directory, so a person's answer is the folder's, kept, and the
    /// editor's windows there read it too. Blocked when this environment's
    /// own trust is.
    pub fn recorded(&self, root: &Path, data_dir: &Path) -> HostEnv {
        let real: Fs = Arc::new(crate::model::filesystem::StdFileSystem);
        let fs = self.filesystem.clone().unwrap_or(real);
        let trust = WorkspaceTrust::for_session(
            root,
            crate::services::workspace_trust::TrustStore::for_project_dir(
                &crate::services::workspace_trust::trust_state_dir(data_dir, fs.as_ref(), root),
            ),
        );
        if self.trust.level() == TrustLevel::Blocked {
            trust.set_level_transient(TrustLevel::Blocked);
        }
        HostEnv {
            trust,
            ..self.clone()
        }
    }

    /// The host environment of the workspace at `root` on this machine: its
    /// own trust and environment, as an editor window there is born under
    /// ([`SessionScope::for_workspace`]), so trusting one project trusts
    /// that project alone.
    ///
    /// [`SessionScope::for_workspace`]: crate::services::authority::SessionScope::for_workspace
    /// Without the editor's directories, each workspace still gets a trust
    /// of its own ([`Self::own_trust`]).
    pub fn for_root(&self, root: &Path) -> HostEnv {
        let Some(dirs) = &self.dirs else {
            return self.undecided(root);
        };
        let real: Fs = Arc::new(crate::model::filesystem::StdFileSystem);
        let fs = self.filesystem.clone().unwrap_or(real);
        let scope =
            crate::services::authority::SessionScope::for_workspace(fs.as_ref(), dirs, root);
        HostEnv {
            trust: scope.trust,
            env: scope.env,
            filesystem: self.filesystem.clone(),
            dirs: self.dirs.clone(),
        }
    }
}

/// Which host a workspace is on, as the command line, `workspace.open` and
/// the dock name it. The registry keeps a host the editor's way
/// ([`SessionAuthoritySpec`], [`HostSpec::spec`]); this is how a person
/// names one, and how the dock shows one ([`HostSpec::of`]).
#[derive(
    Clone,
    Debug,
    PartialEq,
    Eq,
    serde::Serialize,
    serde::Deserialize,
    crate::workspace_server::protocol::TS,
)]
#[serde(tag = "kind", rename_all = "lowercase")]
pub enum HostSpec {
    /// This machine.
    Local,
    /// Another machine, `[user@]host[:port]`, through the editor's remote
    /// agent over `ssh`; with an identity file and further `ssh` options
    /// (`-J jump`, `-o Name=value`) when given.
    Ssh {
        target: String,
        #[serde(default)]
        identity: Option<String>,
        #[serde(default)]
        options: Vec<String>,
    },
    /// A running container: files here, processes through `docker exec`.
    Container { id: String },
    /// The remote agent on this machine, without `ssh`.
    Agent,
    /// A host an editor window reached another way (a Kubernetes pod, a
    /// plugin's container), as its window names it.
    Other { label: String },
}

impl HostSpec {
    /// The host as the user names it.
    pub fn label(&self) -> String {
        match self {
            HostSpec::Local => "local".into(),
            HostSpec::Ssh { target, .. } => format!("ssh {target}"),
            HostSpec::Container { id } => format!("container {id}"),
            HostSpec::Agent => "agent".into(),
            HostSpec::Other { label } => label.clone(),
        }
    }

    /// The host as the registry keeps it, for a workspace at `root` there:
    /// none for the agent on this machine, which lives only as long as the
    /// server that runs it.
    pub fn spec(&self, root: Option<&Path>) -> anyhow::Result<Option<SessionAuthoritySpec>> {
        let root = root.map(|r| r.to_string_lossy().into_owned());
        Ok(Some(match self {
            HostSpec::Local => SessionAuthoritySpec::Local,
            HostSpec::Ssh {
                target,
                identity,
                options,
            } => {
                let params = ConnectionParams::parse(target)
                    .ok_or_else(|| anyhow::anyhow!("bad ssh target {target}"))?;
                SessionAuthoritySpec::RemoteAgent(RemoteAgentSpec {
                    transport: RemoteTransportSpec::Ssh {
                        user: params.user,
                        host: params.host,
                        port: params.port,
                        identity_file: identity.clone(),
                        remote_path: None,
                        extra_args: options.clone(),
                    },
                    base_env: Vec::new(),
                    window: false,
                    label: None,
                    command: None,
                    adopt_window: None,
                })
            }
            HostSpec::Container { id } => SessionAuthoritySpec::Plugin(container(id, root)),
            HostSpec::Agent => return Ok(None),
            HostSpec::Other { label } => {
                anyhow::bail!("{label} is reached from an editor window")
            }
        }))
    }

    /// How the dock shows the host the registry keeps as `spec`.
    pub fn of(spec: &SessionAuthoritySpec) -> HostSpec {
        match spec {
            SessionAuthoritySpec::Local => HostSpec::Local,
            SessionAuthoritySpec::RemoteAgent(agent) => match &agent.transport {
                RemoteTransportSpec::Ssh {
                    user,
                    host,
                    port,
                    identity_file,
                    extra_args,
                    ..
                } => HostSpec::Ssh {
                    target: format!(
                        "{}{host}{}",
                        user.as_deref().map(|u| format!("{u}@")).unwrap_or_default(),
                        port.map(|p| format!(":{p}")).unwrap_or_default()
                    ),
                    identity: identity_file.clone(),
                    options: extra_args.clone(),
                },
                RemoteTransportSpec::KubectlExec { namespace, pod, .. } => HostSpec::Other {
                    label: format!("kube {namespace}/{pod}"),
                },
            },
            SessionAuthoritySpec::Plugin(payload) => match &payload.spawner {
                SpawnerSpec::DockerExec { container_id, .. } => HostSpec::Container {
                    id: container_id.clone(),
                },
                _ => HostSpec::Other {
                    label: payload.display_label.clone(),
                },
            },
        }
    }
}

/// The container `id`, its programs and terminals run at `root` in it
/// (`docker exec -w`): files here, processes through `docker exec`.
fn container(id: &str, root: Option<String>) -> AuthorityPayload {
    // The interactive shell: the user's login shell in the container, at
    // the workspace.
    let mut shell: Vec<String> = vec!["exec".into(), "-it".into()];
    if let Some(r) = &root {
        shell.extend(["-w".into(), r.clone()]);
    }
    shell.extend([
        id.to_string(),
        "sh".into(),
        "-c".into(),
        SSH_EXEC_LOGIN_SHELL.into(),
    ]);
    AuthorityPayload {
        filesystem: FilesystemSpec::Local,
        spawner: SpawnerSpec::DockerExec {
            container_id: id.to_string(),
            user: None,
            workspace: root,
            env: Vec::new(),
        },
        terminal_wrapper: TerminalWrapperSpec::Explicit {
            command: "docker".into(),
            args: shell,
            manages_cwd: true,
        },
        display_label: format!("container {id}"),
        place_name: None,
        path_translation: None,
    }
}

/// Reach the host `spec` names. `root` is the workspace's folder there, where a
/// container runs its programs and terminals (`docker exec -w`); a container
/// is not a connection, so it is reached again once the folder is known.
pub fn connect(
    spec: &HostSpec,
    root: Option<&Path>,
    with: &HostEnv,
) -> anyhow::Result<Arc<Authority>> {
    match spec.spec(root)? {
        Some(kept) => connect_spec(&kept, with),
        None => {
            // The remote agent's filesystem on a local authority: files
            // through the agent protocol, processes here.
            // The channel's tasks run on this runtime, kept with the host.
            let rt = LiveRuntime::multi_thread("workspace-agent", 1)?;
            let channel = rt.block_on(crate::services::remote::spawn_local_agent())?;
            let rfs = crate::services::remote::RemoteFileSystem::new(channel, "agent".into());
            rt.block_on(rfs.prime_sys_info())?;
            let mut authority = EditorAuthority::local(with.trust.clone(), with.env.clone());
            authority.machine = Machine::LocalAgent;
            authority.filesystem = Arc::new(rfs);
            Ok(Arc::new(Authority::new(
                "agent".into(),
                authority,
                Some(Box::new(rt)),
            )))
        }
    }
}

/// Reach the host the registry keeps as `spec`.
pub fn connect_spec(spec: &SessionAuthoritySpec, with: &HostEnv) -> anyhow::Result<Arc<Authority>> {
    let trust = || with.trust.clone();
    let env = || with.env.clone();
    use anyhow::anyhow;
    let host = match spec {
        SessionAuthoritySpec::Local => Authority::local_with(with),
        SessionAuthoritySpec::RemoteAgent(agent) => match &agent.transport {
            RemoteTransportSpec::Ssh {
                user,
                host,
                port,
                identity_file,
                remote_path,
                extra_args,
            } => {
                let params = ConnectionParams {
                    user: user.clone(),
                    host: host.clone(),
                    port: *port,
                    identity_file: identity_file.as_ref().map(std::path::PathBuf::from),
                    extra_args: extra_args.clone(),
                };
                let name = format!("ssh {params}");
                // The connection runs on a runtime of its own, in the keepalive.
                let (authority, keepalive) = runtime().block_on(connect_ssh_authority(
                    params,
                    remote_path.clone(),
                    trust(),
                    env(),
                    None,
                ))?;
                Authority::new(name, authority, Some(Box::new(keepalive)))
            }
            RemoteTransportSpec::KubectlExec { namespace, pod, .. } => {
                let name = format!("kube {namespace}/{pod}");
                let (target, base_env) = agent.clone().into_kube_target();
                let (authority, keepalive) = runtime().block_on(connect_kube_authority(
                    target,
                    base_env,
                    trust(),
                    env(),
                    None,
                ))?;
                Authority::new(name, authority, Some(Box::new(keepalive)))
            }
        },
        SessionAuthoritySpec::Plugin(payload) => {
            let name = payload.display_label.clone();
            let authority = EditorAuthority::from_plugin_payload(payload.clone(), trust(), env())
                .map_err(|e| anyhow!("{name}: {e:?}"))?;
            Authority::new(name, authority, None)
        }
    };
    Ok(Arc::new(host))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn argv(b: &portable_pty::CommandBuilder) -> Vec<String> {
        b.get_argv()
            .iter()
            .map(|a| a.to_string_lossy().into_owned())
            .collect()
    }

    /// Reaching another machine starts from nothing of this one's: its
    /// trust is undecided there (and git, unlookable from here, refused),
    /// and the environment this machine activated does not go with it.
    #[test]
    fn another_machine_gets_a_trust_and_an_environment_of_its_own() {
        let here = HostEnv::default();
        here.trust.set_level(TrustLevel::Trusted);
        here.env.set("export FROM_HERE=1".into(), None);
        let there = here.undecided_anywhere();
        assert!(!Arc::ptr_eq(&here.env, &there.env));
        assert!(
            !there.env.is_active(),
            "this machine's environment stays here"
        );
        assert_eq!(there.trust.level(), TrustLevel::Restricted);
        assert!(!there.trust.is_chosen());
        assert!(there.trust.is_remote());
        assert!(matches!(
            there.trust.decide("git", None),
            crate::services::workspace_trust::SpawnDecision::Deny(_)
        ));
    }

    #[test]
    fn a_container_runs_in_the_container_at_the_workspace() {
        let a = connect(
            &HostSpec::Container { id: "dev-1".into() },
            Some(Path::new("/w")),
            &HostEnv::default(),
        )
        .unwrap();
        let (shell, place) = a.terminal(Path::new("/w"), None);
        let shell = argv(&shell);
        assert_eq!(shell[0], "docker", "{shell:?}");
        // Its tab is named for the container, not for `docker`.
        assert_eq!(
            place.relay().map(|r| (r.place.as_str(), r.client.as_str())),
            Some(("container dev-1", "docker"))
        );
        assert!(shell.windows(2).any(|w| w == ["-w", "/w"]), "{shell:?}");
        let agent = argv(&a.terminal(Path::new("/w"), Some("claude --resume")).0);
        assert_eq!(
            agent[agent.len() - 4..],
            ["dev-1", "sh", "-c", "claude --resume"],
            "{agent:?}"
        );
    }

    #[test]
    fn a_local_program_runs_in_its_folder() {
        let dir = tempfile::tempdir().unwrap();
        let a = Authority::local();
        // A file it makes by a relative name lands in its folder (a shell
        // spells its folder its own way: MSYS's `/c/…` on Windows).
        let out = a
            .run(
                "sh",
                &[
                    "-c".into(),
                    "echo out; echo > here; echo err >&2; exit 3".into(),
                ],
                dir.path(),
            )
            .unwrap();
        assert!(dir.path().join("here").is_file());
        assert_eq!(out.stdout, "out\n");
        assert_eq!(out.stderr, "err\n");
        assert_eq!(out.exit_code, 3);
    }

    #[test]
    fn a_local_terminal_starts_in_the_workspace() {
        let a = Authority::local();
        let (b, place) = a.terminal(Path::new("/w"), Some("echo hi"));
        assert_eq!(argv(&b), ["sh", "-c", "echo hi"]);
        assert!(place.is_here());
        assert_eq!(
            b.get_cwd().map(|c| c.to_string_lossy().into_owned()),
            Some("/w".into())
        );
    }
}
