//! The editor as a client of a workspace server (`fresh --workspace-server
//! ADDR`).
//!
//! A workspace server (today `fresh-poc`) holds the workspaces of one
//! machine: their files, the unsaved text of open documents, processes,
//! terminals and language servers. Browsers attach to it as thick clients;
//! so does the editor, keeping everything it does — buffers, undo, layout,
//! plugins — and reaching the workspace only through the server, the way an
//! SSH session reaches its host only through the remote agent.
//!
//! The server is an [`Authority`], built from parts the editor already has:
//!
//! - **Files and one-shot processes**: the editor's own remote agent, which
//!   the server starts on the workspace's host and pipes to us
//!   (`agent.open`). The agent channel runs over that pipe, so
//!   [`RemoteFileSystem`] and [`RemoteProcessSpawner`] work unchanged.
//! - **Language servers**: [`ServerLongRunningSpawner`], each server a
//!   process the workspace server pipes to us (`proc.pipe`), so the
//!   editor's own LSP client talks to it as to a local child.
//!
//! What the server refuses because its workspace is restricted is retried
//! once the editor's own trust allows it: trusting here trusts the server's
//! workspace too.

use std::path::Path;
use std::process::ExitStatus;
use std::sync::Arc;

use anyhow::{anyhow, Context};
use fresh_workspace_protocol::client::{error_code, Client, Killer, Pipe};
use fresh_workspace_protocol::msg;
use tokio::io::AsyncBufReadExt;

use crate::services::authority::{Authority, CommandWrap, TerminalWrapper};
use crate::services::env_provider::EnvProvider;
use crate::services::remote::{
    shell_quote, AgentChannel, AgentResponse, ChildIn, ChildOut, ExternalChild, LongRunningSpawner,
    ProcessSpawner, RemoteFileSystem, RemoteProcessSpawner, SpawnError, StdioChild,
    DEFAULT_DATA_CHANNEL_CAPACITY,
};
use crate::services::runtime::LiveRuntime;
use crate::services::workspace_trust::{gate, TrustLevel, WorkspaceTrust};
use crate::types::ProcessLimits;

/// What keeps a workspace-server session alive: the client (its event
/// stream), the agent channel over its pipe, and the runtime their tasks run
/// on. Dropping it ends the session; the server then closes what this client
/// opened and stops its processes.
pub struct Keepalive {
    _client: Client,
    _channel: Arc<AgentChannel>,
    _runtime: LiveRuntime,
}

/// A process's exit status from its exit code; none (a signal ended it, or
/// the connection went) reads as killed.
fn status_of(code: Option<i32>) -> ExitStatus {
    #[cfg(unix)]
    {
        use std::os::unix::process::ExitStatusExt;
        match code {
            Some(c) => ExitStatus::from_raw((c & 0xff) << 8),
            None => ExitStatus::from_raw(9),
        }
    }
    #[cfg(windows)]
    {
        use std::os::windows::process::ExitStatusExt;
        ExitStatus::from_raw(code.unwrap_or(1) as u32)
    }
}

/// A process the workspace server runs and pipes to us.
struct PipeChild {
    exit: Option<tokio::sync::oneshot::Receiver<Option<i32>>>,
    status: Option<ExitStatus>,
    killer: Killer,
    runtime: LiveRuntime,
}

#[async_trait::async_trait]
impl ExternalChild for PipeChild {
    fn try_wait(&mut self) -> std::io::Result<Option<ExitStatus>> {
        if self.status.is_none() {
            if let Some(rx) = self.exit.as_mut() {
                match rx.try_recv() {
                    Ok(code) => self.status = Some(status_of(code)),
                    Err(tokio::sync::oneshot::error::TryRecvError::Closed) => {
                        self.status = Some(status_of(None))
                    }
                    Err(tokio::sync::oneshot::error::TryRecvError::Empty) => {}
                }
            }
        }
        Ok(self.status)
    }

    async fn wait(&mut self) -> std::io::Result<ExitStatus> {
        if let Some(s) = self.status {
            return Ok(s);
        }
        let code = match self.exit.take() {
            Some(rx) => rx.await.unwrap_or(None),
            None => None,
        };
        let s = status_of(code);
        self.status = Some(s);
        Ok(s)
    }

    async fn kill(&mut self) -> std::io::Result<()> {
        if self.try_wait()?.is_some() {
            return Ok(());
        }
        self.killer
            .kill()
            .await
            .map_err(|e| std::io::Error::other(e.to_string()))?;
        self.wait().await.map(|_| ())
    }

    fn start_kill(&mut self) {
        let killer = self.killer.clone();
        let _detached = self.runtime.spawn(async move {
            if let Err(e) = killer.kill().await {
                tracing::debug!("workspace server: could not stop a piped process: {e}");
            }
        });
    }
}

/// The parts of a pipe as a [`StdioChild`]. Its standard error is read and
/// dropped unless taken.
fn stdio_child(pipe: Pipe, runtime: &LiveRuntime) -> StdioChild {
    let killer = pipe.killer();
    let Pipe {
        stdin,
        stdout,
        stderr,
        exit,
        ..
    } = pipe;
    let child = PipeChild {
        exit: Some(exit),
        status: None,
        killer,
        runtime: runtime.clone(),
    };
    StdioChild::from_external(
        Box::new(child),
        Box::new(stdin) as ChildIn,
        Box::new(stdout) as ChildOut,
        Some(Box::new(stderr) as ChildOut),
    )
}

/// Language servers (and any long-lived stdio process) as processes the
/// workspace server pipes to us.
pub struct ServerLongRunningSpawner {
    client: Client,
    trust: Arc<WorkspaceTrust>,
    /// Asks whether a program is on the host: the agent's one-shot spawner.
    probe: Arc<dyn ProcessSpawner>,
    runtime: LiveRuntime,
}

#[async_trait::async_trait]
impl LongRunningSpawner for ServerLongRunningSpawner {
    async fn spawn_stdio(
        &self,
        command: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: Option<&Path>,
        _limits: Option<&ProcessLimits>,
    ) -> Result<StdioChild, SpawnError> {
        let cwd = cwd.map(|p| p.to_string_lossy().into_owned());
        gate(&self.trust, command, cwd.as_deref())?;
        let req = msg::ProcPipe {
            program: command.to_string(),
            args: args.to_vec(),
            cwd,
            env,
        };
        let pipe = match self.client.open_pipe(&req).await {
            // Our trust allowed it (`gate` above): the server's workspace
            // is trusted now too.
            Err(e) if error_code(&e) == Some("untrusted") => {
                self.client
                    .call(&msg::WorkspaceTrust {})
                    .await
                    .map_err(|e| SpawnError::Process(e.to_string()))?;
                self.client.open_pipe(&req).await
            }
            other => other,
        }
        .map_err(|e| SpawnError::Process(format!("{command}: {e}")))?;
        Ok(stdio_child(pipe, &self.runtime))
    }

    async fn command_exists(&self, command: &str) -> bool {
        let probe = format!("command -v {}", shell_quote(command));
        self.probe
            .spawn("sh".to_string(), vec!["-c".to_string(), probe], None)
            .await
            .is_ok_and(|r| r.exit_code == 0)
    }
}

/// Connect to the workspace server at `addr` (`host:port`), open the folder
/// `root` on its machine as a workspace, and assemble the [`Authority`]
/// that reaches it. Runs on (and keeps) a runtime of its own.
pub fn connect(
    addr: &str,
    root: &Path,
    trust: Arc<WorkspaceTrust>,
    env: Arc<EnvProvider>,
) -> anyhow::Result<(Authority, Keepalive)> {
    let runtime = LiveRuntime::multi_thread("workspace-server", 2)
        .context("cannot start the workspace server's runtime")?;
    let rt = runtime.clone();
    let (authority, client, channel) = runtime.block_on(async move {
        // Open the workspace, then say hello as a client viewing it.
        let (opener, _) = Client::connect(addr, None).await?;
        let opened = opener
            .call(&msg::WorkspaceOpen {
                root: root.to_string_lossy().into_owned(),
                trusted: trust.level() == TrustLevel::Trusted,
            })
            .await
            .with_context(|| format!("cannot open {} on the workspace server", root.display()))?;
        drop(opener);
        let (client, _) = Client::connect(addr, Some(opened.workspace.id)).await?;

        // The agent, over a pipe: its first line says it is ready.
        let pipe = client.open_pipe(&msg::AgentOpen {}).await?;
        let Pipe {
            stdin,
            stdout,
            mut stderr,
            ..
        } = pipe;
        let _drain = tokio::spawn(async move {
            let _ = tokio::io::copy(&mut stderr, &mut tokio::io::sink()).await;
        });
        let mut reader = tokio::io::BufReader::new(stdout);
        let mut ready = String::new();
        reader.read_line(&mut ready).await?;
        let ready: AgentResponse = serde_json::from_str(&ready)
            .map_err(|e| anyhow!("the agent did not start on the server's host: {e}: {ready:?}"))?;
        if !ready.is_ready() {
            return Err(anyhow!("the agent did not say it is ready"));
        }
        let channel = Arc::new(AgentChannel::from_transport(
            reader,
            stdin,
            DEFAULT_DATA_CHANNEL_CAPACITY,
        ));
        let label = format!("server {addr}");
        let filesystem = RemoteFileSystem::new(channel.clone(), label.clone());
        filesystem.prime_sys_info().await?;
        let process_spawner: Arc<dyn ProcessSpawner> = Arc::new(RemoteProcessSpawner::new(
            channel.clone(),
            env.clone(),
            trust.clone(),
        ));
        let long_running = Arc::new(ServerLongRunningSpawner {
            client: client.clone(),
            trust: trust.clone(),
            probe: process_spawner.clone(),
            runtime: rt.clone(),
        });
        let authority = Authority {
            filesystem: Arc::new(filesystem),
            process_spawner,
            long_running_spawner: long_running,
            terminal_wrapper: TerminalWrapper::host_shell(),
            display_label: label,
            path_translation: None,
            workspace_trust: trust,
            env_provider: env,
            command_wrap: CommandWrap::Direct,
        };
        Ok::<_, anyhow::Error>((authority, client, channel))
    })?;
    Ok((
        authority,
        Keepalive {
            _client: client,
            _channel: channel,
            _runtime: runtime,
        },
    ))
}
