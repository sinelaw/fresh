//! Process spawner abstraction
//!
//! Provides a trait for spawning processes that works transparently on both
//! local and remote hosts. Used by the Editor's SpawnProcess handler (for
//! plugins like git_grep) and by FileProvider (for `git ls-files`).
//!
//! Two orthogonal traits live here:
//!
//! - [`ProcessSpawner`] — one-shot "run and collect" commands. Callers get
//!   `{stdout, stderr, exit_code}` back once the child exits. Used by
//!   plugin `spawnProcess`, find-in-files, `git ls-files`, etc.
//! - [`LongRunningSpawner`] — long-lived stdio processes (LSP servers,
//!   future tool agents). Callers get a [`StdioChild`] they can talk to
//!   via piped stdin/stdout/stderr and kill explicitly. LSP servers route
//!   through this so an authority pointing at a container runs the server
//!   inside the container (via `docker exec -i`) instead of on the host.

use crate::services::env_provider::EnvProvider;
use crate::services::process_hidden::HideWindow;
use crate::services::process_limits::PostSpawnAction;
use crate::services::remote::channel::{AgentChannel, ChannelError};
use crate::services::remote::protocol::{decode_base64, exec_params};
use crate::services::workspace_trust::{gate, WorkspaceTrust};
use crate::types::ProcessLimits;

/// Capture the active environment for a *local* host: run the provider's
/// capture script through `$SHELL -lc …` as a raw subprocess (no env applied —
/// this is how the env is established, so it must not recurse). Returns the
/// captured `KEY=VALUE` pairs, or empty when inactive / on failure.
async fn local_captured_env(provider: &EnvProvider) -> Vec<(String, String)> {
    provider
        .current(|script| async move {
            let shell = std::env::var("SHELL").unwrap_or_else(|_| "/bin/sh".to_string());
            let output = tokio::process::Command::new(&shell)
                .arg("-lc")
                .arg(&script)
                .hide_window()
                .output()
                .await
                .ok()?;
            Some(String::from_utf8_lossy(&output.stdout).into_owned())
        })
        .await
}
use std::borrow::Cow;
use std::path::Path;
use std::process::ExitStatus;
use std::sync::Arc;

/// Resolve a program name to a spawnable form for a *local* child.
///
/// On **Windows** this is the fix for the class of "installed but `program
/// not found`" failures (e.g. issue #2324, `typescript-language-server`).
/// Node-based CLIs install under `npm -g` as `.cmd`/`.bat` shims, but the
/// `CreateProcess` path that `std`/`tokio` use only auto-appends `.exe`
/// when handed a bare name — it does not walk `PATHEXT`. So spawning
/// `typescript-language-server` fails even though our existence check
/// ([`crate::services::lsp::command_exists`]) finds the `.cmd` (it goes
/// through `which`, which *does* honor `PATHEXT`). The two paths disagreed:
/// the editor reported the server present, then the spawn failed.
///
/// Resolving the full path here — also via `which`, so the check and the
/// spawn agree — hands `Command` a path ending in `.cmd`/`.bat`, which
/// `std` (≥ 1.77.2) then runs through `cmd.exe` with the
/// CVE-2024-24576-safe argument escaping. An unresolvable name falls back
/// to the original string so the spawn still surfaces a meaningful error
/// rather than masking a genuine typo.
///
/// It also makes `PATH` order hold: given a bare name, `CreateProcess`
/// searches the application's directory and `System32` before `PATH`, so a
/// `docker.exe` in `System32` won over the one the user (or a test) put
/// first on `PATH`.
///
/// On other platforms it is a pass-through: a plain `PATH` lookup already
/// does the right thing and pre-resolving would differ only cosmetically.
#[cfg(windows)]
pub(crate) fn resolve_program(command: &str) -> Cow<'_, str> {
    match which::which(command) {
        Ok(path) => Cow::Owned(path.to_string_lossy().into_owned()),
        Err(_) => Cow::Borrowed(command),
    }
}

/// Non-Windows pass-through — see the Windows variant for rationale.
#[cfg(not(windows))]
pub(crate) fn resolve_program(command: &str) -> Cow<'_, str> {
    Cow::Borrowed(command)
}

/// A command for a process on this computer: `program` resolved as every
/// local spawn resolves it ([`resolve_program`]), with `args`.
///
/// On Windows, `cmd.exe` parses its own command line and does not undo the
/// C-runtime quoting `Command` applies (`"` becomes `\"`), so a command string
/// with quotes in it reached cmd mangled. When the arguments end in `/c`
/// followed by exactly one argument, that argument is the command line cmd
/// runs: it is passed raw, in quotes, after `/s` so cmd strips exactly those
/// quotes, as `app::shell_command` and Node's `shell: true` do. Any other cmd
/// invocation, such as `cmd /c start "" <url>`, keeps the normal quoting.
pub(crate) fn host_command(program: &str, args: &[String]) -> tokio::process::Command {
    let resolved = resolve_program(program);
    let mut cmd = tokio::process::Command::new(resolved.as_ref());
    #[cfg(windows)]
    if is_cmd_exe(&resolved) {
        if let [head @ .., slash_c, line] = args {
            if slash_c.eq_ignore_ascii_case("/c") {
                cmd.args(head.iter().filter(|a| !a.eq_ignore_ascii_case("/s")))
                    .args(["/s", "/c"])
                    .raw_arg(format!("\"{line}\""));
                return cmd;
            }
        }
    }
    cmd.args(args);
    cmd
}

/// Run `program` on this computer to its end, whatever host the workspace
/// is on: a plugin's `spawnHostProcess`, for either client (the terminal
/// editor's dispatch and the workspace server's `proc.run` with `host`).
/// Workspace Trust decides first (`trust`: the window's), since this does
/// not go through the authority's spawner, whose gate would. Resolves with
/// its stdout, stderr and exit code: -1 when it could not be started (the
/// reason in stderr) or a signal ended it. `kill` stops it, with what it
/// started.
///
/// With `stderr_to`, its stderr is appended to that file (created if
/// missing) as it arrives (a log to watch while it runs, after whatever
/// its caller wrote first) and the stderr returned is empty; if the file
/// cannot be opened, stderr is collected as without it.
pub(crate) async fn run_on_host(
    program: &str,
    args: &[String],
    cwd: Option<&str>,
    stderr_to: Option<&std::path::Path>,
    trust: &WorkspaceTrust,
    mut kill: tokio::sync::oneshot::Receiver<()>,
) -> (String, String, i32) {
    use tokio::io::{AsyncReadExt, BufReader};
    if let crate::services::workspace_trust::SpawnDecision::Deny(reason) =
        trust.decide_with(program, args, cwd)
    {
        return (String::new(), reason, -1);
    }
    // Resolved as the local spawner resolves (`PATH` order and `.cmd` shims
    // on Windows), not by `CreateProcess`'s own search.
    let mut cmd = host_command(program, args);
    // As for `run` (`LocalProcessSpawner`): nothing writes to it, and one
    // reading the editor's stdin could wait forever.
    cmd.stdin(std::process::Stdio::null());
    cmd.stdout(std::process::Stdio::piped());
    cmd.stderr(std::process::Stdio::piped());
    cmd.hide_window();
    if let Some(dir) = cwd {
        cmd.current_dir(dir);
    }
    // Its own process group, so `kill` stops what it started too.
    super::lead_group(&mut cmd);
    let mut child = match cmd.spawn() {
        Ok(c) => c,
        Err(e) => return (String::new(), e.to_string(), -1),
    };
    // The pipes are the reader tasks'; `child.wait()` has the child to
    // itself for the kill-or-exit select.
    let stdout_pipe = child.stdout.take();
    let stderr_pipe = child.stderr.take();
    let stdout = async {
        let mut buf = String::new();
        if let Some(s) = stdout_pipe {
            #[allow(clippy::let_underscore_must_use)]
            let _ = BufReader::new(s).read_to_string(&mut buf).await;
        }
        buf
    };
    let stderr_file = match stderr_to {
        Some(path) => match tokio::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(path)
            .await
        {
            Ok(f) => Some(f),
            Err(e) => {
                tracing::warn!("run_on_host: stderr to {path:?}: {e}; collecting it instead");
                None
            }
        },
        None => None,
    };
    let stderr = async {
        let mut buf = String::new();
        let Some(mut s) = stderr_pipe else {
            return buf;
        };
        match stderr_file {
            // Each chunk is written as it is read, so the file grows while
            // the program runs.
            // A write that fails stops the writing, not the reading: the
            // program must not block on a full pipe.
            Some(file) => {
                use tokio::io::AsyncWriteExt;
                let mut file = Some(file);
                let mut chunk = [0u8; 8192];
                loop {
                    match s.read(&mut chunk).await {
                        Ok(0) | Err(_) => break,
                        Ok(n) => {
                            if let Some(f) = file.as_mut() {
                                let written = f.write_all(&chunk[..n]).await;
                                if written.is_err() || f.flush().await.is_err() {
                                    file = None;
                                }
                            }
                        }
                    }
                }
            }
            None => {
                #[allow(clippy::let_underscore_must_use)]
                let _ = BufReader::new(s).read_to_string(&mut buf).await;
            }
        }
        buf
    };
    let code = async {
        tokio::select! {
            status = child.wait() => status.map(|s| s.code().unwrap_or(-1)).unwrap_or(-1),
            _ = &mut kill => {
                // The whole group (on Windows the process tree): what it
                // started holds its pipes too, so the reads above would
                // wait for it, and it would go on running. A `.cmd` shim's
                // `cmd.exe` is the child, the program under it a grandchild.
                if let Some(pid) = child.id() {
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = tokio::task::spawn_blocking(move || super::kill_group(pid)).await;
                }
                #[allow(clippy::let_underscore_must_use)]
                let _ = child.start_kill();
                child.wait().await.map(|s| s.code().unwrap_or(-1)).unwrap_or(-1)
            }
        }
    };
    tokio::join!(stdout, stderr, code)
}

/// Whether `program` (a name or a path) is `cmd.exe`.
#[cfg(windows)]
fn is_cmd_exe(program: &str) -> bool {
    std::path::Path::new(program)
        .file_stem()
        .is_some_and(|stem| stem.eq_ignore_ascii_case("cmd"))
}

/// Result of spawning a process
#[derive(Debug, Clone)]
pub struct SpawnResult {
    pub stdout: String,
    pub stderr: String,
    pub exit_code: i32,
}

/// Result of [`ProcessSpawner::spawn_raw`]: like [`SpawnResult`], but with
/// stdout kept as the bytes the process wrote, for callers that decode it
/// themselves (e.g. `git show` of a file that isn't UTF-8).
#[derive(Debug, Clone)]
pub struct RawSpawnResult {
    pub stdout: Vec<u8>,
    pub stderr: String,
    pub exit_code: i32,
}

impl From<RawSpawnResult> for SpawnResult {
    fn from(raw: RawSpawnResult) -> Self {
        Self {
            stdout: String::from_utf8_lossy(&raw.stdout).into_owned(),
            stderr: raw.stderr,
            exit_code: raw.exit_code,
        }
    }
}

/// Error from spawning a process
#[derive(Debug, thiserror::Error)]
pub enum SpawnError {
    #[error("Channel error: {0}")]
    Channel(#[from] ChannelError),

    #[error("Process error: {0}")]
    Process(String),

    #[error("Decode error: {0}")]
    Decode(String),
}

/// Trait for spawning processes (local or remote)
///
/// This abstraction allows plugins and core features (like file discovery)
/// to spawn processes transparently on either local or remote filesystems.
#[async_trait::async_trait]
pub trait ProcessSpawner: Send + Sync {
    /// Spawn a process and wait for completion, keeping stdout as the raw
    /// bytes it wrote. The one method every backend implements: the others
    /// derive from it, so none of them can hand back stdout that was already
    /// decoded (lossily) on the way.
    async fn spawn_raw(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
    ) -> Result<RawSpawnResult, SpawnError>;

    /// The agent's channel to another machine it runs programs over, if it
    /// does: what other projects' programs there run over too.
    fn agent_channel(&self) -> Option<Arc<AgentChannel>> {
        None
    }

    /// Spawn a process and wait for completion, with stdout decoded as UTF-8
    /// (invalid sequences replaced).
    async fn spawn(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
    ) -> Result<SpawnResult, SpawnError> {
        self.spawn_raw(command, args, cwd).await.map(Into::into)
    }

    /// Spawn a process, piping stdout directly to a file instead of
    /// buffering it in memory. Default impl buffers and writes; concrete
    /// implementations should override when a streaming path exists.
    ///
    /// `SpawnResult.stdout` is empty on success — the bytes are on disk
    /// at `stdout_to` instead. `stderr` and `exit_code` work as usual.
    async fn spawn_to_file(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: std::path::PathBuf,
    ) -> Result<SpawnResult, SpawnError> {
        // Fallback: collect in memory then write. Concrete impls override
        // to pipe directly.
        let result = self.spawn_raw(command, args, cwd).await?;
        if result.exit_code == 0 || !result.stdout.is_empty() {
            std::fs::write(&stdout_to, &result.stdout)
                .map_err(|e| SpawnError::Process(format!("write {:?}: {}", stdout_to, e)))?;
        }
        Ok(SpawnResult {
            stdout: String::new(),
            stderr: result.stderr,
            exit_code: result.exit_code,
        })
    }

    /// Spawn a process that can be cancelled mid-flight via a oneshot
    /// receiver. When `stdout_to` is `Some`, stdout streams to the file;
    /// when `None`, it's buffered into `SpawnResult.stdout`.
    ///
    /// If `kill_rx` fires before the child exits, the child is killed with
    /// everything it started (its process group, on its host) and the result
    /// reflects the killed exit status. See `process_group`.
    ///
    /// Default impl ignores `kill_rx` (no true cancellation for backends
    /// that buffer in memory). The local, remote-agent (SSH, Kubernetes) and
    /// `docker exec` overrides implement real kill.
    async fn spawn_cancellable(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: Option<std::path::PathBuf>,
        _kill_rx: tokio::sync::oneshot::Receiver<()>,
    ) -> Result<SpawnResult, SpawnError> {
        match stdout_to {
            Some(p) => self.spawn_to_file(command, args, cwd, p).await,
            None => self.spawn(command, args, cwd).await,
        }
    }
}

/// Local process spawner using tokio.
///
/// Used for local file editing (the default). The optional `env` is layered
/// onto every child's environment (under the inherited process env) — this is
/// how an activated environment manager (venv / direnv / mise) injects its
/// captured variables into one-shot spawns. Empty for the plain default.
pub struct LocalProcessSpawner {
    env: Arc<EnvProvider>,
    trust: Arc<WorkspaceTrust>,
}

impl LocalProcessSpawner {
    /// Local spawner gated by `trust`, applying the live `env` provider's
    /// captured environment to every child.
    pub fn new(env: Arc<EnvProvider>, trust: Arc<WorkspaceTrust>) -> Self {
        Self { env, trust }
    }

    async fn apply_env(&self, cmd: &mut tokio::process::Command) {
        let env = local_captured_env(&self.env).await;
        if !env.is_empty() {
            cmd.envs(env.iter().map(|(k, v)| (k.as_str(), v.as_str())));
        }
    }
}

#[async_trait::async_trait]
impl ProcessSpawner for LocalProcessSpawner {
    async fn spawn_raw(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
    ) -> Result<RawSpawnResult, SpawnError> {
        gate(&self.trust, &command, &args, cwd.as_deref())?;
        let mut cmd = tokio::process::Command::new(resolve_program(&command).as_ref());
        cmd.args(&args);
        self.apply_env(&mut cmd).await;
        cmd.hide_window();

        if let Some(ref dir) = cwd {
            cmd.current_dir(dir);
        }

        let output = cmd
            .output()
            .await
            .map_err(|e| SpawnError::Process(e.to_string()))?;

        Ok(RawSpawnResult {
            stdout: output.stdout,
            stderr: String::from_utf8_lossy(&output.stderr).to_string(),
            exit_code: output.status.code().unwrap_or(-1),
        })
    }

    /// Cancellable streaming spawn. Handles both `stdout_to = Some(path)`
    /// (pipe stdout to file) and `stdout_to = None` (buffer in memory),
    /// with kill support via `kill_rx`.
    async fn spawn_cancellable(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: Option<std::path::PathBuf>,
        kill_rx: tokio::sync::oneshot::Receiver<()>,
    ) -> Result<SpawnResult, SpawnError> {
        use std::process::Stdio;
        use tokio::io::AsyncReadExt;

        gate(&self.trust, &command, &args, cwd.as_deref())?;
        let mut cmd = tokio::process::Command::new(resolve_program(&command).as_ref());
        cmd.args(&args);
        self.apply_env(&mut cmd).await;
        cmd.hide_window();
        // Nothing writes to a plugin's child: one that inherited the editor's
        // stdin could read it, and a program like `rg` given no path searches
        // a piped stdin instead of its cwd, waiting forever on one held open.
        cmd.stdin(Stdio::null());
        cmd.stdout(Stdio::piped());
        cmd.stderr(Stdio::piped());
        if let Some(ref dir) = cwd {
            cmd.current_dir(dir);
        }

        // For file-output mode, ensure parent dir exists. Surface the
        // failure as a SpawnError rather than silently dropping — if we
        // can't make the dir, the File::create below would just fail
        // with a less informative error.
        if let Some(ref path) = stdout_to {
            if let Some(parent) = path.parent() {
                if !parent.as_os_str().is_empty() {
                    tokio::fs::create_dir_all(parent).await.map_err(|e| {
                        SpawnError::Process(format!("create_dir_all {:?}: {}", parent, e))
                    })?;
                }
            }
        }

        // Its own process group, so a kill stops what it started too.
        super::lead_group(&mut cmd);

        let mut child = cmd
            .spawn()
            .map_err(|e| SpawnError::Process(e.to_string()))?;

        let mut child_stdout = child
            .stdout
            .take()
            .ok_or_else(|| SpawnError::Process("child stdout missing".to_string()))?;
        let mut child_stderr = child
            .stderr
            .take()
            .ok_or_else(|| SpawnError::Process("child stderr missing".to_string()))?;

        // Drain stdout (to file or buffer) and stderr concurrently —
        // both must be drained or the child can stall on a full pipe.
        let stdout_task: tokio::task::JoinHandle<std::io::Result<Vec<u8>>> = match stdout_to {
            Some(path) => tokio::spawn(async move {
                let mut file = tokio::fs::File::create(&path).await?;
                tokio::io::copy(&mut child_stdout, &mut file).await?;
                use tokio::io::AsyncWriteExt;
                // flush + sync are best-effort durability so a reader
                // opening the file right after spawn resolves sees all
                // bytes. The actual write happened in `copy` above; a
                // flush error here only loses the durability hint.
                if let Err(e) = file.flush().await {
                    tracing::warn!("spawn_cancellable: file flush failed: {}", e);
                }
                if let Err(e) = file.sync_all().await {
                    tracing::warn!("spawn_cancellable: file sync_all failed: {}", e);
                }
                Ok(Vec::new())
            }),
            None => tokio::spawn(async move {
                let mut buf = Vec::new();
                child_stdout.read_to_end(&mut buf).await?;
                Ok(buf)
            }),
        };
        let stderr_task: tokio::task::JoinHandle<std::io::Result<Vec<u8>>> =
            tokio::spawn(async move {
                let mut buf = Vec::new();
                child_stderr.read_to_end(&mut buf).await?;
                Ok(buf)
            });

        // Race child.wait() against kill_rx so the dispatcher can kill
        // mid-stream (e.g. user scrolled past the commit before git
        // finished).
        let exit_code = tokio::select! {
            status = child.wait() => status
                .map(|s| s.code().unwrap_or(-1))
                .unwrap_or(-1),
            _ = kill_rx => {
                // The whole group: what it started holds its pipes too, and
                // the drains below would wait on them.
                if let Some(pid) = child.id() {
                    super::kill_group(pid);
                }
                // start_kill fails only when the process has already
                // exited — and we're about to `wait()` to reap either
                // way, so the failure path collapses with the success
                // path. Log at debug for diagnostic visibility.
                if let Err(e) = child.start_kill() {
                    tracing::debug!("spawn_cancellable: start_kill (already exited?): {}", e);
                }
                child.wait().await.map(|s| s.code().unwrap_or(-1)).unwrap_or(-1)
            }
        };

        // Both drain tasks must finish; on kill they get EOF when the
        // child's pipes close.
        let stdout_bytes = stdout_task
            .await
            .map_err(|e| SpawnError::Process(format!("stdout task: {}", e)))?
            .map_err(|e| SpawnError::Process(format!("stdout drain: {}", e)))?;
        let stderr_bytes = stderr_task
            .await
            .map_err(|e| SpawnError::Process(format!("stderr task: {}", e)))?
            .map_err(|e| SpawnError::Process(format!("stderr drain: {}", e)))?;

        Ok(SpawnResult {
            stdout: String::from_utf8_lossy(&stdout_bytes).to_string(),
            stderr: String::from_utf8_lossy(&stderr_bytes).to_string(),
            exit_code,
        })
    }

    /// Streaming override: pipe child stdout straight into `stdout_to`
    /// via `tokio::io::copy`. The 43 MB stdout of `git show` for the
    /// bun-rust-rewrite commit never lands in a single `String`.
    async fn spawn_to_file(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: std::path::PathBuf,
    ) -> Result<SpawnResult, SpawnError> {
        use std::process::Stdio;
        use tokio::io::AsyncWriteExt;

        gate(&self.trust, &command, &args, cwd.as_deref())?;
        let mut cmd = tokio::process::Command::new(resolve_program(&command).as_ref());
        cmd.args(&args);
        self.apply_env(&mut cmd).await;
        cmd.hide_window();
        cmd.stdout(Stdio::piped());
        cmd.stderr(Stdio::piped());
        if let Some(ref dir) = cwd {
            cmd.current_dir(dir);
        }

        // Ensure the parent dir exists so the open below doesn't ENOENT.
        // Surface failures rather than letting File::create error with a
        // less informative message.
        if let Some(parent) = stdout_to.parent() {
            if !parent.as_os_str().is_empty() {
                tokio::fs::create_dir_all(parent).await.map_err(|e| {
                    SpawnError::Process(format!("create_dir_all {:?}: {}", parent, e))
                })?;
            }
        }

        let mut file = tokio::fs::File::create(&stdout_to)
            .await
            .map_err(|e| SpawnError::Process(format!("create {:?}: {}", stdout_to, e)))?;

        let mut child = cmd
            .spawn()
            .map_err(|e| SpawnError::Process(e.to_string()))?;

        let mut child_stdout = child
            .stdout
            .take()
            .ok_or_else(|| SpawnError::Process("child stdout missing".to_string()))?;
        let mut child_stderr = child
            .stderr
            .take()
            .ok_or_else(|| SpawnError::Process("child stderr missing".to_string()))?;

        // Copy stdout to file and drain stderr concurrently. Both ends
        // must be drained or the child can stall on a full pipe.
        let stdout_task = tokio::spawn(async move {
            let res = tokio::io::copy(&mut child_stdout, &mut file).await;
            // flush + sync are best-effort durability so a reader
            // opening the file right after spawn resolves sees all
            // bytes. The data was already written in `copy` above; a
            // flush error here only loses the durability hint.
            if let Err(e) = file.flush().await {
                tracing::warn!("spawn_to_file: file flush failed: {}", e);
            }
            if let Err(e) = file.sync_all().await {
                tracing::warn!("spawn_to_file: file sync_all failed: {}", e);
            }
            res
        });
        let stderr_task = tokio::spawn(async move {
            let mut buf = Vec::new();
            let res = tokio::io::copy(&mut child_stderr, &mut buf).await;
            res.map(|_| buf)
        });

        let status = child
            .wait()
            .await
            .map_err(|e| SpawnError::Process(format!("wait: {}", e)))?;

        // Drop the empty Vec from the streaming task — its only signal
        // is success/failure of the io::copy and flush, propagated via
        // the `?` operator.
        stdout_task
            .await
            .map_err(|e| SpawnError::Process(format!("stdout task: {}", e)))?
            .map_err(|e| SpawnError::Process(format!("stdout copy: {}", e)))?;
        let stderr_bytes = stderr_task
            .await
            .map_err(|e| SpawnError::Process(format!("stderr task: {}", e)))?
            .map_err(|e| SpawnError::Process(format!("stderr drain: {}", e)))?;

        Ok(SpawnResult {
            stdout: String::new(),
            stderr: String::from_utf8_lossy(&stderr_bytes).to_string(),
            exit_code: status.code().unwrap_or(-1),
        })
    }
}

/// Wrap `(command, args)` so the captured `env` is applied on a backend that
/// passes an argv array (SSH agent / docker) rather than a shell string:
/// `env K=V … command args…`. Empty env ⇒ unchanged. (`command` must not
/// contain `=`, which `env` would mistake for an assignment — true for any
/// program name.)
fn env_wrap(env: &[(String, String)], command: &str, args: &[String]) -> (String, Vec<String>) {
    if env.is_empty() {
        return (command.to_string(), args.to_vec());
    }
    let mut wrapped = Vec::with_capacity(env.len() + 1 + args.len());
    for (k, v) in env {
        wrapped.push(format!("{k}={v}"));
    }
    wrapped.push(command.to_string());
    wrapped.extend(args.iter().cloned());
    ("env".to_string(), wrapped)
}

/// Remote process spawner via SSH agent
pub struct RemoteProcessSpawner {
    channel: Arc<AgentChannel>,
    env: Arc<EnvProvider>,
    trust: Arc<WorkspaceTrust>,
}

impl RemoteProcessSpawner {
    /// Create a new remote process spawner gated by `trust`, applying the live
    /// `env` provider (captured on the remote host) to every spawn.
    pub fn new(
        channel: Arc<AgentChannel>,
        env: Arc<EnvProvider>,
        trust: Arc<WorkspaceTrust>,
    ) -> Self {
        Self {
            channel,
            env,
            trust,
        }
    }

    /// Capture the active env on the *remote* host by running the provider's
    /// script through the agent's raw `exec` (no env applied — recursion-free).
    async fn captured_env(&self) -> Vec<(String, String)> {
        let channel = self.channel.clone();
        self.env
            .current(move |script| async move {
                let params = exec_params("sh", &["-lc".to_string(), script], None);
                let (mut data_rx, _result) =
                    channel.request_streaming("exec", params).await.ok()?;
                let mut stdout = Vec::new();
                while let Some(d) = data_rx.recv().await {
                    if let Some(out) = d.get("out").and_then(|v| v.as_str()) {
                        if let Ok(b) = decode_base64(out) {
                            stdout.extend_from_slice(&b);
                        }
                    }
                }
                Some(String::from_utf8_lossy(&stdout).into_owned())
            })
            .await
    }
}

impl RemoteProcessSpawner {
    /// Run `command` on the host. When `kill` fires first, the agent is told
    /// to cancel the request — which terminates the process — and the run
    /// ends with exit code -1 and what it had written so far.
    async fn exec(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        mut kill: Option<tokio::sync::oneshot::Receiver<()>>,
    ) -> Result<RawSpawnResult, SpawnError> {
        gate(&self.trust, &command, &args, cwd.as_deref())?;
        let captured = self.captured_env().await;
        let (eff_cmd, eff_args) = env_wrap(&captured, &command, &args);
        let params = exec_params(&eff_cmd, &eff_args, cwd.as_deref());

        // With the id, so a consumer that gives up can stop the producer.
        let (request_id, mut data_rx, result_rx) =
            self.channel.request_streaming_id("exec", params).await?;

        let mut stdout = Vec::new();
        let mut stderr = Vec::new();

        // Bounded by the agent's silence, not the command's: a quiet command is
        // fine, a machine that has stopped answering is not. The agent sends an
        // empty chunk every `EXEC_KEEPALIVE_SECS` while the process is quiet, so
        // nothing arriving within `STREAM_IDLE_TIMEOUT` means the agent is gone.
        loop {
            let next = tokio::time::timeout(
                crate::services::remote::channel::STREAM_IDLE_TIMEOUT,
                data_rx.recv(),
            );
            let next = match kill.as_mut() {
                Some(kill_rx) => tokio::select! {
                    next = next => next,
                    killed = kill_rx => {
                        // A dropped sender is no kill: keep reading.
                        kill = None;
                        if killed.is_err() {
                            continue;
                        }
                        self.channel.cancel_detached(request_id);
                        return Ok(RawSpawnResult {
                            stdout,
                            stderr: String::from_utf8_lossy(&stderr).to_string(),
                            exit_code: -1,
                        });
                    }
                },
                None => next.await,
            };
            match next {
                Ok(Some(data)) => {
                    if let Some(out) = data.get("out").and_then(|v| v.as_str()) {
                        if let Ok(decoded) = decode_base64(out) {
                            stdout.extend_from_slice(&decoded);
                        }
                    }
                    if let Some(err) = data.get("err").and_then(|v| v.as_str()) {
                        if let Ok(decoded) = decode_base64(err) {
                            stderr.extend_from_slice(&decoded);
                        }
                    }
                }
                Ok(None) => break,
                Err(_elapsed) => {
                    self.channel.cancel_detached(request_id);
                    return Err(SpawnError::Channel(ChannelError::Timeout));
                }
            }
        }

        // The result is still a promise the remote has to keep, so it gets the same bound.
        let result = match tokio::time::timeout(
            crate::services::remote::channel::STREAM_IDLE_TIMEOUT,
            result_rx,
        )
        .await
        {
            Ok(Ok(result)) => result.map_err(SpawnError::Process)?,
            Ok(Err(_recv)) => return Err(SpawnError::Channel(ChannelError::ChannelClosed)),
            Err(_elapsed) => {
                self.channel.cancel_detached(request_id);
                return Err(SpawnError::Channel(ChannelError::Timeout));
            }
        };

        let exit_code = result
            .get("code")
            .and_then(|v| v.as_i64())
            .map(|c| c as i32)
            .unwrap_or(-1);

        Ok(RawSpawnResult {
            stdout,
            stderr: String::from_utf8_lossy(&stderr).to_string(),
            exit_code,
        })
    }
}

#[async_trait::async_trait]
impl ProcessSpawner for RemoteProcessSpawner {
    fn agent_channel(&self) -> Option<Arc<AgentChannel>> {
        Some(self.channel.clone())
    }

    async fn spawn_raw(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
    ) -> Result<RawSpawnResult, SpawnError> {
        self.exec(command, args, cwd, None).await
    }

    async fn spawn_to_file(
        &self,
        _command: String,
        _args: Vec<String>,
        _cwd: Option<String>,
        _stdout_to: std::path::PathBuf,
    ) -> Result<SpawnResult, SpawnError> {
        Err(SpawnError::Process(
            "stdoutTo is not supported for remote processes".to_string(),
        ))
    }

    /// Killed through the agent: it terminates the process when the request
    /// is cancelled.
    async fn spawn_cancellable(
        &self,
        command: String,
        args: Vec<String>,
        cwd: Option<String>,
        stdout_to: Option<std::path::PathBuf>,
        kill_rx: tokio::sync::oneshot::Receiver<()>,
    ) -> Result<SpawnResult, SpawnError> {
        match stdout_to {
            Some(p) => self.spawn_to_file(command, args, cwd, p).await,
            None => self
                .exec(command, args, cwd, Some(kill_rx))
                .await
                .map(Into::into),
        }
    }
}

/// A long-lived child process with piped stdio streams.
///
/// Wraps [`tokio::process::Child`] so the LSP code (and future callers
/// like plugin-managed tool agents) doesn't reach into concrete process
/// types — that way a container authority can transparently run the
/// child through `docker exec -i` while the caller keeps talking to an
/// ordinary stdin/stdout pair.
///
/// Streams are `Option`-wrapped so callers can [`Self::take_stdin`] /
/// [`Self::take_stdout`] / [`Self::take_stderr`] into their own reader
/// and writer tasks. After all streams are taken, the `StdioChild` is
/// still useful for lifecycle control via [`Self::kill`] and
/// [`Self::wait`].
///
/// `spawned_locally` tells callers whether `id()` names the real child
/// process (true for local spawns) or an intermediate like `docker` /
/// `ssh` (false). LSP's cgroup-attachment step keys off this — applying
/// a cgroup to the `docker` CLI PID doesn't constrain the container-
/// side server it exec'd.
pub struct StdioChild {
    inner: Proc,
    stdin: Option<ChildIn>,
    stdout: Option<ChildOut>,
    stderr: Option<ChildOut>,
    spawned_locally: bool,
    /// The child leads a process group here ([`super::lead_group`]), so
    /// stopping it stops what it started too.
    leads_group: bool,
    /// The process on another host, behind a client (`docker exec`, `ssh`,
    /// `kubectl exec`) whose death does not stop it: stopped with its group
    /// there. Taken once it was stopped.
    host_group: Option<super::HostGroup>,
}

/// A child's standard input, wherever the child runs.
pub type ChildIn = Box<dyn tokio::io::AsyncWrite + Send + Unpin>;
/// A child's standard output or error, wherever the child runs.
pub type ChildOut = Box<dyn tokio::io::AsyncRead + Send + Unpin>;

/// A long-lived process that is not a child of this one: one the workspace
/// server runs on its host and pipes to us. Stopping it is the server's.
#[async_trait::async_trait]
pub trait ExternalChild: Send {
    /// Its exit status if it has ended, without waiting.
    fn try_wait(&mut self) -> std::io::Result<Option<ExitStatus>>;
    /// Wait for it to end.
    async fn wait(&mut self) -> std::io::Result<ExitStatus>;
    /// Stop it (with its process group, on its host) and wait for it.
    async fn kill(&mut self) -> std::io::Result<()>;
    /// Stop it without waiting: it is being dropped.
    fn start_kill(&mut self);
}

enum Proc {
    Local(tokio::process::Child),
    External(Box<dyn ExternalChild>),
}

impl StdioChild {
    /// Construct a `StdioChild` from an already-spawned
    /// `tokio::process::Child`. Pulls the piped streams out of the
    /// child so callers can take them individually later.
    ///
    /// This constructor is for spawners that don't participate in
    /// host-side resource limiting (the Docker variant is the
    /// canonical example). Local spawners should prefer
    /// [`Self::from_local_tokio_child`] so a `PostSpawnAction` produced
    /// by [`ProcessLimits::apply_to_command`] is applied to the child's
    /// PID before the spawner returns.
    pub fn from_tokio_child(mut child: tokio::process::Child, spawned_locally: bool) -> Self {
        let stdin = child.stdin.take().map(|s| Box::new(s) as ChildIn);
        let stdout = child.stdout.take().map(|s| Box::new(s) as ChildOut);
        let stderr = child.stderr.take().map(|s| Box::new(s) as ChildOut);
        Self {
            inner: Proc::Local(child),
            stdin,
            stdout,
            stderr,
            spawned_locally,
            leads_group: false,
            host_group: None,
        }
    }

    /// A process that is not ours (one the workspace server runs and pipes
    /// to us), with its streams.
    pub fn from_external(
        child: Box<dyn ExternalChild>,
        stdin: ChildIn,
        stdout: ChildOut,
        stderr: Option<ChildOut>,
    ) -> Self {
        Self {
            inner: Proc::External(child),
            stdin: Some(stdin),
            stdout: Some(stdout),
            stderr,
            spawned_locally: false,
            leads_group: false,
            host_group: None,
        }
    }

    /// The child leads a process group of its own (it was spawned after
    /// [`super::lead_group`]): stopping it signals the group.
    pub(crate) fn leading_group(mut self) -> Self {
        self.leads_group = true;
        self
    }

    /// The child is the local client of `group`, a process on another host:
    /// stopping it stops that process's group there.
    pub(crate) fn with_host_group(mut self, group: super::HostGroup) -> Self {
        self.host_group = Some(group);
        self
    }

    /// Whether the child is still running.
    fn running(&mut self) -> bool {
        match &mut self.inner {
            Proc::Local(c) => matches!(c.try_wait(), Ok(None)),
            Proc::External(c) => matches!(c.try_wait(), Ok(None)),
        }
    }

    /// Construct a `StdioChild` for a locally-spawned child while
    /// applying any host-side `PostSpawnAction` (cgroup attachment)
    /// returned by [`ProcessLimits::apply_to_command`]. Best-effort:
    /// failure to attach logs a warning but doesn't fail the spawn,
    /// matching the pre-refactor behavior.
    pub fn from_local_tokio_child(
        child: tokio::process::Child,
        post_spawn: PostSpawnAction,
    ) -> Self {
        let out = Self::from_tokio_child(child, true);
        if let Some(pid) = out.id() {
            post_spawn.apply_to_child(pid);
        }
        out
    }

    /// Take the stdin stream. Returns `None` after the first call.
    pub fn take_stdin(&mut self) -> Option<ChildIn> {
        self.stdin.take()
    }

    /// Take the stdout stream. Returns `None` after the first call.
    pub fn take_stdout(&mut self) -> Option<ChildOut> {
        self.stdout.take()
    }

    /// Take the stderr stream. Returns `None` after the first call.
    pub fn take_stderr(&mut self) -> Option<ChildOut> {
        self.stderr.take()
    }

    /// PID of the immediate child process. For local spawns this is
    /// the LSP server itself; for docker/ssh this is the CLI wrapper; a
    /// process the workspace server runs has none here.
    /// Use [`Self::spawned_locally`] to tell which.
    pub fn id(&self) -> Option<u32> {
        match &self.inner {
            Proc::Local(c) => c.id(),
            Proc::External(_) => None,
        }
    }

    /// `true` when the child PID names the real target process. Callers
    /// that only apply host-side resource controls (cgroups, rlimits)
    /// should skip their application when this is `false`.
    pub fn spawned_locally(&self) -> bool {
        self.spawned_locally
    }

    /// Stop the child and everything it started — its process group here,
    /// or on the host it reaches — and wait for it. A child that already
    /// exited is left as it is.
    pub async fn kill(&mut self) -> std::io::Result<()> {
        if !self.running() {
            return Ok(());
        }
        if self.leads_group {
            if let Some(pid) = self.id() {
                super::kill_group(pid);
            }
        }
        if let Some(group) = self.host_group.take() {
            // A round trip to the host; off the async workers.
            if let Err(e) = tokio::task::spawn_blocking(move || group.stop()).await {
                tracing::debug!("StdioChild::kill: stopping the host group: {e}");
            }
        }
        match &mut self.inner {
            Proc::Local(c) => c.kill().await,
            Proc::External(c) => c.kill().await,
        }
    }

    /// Wait for the child to end.
    pub async fn wait(&mut self) -> std::io::Result<ExitStatus> {
        match &mut self.inner {
            Proc::Local(c) => c.wait().await,
            Proc::External(c) => c.wait().await,
        }
    }
}

/// A child dropped while running is stopped with its group, here or on its
/// host (in the background: that takes a round trip). The local process
/// itself is the spawner's `kill_on_drop`.
impl Drop for StdioChild {
    fn drop(&mut self) {
        if !self.running() {
            return;
        }
        if self.leads_group {
            if let Some(pid) = self.id() {
                super::kill_group(pid);
            }
        }
        if let Proc::External(c) = &mut self.inner {
            c.start_kill();
        }
        if let Some(group) = self.host_group.take() {
            let spawned = std::thread::Builder::new()
                .name("stop-host-group".into())
                .spawn(move || group.stop());
            if let Err(e) = spawned {
                tracing::debug!("StdioChild: could not stop the host group: {e}");
            }
        }
    }
}

/// Spawner for long-lived stdio processes (LSP servers, tool agents).
///
/// Separate from [`ProcessSpawner`] because the APIs diverge in two
/// ways that don't compose: [`ProcessSpawner::spawn`] awaits
/// completion and returns collected output; callers of
/// `LongRunningSpawner` need a live child they can read from and
/// write to over time.
///
/// Authorities expose one of these alongside their filesystem and
/// one-shot spawner. Routing LSP spawning through it is what gives
/// container authorities in-container LSP without a special-cased
/// branch in `LspHandle`.
///
/// Callers pass an optional [`ProcessLimits`] block so local spawners
/// can honor host-side memory / CPU limits. Non-local variants (docker,
/// ssh) don't have a meaningful way to impose host limits on their
/// child — cgroups attached to the `docker` CLI PID don't reach into
/// the container — and are expected to ignore them.
#[async_trait::async_trait]
pub trait LongRunningSpawner: Send + Sync {
    /// Spawn `command` with `args` as a long-lived stdio child under
    /// this authority. Stdin/stdout/stderr are piped so the caller can
    /// hand them to dedicated reader/writer tasks. `limits`, when
    /// provided, lets local spawners attach cgroups or `setrlimit`;
    /// remote spawners are expected to ignore it (see trait docs).
    async fn spawn_stdio(
        &self,
        command: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: Option<&Path>,
        limits: Option<&ProcessLimits>,
    ) -> Result<StdioChild, SpawnError>;

    /// Check whether `command` resolves to an executable under this
    /// authority. Routed through the same spawner so an SSH authority
    /// probes the remote `$PATH` and a container authority probes the
    /// container's `$PATH` — unlike `which::which` which only ever sees
    /// the host.
    async fn command_exists(&self, command: &str) -> bool;
}

/// Local long-running spawner using `tokio::process::Command` directly.
///
/// Functionally equivalent to how `LspHandle::spawn` works today, but
/// exposed through the trait so non-local authorities can substitute
/// their own implementation without any LSP-side awareness. Applies
/// any `ProcessLimits` passed in via the same machinery the
/// pre-refactor LSP code used (`apply_to_command` + `apply_to_child`).
pub struct LocalLongRunningSpawner {
    env: Arc<EnvProvider>,
    trust: Arc<WorkspaceTrust>,
}

impl LocalLongRunningSpawner {
    /// Local long-running spawner gated by `trust`, applying the live `env`
    /// provider's captured environment under each child's environment.
    pub fn new(env: Arc<EnvProvider>, trust: Arc<WorkspaceTrust>) -> Self {
        Self { env, trust }
    }
}

#[async_trait::async_trait]
impl LongRunningSpawner for LocalLongRunningSpawner {
    async fn spawn_stdio(
        &self,
        command: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: Option<&Path>,
        limits: Option<&ProcessLimits>,
    ) -> Result<StdioChild, SpawnError> {
        gate(
            &self.trust,
            command,
            args,
            cwd.map(|p| p.to_string_lossy()).as_deref(),
        )?;
        let captured = local_captured_env(&self.env).await;
        let mut cmd = tokio::process::Command::new(resolve_program(command).as_ref());
        cmd.args(args)
            // Provider env first, then the per-call env so the caller wins.
            .envs(captured.iter().map(|(k, v)| (k.as_str(), v.as_str())))
            .envs(env)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .hide_window()
            .kill_on_drop(true);
        if let Some(dir) = cwd {
            cmd.current_dir(dir);
        }

        // Apply pre-spawn hooks (cgroup path selection, setrlimit
        // via `pre_exec`). Errors bubble up so callers see
        // configuration problems early — matches the pre-refactor
        // LSP behavior.
        let post_spawn = match limits {
            Some(lim) => lim
                .apply_to_command(&mut cmd)
                .map_err(|e| SpawnError::Process(format!("Failed to apply process limits: {e}")))?,
            None => PostSpawnAction::default(),
        };

        // Its own process group, so stopping the server stops whatever it
        // started (a language server's workers, a build it runs).
        super::lead_group(&mut cmd);

        let child = cmd
            .spawn()
            .map_err(|e| SpawnError::Process(e.to_string()))?;
        Ok(StdioChild::from_local_tokio_child(child, post_spawn).leading_group())
    }

    async fn command_exists(&self, command: &str) -> bool {
        // Honor the active env's PATH (e.g. a venv's `bin/`) so the existence
        // probe searches the same place `spawn_stdio` will — otherwise a
        // repo-local `pyright`/`ruff` looks missing and the server never
        // starts. Falls back to the process PATH when no env is active.
        let captured = local_captured_env(&self.env).await;
        if let Some((_, path)) = captured.iter().find(|(k, _)| k == "PATH") {
            let cwd = std::env::current_dir().unwrap_or_else(|_| std::path::PathBuf::from("."));
            return which::which_in(command, Some(path), &cwd).is_ok();
        }
        which::which(command).is_ok()
    }
}

/// POSIX shell single-quote: wrap in `'…'`, escaping embedded quotes as
/// `'\''`. Safe to splice into a remote command string.
pub(crate) fn shell_quote(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('\'');
    for c in s.chars() {
        if c == '\'' {
            out.push_str("'\\''");
        } else {
            out.push(c);
        }
    }
    out.push('\'');
    out
}

/// Build the remote shell command for a long-running process:
/// `[cd <cwd> && ]exec env K=V… <command> <args…>` (all shell-quoted).
/// `exec` replaces the login shell so the server *is* the SSH channel's
/// process — EOF/kill propagate to it directly. `env` applies the injected
/// environment then execs the real binary.
fn build_remote_exec(
    env: &[(String, String)],
    cwd: Option<&str>,
    command: &str,
    args: &[String],
) -> String {
    let mut s = String::new();
    if let Some(dir) = cwd {
        s.push_str("cd ");
        s.push_str(&shell_quote(dir));
        s.push_str(" && ");
    }
    s.push_str("exec ");
    if !env.is_empty() {
        s.push_str("env ");
        for (k, v) in env {
            s.push_str(&shell_quote(&format!("{k}={v}")));
            s.push(' ');
        }
    }
    s.push_str(&shell_quote(command));
    for a in args {
        s.push(' ');
        s.push_str(&shell_quote(a));
    }
    s
}

/// Build the remote command for an existence probe. `command -v` is a shell
/// builtin (not a binary), so the env is applied via `export` assignments
/// rather than the `env` binary.
fn build_remote_command_exists(env: &[(String, String)], command: &str) -> String {
    let mut s = String::new();
    // `export` takes only shell identifiers; a key such as
    // `BASH_FUNC_f%%` (an exported Bash function) would abort the probe.
    // Such keys can't change what `command -v` finds, so they are skipped.
    for (k, v) in env.iter().filter(|(k, _)| is_shell_identifier(k)) {
        s.push_str("export ");
        s.push_str(k);
        s.push('=');
        s.push_str(&shell_quote(v));
        s.push_str("; ");
    }
    s.push_str("command -v ");
    s.push_str(&shell_quote(command));
    s.push_str(" >/dev/null 2>&1");
    s
}

/// Whether `k` is a POSIX shell variable name: `[A-Za-z_][A-Za-z0-9_]*`.
fn is_shell_identifier(k: &str) -> bool {
    let mut chars = k.chars();
    matches!(chars.next(), Some(c) if c.is_ascii_alphabetic() || c == '_')
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
}

/// Assemble the `ssh` argv: connection options, `user@host`, then the single
/// remote command string (ssh concatenates trailing args with spaces, so the
/// command must already be one shell-quoted string). Mirrors the options the
/// agent connection uses.
fn build_ssh_args(
    params: &crate::services::remote::ConnectionParams,
    remote_cmd: &str,
) -> Vec<String> {
    let mut a = vec![
        "-o".to_string(),
        "StrictHostKeyChecking=accept-new".to_string(),
        "-o".to_string(),
        "BatchMode=yes".to_string(),
    ];
    if let Some(port) = params.port {
        a.push("-p".to_string());
        a.push(port.to_string());
    }
    if let Some(ref identity) = params.identity_file {
        a.push("-i".to_string());
        a.push(identity.to_string_lossy().into_owned());
    }
    a.extend(params.extra_args.iter().cloned());
    a.push(params.ssh_target());
    a.push(remote_cmd.to_string());
    a
}

/// Assemble the `ssh` argv for an *interactive terminal* under a remote
/// authority. Unlike [`build_ssh_args`] (one-shot, non-interactive LSP /
/// probe spawns) this:
///
/// * forces remote PTY allocation with `-t` so the remote shell behaves
///   interactively (job control, line editing, a real prompt);
/// * omits `BatchMode=yes` so auth prompts (key passphrase, password,
///   2FA) can surface *inside* the embedded terminal rather than failing;
/// * runs an interactive login shell (`exec ${SHELL:-/bin/sh} -l`) after
///   `cd`-ing into the workspace, so the user lands where the editor is
///   rooted with their normal remote environment.
///
/// Returned as the argv *after* the leading `ssh` program name; the caller
/// (the SSH terminal wrapper) sets `command = "ssh"` and these as `args`.
pub fn build_ssh_terminal_args(
    params: &crate::services::remote::ConnectionParams,
    remote_dir: Option<&str>,
) -> Vec<String> {
    build_ssh_remote_args(params, remote_dir, SSH_EXEC_LOGIN_SHELL)
}

/// Build the `ssh` argv that runs an interactive *agent* `argv` on the remote
/// host, rooted at the workspace dir — the agent analogue of
/// [`build_ssh_terminal_args`]. `ssh` has no cwd flag, so cwd is pinned through
/// the same `cd <dir>` shell hop the bare terminal uses; the agent argv is then
/// handed to a remote **login** shell (`exec $SHELL -lc 'exec <argv>'`) so its
/// profile-derived `PATH` resolves the agent binary exactly as the bare
/// terminal would. The argv is POSIX-quoted, so paths/args with spaces survive
/// the remote shell's re-parse intact. Without this an agent command under an
/// SSH session ran on the **local** host instead of the remote.
pub fn build_ssh_agent_terminal_args(
    params: &crate::services::remote::ConnectionParams,
    remote_dir: Option<&str>,
    argv: &[String],
) -> Vec<String> {
    build_ssh_remote_args(params, remote_dir, &agent_login_exec_tail(argv))
}

/// Shared body of the SSH integrated-terminal argv: the `ssh` flags + target,
/// then a remote command that lands in the workspace and runs `exec_tail`,
/// wrapped in `exec sh -c '…'` so the remote *login* shell (possibly fish, which
/// is not POSIX) only has to parse the wrapper, not the POSIX script inside it
/// (issue #2584). The bare terminal passes [`SSH_EXEC_LOGIN_SHELL`]; the agent
/// terminal passes [`agent_login_exec_tail`]. Kept as one function so the
/// cwd-landing logic (and the `-t` / StrictHostKeyChecking / `-p` / `-i` /
/// extra-args assembly) stays identical between the two.
fn build_ssh_remote_args(
    params: &crate::services::remote::ConnectionParams,
    remote_dir: Option<&str>,
    exec_tail: &str,
) -> Vec<String> {
    let mut a = vec![
        "-t".to_string(),
        "-o".to_string(),
        "StrictHostKeyChecking=accept-new".to_string(),
    ];
    if let Some(port) = params.port {
        a.push("-p".to_string());
        a.push(port.to_string());
    }
    if let Some(ref identity) = params.identity_file {
        a.push("-i".to_string());
        a.push(identity.to_string_lossy().into_owned());
    }
    a.extend(params.extra_args.iter().cloned());
    a.push(params.ssh_target());

    // Land in the workspace (when known), then run `exec_tail`. `remote_dir`
    // is whatever path the URL pointed at, which may be a *file* (`fresh
    // ssh://host/proj/main.rs`) — so fall back to its parent dir, and treat a
    // failed `cd` as non-fatal so the command always starts. `exec` replaces
    // the ssh-side shell so closing the terminal tears the session down
    // cleanly.
    let mut script = String::new();
    if let Some(dir) = remote_dir.filter(|d| !d.is_empty()) {
        let quoted = shell_quote(dir);
        script.push_str(&format!(
            "d={quoted}; [ -d \"$d\" ] || d=$(dirname \"$d\"); cd \"$d\" 2>/dev/null; "
        ));
    }
    script.push_str(exec_tail);

    // `ssh host <cmd>` hands `<cmd>` to the remote account's *login* shell,
    // which is not guaranteed to be POSIX: fish rejects both `d=…` assignment
    // syntax and `${SHELL:-…}` parameter expansion (issue #2584). Route the
    // POSIX `script` through `sh -c` so the login shell only ever has to parse
    // `exec sh -c '<single-quoted literal>'` — which fish, bash, zsh, csh and
    // tcsh all handle identically — mirroring the K8s path's `sh -lc` wrapper.
    // The final `exec ${SHELL:-…}` inside `script` still drops the user into
    // *their* login shell; only the one-shot landing logic runs under `sh`.
    // `exec sh` keeps the process chain flat so closing the terminal still
    // tears the session down. NB: `apply_remote_terminal_env` splices the
    // env-activation launcher into this single-quoted literal, so its single
    // quotes must be re-quoted as `'\''` there.
    a.push(format!("exec sh -c {}", shell_quote(&script)));
    a
}

/// The `exec ${SHELL:-/bin/sh} -lc '<exec argv…>'` tail shared by the SSH and
/// K8s **agent** terminals: hand the agent argv to a remote **login** shell (so
/// its profile-derived `PATH` resolves the agent binary), which `exec`s it as
/// the session leader (so closing the terminal tears it down). Each argv token
/// is POSIX-quoted, then the whole `exec …` string is quoted again as the
/// single `-c` argument, so the argv survives the remote shell's re-parse with
/// spaces/metacharacters intact. `argv` is always non-empty here (the empty
/// case falls back to the bare-shell wrapper before reaching this).
fn agent_login_exec_tail(argv: &[String]) -> String {
    let joined = argv
        .iter()
        .map(|a| shell_quote(a))
        .collect::<Vec<_>>()
        .join(" ");
    format!(
        "exec ${{SHELL:-/bin/sh}} -lc {}",
        shell_quote(&format!("exec {joined}"))
    )
}

/// The tail of the SSH terminal's remote command: hand control to the user's
/// login shell. Factored into a constant so the activated-env path can find and
/// rewrite exactly this segment into a launcher (see
/// [`ssh_remote_env_launcher`]) without re-deriving the whole command. This tail
/// runs under the `sh -c` wrapper that [`build_ssh_remote_args`] adds, so it
/// only needs POSIX `sh`, not the (possibly non-POSIX) login shell.
pub const SSH_EXEC_LOGIN_SHELL: &str = "exec ${SHELL:-/bin/sh} -l";

/// Build the replacement for [`SSH_EXEC_LOGIN_SHELL`] that applies the activated
/// environment (venv/direnv/mise) in the SSH-backed integrated terminal before
/// handing off to the user's login shell — the remote analogue of the local
/// terminal's `CommandBuilder.env` injection (issue #2355; see
/// `docs/internal/uniform-env-activation-design.md`).
///
/// The result is `exec python3 -c '<literal>'`. python3 is already required on
/// every SSH remote (it runs the agent), so this adds no dependency and needs
/// no agent-PTY work — the existing `ssh -t` keeps providing the PTY. The
/// `'<literal>'` is a single shell-literal token containing no single quotes, so
/// the user's *login* shell (which `ssh` uses to parse the command — possibly
/// fish) passes it through verbatim regardless of its quoting rules. The literal
/// base64-decodes and `exec`s a python launcher that, on the remote: captures
/// the activation **delta** (run the recipe in `bash`, diff against a clean
/// login env), applies it to `os.environ` as data — never re-parsed by the
/// user's interactive shell — then `exec`s `$SHELL -l`. Capturing on the remote
/// keeps everything one round-trip and always fresh; the recipe is embedded as
/// a JSON string literal (safe for any byte content).
pub fn ssh_remote_env_launcher(recipe: &str) -> String {
    use base64::{engine::general_purpose::STANDARD as BASE64, Engine};

    let recipe_json = serde_json::to_string(recipe).unwrap_or_else(|_| "\"\"".to_string());
    // NB: the Rust raw string is the *python source*. `\\n` here is two chars
    // (backslash, n) in the source, which python parses to a single `\n` for
    // `printf` to turn into a newline. `{{` / `}}` are literal braces.
    let launcher_src = format!(
        r#"import os,subprocess
_r={recipe_json}
_S="{sentinel}"
_D={dump_json}
_script=_D+"; printf '%s\\n' '"+_S+"'; "+_r+"; "+_D
try:
    _o=subprocess.run(["bash","-lc",_script],stdout=subprocess.PIPE,stderr=subprocess.DEVNULL).stdout.decode("utf-8","replace")
except Exception:
    _o=""
_M="{marker}"
def _p(t):
    d={{}}
    i=t.find(_M)
    if i>=0:
        t=t[i+len(_M):]
        if t.startswith("\n"): t=t[1:]
    for r in (t.split("\0") if "\0" in t else t.splitlines()):
        i=r.find("=")
        if i>0: d[r[:i]]=r[i+1:]
    return d
if _S in _o:
    _b,_a=_o.split(_S,1)
    _bb=_p(_b); _aa=_p(_a)
    for k,v in _aa.items():
        if _bb.get(k)!=v: os.environ[k]=v
    for k in list(_bb):
        if k not in _aa: os.environ.pop(k,None)
_sh=os.environ.get("SHELL") or "/bin/sh"
os.execvp(_sh,[_sh,"-l"])
"#,
        sentinel = crate::services::env_provider::DELTA_SENTINEL,
        dump_json = serde_json::to_string(crate::services::env_provider::ENV_DUMP)
            .unwrap_or_else(|_| "\"\"".to_string()),
        marker = crate::services::env_provider::ENV_DUMP_MARKER,
    );

    let b64 = BASE64.encode(launcher_src.as_bytes());
    format!("exec python3 -c 'import base64;exec(base64.b64decode(\"{b64}\").decode())'")
}

/// Build the `kubectl` argv that opens the integrated terminal as an
/// interactive login shell *inside the pod*:
///
/// ```text
/// [--context CTX] exec -it -n NS [-c C] POD -- sh -lc 'cd WS; exec "$SHELL" -l'
/// ```
///
/// The K8s analogue of [`build_ssh_terminal_args`]. `-it` allocates a TTY (so
/// resize / curses apps work — `kubectl` itself implements the resize
/// protocol), and the `sh -lc` wrapper pins cwd, so the authority's terminal
/// wrapper sets `manages_cwd = true`. A failed `cd` is non-fatal so the shell
/// always starts; `exec` replaces the wrapper shell so closing the terminal
/// tears the exec session down cleanly.
pub fn build_kube_terminal_args(
    target: &crate::services::remote::KubeTarget,
    base_env: &[(String, String)],
) -> Vec<String> {
    build_kube_remote_args(target, base_env, "exec ${SHELL:-/bin/sh} -l")
}

/// Build the `kubectl` argv that runs an interactive *agent* `argv` inside the
/// pod, rooted at the workspace dir — the agent analogue of
/// [`build_kube_terminal_args`]. `kubectl exec` has no cwd flag, so cwd is
/// pinned through the same `cd <ws>` shell hop the bare terminal uses, and the
/// agent argv is handed to a pod-side **login** shell (`exec $SHELL -lc 'exec
/// <argv>'`) so its `PATH` resolves the agent binary. Without this an agent
/// command under a K8s session ran on the **local** host instead of the pod.
pub fn build_kube_agent_terminal_args(
    target: &crate::services::remote::KubeTarget,
    base_env: &[(String, String)],
    argv: &[String],
) -> Vec<String> {
    build_kube_remote_args(target, base_env, &agent_login_exec_tail(argv))
}

/// Shared body of the K8s integrated-terminal argv: export the in-pod env
/// probe, land in the workspace, then run `exec_tail` inside a `sh -lc`
/// wrapper. The bare terminal passes `exec ${SHELL:-/bin/sh} -l`; the agent
/// terminal passes [`agent_login_exec_tail`]. Kept as one function so the
/// env-export + cwd-landing logic stays identical between the two.
fn build_kube_remote_args(
    target: &crate::services::remote::KubeTarget,
    base_env: &[(String, String)],
    exec_tail: &str,
) -> Vec<String> {
    let mut remote_cmd = String::new();
    // Apply the captured in-pod env probe to the integrated terminal so it
    // matches what LSP / spawnProcess get in the pod (issue #2355; see
    // docs/internal/uniform-env-activation-design.md). `kubectl exec` has no
    // `-e` flag, so — like the documented `kubectl exec -- env …` / `sh -c
    // 'export …'` workarounds — we `export` each pair inside the `sh -lc`
    // wrapper we already control. Values are POSIX-quoted (the parser is the
    // `sh` we spawn, not the user's interactive shell), so this is data, not
    // shell-injected. Exports come first so the subsequent `cd`/login shell
    // inherit them.
    for (k, v) in base_env {
        remote_cmd.push_str(&format!("export {}={}; ", k, shell_quote(v)));
    }
    if let Some(dir) = target.workspace.as_deref().filter(|d| !d.is_empty()) {
        let quoted = shell_quote(dir);
        remote_cmd.push_str(&format!(
            "d={quoted}; [ -d \"$d\" ] || d=$(dirname \"$d\"); cd \"$d\" 2>/dev/null; "
        ));
    }
    remote_cmd.push_str(exec_tail);
    crate::services::remote::transport::kubectl_exec_argv(
        target,
        &["-it"],
        "sh",
        &["-lc".to_string(), remote_cmd],
    )
}

/// Long-running spawner over SSH: each LSP server (or tool agent) gets its own
/// `ssh user@host <remote-cmd>` subprocess, whose piped stdio *is* the remote
/// process's stdio. Returning a real local [`tokio::process::Child`] (the ssh
/// client) means the LSP I/O layer talks to ordinary `ChildStdin`/`ChildStdout`
/// with no awareness it's remote — the same trick the Docker spawner uses with
/// the local `docker` CLI.
///
/// This opens a separate SSH connection per server rather than multiplexing
/// through the agent: the agent's one-shot `exec` can't keep a process alive
/// with writable stdin, and abstracting `StdioChild` / the whole LSP I/O layer
/// over the agent channel would be a far larger change. The tradeoff is extra
/// SSH connections; the win is LSP that actually runs on the remote host
/// instead of the host-local fallback.
pub struct RemoteLongRunningSpawner {
    params: crate::services::remote::ConnectionParams,
    env: Arc<EnvProvider>,
    trust: Arc<WorkspaceTrust>,
}

impl RemoteLongRunningSpawner {
    /// Spawner for `params`, gated by `trust`, applying the live `env` provider
    /// (captured on the remote host) to every server it launches.
    pub fn new(
        params: crate::services::remote::ConnectionParams,
        env: Arc<EnvProvider>,
        trust: Arc<WorkspaceTrust>,
    ) -> Self {
        Self { params, env, trust }
    }

    /// Capture the active env on the *remote* host: run the provider's script
    /// through a one-shot `ssh … <script>` (raw — no env applied).
    async fn captured_env(&self) -> Vec<(String, String)> {
        let params = self.params.clone();
        self.env
            .current(move |script| async move {
                let ssh_args = build_ssh_args(&params, &script);
                let output = tokio::process::Command::new("ssh")
                    .args(&ssh_args)
                    .hide_window()
                    .output()
                    .await
                    .ok()?;
                Some(String::from_utf8_lossy(&output.stdout).into_owned())
            })
            .await
    }
}

#[async_trait::async_trait]
impl LongRunningSpawner for RemoteLongRunningSpawner {
    async fn spawn_stdio(
        &self,
        command: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: Option<&Path>,
        _limits: Option<&ProcessLimits>,
    ) -> Result<StdioChild, SpawnError> {
        // Host-side process limits don't reach a remote process (the local
        // PID is the ssh client), so `_limits` is ignored — same as Docker.
        let cwd_str = cwd.map(|p| p.to_string_lossy().into_owned());
        gate(&self.trust, command, args, cwd_str.as_deref())?;

        // Captured (provider) env first, then the per-call env so the caller
        // wins on conflict (mirrors the local layering).
        let mut merged = self.captured_env().await;
        merged.extend(env);

        let remote = build_remote_exec(&merged, cwd_str.as_deref(), command, args);
        // Recorded on the host, so stopping it reaches the server and what it
        // started: the ssh client's death does not (sshd only closes its
        // input). The login shell parses only the quoted `exec sh …` line.
        let params = self.params.clone();
        let (group, (sh, sh_args)) =
            super::HostGroup::wrap("sh", &["-c".to_string(), remote], move |script| {
                let mut a = vec!["ssh".to_string()];
                a.extend(build_ssh_args(
                    &params,
                    &format!("exec sh -c {}", shell_quote(script)),
                ));
                a
            });
        let mut line = format!("exec {}", shell_quote(&sh));
        for a in &sh_args {
            line.push(' ');
            line.push_str(&shell_quote(a));
        }
        let ssh_args = build_ssh_args(&self.params, &line);

        let mut cmd = tokio::process::Command::new("ssh");
        cmd.args(&ssh_args)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .hide_window()
            .kill_on_drop(true);

        let child = cmd
            .spawn()
            .map_err(|e| SpawnError::Process(e.to_string()))?;
        // `spawned_locally = false`: the local PID is the ssh client, not the
        // remote server, so host-only resource controls skip themselves.
        Ok(StdioChild::from_tokio_child(child, false).with_host_group(group))
    }

    async fn command_exists(&self, command: &str) -> bool {
        let captured = self.captured_env().await;
        let remote = build_remote_command_exists(&captured, command);
        let ssh_args = build_ssh_args(&self.params, &remote);
        match tokio::process::Command::new("ssh")
            .args(&ssh_args)
            .hide_window()
            .output()
            .await
        {
            Ok(output) => output.status.success(),
            Err(_) => false,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tokio::io::AsyncReadExt;

    // On non-Windows, `resolve_program` is a pure pass-through: PATH lookup
    // at spawn time already does the right thing, so the command string must
    // be returned untouched (no surprise absolute-path rewrites).
    #[cfg(not(windows))]
    #[test]
    fn resolve_program_is_passthrough_on_unix() {
        assert_eq!(
            resolve_program("typescript-language-server"),
            "typescript-language-server"
        );
        assert_eq!(resolve_program("sh"), "sh");
        assert_eq!(resolve_program(""), "");
    }

    // On Windows, an unresolvable name must fall back to itself so the spawn
    // still surfaces a meaningful "not found" error rather than a panic, while
    // a real binary resolves to a full, spawnable path.
    #[cfg(windows)]
    #[test]
    fn resolve_program_falls_back_and_resolves_on_windows() {
        assert_eq!(
            resolve_program("fresh-unlikely-binary-name-ygzu9"),
            "fresh-unlikely-binary-name-ygzu9"
        );
        // `cmd` is always present on Windows and resolves to an absolute path.
        let resolved = resolve_program("cmd");
        assert!(
            std::path::Path::new(resolved.as_ref()).is_absolute(),
            "expected an absolute path, got {resolved:?}"
        );
    }

    #[tokio::test]
    async fn test_local_spawner() {
        let spawner = LocalProcessSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let result = spawner
            .spawn("echo".to_string(), vec!["hello".to_string()], None)
            .await
            .unwrap();

        assert_eq!(result.exit_code, 0);
        assert!(result.stdout.trim() == "hello");
    }

    #[tokio::test]
    async fn test_local_spawner_stdout_to_file() {
        let spawner = LocalProcessSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let tmp =
            std::env::temp_dir().join(format!("fresh-spawner-test-{}.out", std::process::id()));
        // Best-effort cleanup of any leftover from a previous run.
        // Failure (e.g. NotFound) is fine — the spawn below will
        // create the file fresh.
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&tmp);
        let result = spawner
            .spawn_to_file(
                "echo".to_string(),
                vec!["hello-from-disk".to_string()],
                None,
                tmp.clone(),
            )
            .await
            .unwrap();

        assert_eq!(result.exit_code, 0);
        assert!(
            result.stdout.is_empty(),
            "stdout should be empty when streaming"
        );
        let contents = std::fs::read_to_string(&tmp).expect("output file should exist");
        assert_eq!(contents.trim(), "hello-from-disk");
        // Best-effort cleanup — leaving a temp file behind on
        // failure is acceptable and the next run's pre-cleanup
        // handles it.
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&tmp);
    }

    #[tokio::test]
    async fn test_local_spawner_cancellable_kill() {
        let spawner = LocalProcessSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let (kill_tx, kill_rx) = tokio::sync::oneshot::channel::<()>();

        // Start a sleep that would take 30s normally; fire kill after 100ms.
        let task = tokio::spawn(async move {
            spawner
                .spawn_cancellable(
                    "sleep".to_string(),
                    vec!["30".to_string()],
                    None,
                    None,
                    kill_rx,
                )
                .await
        });

        tokio::time::sleep(std::time::Duration::from_millis(100)).await;
        // Fire the kill. Err means the receiver was dropped (task
        // already finished), which would mean the 30s sleep returned
        // promptly on its own — impossible in this test window, but
        // not worth a panic either way; the subsequent task.await
        // surfaces any real problem.
        #[allow(clippy::let_underscore_must_use)]
        let _ = kill_tx.send(());

        let start = std::time::Instant::now();
        let result = task.await.unwrap().unwrap();
        let elapsed = start.elapsed();

        // SIGKILL'd sleep on Unix returns exit_code 137 or -1 (no code).
        // The point is we returned promptly, not after 30s.
        assert!(
            elapsed < std::time::Duration::from_secs(5),
            "kill should be prompt, took {:?}",
            elapsed
        );
        assert_ne!(result.exit_code, 0, "killed process shouldn't be exit 0");
    }

    /// A kill reaches the process on the host: the agent terminates it, so
    /// what it would have done next never happens. The hosts are Unix: the
    /// agent's `select` on pipes, and `sh`, are not on Windows.
    #[cfg(unix)]
    #[tokio::test]
    async fn test_remote_spawner_cancellable_kill() {
        let Ok(channel) = crate::services::remote::spawn_local_agent().await else {
            eprintln!("Skipping test: could not spawn the agent");
            return;
        };
        // Held for the whole test, as the authority holds it: the cancel is
        // written after the run has returned
        let spawner = RemoteProcessSpawner::new(
            channel.clone(),
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let dir = tempfile::tempdir().unwrap();
        let marker = dir.path().join("not-killed");
        let script = format!("echo started; sleep 1; touch '{}'", marker.display());
        let (kill_tx, kill_rx) = tokio::sync::oneshot::channel::<()>();
        let task = tokio::spawn(async move {
            spawner
                .spawn_cancellable(
                    "sh".to_string(),
                    vec!["-c".to_string(), script],
                    None,
                    None,
                    kill_rx,
                )
                .await
        });

        tokio::time::sleep(std::time::Duration::from_millis(200)).await;
        #[allow(clippy::let_underscore_must_use)]
        let _ = kill_tx.send(());
        let result = task.await.unwrap().unwrap();
        assert_eq!(result.exit_code, -1, "a killed run ends with -1");

        tokio::time::sleep(std::time::Duration::from_millis(1500)).await;
        assert!(!marker.exists(), "the process ran on after the kill");
        drop(channel);
    }

    /// `sh` starting two sleeps marked `a` and `b`, and waiting for them.
    #[cfg(target_os = "linux")]
    fn two_sleeps(a: u32, b: u32) -> Vec<String> {
        vec!["-c".into(), format!("sleep {a} & sleep {b}; wait")]
    }

    /// Whether both sleeps of [`two_sleeps`] are running.
    #[cfg(target_os = "linux")]
    fn sleeping(a: u32, b: u32) -> bool {
        use super::super::process_group::probe::running;
        running(&format!("sleep {a}")) && running(&format!("sleep {b}"))
    }

    /// Whether both sleeps of [`two_sleeps`] are gone.
    #[cfg(target_os = "linux")]
    fn gone(a: u32, b: u32) -> bool {
        use super::super::process_group::probe::running;
        !running(&format!("sleep {a}")) && !running(&format!("sleep {b}"))
    }

    /// A kill stops what the process started too, so its output (which
    /// those hold open) ends and the run returns.
    #[cfg(target_os = "linux")]
    #[tokio::test(flavor = "multi_thread")]
    async fn local_kill_reaches_the_process_group() {
        use super::super::process_group::probe::wait_until;
        let spawner = LocalProcessSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let (kill_tx, kill_rx) = tokio::sync::oneshot::channel::<()>();
        let task = tokio::spawn(async move {
            spawner
                .spawn_cancellable("sh".into(), two_sleeps(7341, 7342), None, None, kill_rx)
                .await
        });
        assert!(
            tokio::task::spawn_blocking(|| wait_until(|| sleeping(7341, 7342)))
                .await
                .unwrap()
        );
        kill_tx.send(()).unwrap();
        let result = tokio::time::timeout(std::time::Duration::from_secs(10), task)
            .await
            .expect("the run returns once its group is killed")
            .unwrap()
            .unwrap();
        assert_ne!(result.exit_code, 0);
        assert!(
            tokio::task::spawn_blocking(|| wait_until(|| gone(7341, 7342)))
                .await
                .unwrap()
        );
    }

    /// The agent stops a killed process's group on its host.
    #[cfg(target_os = "linux")]
    #[tokio::test(flavor = "multi_thread")]
    async fn remote_kill_reaches_the_process_group() {
        use super::super::process_group::probe::wait_until;
        let Ok(channel) = crate::services::remote::spawn_local_agent().await else {
            eprintln!("Skipping test: could not spawn the agent");
            return;
        };
        let spawner = RemoteProcessSpawner::new(
            channel.clone(),
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let (kill_tx, kill_rx) = tokio::sync::oneshot::channel::<()>();
        let task = tokio::spawn(async move {
            spawner
                .spawn_cancellable("sh".into(), two_sleeps(7351, 7352), None, None, kill_rx)
                .await
        });
        assert!(
            tokio::task::spawn_blocking(|| wait_until(|| sleeping(7351, 7352)))
                .await
                .unwrap()
        );
        kill_tx.send(()).unwrap();
        task.await.unwrap().unwrap();
        assert!(
            tokio::task::spawn_blocking(|| wait_until(|| gone(7351, 7352)))
                .await
                .unwrap()
        );
        drop(channel);
    }

    /// A long-running child is stopped with its group, by `kill` and when
    /// dropped while running.
    #[cfg(target_os = "linux")]
    #[tokio::test(flavor = "multi_thread")]
    async fn local_long_running_stops_its_group() {
        use super::super::process_group::probe::wait_until;
        let spawner = LocalLongRunningSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let mut killed = spawner
            .spawn_stdio("sh", &two_sleeps(7361, 7362), Vec::new(), None, None)
            .await
            .unwrap();
        let dropped = spawner
            .spawn_stdio("sh", &two_sleeps(7363, 7364), Vec::new(), None, None)
            .await
            .unwrap();
        assert!(tokio::task::spawn_blocking(|| wait_until(
            || sleeping(7361, 7362) && sleeping(7363, 7364)
        ))
        .await
        .unwrap());
        killed.kill().await.unwrap();
        drop(dropped);
        assert!(tokio::task::spawn_blocking(
            || wait_until(|| gone(7361, 7362) && gone(7363, 7364))
        )
        .await
        .unwrap());
    }

    #[tokio::test]
    async fn local_long_running_spawn_stdio_pipes_output() {
        let spawner = LocalLongRunningSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let mut child = spawner
            .spawn_stdio(
                "sh",
                &["-c".into(), "echo hi".into()],
                Vec::new(),
                None,
                None,
            )
            .await
            .expect("spawn succeeds");

        let mut stdout = child.take_stdout().expect("stdout piped");
        let mut buf = String::new();
        stdout.read_to_string(&mut buf).await.unwrap();
        assert_eq!(buf.trim(), "hi");

        let status = child.wait().await.unwrap();
        assert!(status.success());
        assert!(child.spawned_locally());
    }

    #[tokio::test]
    async fn local_long_running_command_exists_for_sh() {
        let spawner = LocalLongRunningSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        assert!(spawner.command_exists("sh").await);
        assert!(
            !spawner
                .command_exists("fresh-unlikely-binary-name-ygzu9")
                .await
        );
    }

    // Unix-only: the local env capture runs the recipe through a POSIX login
    // shell (`$SHELL -lc`, falling back to `/bin/sh`). On Windows there is no
    // such shell, so capture intentionally no-ops — there's nothing to assert.
    #[cfg(unix)]
    #[tokio::test]
    async fn local_spawner_applies_active_env_provider() {
        // Full local path: an active provider whose snippet exports a var →
        // captured via the login shell → injected into the spawned child.
        let env = Arc::new(EnvProvider::inactive());
        env.set("export FRESH_ENV_TEST=hi-from-provider".into(), None);
        let spawner = LocalProcessSpawner::new(env, Arc::new(WorkspaceTrust::permissive()));
        let result = spawner
            .spawn(
                "sh".into(),
                vec!["-c".into(), "printf %s \"$FRESH_ENV_TEST\"".into()],
                None,
            )
            .await
            .unwrap();
        assert_eq!(result.exit_code, 0);
        assert_eq!(result.stdout, "hi-from-provider");
    }

    #[tokio::test]
    async fn local_spawner_inactive_provider_injects_nothing() {
        let spawner = LocalProcessSpawner::new(
            Arc::new(EnvProvider::inactive()),
            Arc::new(WorkspaceTrust::permissive()),
        );
        let result = spawner
            .spawn(
                "sh".into(),
                vec!["-c".into(), "printf %s \"${FRESH_ENV_TEST:-unset}\"".into()],
                None,
            )
            .await
            .unwrap();
        assert_eq!(result.stdout, "unset");
    }

    // --- RemoteLongRunningSpawner command builders (pure, no SSH needed) ---

    #[test]
    fn shell_quote_wraps_and_escapes() {
        assert_eq!(shell_quote("abc"), "'abc'");
        assert_eq!(shell_quote("a b/c"), "'a b/c'");
        assert_eq!(shell_quote("a'b"), "'a'\\''b'");
    }

    #[test]
    fn build_remote_exec_with_cwd_and_env() {
        let env = vec![("VIRTUAL_ENV".to_string(), "/proj/.venv".to_string())];
        let s = build_remote_exec(&env, Some("/proj dir"), "python", &["x.py".to_string()]);
        assert_eq!(
            s,
            "cd '/proj dir' && exec env 'VIRTUAL_ENV=/proj/.venv' 'python' 'x.py'"
        );
    }

    /// Issue #3586: a key that isn't a shell identifier and a value with a
    /// newline reach the remote `env` as one quoted word each.
    #[test]
    fn build_remote_exec_quotes_whole_assignments() {
        let env = vec![(
            "BASH_FUNC_f%%".to_string(),
            "() {  local x=1\n}".to_string(),
        )];
        assert_eq!(
            build_remote_exec(&env, None, "tsc", &[]),
            "exec env 'BASH_FUNC_f%%=() {  local x=1\n}' 'tsc'"
        );
    }

    #[test]
    fn build_remote_command_exists_skips_non_identifier_keys() {
        let env = vec![
            ("BASH_FUNC_f%%".to_string(), "() { :; }".to_string()),
            ("PATH".to_string(), "/v/bin".to_string()),
        ];
        assert_eq!(
            build_remote_command_exists(&env, "tsc"),
            "export PATH='/v/bin'; command -v 'tsc' >/dev/null 2>&1"
        );
    }

    #[test]
    fn build_remote_exec_minimal() {
        assert_eq!(build_remote_exec(&[], None, "gopls", &[]), "exec 'gopls'");
    }

    #[test]
    fn build_remote_command_exists_exports_env() {
        let env = vec![("PATH".to_string(), "/proj/.venv/bin:/usr/bin".to_string())];
        assert_eq!(
            build_remote_command_exists(&env, "pyright"),
            "export PATH='/proj/.venv/bin:/usr/bin'; command -v 'pyright' >/dev/null 2>&1"
        );
    }

    #[test]
    fn build_ssh_args_full() {
        let params = crate::services::remote::ConnectionParams {
            user: Some("u".into()),
            host: "h".into(),
            port: Some(2222),
            identity_file: Some(std::path::PathBuf::from("/k")),
            extra_args: Vec::new(),
        };
        let a = build_ssh_args(&params, "echo hi");
        let expected: Vec<String> = [
            "-o",
            "StrictHostKeyChecking=accept-new",
            "-o",
            "BatchMode=yes",
            "-p",
            "2222",
            "-i",
            "/k",
            "u@h",
            "echo hi",
        ]
        .into_iter()
        .map(String::from)
        .collect();
        assert_eq!(a, expected);
    }

    #[test]
    fn build_ssh_args_omits_user_and_threads_extra_args() {
        // No user → bare host target; extra args land verbatim before it.
        let params = crate::services::remote::ConnectionParams {
            user: None,
            host: "h".into(),
            port: None,
            identity_file: None,
            extra_args: vec!["-J".into(), "jump".into()],
        };
        let a = build_ssh_args(&params, "echo hi");
        let expected: Vec<String> = [
            "-o",
            "StrictHostKeyChecking=accept-new",
            "-o",
            "BatchMode=yes",
            "-J",
            "jump",
            "h",
            "echo hi",
        ]
        .into_iter()
        .map(String::from)
        .collect();
        assert_eq!(a, expected);
    }

    #[test]
    fn build_ssh_terminal_args_forces_tty_and_login_shell() {
        let params = crate::services::remote::ConnectionParams {
            user: Some("u".into()),
            host: "h".into(),
            port: Some(2222),
            identity_file: Some(std::path::PathBuf::from("/k")),
            extra_args: Vec::new(),
        };
        let a = build_ssh_terminal_args(&params, Some("/proj dir"));
        let expected: Vec<String> = [
            "-t",
            "-o",
            "StrictHostKeyChecking=accept-new",
            "-p",
            "2222",
            "-i",
            "/k",
            "u@h",
            // The POSIX landing script is wrapped in `exec sh -c '…'` so a
            // non-POSIX remote login shell (fish) only parses the wrapper
            // (issue #2584). `shell_quote` re-quotes the dir's own single
            // quotes as `'\''`.
            "exec sh -c 'd='\\''/proj dir'\\''; [ -d \"$d\" ] || d=$(dirname \"$d\"); cd \"$d\" 2>/dev/null; exec ${SHELL:-/bin/sh} -l'",
        ]
        .into_iter()
        .map(String::from)
        .collect();
        assert_eq!(a, expected);
        // No BatchMode — interactive auth must be able to prompt in the PTY.
        assert!(!a.iter().any(|s| s == "BatchMode=yes"));
        // The exec tail is still the shared constant the env path rewrites,
        // now living inside the `sh -c` literal.
        assert!(a.last().unwrap().contains(SSH_EXEC_LOGIN_SHELL));
        // The whole remote command is the `sh -c` wrapper.
        assert!(a.last().unwrap().starts_with("exec sh -c '"));
    }

    #[test]
    fn ssh_remote_env_launcher_is_a_safe_single_quoted_python_oneliner() {
        use base64::{engine::general_purpose::STANDARD as BASE64, Engine};

        let recipe = "eval \"$(direnv export bash)\"";
        let launcher = ssh_remote_env_launcher(recipe);

        // Shape: replaces the login-shell exec with a python3 -c invocation.
        assert!(launcher.starts_with("exec python3 -c '"));
        assert!(launcher.ends_with('\''));
        // The python argument is a single shell-literal token: no *inner* single
        // quotes, so the user's login shell (bash/zsh/fish) passes it verbatim
        // regardless of its quoting rules.
        let inner = launcher
            .trim_start_matches("exec python3 -c '")
            .trim_end_matches('\'');
        assert!(
            !inner.contains('\''),
            "inner literal must not contain a single quote"
        );

        // The base64 blob decodes to python that embeds the recipe and splits on
        // the same sentinel the local delta capture uses.
        let b64 = inner
            .trim_start_matches("import base64;exec(base64.b64decode(\"")
            .trim_end_matches("\").decode())");
        let src = String::from_utf8(BASE64.decode(b64).unwrap()).unwrap();
        assert!(
            src.contains("direnv export bash"),
            "recipe must be embedded"
        );
        assert!(src.contains(crate::services::env_provider::DELTA_SENTINEL));
        assert!(src.contains("os.execvp"));
    }

    /// Issue #3586: run the real launcher on this host. An exported Bash
    /// function from the recipe reaches the shell it execs whole, and a value
    /// with a newline is not split into a second variable.
    #[cfg(unix)]
    #[test]
    fn ssh_launcher_carries_multiline_values_to_the_shell() {
        let have = |p: &str| {
            std::process::Command::new(p)
                .arg("--version")
                .output()
                .is_ok()
        };
        if !have("python3") || !have("bash") {
            eprintln!("skipping: python3 or bash not installed");
            return;
        }
        let tmp = tempfile::tempdir().unwrap();
        let shell = tmp.path().join("shell.sh");
        std::fs::write(
            &shell,
            // A Bash login shell, as `$SHELL` usually is. (dash would drop
            // `BASH_FUNC_demo_function%%` itself: it keeps no variable whose
            // name isn't a shell identifier.)
            "#!/usr/bin/env bash\ndemo_function; printf \"[%s][%s]\" \"$MULTI\" \"${INJECTED-unset}\"\n",
        )
        .unwrap();
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&shell, std::fs::Permissions::from_mode(0o755)).unwrap();

        let launcher = ssh_remote_env_launcher(
            "echo 'Using python=3.11'; \
             demo_function() { if true; then echo hello; fi; }; export -f demo_function; \
             export MULTI=$'line1\\nINJECTED=evil'",
        );
        let out = std::process::Command::new("sh")
            .arg("-c")
            .arg(&launcher)
            .env("SHELL", &shell)
            .output()
            .unwrap();
        assert_eq!(
            String::from_utf8_lossy(&out.stdout),
            "hello\n[line1\nINJECTED=evil][unset]",
            "stderr: {}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    #[test]
    fn ssh_launcher_embeds_recipes_with_quotes_safely() {
        // A recipe containing single quotes must not break the outer literal.
        let recipe = "export X='a b'; source ./.venv/bin/activate";
        let launcher = ssh_remote_env_launcher(recipe);
        let inner = launcher
            .trim_start_matches("exec python3 -c '")
            .trim_end_matches('\'');
        assert!(
            !inner.contains('\''),
            "recipe quotes must be base64-encapsulated, never leak into the literal"
        );
    }

    /// Regression for #2584: the SSH integrated terminal broke when the remote
    /// account's login shell was fish, because `ssh host <cmd>` hands `<cmd>` to
    /// that login shell and the POSIX landing script (`d=…`, `${SHELL:-…}`) is
    /// not valid fish (`Unsupported use of '='`). The command is now wrapped in
    /// `exec sh -c '<literal>'`, which every shell parses. Runs the *real*
    /// generated command through `fish --no-execute` (parse-only). Skips when
    /// fish isn't installed, mirroring the sshd-based integration test.
    #[cfg(target_os = "linux")]
    #[test]
    fn ssh_terminal_command_parses_under_a_fish_login_shell() {
        let Ok(fish) = which::which("fish") else {
            eprintln!("skipping: fish not installed");
            return;
        };
        // `fish --no-execute` is a parse-only syntax check: it exits non-zero
        // on a parse error like the reported `Unsupported use of '='`.
        let parses = |cmd: &str| {
            std::process::Command::new(&fish)
                .args(["--no-execute", "-c", cmd])
                .output()
                .expect("run fish")
                .status
                .success()
        };

        // Control: the bare POSIX landing script (the pre-fix shape) is exactly
        // what fish rejects — this is the bug being fixed.
        assert!(
            !parses("d='/proj'; cd \"$d\"; exec ${SHELL:-/bin/sh} -l"),
            "control: a bare POSIX command must be rejected by fish"
        );

        let params = crate::services::remote::ConnectionParams {
            user: Some("u".into()),
            host: "h".into(),
            port: None,
            identity_file: None,
            extra_args: Vec::new(),
        };
        // The real generated command — with a space in the path, exercising the
        // nested single-quoting — parses cleanly under fish.
        let remote_cmd = build_ssh_terminal_args(&params, Some("/proj dir"))
            .pop()
            .unwrap();
        assert!(
            parses(&remote_cmd),
            "generated SSH terminal command must parse under fish: {remote_cmd}"
        );

        // The env-activation variant also parses: the launcher (which itself
        // contains single quotes) is spliced into the `sh -c` literal exactly
        // as `apply_remote_terminal_env` does, re-quoting `'` as `'\''`.
        let launcher =
            ssh_remote_env_launcher("eval \"$(direnv export bash)\"").replace('\'', "'\\''");
        let with_env = remote_cmd.replace(SSH_EXEC_LOGIN_SHELL, &launcher);
        assert!(
            parses(&with_env),
            "env-activation SSH terminal command must parse under fish: {with_env}"
        );
    }

    #[test]
    fn build_ssh_terminal_args_without_dir_skips_cd() {
        let params = crate::services::remote::ConnectionParams {
            user: Some("u".into()),
            host: "h".into(),
            port: None,
            identity_file: None,
            extra_args: Vec::new(),
        };
        let a = build_ssh_terminal_args(&params, None);
        assert_eq!(
            a,
            vec![
                "-t",
                "-o",
                "StrictHostKeyChecking=accept-new",
                "u@h",
                // No cd hop, but still `sh -c`-wrapped so a non-POSIX login
                // shell can parse it (issue #2584).
                "exec sh -c 'exec ${SHELL:-/bin/sh} -l'",
            ]
        );
        // Empty dir is treated the same as no dir.
        assert_eq!(build_ssh_terminal_args(&params, Some("")), a);
    }

    #[test]
    fn build_ssh_agent_terminal_args_runs_agent_in_remote_workspace() {
        let params = crate::services::remote::ConnectionParams {
            user: Some("u".into()),
            host: "h".into(),
            port: Some(2222),
            identity_file: Some(std::path::PathBuf::from("/k")),
            extra_args: Vec::new(),
        };
        let argv = vec![
            "claude".to_string(),
            "--resume".to_string(),
            "u-1".to_string(),
        ];
        let a = build_ssh_agent_terminal_args(&params, Some("/srv/proj"), &argv);

        // Same ssh head as the bare terminal: -t, StrictHostKeyChecking, port,
        // identity, then the target.
        assert_eq!(
            &a[..8],
            &[
                "-t",
                "-o",
                "StrictHostKeyChecking=accept-new",
                "-p",
                "2222",
                "-i",
                "/k",
                "u@h",
            ]
        );
        let remote_cmd = a.last().unwrap();
        // Lands in the workspace before exec'ing the agent.
        assert!(remote_cmd.contains("cd \"$d\"") && remote_cmd.contains("'/srv/proj'"));
        // Hands the agent to a remote *login* shell so its PATH resolves it,
        // then execs the (quoted) agent argv.
        assert!(remote_cmd.contains("exec ${SHELL:-/bin/sh} -lc "));
        assert!(
            remote_cmd.contains("claude")
                && remote_cmd.contains("--resume")
                && remote_cmd.contains("u-1")
        );
    }

    #[test]
    fn build_ssh_agent_terminal_args_quotes_args_with_spaces() {
        // An argv token containing a space (or shell metacharacter) must be
        // POSIX-quoted so the remote shell parses it as a single argument
        // rather than splitting it.
        let params = crate::services::remote::ConnectionParams {
            user: None,
            host: "h".into(),
            port: None,
            identity_file: None,
            extra_args: Vec::new(),
        };
        let argv = vec!["agent".to_string(), "a b".to_string()];
        let remote_cmd = build_ssh_agent_terminal_args(&params, None, &argv)
            .pop()
            .unwrap();
        // The space-containing token appears single-quoted, never bare.
        assert!(remote_cmd.contains("'a b'"));
    }

    #[test]
    fn build_kube_agent_terminal_args_runs_agent_in_pod_workspace() {
        let target = crate::services::remote::KubeTarget {
            context: None,
            namespace: "dev".into(),
            pod: "pod-1".into(),
            container: None,
            workspace: Some("/workspace".into()),
        };
        let argv = vec![
            "claude".to_string(),
            "--resume".to_string(),
            "u-1".to_string(),
        ];
        let a = build_kube_agent_terminal_args(&target, &[], &argv);
        // `kubectl exec -it … -- sh -lc '<remote_cmd>'`.
        assert_eq!(a[0], "exec");
        assert!(a.contains(&"-it".to_string()));
        assert!(a.contains(&"sh".to_string()) && a.contains(&"-lc".to_string()));
        let remote_cmd = a.last().unwrap();
        assert!(remote_cmd.contains("cd \"$d\"") && remote_cmd.contains("'/workspace'"));
        assert!(remote_cmd.contains("exec ${SHELL:-/bin/sh} -lc "));
        assert!(remote_cmd.contains("claude"));
    }

    #[test]
    fn build_kube_terminal_args_allocates_tty_and_pins_cwd() {
        let target = crate::services::remote::KubeTarget {
            context: Some("prod".into()),
            namespace: "dev".into(),
            pod: "pod-1".into(),
            container: Some("app".into()),
            workspace: Some("/workspace".into()),
        };
        let a = build_kube_terminal_args(&target, &[]);
        let expected: Vec<String> = [
            "--context",
            "prod",
            "exec",
            "-it",
            "-n",
            "dev",
            "-c",
            "app",
            "pod-1",
            "--",
            "sh",
            "-lc",
            "d='/workspace'; [ -d \"$d\" ] || d=$(dirname \"$d\"); cd \"$d\" 2>/dev/null; exec ${SHELL:-/bin/sh} -l",
        ]
        .into_iter()
        .map(String::from)
        .collect();
        assert_eq!(a, expected);
    }

    #[test]
    fn build_kube_terminal_args_exports_base_env_before_login_shell() {
        let target = crate::services::remote::KubeTarget {
            context: None,
            namespace: "dev".into(),
            pod: "pod-1".into(),
            container: None,
            workspace: None,
        };
        let base_env = vec![
            ("VIRTUAL_ENV".to_string(), "/c/.venv".to_string()),
            ("MSG".to_string(), "a b".to_string()),
        ];
        let a = build_kube_terminal_args(&target, &base_env);
        // The in-pod env probe is exported (POSIX-quoted) inside the sh -lc
        // wrapper, before handing off to the login shell.
        assert_eq!(
            a.last().unwrap(),
            "export VIRTUAL_ENV='/c/.venv'; export MSG='a b'; exec ${SHELL:-/bin/sh} -l"
        );
    }

    #[test]
    fn build_kube_terminal_args_without_workspace_skips_cd() {
        let target = crate::services::remote::KubeTarget {
            context: None,
            namespace: "dev".into(),
            pod: "pod-1".into(),
            container: None,
            workspace: None,
        };
        let a = build_kube_terminal_args(&target, &[]);
        assert_eq!(
            a,
            vec![
                "exec",
                "-it",
                "-n",
                "dev",
                "pod-1",
                "--",
                "sh",
                "-lc",
                "exec ${SHELL:-/bin/sh} -l",
            ]
        );
    }
}
