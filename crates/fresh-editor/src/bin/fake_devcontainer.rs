//! A fake `devcontainer` and `docker` CLI for Fresh's dev-container tests,
//! the same program on every platform, Windows included.
//!
//! One binary with two personalities, chosen by the name it is run under:
//! put copies (or links) named `devcontainer` and `docker` first on `PATH`.
//! It needs no Docker daemon, no Node and no images. A "container" is a
//! directory of state files, and `docker exec` runs its command on this
//! computer, in a POSIX userland: the system's on Unix, the one named by
//! `FAKE_DC_POSIX_BIN` on Windows (Git for Windows' `usr\bin`), the way a
//! real dev container is Linux whatever the host is.
//!
//! State lives under `FAKE_DEVCONTAINER_STATE`:
//!
//! ```text
//! last_id                    id of the container the last `up` returned
//! exec_history               one line per `docker exec`: id \t -e pairs \t argv
//! up_history                 one line per `devcontainer up`: its arguments, \t-separated
//! up_heartbeat               a count `up` raises every 50 ms while it hangs
//! up_pid                     the process id of an `up` that hangs
//! probe_response             what the userEnvProbe exec prints, if present
//! container_fs/<abs path>    files `docker exec <id> cat <abs path>` reads
//! containers/<id>/workspace  host workspace folder
//!                 status     running | stopped
//!                 created_at seconds since the epoch
//!                 remote_user, remote_workspace, container_env, ports, logs
//!                 mounts     the workspace's bind mount: source \t target
//! ```
//!
//! Knobs for `devcontainer up` (environment variables):
//!
//! | Variable | Effect |
//! |---|---|
//! | `FAKE_DC_UP_DELAY_MS` | Sleep after each progress line (default 150). |
//! | `FAKE_DC_UP_LINES` | Number of "pulling layers" lines (default 6). |
//! | `FAKE_DC_UP_FAIL=1` | Fail with `error: <reason>` on stderr. |
//! | `FAKE_DC_UP_FAIL_REASON` | The reason (default `image not found: ubuntu:bogus`). |
//! | `FAKE_DC_UP_FAIL_SILENT=1` | Fail at once, printing nothing (as a CLI killed does). |
//! | `FAKE_DC_UP_HANG=1` | Never finish (for cancel tests), counting in `up_heartbeat`. |
//! | `FAKE_DC_UP_HANG_AFTER_LINES=1` | With `FAKE_DC_UP_HANG`, print the layer lines first. |
//! | `FAKE_DC_UP_BAD_JSON=1` | Print a result line that is not JSON. |
//! | `FAKE_DC_UP_NO_CONTAINER_ID=1` | Leave `containerId` out of the result. |
//! | `FAKE_DC_REMOTE_USER` | `remoteUser` (empty for none); default from the config. |
//! | `FAKE_DC_REMOTE_WORKSPACE` | `remoteWorkspaceFolder` (default `/workspaces/<name>`). |
//! | `FAKE_DC_CONTAINER_ENV` | Extra `K=V;K=V` container env. |
//! | `FAKE_DC_PORTS` | Comma-separated ports `docker port` reports. |
//! | `FAKE_DC_CONTAINER_ID` | The `containerId` to report, e.g. a real container's, for a test that runs the real `docker` against it. |
//! | `FAKE_DC_VM_MOUNT_SOURCES=1` | `docker inspect` reports each mount's source in `Mounts` as Docker Desktop's VM path (`/run/desktop/mnt/host/...`); `HostConfig` keeps the client's. |
//!
//! For `docker exec`, `FAKE_DC_STRICT_CWD=1` resolves `-w` through the
//! workspace mount, rejecting the host-only path and missing directories.
//! The exec'd command sees
//! `FAKE_DC_USER`, `FAKE_DC_CONTAINER_ID` and `FAKE_DC_REQUESTED_CWD`.

use std::ffi::OsString;
use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, ExitCode, Stdio};
use std::time::{Duration, SystemTime, UNIX_EPOCH};

/// What `devcontainer up` prints for a missing state variable and the like.
fn fail(code: u8, message: &str) -> ExitCode {
    eprintln!("{message}");
    ExitCode::from(code)
}

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().collect();
    let personality = args
        .first()
        .map(|a| {
            Path::new(a)
                .file_stem()
                .map(|s| s.to_string_lossy().to_lowercase())
                .unwrap_or_default()
        })
        .unwrap_or_default();
    let rest = &args[1..];
    match personality.as_str() {
        "devcontainer" => devcontainer(rest),
        "docker" => docker(rest),
        other => fail(
            64,
            &format!("fake-devcontainer: run me as `devcontainer` or `docker`, not `{other}`"),
        ),
    }
}

// =============================================================================
// State
// =============================================================================

fn state_dir() -> Result<PathBuf, String> {
    match std::env::var_os("FAKE_DEVCONTAINER_STATE") {
        Some(dir) if !dir.is_empty() => Ok(PathBuf::from(dir)),
        _ => Err("fake-devcontainer: FAKE_DEVCONTAINER_STATE is not set".to_string()),
    }
}

fn containers_dir(state: &Path) -> PathBuf {
    state.join("containers")
}

fn read_trimmed(path: &Path) -> Option<String> {
    fs::read_to_string(path)
        .ok()
        .map(|s| s.trim_end_matches(['\n', '\r']).to_string())
}

fn write_line(path: &Path, value: &str) -> io::Result<()> {
    fs::write(path, format!("{value}\n"))
}

fn now_secs() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0)
}

/// The most recently created running container for `workspace`.
fn find_running_container(state: &Path, workspace: &str) -> Option<String> {
    let mut best: Option<(u64, String)> = None;
    for entry in fs::read_dir(containers_dir(state)).ok()?.flatten() {
        let dir = entry.path();
        if read_trimmed(&dir.join("workspace")).as_deref() != Some(workspace) {
            continue;
        }
        if read_trimmed(&dir.join("status")).as_deref() != Some("running") {
            continue;
        }
        let created: u64 = read_trimmed(&dir.join("created_at"))
            .and_then(|s| s.parse().ok())
            .unwrap_or(0);
        if best.as_ref().is_none_or(|(ts, _)| created > *ts) {
            best = Some((created, entry.file_name().to_string_lossy().into_owned()));
        }
    }
    best.map(|(_, id)| id)
}

fn sleep_ms(ms: u64) {
    if ms > 0 {
        std::thread::sleep(Duration::from_millis(ms));
    }
}

fn env_flag(name: &str) -> bool {
    std::env::var(name).is_ok_and(|v| v == "1")
}

// =============================================================================
// The POSIX userland commands run in
// =============================================================================

/// The `PATH` for a "container" command: on Windows the POSIX userland
/// (`FAKE_DC_POSIX_BIN`) ahead of this computer's `PATH`; elsewhere none,
/// so the command inherits this process's.
fn container_path() -> Result<Option<OsString>, String> {
    if cfg!(windows) {
        let posix = std::env::var_os("FAKE_DC_POSIX_BIN")
            .filter(|p| !p.is_empty())
            .ok_or("fake-devcontainer: FAKE_DC_POSIX_BIN must name a POSIX userland on Windows")?;
        let host = std::env::var_os("PATH").unwrap_or_default();
        let mut joined = posix;
        joined.push(";");
        joined.push(host);
        Ok(Some(joined))
    } else {
        Ok(None)
    }
}

/// `argv` run the way a Linux container would: directly on Unix, through
/// the userland's `sh` on Windows (which also runs shebang scripts).
fn container_command(argv: &[String]) -> Result<Command, String> {
    let mut cmd = if cfg!(windows) {
        let mut c = Command::new("sh");
        c.arg("-c").arg("exec \"$@\"").arg("sh").args(argv);
        c
    } else {
        let mut c = Command::new(&argv[0]);
        c.args(&argv[1..]);
        c
    };
    if let Some(path) = container_path()? {
        cmd.env("PATH", path);
    }
    Ok(cmd)
}

/// Keep this process's stdout and stderr out of the processes it starts
/// from here on. On Windows a child inherits every inheritable handle, not
/// just its own three: a background hook given null output still held
/// `up`'s output pipes, so whoever read `up` (the editor) waited for the
/// hook to finish before it saw `up` end. Unix closes them on exec already.
#[cfg(windows)]
fn keep_own_output_from_children() {
    use std::os::windows::io::AsRawHandle;
    use windows_sys::Win32::Foundation::{SetHandleInformation, HANDLE_FLAG_INHERIT};
    for handle in [io::stdout().as_raw_handle(), io::stderr().as_raw_handle()] {
        if !handle.is_null() {
            // SAFETY: a handle this process owns for its whole life; only
            // its inherit flag changes. A failure leaves it inheritable,
            // which costs only the wait described above.
            unsafe {
                SetHandleInformation(handle, HANDLE_FLAG_INHERIT, 0);
            }
        }
    }
}

#[cfg(not(windows))]
fn keep_own_output_from_children() {}

fn shell_command(script: &str) -> Result<Command, String> {
    container_command(&["sh".to_string(), "-c".to_string(), script.to_string()])
}

// =============================================================================
// devcontainer
// =============================================================================

fn devcontainer(args: &[String]) -> ExitCode {
    let Some(sub) = args.first() else {
        return fail(
            64,
            "usage: devcontainer up|read-configuration|reset|--version",
        );
    };
    let rest = &args[1..];
    let result = match sub.as_str() {
        "up" => cmd_up(rest),
        "read-configuration" => {
            println!("{{\"configuration\":{{}},\"workspace\":{{}}}}");
            Ok(ExitCode::SUCCESS)
        }
        "reset" => cmd_reset(),
        "--version" => {
            println!("0.0.0-fake");
            Ok(ExitCode::SUCCESS)
        }
        "--help" | "-h" | "help" => {
            eprintln!(
                "fake devcontainer CLI: up --workspace-folder <path> [--remove-existing-container]"
            );
            Ok(ExitCode::SUCCESS)
        }
        other => Err(format!(
            "fake-devcontainer: unsupported subcommand: {other}"
        )),
    };
    result.unwrap_or_else(|e| fail(64, &e))
}

fn cmd_reset() -> Result<ExitCode, String> {
    let state = state_dir()?;
    let _ = fs::remove_dir_all(containers_dir(&state));
    let _ = fs::remove_file(state.join("last_id"));
    fs::create_dir_all(containers_dir(&state)).map_err(|e| e.to_string())?;
    eprintln!("fake-devcontainer: reset {}", state.display());
    Ok(ExitCode::SUCCESS)
}

/// The workspace's devcontainer.json, parsed as JSONC.
fn read_config(workspace: &Path) -> Option<serde_json::Value> {
    [
        workspace.join(".devcontainer").join("devcontainer.json"),
        workspace.join(".devcontainer.json"),
    ]
    .into_iter()
    .find_map(|path| {
        let text = fs::read_to_string(path).ok()?;
        jsonc_parser::parse_to_serde_value(&text, &Default::default()).ok()
    })
}

fn config_string(config: Option<&serde_json::Value>, field: &str) -> Option<String> {
    config?
        .get(field)?
        .as_str()
        .filter(|s| !s.is_empty())
        .map(str::to_string)
}

/// Progress goes to stderr and to the container's `logs` file.
struct Progress {
    logs: PathBuf,
    delay_ms: u64,
}

impl Progress {
    fn emit(&self, line: &str) {
        eprintln!("{line}");
        if let Ok(mut f) = fs::OpenOptions::new()
            .append(true)
            .create(true)
            .open(&self.logs)
        {
            let _ = writeln!(f, "{line}");
        }
    }

    fn pause(&self) {
        sleep_ms(self.delay_ms);
    }
}

fn cmd_up(args: &[String]) -> Result<ExitCode, String> {
    let mut workspace: Option<String> = None;
    let mut remove_existing = false;
    let mut i = 0;
    while i < args.len() {
        let arg = &args[i];
        if arg == "--workspace-folder" {
            workspace = args.get(i + 1).cloned();
            i += 2;
        } else if let Some(value) = arg.strip_prefix("--workspace-folder=") {
            workspace = Some(value.to_string());
            i += 1;
        } else if arg == "--remove-existing-container" {
            remove_existing = true;
            i += 1;
        } else if matches!(
            arg.as_str(),
            "--id-label" | "--mount-workspace-git-root" | "--config" | "--override-config"
        ) {
            i += 2;
        } else {
            // Forgiving about everything else, as the real CLI accepts dozens.
            i += 1;
        }
    }
    let Some(workspace) = workspace.filter(|w| !w.is_empty()) else {
        return Err("fake-devcontainer: --workspace-folder is required".to_string());
    };

    let state = state_dir()?;
    fs::create_dir_all(containers_dir(&state)).map_err(|e| e.to_string())?;
    if let Ok(mut f) = fs::OpenOptions::new()
        .append(true)
        .create(true)
        .open(state.join("up_history"))
    {
        let _ = writeln!(f, "{}", args.join("\t"));
    }
    let delay_ms: u64 = std::env::var("FAKE_DC_UP_DELAY_MS")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(150);
    let lines: u32 = std::env::var("FAKE_DC_UP_LINES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(6);

    if remove_existing {
        if let Some(existing) = find_running_container(&state, &workspace) {
            let _ = write_line(
                &containers_dir(&state).join(&existing).join("status"),
                "stopped",
            );
            eprintln!("stopping existing container {existing}");
            sleep_ms(delay_ms);
        }
    }
    let reused = if remove_existing {
        None
    } else {
        find_running_container(&state, &workspace)
    };
    let container_id = match (std::env::var("FAKE_DC_CONTAINER_ID"), &reused) {
        (Ok(id), _) if !id.is_empty() => id,
        (_, Some(id)) => {
            eprintln!("reusing container {id}");
            sleep_ms(delay_ms);
            id.clone()
        }
        (_, None) => uuid::Uuid::new_v4().simple().to_string()[..12].to_string(),
    };

    let cdir = containers_dir(&state).join(&container_id);
    fs::create_dir_all(&cdir).map_err(|e| e.to_string())?;
    let io = |r: io::Result<()>| r.map_err(|e| e.to_string());
    io(write_line(&cdir.join("workspace"), &workspace))?;
    io(write_line(
        &cdir.join("created_at"),
        &now_secs().to_string(),
    ))?;
    io(write_line(&cdir.join("status"), "running"))?;

    let workspace_path = PathBuf::from(&workspace);
    let config = read_config(&workspace_path);

    // `remoteUser` per spec: the config's `remoteUser`, else its
    // `containerUser`, else none. `FAKE_DC_REMOTE_USER` overrides (empty
    // for none).
    let remote_user = match std::env::var("FAKE_DC_REMOTE_USER") {
        Ok(v) => v,
        Err(_) => config_string(config.as_ref(), "remoteUser")
            .or_else(|| config_string(config.as_ref(), "containerUser"))
            .unwrap_or_default(),
    };
    io(write_line(&cdir.join("remote_user"), &remote_user))?;

    let remote_workspace = match std::env::var("FAKE_DC_REMOTE_WORKSPACE") {
        Ok(v) => v,
        Err(_) => format!(
            "/workspaces/{}",
            workspace_path
                .file_name()
                .map(|n| n.to_string_lossy().into_owned())
                .unwrap_or_default()
        ),
    };
    io(write_line(
        &cdir.join("remote_workspace"),
        &remote_workspace,
    ))?;

    // The workspace's bind mount, as the CLI makes it: the config's
    // `workspaceMount` (its `${localWorkspaceFolder}` filled in), else the
    // folder at `remoteWorkspaceFolder`. `docker inspect` reports it.
    let basename = workspace_path
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_default();
    let (mount_source, mount_target) = config_string(config.as_ref(), "workspaceMount")
        .and_then(|spec| {
            let field = |names: &[&str]| {
                spec.split(',').find_map(|kv| {
                    let (k, v) = kv.split_once('=')?;
                    names.contains(&k.trim()).then(|| v.trim().to_string())
                })
            };
            let source = field(&["source", "src"])?
                .replace("${localWorkspaceFolderBasename}", &basename)
                .replace("${localWorkspaceFolder}", &workspace);
            Some((source, field(&["target", "destination", "dst"])?))
        })
        .unwrap_or_else(|| (workspace.clone(), remote_workspace.clone()));
    io(fs::write(
        cdir.join("mounts"),
        format!("{mount_source}\t{mount_target}\n"),
    ))?;

    // `containerEnv`, replayed into every `docker exec` and lifecycle hook.
    let mut container_env: Vec<(String, String)> = Vec::new();
    if let Some(obj) = config
        .as_ref()
        .and_then(|c| c.get("containerEnv"))
        .and_then(|v| v.as_object())
    {
        for (k, v) in obj {
            if let Some(v) = v.as_str() {
                container_env.push((k.clone(), v.to_string()));
            }
        }
    }
    if let Ok(extra) = std::env::var("FAKE_DC_CONTAINER_ENV") {
        for kv in extra.split(';').filter(|kv| !kv.is_empty()) {
            if let Some((k, v)) = kv.split_once('=') {
                container_env.push((k.to_string(), v.to_string()));
            }
        }
    }
    let env_text: String = container_env
        .iter()
        .map(|(k, v)| format!("{k}={v}\n"))
        .collect();
    io(fs::write(cdir.join("container_env"), env_text))?;

    let mut ports = String::new();
    if let Ok(list) = std::env::var("FAKE_DC_PORTS") {
        for (n, port) in list.split(',').filter(|p| !p.is_empty()).enumerate() {
            ports.push_str(&format!("{port}/tcp -> 0.0.0.0:{}\n", 32768 + n));
        }
    }
    io(fs::write(cdir.join("ports"), ports))?;

    io(fs::write(cdir.join("logs"), ""))?;
    if env_flag("FAKE_DC_UP_FAIL_SILENT") {
        let _ = write_line(&cdir.join("status"), "stopped");
        return Ok(ExitCode::from(1));
    }
    let progress = Progress {
        logs: cdir.join("logs"),
        delay_ms,
    };
    progress.emit("[+] Building 0.0s ...");
    progress.pause();
    progress.emit("[+] Building 0.5s ...   resolving image");
    progress.pause();

    if env_flag("FAKE_DC_UP_HANG") {
        if env_flag("FAKE_DC_UP_HANG_AFTER_LINES") {
            for n in 1..=lines {
                progress.emit(&format!(
                    "[+] Building {:.1}s ...   pulling layers ({n}/{lines})",
                    f64::from(n) * 0.7 + 1.0
                ));
                progress.pause();
            }
        }
        progress.emit("[+] Hanging on purpose for cancel test (FAKE_DC_UP_HANG=1)");
        // A count that goes on rising while this process lives, so a test
        // can tell a stopped `up` from one still running.
        let _ = fs::write(state.join("up_pid"), std::process::id().to_string());
        let heartbeat = state.join("up_heartbeat");
        let mut n: u64 = 0;
        loop {
            let _ = fs::write(&heartbeat, n.to_string());
            n += 1;
            std::thread::sleep(Duration::from_millis(50));
        }
    }

    for n in 1..=lines {
        progress.emit(&format!(
            "[+] Building {:.1}s ...   pulling layers ({n}/{lines})",
            f64::from(n) * 0.7 + 1.0
        ));
        progress.pause();
    }

    if env_flag("FAKE_DC_UP_FAIL") {
        let reason = std::env::var("FAKE_DC_UP_FAIL_REASON")
            .unwrap_or_else(|_| "image not found: ubuntu:bogus".to_string());
        progress.emit(&format!("error: {reason}"));
        let _ = write_line(&cdir.join("status"), "stopped");
        return Ok(ExitCode::from(1));
    }

    progress.emit(&format!("[+] Starting container {container_id}"));
    progress.pause();

    // The hooks the CLI runs in the container, in spec order, string form
    // only (as the bash fake did). Up to and including `waitFor` (default
    // `updateContentCommand`) they block `up`. The rest run after `up`
    // returns, still one after another in spec order, each only if the one
    // before succeeded: one background shell runs them all.
    if let Some(config) = config.as_ref() {
        let wait_for = config_string(Some(config), "waitFor")
            .unwrap_or_else(|| "updateContentCommand".to_string());
        let mut blocking = true;
        let mut deferred: Vec<String> = Vec::new();
        for hook in [
            "onCreateCommand",
            "updateContentCommand",
            "postCreateCommand",
            "postStartCommand",
            "postAttachCommand",
        ] {
            if let Some(script) = config_string(Some(config), hook) {
                if blocking {
                    progress.emit(&format!("[+] Running {hook}"));
                    let status = shell_command(&script)?
                        .current_dir(&workspace_path)
                        .envs(container_env.iter().cloned())
                        .stdin(Stdio::null())
                        .stdout(io::stderr())
                        .status()
                        .map_err(|e| format!("fake-devcontainer: running {hook}: {e}"))?;
                    if !status.success() {
                        progress.emit(&format!("error: {hook} exited non-zero"));
                        let _ = write_line(&cdir.join("status"), "stopped");
                        return Ok(ExitCode::from(1));
                    }
                } else {
                    progress.emit(&format!("[+] Backgrounding {hook} (waitFor={wait_for})"));
                    deferred.push(format!("( {script}\n)"));
                }
                progress.pause();
            }
            if hook == wait_for {
                blocking = false;
            }
        }
        if !deferred.is_empty() {
            // Not waited for: it outlives `up`, as the real CLI's does.
            keep_own_output_from_children();
            let _ = shell_command(&deferred.join(" && "))?
                .current_dir(&workspace_path)
                .envs(container_env.iter().cloned())
                .stdin(Stdio::null())
                .stdout(Stdio::null())
                .stderr(Stdio::null())
                .spawn();
        }
    }

    io(write_line(&state.join("last_id"), &container_id))?;

    if env_flag("FAKE_DC_UP_BAD_JSON") {
        println!("{{ this is not valid json");
        return Ok(ExitCode::SUCCESS);
    }
    let mut result = serde_json::Map::new();
    result.insert("outcome".into(), "success".into());
    if !env_flag("FAKE_DC_UP_NO_CONTAINER_ID") {
        result.insert("containerId".into(), container_id.clone().into());
    }
    if !remote_user.is_empty() {
        result.insert("remoteUser".into(), remote_user.into());
    }
    result.insert("remoteWorkspaceFolder".into(), remote_workspace.into());
    println!("{}", serde_json::Value::Object(result));
    Ok(ExitCode::SUCCESS)
}

// =============================================================================
// docker
// =============================================================================

fn docker(args: &[String]) -> ExitCode {
    let Some(sub) = args.first() else {
        return fail(
            64,
            "usage: docker exec|logs|port|inspect|stop|info|version|ps",
        );
    };
    let rest = &args[1..];
    let result = match sub.as_str() {
        "exec" => cmd_exec(rest),
        "logs" => cmd_logs(rest),
        "port" => cmd_port(rest),
        "inspect" => cmd_inspect(rest),
        "stop" => cmd_stop(rest),
        "info" => {
            println!("Client: fake-docker\n Version: 0.0.0\nServer: fake-docker");
            Ok(ExitCode::SUCCESS)
        }
        "version" | "--version" => {
            println!("fake-docker 0.0.0");
            Ok(ExitCode::SUCCESS)
        }
        "ps" => cmd_ps(),
        "--help" | "-h" | "help" => {
            eprintln!("fake docker CLI: exec, logs, port, stop, info, version, ps");
            Ok(ExitCode::SUCCESS)
        }
        other => Err(format!("fake-docker: unsupported subcommand: {other}")),
    };
    result.unwrap_or_else(|e| fail(64, &e))
}

fn read_env_file(path: &Path) -> Vec<(String, String)> {
    fs::read_to_string(path)
        .unwrap_or_default()
        .lines()
        .filter_map(|line| line.split_once('='))
        .map(|(k, v)| (k.to_string(), v.to_string()))
        .collect()
}

/// The userEnvProbe exec: plain `bash <flags> -c env`, or `-c` followed by
/// the plugin's env-dump script (lib/env_dump.ts). Answered from
/// `probe_response` so tests do not depend on the host's bash. A probe
/// wrapped in `env K=V …` is not this shape and runs for real.
fn is_env_probe(argv: &[String]) -> bool {
    if argv.len() < 2 || argv[0] != "bash" {
        return false;
    }
    let last = &argv[argv.len() - 1];
    let before = &argv[argv.len() - 2];
    before == "-c" && (last == "env" || last.contains("__FRESH_ENV_DUMP_"))
}

fn cmd_exec(args: &[String]) -> Result<ExitCode, String> {
    let mut user = String::new();
    let mut workdir = String::new();
    let mut env_pairs: Vec<String> = Vec::new();
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "-i" | "-t" | "-it" | "-ti" => i += 1,
            "-u" => {
                user = args.get(i + 1).cloned().unwrap_or_default();
                i += 2;
            }
            "-w" => {
                workdir = args.get(i + 1).cloned().unwrap_or_default();
                i += 2;
            }
            "-e" => {
                env_pairs.push(args.get(i + 1).cloned().unwrap_or_default());
                i += 2;
            }
            "--" => {
                i += 1;
                break;
            }
            _ => break,
        }
    }
    let Some(container_id) = args.get(i).cloned() else {
        return Err("fake-docker exec: missing container id".to_string());
    };
    let argv: Vec<String> = args[i + 1..].to_vec();
    if argv.is_empty() {
        return Err("fake-docker exec: missing command".to_string());
    }

    let state = state_dir()?;
    let cdir = containers_dir(&state).join(&container_id);

    // What reached the "container", for tests to assert on.
    if let Ok(mut f) = fs::OpenOptions::new()
        .append(true)
        .create(true)
        .open(state.join("exec_history"))
    {
        let _ = writeln!(
            f,
            "{container_id}\t{}\t{}",
            env_pairs.join(";"),
            argv.join(" ")
        );
    }

    if is_env_probe(&argv) {
        match fs::read_to_string(state.join("probe_response")) {
            Ok(text) => print!("{text}"),
            Err(_) => print!(
                "PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin\nHOME=/root\nLANG=C.UTF-8\n"
            ),
        }
        return Ok(ExitCode::SUCCESS);
    }

    // `cat <abs path>…` reads `container_fs/<abs path>` when every file is
    // stashed there: the container's own files, which need not exist here.
    if argv[0] == "cat" && argv.len() >= 2 {
        let stash = state.join("container_fs");
        let stashed: Option<Vec<PathBuf>> = argv[1..]
            .iter()
            .map(|p| {
                let rel = p.strip_prefix('/')?;
                let file = stash.join(rel);
                file.is_file().then_some(file)
            })
            .collect();
        if let Some(files) = stashed {
            let mut out = io::stdout().lock();
            for file in files {
                let bytes = fs::read(&file).map_err(|e| e.to_string())?;
                out.write_all(&bytes).map_err(|e| e.to_string())?;
            }
            return Ok(ExitCode::SUCCESS);
        }
    }

    // Keep the requested -w visible to probes even when the command runs
    // in the corresponding directory on this computer.
    let strict = env_flag("FAKE_DC_STRICT_CWD");
    let mut dir = PathBuf::from(&workdir);
    if workdir.is_empty() {
        if let Some(ws) = read_trimmed(&cdir.join("workspace")) {
            dir = PathBuf::from(ws);
        }
    } else if strict {
        let mounts = fs::read_to_string(cdir.join("mounts")).map_err(|e| e.to_string())?;
        for mount in mounts.lines() {
            let Some((source, target)) = mount.split_once('\t') else {
                continue;
            };
            if let Ok(relative) = dir.strip_prefix(target) {
                dir = Path::new(source).join(relative);
                break;
            }
            if dir.starts_with(source) {
                return Err(format!(
                    "fake-docker exec: -w '{workdir}' is not visible in the container (mount: {source} -> {target})"
                ));
            }
        }
    }
    let mut cmd = container_command(&argv)?;
    if !dir.as_os_str().is_empty() {
        if dir.is_dir() {
            cmd.current_dir(&dir);
        } else if strict {
            return Err(format!(
                "fake-docker exec: -w '{workdir}' does not exist (FAKE_DC_STRICT_CWD=1)"
            ));
        }
    }
    // `-e` first, then `containerEnv` over it, as the bash fake exported
    // them. On Windows a Linux `PATH` cannot be used to find programs, so
    // the userland's `PATH` (set by `container_command`) stays.
    let windows = cfg!(windows);
    for (k, v) in env_pairs
        .iter()
        .filter_map(|kv| kv.split_once('='))
        .map(|(k, v)| (k.to_string(), v.to_string()))
        .chain(read_env_file(&cdir.join("container_env")))
    {
        if windows && k.eq_ignore_ascii_case("PATH") {
            continue;
        }
        cmd.env(k, v);
    }
    cmd.env("FAKE_DC_REQUESTED_CWD", &workdir)
        .env("FAKE_DC_USER", &user)
        .env("FAKE_DC_CONTAINER_ID", &container_id);

    run_replacing(cmd)
}

/// Run `cmd` in this process's place: `exec` on Unix, so a kill of this
/// process reaches the command; spawn-and-wait elsewhere.
fn run_replacing(mut cmd: Command) -> Result<ExitCode, String> {
    #[cfg(unix)]
    {
        use std::os::unix::process::CommandExt;
        let err = cmd.exec();
        Err(format!("fake-docker exec: {err}"))
    }
    #[cfg(not(unix))]
    {
        let status = cmd.status().map_err(|e| format!("fake-docker exec: {e}"))?;
        // A code that does not fit (Windows' NTSTATUS crash codes are
        // negative as i32) is a failure, never 0.
        Ok(match status.code() {
            Some(0) => ExitCode::SUCCESS,
            Some(code) => ExitCode::from(u8::try_from(code).ok().filter(|c| *c != 0).unwrap_or(1)),
            None => ExitCode::from(1),
        })
    }
}

fn cmd_logs(args: &[String]) -> Result<ExitCode, String> {
    let mut tail = "1000".to_string();
    let mut i = 0;
    while i < args.len() {
        let arg = &args[i];
        if arg == "--tail" {
            tail = args.get(i + 1).cloned().unwrap_or_else(|| "1000".into());
            i += 2;
        } else if let Some(v) = arg.strip_prefix("--tail=") {
            tail = v.to_string();
            i += 1;
        } else if arg == "-f" || arg == "--follow" {
            i += 1;
        } else {
            break;
        }
    }
    let Some(id) = args.get(i) else {
        return Err("fake-docker logs: missing container id".to_string());
    };
    let log = containers_dir(&state_dir()?).join(id).join("logs");
    match fs::read_to_string(&log) {
        Ok(text) => {
            let lines: Vec<&str> = text.lines().collect();
            let start = match tail.parse::<usize>() {
                Ok(n) => lines.len().saturating_sub(n),
                Err(_) => 0, // "all"
            };
            for line in &lines[start..] {
                println!("{line}");
            }
        }
        Err(_) => println!("(fake-docker) no logs recorded for {id}"),
    }
    Ok(ExitCode::SUCCESS)
}

fn cmd_port(args: &[String]) -> Result<ExitCode, String> {
    let Some(id) = args.first() else {
        return Err("fake-docker port: missing container id".to_string());
    };
    match fs::read_to_string(containers_dir(&state_dir()?).join(id).join("ports")) {
        Ok(text) => {
            print!("{text}");
            Ok(ExitCode::SUCCESS)
        }
        Err(_) => Ok(ExitCode::from(1)),
    }
}

/// `docker inspect <id>`: the container's bind mounts, in the shape Docker
/// reports them — what the client gave (`HostConfig.Mounts`) and what the
/// daemon made (`Mounts`).
fn cmd_inspect(args: &[String]) -> Result<ExitCode, String> {
    let Some(id) = args.iter().find(|a| !a.starts_with('-')) else {
        return Err("fake-docker inspect: missing container id".to_string());
    };
    let Ok(text) = fs::read_to_string(containers_dir(&state_dir()?).join(id).join("mounts")) else {
        eprintln!("Error: No such object: {id}");
        return Ok(ExitCode::from(1));
    };
    let vm = env_flag("FAKE_DC_VM_MOUNT_SOURCES");
    let mut client = Vec::new();
    let mut daemon = Vec::new();
    for line in text.lines() {
        let Some((source, target)) = line.split_once('\t') else {
            continue;
        };
        client.push(serde_json::json!({ "Type": "bind", "Source": source, "Target": target }));
        let reported = if vm {
            let s = source.replace('\\', "/").replacen(':', "", 1);
            format!("/run/desktop/mnt/host/{}", s.trim_start_matches('/'))
        } else {
            source.to_string()
        };
        daemon
            .push(serde_json::json!({ "Type": "bind", "Source": reported, "Destination": target }));
    }
    let out = serde_json::json!([{
        "Id": id,
        "Mounts": daemon,
        "HostConfig": { "Binds": null, "Mounts": client },
    }]);
    println!("{out}");
    Ok(ExitCode::SUCCESS)
}

fn cmd_stop(args: &[String]) -> Result<ExitCode, String> {
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "-t" | "--time" => i += 2,
            a if a.starts_with('-') => i += 1,
            _ => break,
        }
    }
    if i >= args.len() {
        return Err("fake-docker stop: missing container id".to_string());
    }
    let state = state_dir()?;
    let mut code = ExitCode::SUCCESS;
    for id in &args[i..] {
        let cdir = containers_dir(&state).join(id);
        if !cdir.is_dir() {
            eprintln!("fake-docker stop: no such container {id}");
            code = ExitCode::from(1);
            continue;
        }
        write_line(&cdir.join("status"), "stopped").map_err(|e| e.to_string())?;
        println!("{id}");
    }
    Ok(code)
}

fn cmd_ps() -> Result<ExitCode, String> {
    let state = state_dir()?;
    println!("CONTAINER ID  STATUS   WORKSPACE");
    if let Ok(entries) = fs::read_dir(containers_dir(&state)) {
        for entry in entries.flatten() {
            let dir = entry.path();
            println!(
                "{}  {}  {}",
                entry.file_name().to_string_lossy(),
                read_trimmed(&dir.join("status")).unwrap_or_else(|| "?".into()),
                read_trimmed(&dir.join("workspace")).unwrap_or_else(|| "?".into()),
            );
        }
    }
    Ok(ExitCode::SUCCESS)
}
