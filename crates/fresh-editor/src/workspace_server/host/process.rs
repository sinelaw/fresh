//! Processes run on the workspace's host for a client — run to their end
//! (a plugin's `runOnTarget`, `spawnProcess`), or piped (`proc.pipe`: a
//! client's language server, the editor's remote agent) — and paths a
//! client watches.

use crate::services::remote::{ChildIn, ChildOut};
use crate::workspace_server::host::authority::runtime;
use crate::workspace_server::host::hub::Room;
use crate::workspace_server::host::root::Root;
use anyhow::Result;
use base64::Engine;
use serde_json::json;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tokio::sync::oneshot;

/// A running process: who started it, what kills it (taken once it was
/// killed), and a piped one's standard input (taken once closed).
struct Running {
    client: u64,
    kill: Option<oneshot::Sender<()>>,
    stdin: Option<Arc<tokio::sync::Mutex<ChildIn>>>,
}

/// Forward a pipe's output stream to its client as `proc.data`, until it
/// ends.
async fn forward(room: Room, client: u64, id: u64, stream: &'static str, mut out: ChildOut) {
    use tokio::io::AsyncReadExt;
    let mut buf = vec![0u8; 64 * 1024];
    loop {
        match out.read(&mut buf).await {
            Ok(0) | Err(_) => return,
            Ok(n) => room.send(
                client,
                &json!({"ev": "proc.data", "proc": id, "stream": stream,
                        "data": base64::engine::general_purpose::STANDARD.encode(&buf[..n])}),
            ),
        }
    }
}

type Table = Arc<Mutex<HashMap<u64, Running>>>;

#[derive(Default)]
pub struct Procs {
    running: Table,
    next: AtomicU64,
}

/// Kill process `id` through the spawner that started it. Returns whether
/// it was running (and not already killed).
fn stop(running: &Table, id: u64) -> bool {
    let kill = running
        .lock()
        .unwrap()
        .get_mut(&id)
        .and_then(|r| r.kill.take());
    kill.is_some_and(|k| k.send(()).is_ok())
}

impl Procs {
    /// Start `program` through the host's spawner; its result is sent to
    /// `client` as `proc.exit` (with the reason in `stderr` when it could
    /// not be started). With `stdout_to`, its standard output is written to
    /// that file instead of being sent.
    #[allow(clippy::too_many_arguments)]
    pub fn run(
        &self,
        room: Room,
        ws: &Root,
        client: u64,
        program: &str,
        args: &[String],
        cwd: Option<&str>,
        stdout_to: Option<&str>,
    ) -> Result<u64> {
        let cwd = cwd
            .map(|c| ws.resolve(c))
            .unwrap_or_else(|| ws.root.clone());
        let stdout_to = stdout_to.map(|p| ws.resolve(p));
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = oneshot::channel();
        self.running.lock().unwrap().insert(
            id,
            Running {
                client,
                kill: Some(tx),
                stdin: None,
            },
        );
        let spawner = ws.authority.editor().process_spawner.clone();
        let running = self.running.clone();
        let (program, args) = (program.to_string(), args.to_vec());
        let cwd = cwd.to_string_lossy().into_owned();
        runtime().spawn(async move {
            let result = spawner
                .spawn_cancellable(program.clone(), args, Some(cwd), stdout_to, rx)
                .await;
            let killed = running
                .lock()
                .unwrap()
                .remove(&id)
                .is_none_or(|r| r.kill.is_none());
            // Its exit code; none when a signal ended it, or it was killed.
            let (code, stdout, stderr) = match result {
                Ok(o) => (
                    (!killed && o.exit_code != -1).then_some(o.exit_code),
                    o.stdout,
                    o.stderr,
                ),
                Err(e) => (None, String::new(), format!("{program}: {e}")),
            };
            room.send(
                client,
                &json!({"ev": "proc.exit", "proc": id, "code": code, "stdout": stdout, "stderr": stderr}),
            );
        });
        Ok(id)
    }

    /// Start `program` on this computer, whatever host the workspace is on
    /// (a plugin's `spawnHostProcess`, as the editor runs it:
    /// `run_on_host`), in `cwd` (default: the workspace's root when that is
    /// a folder here, else the server's own folder); its result is sent to
    /// `client` as `proc.exit`, as `run`'s is.
    pub fn run_on_host(
        &self,
        room: Room,
        ws: &Root,
        client: u64,
        program: &str,
        args: &[String],
        cwd: Option<&str>,
    ) -> u64 {
        let cwd = cwd.map(str::to_string).or_else(|| {
            ws.root
                .is_dir()
                .then(|| ws.root.to_string_lossy().into_owned())
        });
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = oneshot::channel();
        self.running.lock().unwrap().insert(
            id,
            Running {
                client,
                kill: Some(tx),
                stdin: None,
            },
        );
        let trust = ws.authority.editor().workspace_trust.clone();
        let running = self.running.clone();
        let (program, args) = (program.to_string(), args.to_vec());
        runtime().spawn(async move {
            let (stdout, stderr, code) =
                crate::services::remote::run_on_host(&program, &args, cwd.as_deref(), &trust, rx)
                    .await;
            let killed = running
                .lock()
                .unwrap()
                .remove(&id)
                .is_none_or(|r| r.kill.is_none());
            room.send(
                client,
                &json!({"ev": "proc.exit", "proc": id,
                        "code": (!killed && code != -1).then_some(code),
                        "stdout": stdout, "stderr": stderr}),
            );
        });
        id
    }

    /// Start `program` piped to `client`: its output comes as `proc.data`
    /// events and its end as `proc.exit`, and `proc.write` feeds its input.
    /// `feed` is written to its input first (the agent's source, for the
    /// agent's bootstrap).
    #[allow(clippy::too_many_arguments)]
    pub fn pipe(
        &self,
        room: Room,
        ws: &Root,
        client: u64,
        program: &str,
        args: &[String],
        env: Vec<(String, String)>,
        cwd: Option<&str>,
        feed: Option<&[u8]>,
    ) -> Result<u64> {
        use tokio::io::AsyncWriteExt;
        let cwd = cwd
            .map(|c| ws.resolve(c))
            .unwrap_or_else(|| ws.root.clone());
        let mut child = ws.authority.spawn_stdio(program, args, env, &cwd)?;
        let mut stdin = child
            .take_stdin()
            .ok_or_else(|| anyhow::anyhow!("{program}: no standard input"))?;
        if let Some(bytes) = feed {
            runtime().block_on(async {
                stdin.write_all(bytes).await?;
                stdin.flush().await
            })?;
        }
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = oneshot::channel::<()>();
        self.running.lock().unwrap().insert(
            id,
            Running {
                client,
                kill: Some(tx),
                stdin: Some(Arc::new(tokio::sync::Mutex::new(stdin))),
            },
        );
        let out = child
            .take_stdout()
            .map(|o| runtime().spawn(forward(room.clone(), client, id, "out", o)));
        let err = child
            .take_stderr()
            .map(|e| runtime().spawn(forward(room.clone(), client, id, "err", e)));
        let running = self.running.clone();
        runtime().spawn(async move {
            let killed = tokio::select! {
                status = child.wait() => {
                    // Its output may still be in flight: it goes first.
                    for t in [out, err].into_iter().flatten() {
                        let _ = t.await;
                    }
                    running.lock().unwrap().remove(&id);
                    room.send(client, &json!({"ev": "proc.exit", "proc": id,
                        "code": status.ok().and_then(|s| s.code())}));
                    return;
                }
                k = rx => k.is_ok(),
            };
            if killed {
                // With its process group, on its host.
                let _ = child.kill().await;
            }
            for t in [out, err].into_iter().flatten() {
                let _ = t.await;
            }
            running.lock().unwrap().remove(&id);
            room.send(
                client,
                &json!({"ev": "proc.exit", "proc": id, "code": null}),
            );
        });
        Ok(id)
    }

    /// Write `data` to piped process `id`'s standard input.
    pub fn write(&self, id: u64, data: &[u8]) -> Result<()> {
        use tokio::io::AsyncWriteExt;
        let stdin = self
            .running
            .lock()
            .unwrap()
            .get(&id)
            .and_then(|r| r.stdin.clone())
            .ok_or_else(|| {
                crate::workspace_server::host::error::err(
                    crate::workspace_server::host::error::Code::NotFound,
                    format!("no input for process {id}"),
                )
            })?;
        runtime().block_on(async {
            let mut w = stdin.lock().await;
            w.write_all(data).await?;
            w.flush().await
        })?;
        Ok(())
    }

    /// End piped process `id`'s standard input.
    pub fn close_stdin(&self, id: u64) -> Result<()> {
        use tokio::io::AsyncWriteExt;
        let stdin = self
            .running
            .lock()
            .unwrap()
            .get_mut(&id)
            .and_then(|r| r.stdin.take());
        if let Some(stdin) = stdin {
            runtime().block_on(async { stdin.lock().await.shutdown().await })?;
        }
        Ok(())
    }

    /// Kill process `id`. Returns whether it was running.
    pub fn kill(&self, id: u64) -> bool {
        stop(&self.running, id)
    }

    /// A client disconnected: nobody is left to report its processes to,
    /// so they are killed.
    pub fn drop_client(&self, client: u64) {
        let ids: Vec<u64> = self
            .running
            .lock()
            .unwrap()
            .iter()
            .filter(|(_, r)| r.client == client)
            .map(|(id, _)| *id)
            .collect();
        for id in ids {
            stop(&self.running, id);
        }
    }

    /// Kill every process, and wait (a while) for them to end.
    pub fn stop_all(&self) {
        let ids: Vec<u64> = self.running.lock().unwrap().keys().copied().collect();
        for id in ids {
            stop(&self.running, id);
        }
        let end = Instant::now() + Duration::from_secs(5);
        while self.count() > 0 && Instant::now() < end {
            std::thread::sleep(Duration::from_millis(10));
        }
    }

    /// How many processes are running.
    pub fn count(&self) -> usize {
        self.running.lock().unwrap().len()
    }
}

struct Watch {
    client: u64,
    path: PathBuf,
    last: Option<(u64, u64)>,
}

/// Paths watched by polling their size and modification time.
#[derive(Default)]
pub struct Watches {
    map: Arc<Mutex<HashMap<u64, Watch>>>,
    next: AtomicU64,
}

impl Watches {
    /// Poll every watched path's (size, mtime) through the workspace's
    /// filesystem, so a remote host's paths are watched the same way.
    /// Stops when the watches go (their workspace was closed).
    pub fn start(&self, room: Room, ws: Arc<Root>) {
        let weak = Arc::downgrade(&self.map);
        std::thread::spawn(move || loop {
            std::thread::sleep(Duration::from_millis(500));
            let Some(map) = weak.upgrade() else { return };
            let paths: Vec<(u64, PathBuf)> = map
                .lock()
                .unwrap()
                .iter()
                .map(|(id, w)| (*id, w.path.clone()))
                .collect();
            let sigs: Vec<(u64, Option<(u64, u64)>)> =
                paths.iter().map(|(id, p)| (*id, ws.signature(p))).collect();
            let mut m = map.lock().unwrap();
            for (id, now) in sigs {
                let Some(w) = m.get_mut(&id) else { continue };
                if now != w.last {
                    w.last = now;
                    room.send(
                        w.client,
                        &json!({"ev": "fs.changed", "watch": id, "path": w.path.to_string_lossy()}),
                    );
                }
            }
        });
    }

    pub fn add(&self, ws: &Root, client: u64, path: PathBuf) -> u64 {
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let last = ws.signature(&path);
        self.map
            .lock()
            .unwrap()
            .insert(id, Watch { client, path, last });
        id
    }

    pub fn remove(&self, id: u64) {
        self.map.lock().unwrap().remove(&id);
    }

    pub fn drop_client(&self, client: u64) {
        self.map.lock().unwrap().retain(|_, w| w.client != client);
    }

    /// How many paths are watched.
    #[cfg(test)]
    pub fn count(&self) -> usize {
        self.map.lock().unwrap().len()
    }
}
