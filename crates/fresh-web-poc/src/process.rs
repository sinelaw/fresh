//! Processes run on the workspace's host for a client (a plugin's
//! `runOnTarget`, `spawnProcess`), and paths a client watches.

use crate::authority::runtime;
use crate::hub::Room;
use crate::workspace::Workspace;
use anyhow::Result;
use serde_json::json;
use std::collections::HashMap;
use std::path::PathBuf;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};
use tokio::sync::oneshot;

/// A running process: who started it, and what kills it (taken once it was
/// killed).
struct Running {
    client: u64,
    kill: Option<oneshot::Sender<()>>,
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
    /// not be started).
    pub fn run(
        &self,
        room: Room,
        ws: &Workspace,
        client: u64,
        program: &str,
        args: &[String],
        cwd: Option<&str>,
    ) -> Result<u64> {
        let cwd = cwd
            .map(|c| ws.resolve(c))
            .unwrap_or_else(|| ws.root.clone());
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = oneshot::channel();
        self.running.lock().unwrap().insert(
            id,
            Running {
                client,
                kill: Some(tx),
            },
        );
        let spawner = ws.authority.editor().process_spawner.clone();
        let running = self.running.clone();
        let (program, args) = (program.to_string(), args.to_vec());
        let cwd = cwd.to_string_lossy().into_owned();
        runtime().spawn(async move {
            let result = spawner
                .spawn_cancellable(program.clone(), args, Some(cwd), None, rx)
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
    pub fn start(&self, room: Room, ws: Arc<Workspace>) {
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

    pub fn add(&self, ws: &Workspace, client: u64, path: PathBuf) -> u64 {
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
