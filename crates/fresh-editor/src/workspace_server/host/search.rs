//! The project searches a client started (`search.begin`): the editor's own
//! search ([`crate::services::project_search`]) run over the workspace, its
//! matches sent to the client as `search.found` while it runs, the last
//! with `done`. A client drains them as the editor's `SearchHandle.take()`
//! drains its handle.

use crate::workspace_server::host::authority::runtime;
use crate::workspace_server::host::hub::Room;
use fresh_core::api::SearchHandleState;
use serde_json::json;
use std::collections::HashMap;
use std::sync::atomic::Ordering;
use std::sync::{Arc, Mutex};
use std::time::Duration;

/// How often a running search's new matches go to its client.
const FORWARD_EVERY: Duration = Duration::from_millis(40);

type Running = Arc<Mutex<HashMap<(u64, u64), Arc<SearchHandleState>>>>;

#[derive(Default)]
pub struct Searches {
    /// By client and the client's id for the search.
    running: Running,
}

impl Searches {
    /// Send search `id`'s matches to `client` as they come, until it is
    /// done or cancelled. One the client started before under the same id is
    /// cancelled.
    pub fn forward(&self, room: Room, client: u64, id: u64, handle: Arc<SearchHandleState>) {
        if let Some(old) = self
            .running
            .lock()
            .unwrap()
            .insert((client, id), Arc::clone(&handle))
        {
            old.cancel.store(true, Ordering::Relaxed);
        }
        let running = Arc::clone(&self.running);
        runtime().spawn(async move {
            loop {
                let cancelled = handle.cancel.load(Ordering::Relaxed);
                let (matches, done, truncated, error) = {
                    let mut s = match handle.state.lock() {
                        Ok(s) => s,
                        Err(poisoned) => poisoned.into_inner(),
                    };
                    (
                        std::mem::take(&mut s.pending),
                        s.done || cancelled,
                        s.truncated,
                        s.error.clone(),
                    )
                };
                if !matches.is_empty() || done {
                    room.send(
                        client,
                        &json!({"ev": "search.found", "search": id, "matches": matches,
                                "done": done, "truncated": truncated, "error": error}),
                    );
                }
                if done {
                    break;
                }
                tokio::time::sleep(FORWARD_EVERY).await;
            }
            let mut running = running.lock().unwrap();
            if running
                .get(&(client, id))
                .is_some_and(|h| Arc::ptr_eq(h, &handle))
            {
                running.remove(&(client, id));
            }
        });
    }

    /// `search.cancel`: `client`'s search `id` stops (its last
    /// `search.found` says it is done).
    pub fn cancel(&self, client: u64, id: u64) {
        if let Some(h) = self.running.lock().unwrap().get(&(client, id)) {
            h.cancel.store(true, Ordering::Relaxed);
        }
    }

    /// A client's event stream ended: its searches stop.
    pub fn drop_client(&self, client: u64) {
        for ((c, _), h) in self.running.lock().unwrap().iter() {
            if *c == client {
                h.cancel.store(true, Ordering::Relaxed);
            }
        }
    }
}
