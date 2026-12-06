//! Clients and the events pushed to them.
//!
//! A client gets an id from `hello` and then holds one Server-Sent Events
//! stream (`GET /events?client=ID`). Events queued before the stream opens
//! wait in its channel. A client whose stream drops is forgotten, and what it
//! had open is released.
//!
//! Each client views one workspace (or none, when there is none to view):
//! its workspace's events go to it through that workspace's [`Room`], and
//! the orchestrator's (workspaces opened, closed, their status) go to every
//! client.

use serde_json::Value;

/// An event as a client receives it: a value in memory, shared by every
/// client it goes to (HTTP writes it out as JSON at its own edge).
pub type Message = Arc<Value>;
use std::collections::HashMap;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use tokio::sync::mpsc::{
    unbounded_channel as channel, UnboundedReceiver as Receiver, UnboundedSender as Sender,
};

struct Slot {
    tx: Sender<Message>,
    rx: Option<Receiver<Message>>,
    /// The workspace the client views.
    workspace: Option<u64>,
    /// Told each time an event is queued: a client in this process, which
    /// delivers its events as they come ([`Hub::set_wake`]).
    wake: Option<Wake>,
}

/// What a client in this process is told when an event is queued for it.
pub type Wake = Arc<dyn Fn() + Send + Sync>;

impl Slot {
    fn push(&self, msg: Message) {
        if self.tx.send(msg).is_ok() {
            if let Some(wake) = &self.wake {
                wake();
            }
        }
    }
}

#[derive(Default)]
pub struct Hub {
    clients: Mutex<HashMap<u64, Slot>>,
    next: AtomicU64,
    /// Served over HTTP: clients that list the workspaces (browsers) can
    /// connect, so the workspaces' status is followed for them.
    served: AtomicBool,
}

impl Hub {
    /// Clients may connect over HTTP from now on.
    pub fn set_served(&self) {
        self.served.store(true, Ordering::SeqCst);
    }

    /// Whether clients may connect over HTTP.
    pub fn served(&self) -> bool {
        self.served.load(Ordering::SeqCst)
    }

    /// A new client viewing `workspace`.
    pub fn register(&self, workspace: Option<u64>) -> u64 {
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = channel();
        self.clients.lock().unwrap().insert(
            id,
            Slot {
                tx,
                rx: Some(rx),
                workspace,
                wake: None,
            },
        );
        id
    }

    /// `wake` is called each time an event is queued for `client` from now
    /// on: a client in this process takes its stream and delivers what
    /// comes as it comes. Called with the hub's clients held, so it must
    /// only signal.
    pub fn set_wake(&self, client: u64, wake: Wake) {
        if let Some(s) = self.clients.lock().unwrap().get_mut(&client) {
            s.wake = Some(wake);
        }
    }

    /// The receiving end of `client`'s events, once: the stream takes it.
    pub fn take_stream(&self, client: u64) -> Option<Receiver<Message>> {
        self.clients.lock().unwrap().get_mut(&client)?.rx.take()
    }

    /// Whether `client`'s stream was never opened; if so it cannot be from
    /// now on (its receiving end is gone), so the client can be dropped.
    pub fn close_unopened(&self, client: u64) -> bool {
        self.clients
            .lock()
            .unwrap()
            .get_mut(&client)
            .is_some_and(|s| s.rx.take().is_some())
    }

    /// The workspace `client` views (none: it views none); an unknown
    /// client is an error.
    pub fn workspace_of(&self, client: u64) -> anyhow::Result<Option<u64>> {
        self.clients
            .lock()
            .unwrap()
            .get(&client)
            .map(|s| s.workspace)
            .ok_or_else(|| {
                crate::workspace_server::host::error::err(
                    crate::workspace_server::host::error::Code::UnknownClient,
                    format!("unknown client {client}: say hello first"),
                )
            })
    }

    /// How many clients view `workspace`.
    pub fn viewers(&self, workspace: u64) -> usize {
        self.clients
            .lock()
            .unwrap()
            .values()
            .filter(|s| s.workspace == Some(workspace))
            .count()
    }

    pub fn forget(&self, client: u64) {
        self.clients.lock().unwrap().remove(&client);
    }

    pub fn send(&self, client: u64, ev: &Value) {
        if let Some(s) = self.clients.lock().unwrap().get(&client) {
            s.push(Arc::new(ev.clone()));
        }
    }

    /// To every client (`workspace` `None`), or every one viewing
    /// `workspace`.
    fn broadcast_to(&self, workspace: Option<u64>, ev: &Value) {
        let msg: Message = Arc::new(ev.clone());
        for s in self.clients.lock().unwrap().values() {
            if workspace.is_none() || s.workspace == workspace {
                s.push(msg.clone());
            }
        }
    }

    /// To every client, whatever it views.
    pub fn broadcast(&self, ev: &Value) {
        self.broadcast_to(None, ev);
    }
}

/// One workspace's clients: the hub, narrowed to the clients viewing it.
#[derive(Clone)]
pub struct Room {
    hub: Arc<Hub>,
    workspace: u64,
}

impl Room {
    pub fn new(hub: Arc<Hub>, workspace: u64) -> Self {
        Room { hub, workspace }
    }

    /// Whether `client` is registered and views this workspace.
    pub fn has(&self, client: u64) -> bool {
        matches!(self.hub.workspace_of(client), Ok(Some(w)) if w == self.workspace)
    }

    pub fn send(&self, client: u64, ev: &Value) {
        if self.has(client) {
            self.hub.send(client, ev);
        }
    }

    /// To every client viewing the workspace.
    pub fn broadcast(&self, ev: &Value) {
        self.hub.broadcast_to(Some(self.workspace), ev);
    }

    pub fn viewers(&self) -> usize {
        self.hub.viewers(self.workspace)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A client whose stream was never opened is closed to it; one whose
    /// stream is open is not.
    #[test]
    fn only_a_client_that_never_opened_its_stream_is_closed() {
        let hub = Hub::default();
        let opened = hub.register(None);
        let idle = hub.register(None);
        let _stream = hub.take_stream(opened).expect("its stream");
        assert!(!hub.close_unopened(opened));
        assert!(hub.close_unopened(idle));
        // Too late to open it now.
        assert!(hub.take_stream(idle).is_none());
    }
}
