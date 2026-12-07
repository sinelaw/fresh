//! Clients and the events pushed to them.
//!
//! A client gets an id from `hello` and then holds one Server-Sent Events
//! stream (`GET /events?client=ID`). Events queued before the stream opens
//! wait in its channel. A client whose stream drops is forgotten, and what it
//! had open is released.
//!
//! The hub keeps no record of what a client looks at: each request names
//! its workspace, and a client works in every workspace it named
//! ([`Hub::join`]). A workspace's events go, through its [`Room`], to the
//! clients working in it, each tagged with the workspace's `stable_id`
//! (`workspace`) for the client to route; the orchestrator's (workspaces
//! opened, closed, their status) go to every client. That a client works
//! in a workspace is also what holds the workspace started for it
//! (`Orchestrator::release`); a client gone works in none.

use fresh_core::WindowId;
use serde_json::Value;

/// An event as a client receives it: a value in memory, shared by every
/// client it goes to (HTTP writes it out as JSON at its own edge).
pub type Message = Arc<Value>;
use std::collections::{HashMap, HashSet};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use tokio::sync::mpsc::{
    unbounded_channel as channel, UnboundedReceiver as Receiver, UnboundedSender as Sender,
};

struct Slot {
    tx: Sender<Message>,
    rx: Option<Receiver<Message>>,
    /// The workspaces the client works in: those its requests named
    /// (by `stable_id`), whose events it gets.
    workspaces: HashSet<WindowId>,
    /// Told each time an event is queued: a client in this process, which
    /// delivers its events as they come ([`Hub::set_wake`]).
    wake: Option<Wake>,
    /// A remote client (a page) whose stream is open: it watches the
    /// session until the stream goes and the client with it.
    watching: bool,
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

    /// A new client, working in no workspace yet.
    pub fn register(&self) -> u64 {
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let (tx, rx) = channel();
        self.clients.lock().unwrap().insert(
            id,
            Slot {
                tx,
                rx: Some(rx),
                workspaces: HashSet::new(),
                wake: None,
                watching: false,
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

    /// The receiving end of a remote client's events, once, as
    /// [`Self::take_stream`]: that client watches the session while it is
    /// registered (its stream going forgets it).
    pub fn watch(&self, client: u64) -> Option<Receiver<Message>> {
        let mut clients = self.clients.lock().unwrap();
        let slot = clients.get_mut(&client)?;
        let rx = slot.rx.take()?;
        slot.watching = true;
        Some(rx)
    }

    /// Whether a remote client watches the session now: one that comes
    /// attaches to it. A program that only makes requests never opens a
    /// stream, and the process's own in-process clients are not watchers.
    pub fn watched(&self) -> bool {
        self.clients.lock().unwrap().values().any(|s| s.watching)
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

    /// Whether `client` is registered: an unknown one is an error.
    pub fn known(&self, client: u64) -> anyhow::Result<()> {
        if self.clients.lock().unwrap().contains_key(&client) {
            return Ok(());
        }
        Err(crate::workspace_server::host::error::err(
            crate::workspace_server::host::error::Code::UnknownClient,
            format!("unknown client {client}: say hello first"),
        ))
    }

    /// `client` works in `workspace` from now on (a request of its named
    /// it): it gets the workspace's events.
    pub fn join(&self, client: u64, workspace: &WindowId) -> anyhow::Result<()> {
        self.known(client)?;
        if let Some(s) = self.clients.lock().unwrap().get_mut(&client) {
            if !s.workspaces.contains(workspace) {
                s.workspaces.insert(workspace.clone());
            }
        }
        Ok(())
    }

    /// `client` no longer works in `workspace`: it gets none of its events.
    pub fn leave(&self, client: u64, workspace: &WindowId) {
        if let Some(s) = self.clients.lock().unwrap().get_mut(&client) {
            s.workspaces.remove(workspace);
        }
    }

    /// The workspaces `client` works in.
    pub fn joined(&self, client: u64) -> Vec<WindowId> {
        self.clients
            .lock()
            .unwrap()
            .get(&client)
            .map(|s| s.workspaces.iter().cloned().collect())
            .unwrap_or_default()
    }

    /// Workspace `workspace` is gone: no client works in it any more.
    pub fn closed(&self, workspace: &WindowId) {
        for s in self.clients.lock().unwrap().values_mut() {
            s.workspaces.remove(workspace);
        }
    }

    /// Whether `client` is registered and works in `workspace`.
    fn works_in(&self, client: u64, workspace: &WindowId) -> bool {
        self.clients
            .lock()
            .unwrap()
            .get(&client)
            .is_some_and(|s| s.workspaces.contains(workspace))
    }

    /// How many clients work in `workspace`.
    pub fn viewers(&self, workspace: &WindowId) -> usize {
        self.clients
            .lock()
            .unwrap()
            .values()
            .filter(|s| s.workspaces.contains(workspace))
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

    /// To every client (`workspace` `None`), or every one working in
    /// `workspace`.
    fn broadcast_to(&self, workspace: Option<&WindowId>, msg: Message) {
        for s in self.clients.lock().unwrap().values() {
            if workspace.is_none_or(|w| s.workspaces.contains(w)) {
                s.push(msg.clone());
            }
        }
    }

    /// To every client, whatever it works in.
    pub fn broadcast(&self, ev: &Value) {
        self.broadcast_to(None, Arc::new(ev.clone()));
    }
}

/// One workspace's clients: the hub, narrowed to the clients working in
/// it. What it sends is tagged with the workspace (`workspace`: its
/// `stable_id`), for a client working in several to route.
#[derive(Clone)]
///
/// A room is one started workspace's, not its id's: once the workspace
/// stops ([`Self::close`]), what it still sends (a terminal it killed
/// reporting its exit) reaches no one, not the clients of a workspace
/// started under the same id after it.
pub struct Room {
    hub: Arc<Hub>,
    workspace: WindowId,
    open: Arc<std::sync::atomic::AtomicBool>,
}

impl Room {
    pub fn new(hub: Arc<Hub>, workspace: &WindowId) -> Self {
        Room {
            hub,
            workspace: workspace.clone(),
            open: Arc::new(std::sync::atomic::AtomicBool::new(true)),
        }
    }

    /// The workspace stopped: nothing it sends from now on is delivered.
    pub fn close(&self) {
        self.open.store(false, std::sync::atomic::Ordering::SeqCst);
    }

    fn is_open(&self) -> bool {
        self.open.load(std::sync::atomic::Ordering::SeqCst)
    }

    /// `ev`, tagged with the workspace.
    fn tagged(&self, ev: &Value) -> Message {
        let mut ev = ev.clone();
        if let Some(o) = ev.as_object_mut() {
            o.insert("workspace".into(), Value::from(self.workspace.as_str()));
        }
        Arc::new(ev)
    }

    /// Whether `client` is registered and works in this workspace.
    pub fn has(&self, client: u64) -> bool {
        self.hub.works_in(client, &self.workspace)
    }

    pub fn send(&self, client: u64, ev: &Value) {
        if !self.is_open() {
            return;
        }
        if let Some(s) = self.hub.clients.lock().unwrap().get(&client) {
            if s.workspaces.contains(&self.workspace) {
                s.push(self.tagged(ev));
            }
        }
    }

    /// To every client working in the workspace.
    pub fn broadcast(&self, ev: &Value) {
        if !self.is_open() {
            return;
        }
        self.hub
            .broadcast_to(Some(&self.workspace), self.tagged(ev));
    }

    pub fn viewers(&self) -> usize {
        self.hub.viewers(&self.workspace)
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
        let opened = hub.register();
        let idle = hub.register();
        let _stream = hub.take_stream(opened).expect("its stream");
        assert!(!hub.close_unopened(opened));
        assert!(hub.close_unopened(idle));
        // Too late to open it now.
        assert!(hub.take_stream(idle).is_none());
    }

    /// The session is watched while a remote client has its stream open:
    /// not by a client in this process, nor once the watcher is gone.
    #[test]
    fn the_session_is_watched_only_while_a_remote_stream_is_open() {
        let hub = Hub::default();
        let local = hub.register();
        let _local = hub.take_stream(local).expect("its stream");
        assert!(!hub.watched());
        let page = hub.register();
        assert!(!hub.watched());
        let _page = hub.watch(page).expect("its stream");
        assert!(hub.watched());
        hub.forget(page);
        assert!(!hub.watched());
    }
}

#[cfg(test)]
mod room_tests {
    use super::*;

    /// A workspace's events go to the clients working in it, tagged with
    /// it; a client working in two gets both workspaces', each tagged with
    /// its own.
    #[test]
    fn a_rooms_events_go_to_the_clients_working_in_it_tagged() {
        let hub = Arc::new(Hub::default());
        let both = hub.register();
        let one = hub.register();
        let none = hub.register();
        let mut rx_both = hub.take_stream(both).unwrap();
        let mut rx_one = hub.take_stream(one).unwrap();
        let mut rx_none = hub.take_stream(none).unwrap();
        let (ws_a, ws_b) = (WindowId::from_string("ws-a"), WindowId::from_string("ws-b"));
        hub.join(both, &ws_a).unwrap();
        hub.join(both, &ws_b).unwrap();
        hub.join(one, &ws_a).unwrap();
        let (a, b) = (Room::new(hub.clone(), &ws_a), Room::new(hub.clone(), &ws_b));
        a.broadcast(&serde_json::json!({"ev": "x", "n": 1}));
        b.broadcast(&serde_json::json!({"ev": "x", "n": 2}));
        b.send(one, &serde_json::json!({"ev": "y"}));
        let got = |rx: &mut Receiver<Message>| {
            std::iter::from_fn(|| rx.try_recv().ok())
                .map(|m| (m["n"].clone(), m["workspace"].clone()))
                .collect::<Vec<_>>()
        };
        assert_eq!(
            got(&mut rx_both),
            [(1.into(), "ws-a".into()), (2.into(), "ws-b".into())]
        );
        assert_eq!(got(&mut rx_one), [(1.into(), "ws-a".into())]);
        assert!(got(&mut rx_none).is_empty());
        assert_eq!((a.viewers(), b.viewers()), (2, 1));
        hub.closed(&ws_a);
        assert_eq!(a.viewers(), 0);
        assert_eq!(hub.joined(both), [ws_b]);
    }

    /// What a stopped workspace still sends (a terminal it killed
    /// reporting its exit) does not reach the clients of the workspace
    /// started under its id after it.
    #[test]
    fn a_stopped_workspaces_events_do_not_reach_the_next_under_its_id() {
        let hub = Arc::new(Hub::default());
        let client = hub.register();
        let mut rx = hub.take_stream(client).unwrap();
        let id = WindowId::from_string("ws-a");
        let stopped = Room::new(hub.clone(), &id);
        stopped.close();
        let started = Room::new(hub.clone(), &id);
        hub.join(client, &id).unwrap();

        stopped.broadcast(&serde_json::json!({"ev": "term.exit", "term": 1}));
        stopped.send(client, &serde_json::json!({"ev": "term.exit", "term": 1}));
        started.broadcast(&serde_json::json!({"ev": "term.data", "term": 1}));

        let got: Vec<_> = std::iter::from_fn(|| rx.try_recv().ok())
            .map(|m| m["ev"].clone())
            .collect();
        assert_eq!(got, ["term.data"]);
    }
}
