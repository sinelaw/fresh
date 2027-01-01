//! Clients and the events pushed to them.
//!
//! A client gets an id from `hello` and then holds one Server-Sent Events
//! stream (`GET /events?client=ID`). Events queued before the stream opens
//! wait in its channel. A remote client's stream numbers what it sends, and
//! keeps the last of it ([`Sent`]): a stream that drops (a network blip, a
//! laptop's sleep) can be opened again for a while ([`RECONNECT_GRACE`]),
//! from the last event the client got (the browser reconnects with it,
//! `Last-Event-ID`), what it missed sent again. A client whose stream stays
//! closed past that is forgotten, and what it had open is released.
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
use std::collections::{HashMap, HashSet, VecDeque};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use tokio::sync::mpsc::{
    unbounded_channel as channel, UnboundedReceiver as Receiver, UnboundedSender as Sender,
};

/// How long a remote client whose stream dropped is kept, for its stream to
/// be opened again (a browser tries again after a few seconds).
pub const RECONNECT_GRACE: std::time::Duration = std::time::Duration::from_secs(30);

/// The most of the last events a stream sent that are kept, to send again,
/// by count and by size: only what a dropped connection may have had on
/// its way is needed (a terminal's output, in chunks of tens of KB, would
/// otherwise keep megabytes for as long as the page is open).
const KEPT: usize = 1024;
const KEPT_BYTES: usize = 1 << 20;

/// What a remote client's stream has sent: each event numbered (its SSE
/// `id`), the last of them kept (at most [`KEPT`], [`KEPT_BYTES`] in all,
/// but always the last one).
#[derive(Default)]
pub struct Sent {
    last: u64,
    kept: VecDeque<(u64, Message, usize)>,
    bytes: usize,
}

impl Sent {
    /// `msg`, `bytes` long as sent: its number.
    pub fn record(&mut self, msg: Message, bytes: usize) -> u64 {
        self.last += 1;
        self.kept.push_back((self.last, msg, bytes));
        self.bytes += bytes;
        while self.kept.len() > 1 && (self.kept.len() > KEPT || self.bytes > KEPT_BYTES) {
            if let Some((_, _, b)) = self.kept.pop_front() {
                self.bytes -= b;
            }
        }
        self.last
    }

    /// What was sent after event `seen`, if all of it is still kept.
    fn after(&self, seen: u64) -> Option<VecDeque<(u64, Message)>> {
        let oldest = self.kept.front().map_or(self.last + 1, |(id, ..)| *id);
        if seen > self.last || seen + 1 < oldest {
            return None;
        }
        Some(
            self.kept
                .iter()
                .filter(|(id, ..)| *id > seen)
                .map(|(id, m, _)| (*id, m.clone()))
                .collect(),
        )
    }
}

/// A remote client's stream, opened: its events, what it sent before
/// (to number on from), what the client missed (to send first), which
/// opening of the stream this is ([`Hub::close_stream`]), and what tells it
/// to end because the client opened it again ([`Opened::Busy`]).
pub struct OpenStream {
    pub rx: Receiver<Message>,
    pub sent: Sent,
    pub missed: VecDeque<(u64, Message)>,
    pub opening: u64,
    pub superseded: Arc<tokio::sync::Notify>,
}

/// What opening a client's stream came to.
pub enum Opened {
    Open(OpenStream),
    /// Its stream is open still (the server has not seen its connection
    /// go, the client has): told to end, through this, it gives back what
    /// it holds, for the client to open it again.
    Busy(Arc<tokio::sync::Notify>),
    /// No such client, or what it missed is no longer kept: it must start
    /// again.
    Refused,
}

struct Slot {
    tx: Sender<Message>,
    rx: Option<Receiver<Message>>,
    /// What its stream sent, while the stream is closed (held by the
    /// stream while it is open).
    sent: Sent,
    /// How many times its stream was opened.
    openings: u64,
    /// Tells its open stream to end ([`Opened::Busy`]).
    superseded: Arc<tokio::sync::Notify>,
    /// Its stream stayed closed too long: it is being dropped, and can no
    /// longer be opened.
    expired: bool,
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

/// Generation-counted condvar gate so background workspace followers can park
/// with zero wakeups while idle, without missing notifications or holding a
/// strong reference to [`super::workspace::Workspace`].
#[derive(Default)]
pub(crate) struct IdleGate {
    state: Mutex<(u64, bool)>,
    cvar: std::sync::Condvar,
}

impl IdleGate {
    pub(crate) fn gen(&self) -> u64 {
        self.state.lock().unwrap().0
    }

    pub(crate) fn notify(&self) {
        let mut s = self.state.lock().unwrap();
        s.0 = s.0.wrapping_add(1);
        self.cvar.notify_all();
    }

    pub(crate) fn close(&self) {
        let mut s = self.state.lock().unwrap();
        s.1 = true;
        self.cvar.notify_all();
    }

    /// Park until [`Self::notify`] advances the generation past `seen` or
    /// [`Self::close`] is called. Returns `false` if closed.
    pub(crate) fn wait_if_unchanged(&self, seen: u64) -> bool {
        let mut s = self.state.lock().unwrap();
        while !s.1 && s.0 == seen {
            s = self.cvar.wait(s).unwrap();
        }
        !s.1
    }

    /// Sleep up to `timeout`, waking early only on [`Self::close`]. Returns
    /// `false` if closed.
    pub(crate) fn wait_interval(&self, timeout: std::time::Duration) -> bool {
        let s = self.state.lock().unwrap();
        let (s, _) = self.cvar.wait_timeout_while(s, timeout, |s| !s.1).unwrap();
        !s.1
    }
}

#[derive(Default)]
pub struct Hub {
    clients: Mutex<HashMap<u64, Slot>>,
    next: AtomicU64,
    /// Served over HTTP: clients that list the workspaces (browsers) can
    /// connect, so the workspaces' status is followed for them.
    served: AtomicBool,
    /// Gates to wake when [`Self::set_served`] flips `served` from false to true.
    served_wakers: Mutex<Vec<std::sync::Weak<IdleGate>>>,
}

impl Hub {
    /// Clients may connect over HTTP from now on.
    pub fn set_served(&self) {
        let wakers = {
            let mut guard = self.served_wakers.lock().unwrap();
            self.served.store(true, Ordering::SeqCst);
            std::mem::take(&mut *guard)
        };
        for w in wakers {
            if let Some(gate) = w.upgrade() {
                gate.notify();
            }
        }
    }

    /// Whether clients may connect over HTTP.
    pub fn served(&self) -> bool {
        self.served.load(Ordering::SeqCst)
    }

    /// Register `gate` to be notified if [`Self::set_served`] is called later.
    pub(crate) fn on_served(&self, gate: &Arc<IdleGate>) {
        let mut wakers = self.served_wakers.lock().unwrap();
        if self.served.load(Ordering::SeqCst) {
            drop(wakers);
            gate.notify();
            return;
        }
        wakers.retain(|w| w.strong_count() > 0);
        wakers.push(Arc::downgrade(gate));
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
                sent: Sent::default(),
                openings: 0,
                superseded: Arc::new(tokio::sync::Notify::new()),
                expired: false,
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
        match self.open_stream(client, None) {
            Opened::Open(s) => Some(s.rx),
            Opened::Busy(_) | Opened::Refused => None,
        }
    }

    /// A remote client's stream opened, or opened again after it dropped,
    /// from event `seen` (the last the client got; none: it got none).
    pub fn open_stream(&self, client: u64, seen: Option<u64>) -> Opened {
        let mut clients = self.clients.lock().unwrap();
        let Some(slot) = clients.get_mut(&client).filter(|s| !s.expired) else {
            return Opened::Refused;
        };
        let Some(rx) = slot.rx.take() else {
            // (Only a stream once opened gives its end back.)
            if slot.openings == 0 {
                return Opened::Refused;
            }
            return Opened::Busy(slot.superseded.clone());
        };
        let Some(missed) = slot.sent.after(seen.unwrap_or(0)) else {
            slot.rx = Some(rx);
            return Opened::Refused;
        };
        slot.watching = true;
        slot.openings += 1;
        // A new signal for this opening: one meant for the one before
        // (given, never taken) does not end it.
        slot.superseded = Arc::new(tokio::sync::Notify::new());
        Opened::Open(OpenStream {
            rx,
            sent: std::mem::take(&mut slot.sent),
            missed,
            opening: slot.openings,
            superseded: slot.superseded.clone(),
        })
    }

    /// `client`'s stream closed (its connection went): what it holds is
    /// kept, for the stream to be opened again. The opening it was, to
    /// tell later whether it was opened again ([`Self::reopened`]); none
    /// when the client is gone.
    pub fn close_stream(&self, client: u64, rx: Receiver<Message>, sent: Sent) -> Option<u64> {
        let mut clients = self.clients.lock().unwrap();
        let slot = clients.get_mut(&client)?;
        slot.rx = Some(rx);
        slot.sent = sent;
        slot.watching = false;
        Some(slot.openings)
    }

    /// `client`'s stream, closed since its opening `opening`, was not
    /// opened again: it is marked so it cannot be from now on, to be
    /// dropped. False when it was opened again, or the client is gone.
    pub fn expire(&self, client: u64, opening: u64) -> bool {
        let mut clients = self.clients.lock().unwrap();
        let Some(s) = clients.get_mut(&client) else {
            return false;
        };
        if s.expired || s.openings != opening || s.rx.is_none() {
            return false;
        }
        s.expired = true;
        true
    }

    /// Whether a remote client watches the session now: one that comes
    /// attaches to it. A program that only makes requests never opens a
    /// stream, and the process's own in-process clients are not watchers.
    pub fn watched(&self) -> bool {
        self.clients.lock().unwrap().values().any(|s| s.watching)
    }

    /// Whether `client`'s stream was never opened; if so it cannot be from
    /// now on (its receiving end is gone), so the client can be dropped.
    /// (One opened and closed since waits to be opened again.)
    pub fn close_unopened(&self, client: u64) -> bool {
        self.clients
            .lock()
            .unwrap()
            .get_mut(&client)
            .is_some_and(|s| s.openings == 0 && s.rx.take().is_some())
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
mod stream_tests {
    use super::*;

    fn ev(n: u64) -> Value {
        serde_json::json!({ "ev": "x", "n": n })
    }

    fn open(o: Opened) -> OpenStream {
        match o {
            Opened::Open(s) => s,
            Opened::Busy(_) => panic!("busy"),
            Opened::Refused => panic!("refused"),
        }
    }
    fn refused(o: Opened) -> bool {
        matches!(o, Opened::Refused)
    }

    /// The events a stream takes, numbered as it sends them (each counted
    /// `bytes` long).
    fn take_sized(s: &mut OpenStream, n: usize, bytes: usize) -> Vec<(u64, Value)> {
        (0..n)
            .map(|_| {
                let m = s.missed.pop_front().unwrap_or_else(|| {
                    let m = s.rx.try_recv().expect("an event");
                    (s.sent.record(m.clone(), bytes), m)
                });
                (m.0, (*m.1).clone())
            })
            .collect()
    }
    fn take(s: &mut OpenStream, n: usize) -> Vec<(u64, Value)> {
        take_sized(s, n, 10)
    }

    /// A stream that drops is opened again from the last event the client
    /// got: what it missed (sent as the connection went, or queued since)
    /// comes first, then what comes after, numbered on.
    #[test]
    fn a_stream_opened_again_goes_on_from_the_last_event_the_client_got() {
        let hub = Hub::default();
        let c = hub.register();
        let mut s = open(hub.open_stream(c, None));
        for n in 1..=3 {
            hub.send(c, &ev(n));
        }
        assert_eq!(take(&mut s, 3), vec![(1, ev(1)), (2, ev(2)), (3, ev(3))]);
        assert!(hub.watched());
        // The connection goes; the client got event 1 only. More is sent.
        hub.close_stream(c, s.rx, s.sent).expect("still known");
        assert!(!hub.watched());
        hub.send(c, &ev(4));
        let mut again = open(hub.open_stream(c, Some(1)));
        assert_eq!(
            take(&mut again, 3),
            vec![(2, ev(2)), (3, ev(3)), (4, ev(4))]
        );
    }

    /// A client opening its stream while the server still holds the one
    /// before (its connection gone unseen) has the one before told to end;
    /// once that gives back what it held, the client's opens.
    #[test]
    fn a_stream_opened_while_the_one_before_is_held_ends_that_one() {
        let hub = Hub::default();
        let c = hub.register();
        let mut s = open(hub.open_stream(c, None));
        hub.send(c, &ev(1));
        take(&mut s, 1);
        let Opened::Busy(end) = hub.open_stream(c, Some(1)) else {
            panic!("not busy");
        };
        // The signal is kept for the stream until it next waits.
        end.notify_one();
        let ended = s.superseded.clone();
        let rt = tokio::runtime::Builder::new_current_thread()
            .enable_all()
            .build()
            .unwrap();
        rt.block_on(async {
            tokio::time::timeout(std::time::Duration::from_secs(1), ended.notified())
                .await
                .expect("told to end");
        });
        hub.close_stream(c, s.rx, s.sent).expect("still known");
        let again = open(hub.open_stream(c, Some(1)));
        assert!(again.missed.is_empty());
        // The new stream has a signal of its own: the one given before
        // does not end it.
        assert!(!Arc::ptr_eq(&again.superseded, &end));
    }

    /// A stream is not opened again from an event it never sent, nor from
    /// one so old that what came after it is no longer kept; a refusal
    /// leaves it as it was.
    #[test]
    fn a_stream_is_not_opened_again_past_what_it_keeps() {
        let hub = Hub::default();
        let c = hub.register();
        let mut s = open(hub.open_stream(c, None));
        for n in 0..(KEPT as u64 + 10) {
            hub.send(c, &ev(n));
        }
        take(&mut s, KEPT + 10);
        hub.close_stream(c, s.rx, s.sent).expect("still known");
        assert!(refused(hub.open_stream(c, Some(KEPT as u64 + 11))));
        assert!(refused(hub.open_stream(c, Some(5))));
        assert!(refused(hub.open_stream(c, None)));
        let again = open(hub.open_stream(c, Some(KEPT as u64)));
        assert_eq!(again.missed.len(), 10);
    }

    /// What is kept is bounded by its size too, the last event kept
    /// whatever its size.
    #[test]
    fn what_a_stream_keeps_is_bounded_by_size() {
        let hub = Hub::default();
        let c = hub.register();
        let mut s = open(hub.open_stream(c, None));
        for n in 0..10 {
            hub.send(c, &ev(n));
        }
        // Each a quarter of what is kept, less a byte: four fit.
        take_sized(&mut s, 10, KEPT_BYTES / 4 - 1);
        assert_eq!(s.sent.kept.len(), 4);
        hub.send(c, &ev(10));
        take_sized(&mut s, 1, 2 * KEPT_BYTES);
        assert_eq!(s.sent.kept.len(), 1);
        assert_eq!(s.sent.bytes, 2 * KEPT_BYTES);
        hub.close_stream(c, s.rx, s.sent).expect("still known");
        assert!(refused(hub.open_stream(c, Some(9))));
        assert!(open(hub.open_stream(c, Some(10))).missed.len() == 1);
    }

    /// A stream that closed waits to be opened again: it is not one that
    /// was never opened; once it expires it cannot be.
    #[test]
    fn a_closed_stream_waits_to_be_opened_again_until_it_expires() {
        let hub = Hub::default();
        let c = hub.register();
        let s = open(hub.open_stream(c, None));
        let opening = hub.close_stream(c, s.rx, s.sent).expect("still known");
        assert!(!hub.close_unopened(c));
        let s = open(hub.open_stream(c, Some(0)));
        // Opened again: that closing does not expire it.
        assert!(!hub.expire(c, opening));
        let opening = hub.close_stream(c, s.rx, s.sent).expect("still known");
        assert!(hub.expire(c, opening));
        assert!(!hub.expire(c, opening));
        assert!(refused(hub.open_stream(c, Some(0))));
    }

    /// A client forgotten meanwhile cannot have its stream back.
    #[test]
    fn a_forgotten_clients_stream_is_gone() {
        let hub = Hub::default();
        let c = hub.register();
        let s = open(hub.open_stream(c, None));
        hub.forget(c);
        assert!(hub.close_stream(c, s.rx, s.sent).is_none());
        assert!(!hub.expire(c, 1));
        assert!(refused(hub.open_stream(c, None)));
    }

    #[test]
    fn idle_gate_does_not_miss_notify_between_gen_and_wait() {
        let gate = Arc::new(IdleGate::default());
        let seen = gate.gen();
        // Notify happens before wait_if_unchanged is entered.
        gate.notify();
        assert!(gate.wait_if_unchanged(seen));

        // Closing unblocks a parked waiter promptly and returns false.
        let seen2 = gate.gen();
        let g = gate.clone();
        let t = std::thread::spawn(move || g.wait_if_unchanged(seen2));
        std::thread::sleep(std::time::Duration::from_millis(10));
        gate.close();
        assert!(!t.join().unwrap());
    }

    #[test]
    fn hub_set_served_wakes_registered_gates() {
        let hub = Hub::default();
        let gate = Arc::new(IdleGate::default());
        hub.on_served(&gate);
        let seen = gate.gen();

        let g = gate.clone();
        let t = std::thread::spawn(move || g.wait_if_unchanged(seen));
        std::thread::sleep(std::time::Duration::from_millis(10));
        hub.set_served();
        assert!(t.join().unwrap());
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
