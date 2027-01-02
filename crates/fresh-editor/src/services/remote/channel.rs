//! Agent communication channel
//!
//! Handles request/response multiplexing over SSH stdin/stdout.
//! Supports transport hot-swapping for automatic reconnection:
//! the read/write tasks survive connection drops and resume when
//! a new transport is provided via `replace_transport()`.

use crate::services::remote::protocol::{AgentRequest, AgentResponse};
use std::collections::HashMap;
use std::io;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::io::{AsyncBufRead, AsyncBufReadExt, AsyncWrite, AsyncWriteExt};
use tokio::sync::{mpsc, oneshot};
use tracing::{debug, warn};

/// How long a stream may deliver nothing before its consumer gives up. An idle
/// bound, not a total one: every chunk resets it. Must exceed the agent's
/// `EXEC_KEEPALIVE_SECS` (`agent.py`), which keeps a quiet `exec` talking.
pub const STREAM_IDLE_TIMEOUT: Duration = Duration::from_secs(45);

/// What ended a wait for the next streamed chunk.
#[derive(Debug)]
pub enum ChunkWait {
    Data(serde_json::Value),
    /// The stream finished, or the connection went away under it.
    Closed,
    /// Nothing arrived for [`STREAM_IDLE_TIMEOUT`].
    Idle,
    /// The caller's cancellation flag was set.
    Cancelled,
}

/// Wait for the next streamed chunk, or for a reason to stop waiting.
///
/// `blocking_recv` wakes only on data, so it cannot see a caller that has gone
/// or a machine gone quiet. Polled rather than timed: this runs under
/// `spawn_blocking`, where a timer would cost a scratch thread per chunk.
pub fn recv_chunk_blocking(
    rx: &mut mpsc::Receiver<serde_json::Value>,
    cancel: &std::sync::atomic::AtomicBool,
    idle: Duration,
) -> ChunkWait {
    use std::sync::atomic::Ordering as AtomicOrdering;
    use tokio::sync::mpsc::error::TryRecvError;

    const MAX_NAP: Duration = Duration::from_millis(8);
    let start = std::time::Instant::now();
    let mut nap = Duration::from_micros(50);
    loop {
        match rx.try_recv() {
            Ok(value) => return ChunkWait::Data(value),
            Err(TryRecvError::Disconnected) => return ChunkWait::Closed,
            Err(TryRecvError::Empty) => {}
        }
        // Cancellation first: a gone caller should not wait out the idle bound.
        if cancel.load(AtomicOrdering::Relaxed) {
            return ChunkWait::Cancelled;
        }
        if start.elapsed() >= idle {
            return ChunkWait::Idle;
        }
        std::thread::sleep(nap);
        nap = (nap * 2).min(MAX_NAP);
    }
}

/// Default capacity for the per-request streaming data channel.
pub const DEFAULT_DATA_CHANNEL_CAPACITY: usize = 64;

/// Default timeout for remote requests. If a response is not received within
/// this duration, the request fails with `ChannelError::Timeout` and the
/// connection is marked as disconnected.
const DEFAULT_REQUEST_TIMEOUT: Duration = Duration::from_secs(10);

/// Test-only: microseconds to sleep in the consumer loop between chunks.
/// Set to a non-zero value from tests to simulate a slow consumer and
/// deterministically reproduce channel backpressure scenarios.
/// Always compiled (not cfg(test)) because integration tests need access.
pub static TEST_RECV_DELAY_US: AtomicU64 = AtomicU64::new(0);

/// Error type for channel operations
#[derive(Debug, thiserror::Error)]
pub enum ChannelError {
    #[error("IO error: {0}")]
    Io(#[from] io::Error),

    #[error("JSON error: {0}")]
    Json(#[from] serde_json::Error),

    #[error("Channel closed")]
    ChannelClosed,

    #[error("Request cancelled")]
    Cancelled,

    #[error("Request timed out")]
    Timeout,

    #[error("Remote error: {0}")]
    Remote(String),
}

/// Pending request state
struct PendingRequest {
    /// Channel for streaming data
    data_tx: mpsc::Sender<serde_json::Value>,
    /// Channel for final result
    result_tx: oneshot::Sender<Result<serde_json::Value, String>>,
}

/// Boxed async reader type used by the read task.
type BoxedReader = Box<dyn AsyncBufRead + Unpin + Send>;
/// Boxed async writer type used by the write task.
type BoxedWriter = Box<dyn AsyncWrite + Unpin + Send>;

/// Process-global source of stable per-channel ids. Lets the editor map an
/// `AsyncMessage::RemoteReconnected` back to the window whose authority owns
/// this channel, without the channel knowing anything about windows.
static NEXT_CHANNEL_ID: AtomicU64 = AtomicU64::new(1);

/// A streaming request in flight: its id, the stream of partial results,
/// and the final result.
pub type StreamingRequest = (
    u64,
    mpsc::Receiver<serde_json::Value>,
    oneshot::Receiver<Result<serde_json::Value, String>>,
);

/// Communication channel with the remote agent
pub struct AgentChannel {
    /// Stable identity for this channel, assigned at creation. Survives
    /// transport hot-swaps (the channel object is reused across reconnects),
    /// so it's a durable key for "this remote session".
    id: u64,
    /// Notified once each time the transport is hot-swapped back in
    /// (`replace_transport`). The editor spawns a forwarder that turns each
    /// notification into an `AsyncMessage::RemoteReconnected`, so a silent
    /// background reconnect reaches the app event-driven rather than by
    /// polling `is_connected()`.
    reconnect_notify: Arc<tokio::sync::Notify>,
    /// The user asks the reconnect task to try now ([`Self::ask_retry`]).
    retry_asked: tokio::sync::Notify,
    /// Why the attempt asked for failed, until it is taken.
    retry_failure: Mutex<Option<String>>,
    /// Sender to the write task
    write_tx: mpsc::Sender<String>,
    /// Pending requests awaiting responses
    pending: Arc<Mutex<HashMap<u64, PendingRequest>>>,
    /// Next request ID
    next_id: AtomicU64,
    /// Whether the channel is connected
    connected: Arc<std::sync::atomic::AtomicBool>,
    /// Capacity for per-request streaming data channels
    data_channel_capacity: usize,
    /// Timeout for individual requests (stored as milliseconds for atomic access)
    request_timeout_ms: AtomicU64,
    /// Sender to deliver a new reader to the read task after reconnection
    new_reader_tx: mpsc::Sender<BoxedReader>,
    /// Sender to deliver a new writer to the write task after reconnection
    new_writer_tx: mpsc::Sender<BoxedWriter>,
}

impl AgentChannel {
    /// Create a new channel from async read/write handles
    ///
    /// Must be called from within a Tokio runtime context.
    pub fn new(
        reader: tokio::io::BufReader<tokio::process::ChildStdout>,
        writer: tokio::process::ChildStdin,
    ) -> Self {
        Self::with_capacity(reader, writer, DEFAULT_DATA_CHANNEL_CAPACITY)
    }

    /// Create a new channel with a custom data channel capacity.
    ///
    /// Lower capacity makes channel overflow more likely if `try_send` is used,
    /// which is useful for stress-testing backpressure handling.
    pub fn with_capacity(
        reader: tokio::io::BufReader<tokio::process::ChildStdout>,
        writer: tokio::process::ChildStdin,
        data_channel_capacity: usize,
    ) -> Self {
        Self::from_transport(reader, writer, data_channel_capacity)
    }

    /// Create a new channel from any async reader/writer pair.
    ///
    /// This is the generic constructor used by both production code (via
    /// `new`/`with_capacity`) and tests (via arbitrary `AsyncBufRead`/`AsyncWrite`
    /// implementations like `DuplexStream`).
    ///
    /// Must be called from within a Tokio runtime context.
    pub fn from_transport<R, W>(reader: R, writer: W, data_channel_capacity: usize) -> Self
    where
        R: AsyncBufRead + Unpin + Send + 'static,
        W: AsyncWrite + Unpin + Send + 'static,
    {
        let pending: Arc<Mutex<HashMap<u64, PendingRequest>>> =
            Arc::new(Mutex::new(HashMap::new()));
        let connected = Arc::new(std::sync::atomic::AtomicBool::new(true));

        // Channel for outgoing requests (lives for the lifetime of the AgentChannel)
        let (write_tx, write_rx) = mpsc::channel::<String>(64);

        // Channels for delivering replacement transports on reconnection.
        // Capacity 1: at most one pending reconnection at a time.
        let (new_reader_tx, new_reader_rx) = mpsc::channel::<BoxedReader>(1);
        let (new_writer_tx, new_writer_rx) = mpsc::channel::<BoxedWriter>(1);

        // Spawn write task (lives for the lifetime of the AgentChannel)
        let connected_write = connected.clone();
        tokio::spawn(Self::write_task(
            Box::new(writer),
            write_rx,
            new_writer_rx,
            connected_write,
        ));

        // Spawn read task (lives for the lifetime of the AgentChannel)
        let pending_read = pending.clone();
        let connected_read = connected.clone();
        tokio::spawn(Self::read_task(
            Box::new(reader),
            new_reader_rx,
            pending_read,
            connected_read,
        ));

        Self {
            id: NEXT_CHANNEL_ID.fetch_add(1, Ordering::Relaxed),
            reconnect_notify: Arc::new(tokio::sync::Notify::new()),
            retry_asked: tokio::sync::Notify::new(),
            retry_failure: Mutex::new(None),
            write_tx,
            pending,
            next_id: AtomicU64::new(1),
            connected,
            data_channel_capacity,
            request_timeout_ms: AtomicU64::new(DEFAULT_REQUEST_TIMEOUT.as_millis() as u64),
            new_reader_tx,
            new_writer_tx,
        }
    }

    /// Long-lived write task. Reads outgoing messages from `write_rx` and
    /// writes them to the current transport. On transport error or when a new
    /// transport arrives via `new_writer_rx`, switches to the new writer.
    async fn write_task(
        mut writer: BoxedWriter,
        mut write_rx: mpsc::Receiver<String>,
        mut new_writer_rx: mpsc::Receiver<BoxedWriter>,
        connected: Arc<std::sync::atomic::AtomicBool>,
    ) {
        loop {
            // Biased so a waiting replacement is always taken before the next
            // message. `replace_transport` queues the writer before the reader,
            // and `connected` only turns true once the read task has the new
            // reader, so a request sent after a swap can find both branches
            // ready. An unbiased select could then pick the request and write
            // it to the old transport, where nobody answers it.
            tokio::select! {
                biased;
                // Reconnection: new transport arrived, switch immediately
                new_writer = new_writer_rx.recv() => {
                    match new_writer {
                        Some(w) => { writer = w; }
                        None => break, // AgentChannel dropped
                    }
                }
                // Normal path: send outgoing message
                msg = write_rx.recv() => {
                    let Some(msg) = msg else { break }; // AgentChannel dropped

                    let write_ok = writer.write_all(msg.as_bytes()).await.is_ok()
                        && writer.flush().await.is_ok();

                    if !write_ok {
                        connected.store(false, Ordering::SeqCst);
                        // Wait for replacement (can't select here, just block)
                        match new_writer_rx.recv().await {
                            Some(new_writer) => { writer = new_writer; continue; }
                            None => break,
                        }
                    }
                }
            }
        }
    }

    /// Long-lived read task. Reads responses from the current transport and
    /// dispatches them to pending requests. On transport error or when a new
    /// transport arrives, cleans up pending requests and switches readers.
    async fn read_task(
        mut reader: BoxedReader,
        mut new_reader_rx: mpsc::Receiver<BoxedReader>,
        pending: Arc<Mutex<HashMap<u64, PendingRequest>>>,
        connected: Arc<std::sync::atomic::AtomicBool>,
    ) {
        // The `pending` map is owned by the `AgentChannel`, not by this task,
        // so nobody releases the callers parked on those results if this task
        // simply goes away — which is exactly what runtime shutdown does: it
        // drops the task mid-await when the session keepalive that owns the
        // runtime is dropped (#3299). Failing them from a drop guard covers
        // that, and every other way out of the loop below, in one place.
        struct DrainOnDrop(Arc<Mutex<HashMap<u64, PendingRequest>>>);
        impl Drop for DrainOnDrop {
            fn drop(&mut self) {
                AgentChannel::drain_pending(&self.0);
            }
        }
        let _drain_on_drop = DrainOnDrop(Arc::clone(&pending));

        let mut line = String::new();

        loop {
            line.clear();

            tokio::select! {
                read_result = reader.read_line(&mut line) => {
                    match read_result {
                        Ok(0) | Err(_) => {
                            // EOF or error — transport is dead
                            connected.store(false, Ordering::SeqCst);
                            Self::drain_pending(&pending);

                            // Wait for replacement reader, then take it the
                            // way the branch below does — connected again
                            // included. A transport ending in EOF is the
                            // common case, not the odd one: a dropped SSH
                            // connection, or the old agent quitting as soon
                            // as the write task lets go of its stdin during
                            // a swap. Without the flag set here the channel
                            // stayed disconnected on a live transport, and
                            // `replace_transport_blocking` waited for it for
                            // ever.
                            match new_reader_rx.recv().await {
                                Some(new_reader) => {
                                    Self::drain_pending(&pending);
                                    reader = new_reader;
                                    connected.store(true, Ordering::SeqCst);
                                    continue;
                                }
                                None => break,
                            }
                        }
                        Ok(_) => {
                            if let Ok(resp) = serde_json::from_str::<AgentResponse>(&line) {
                                Self::handle_response(&pending, resp).await;
                            }
                        }
                    }
                }
                // Reconnection: new transport arrived, switch immediately.
                // Drain pending requests from the old connection first —
                // they were sent to the old agent and won't get responses
                // on the new one. Then mark connected so new requests can
                // be submitted.
                new_reader = new_reader_rx.recv() => {
                    match new_reader {
                        Some(r) => {
                            Self::drain_pending(&pending);
                            reader = r;
                            connected.store(true, Ordering::SeqCst);
                        }
                        None => break, // AgentChannel dropped
                    }
                }
            }
        }
    }

    /// Fail all pending requests with "connection closed" so callers don't hang.
    fn drain_pending(pending: &Arc<Mutex<HashMap<u64, PendingRequest>>>) {
        let mut pending = pending.lock().unwrap();
        for (id, req) in pending.drain() {
            match req.result_tx.send(Err("connection closed".to_string())) {
                Ok(()) => {}
                Err(_) => {
                    warn!("request {id}: receiver dropped during disconnect cleanup");
                }
            }
        }
    }

    /// Handle an incoming response.
    ///
    /// For streaming data, uses `send().await` to apply backpressure when the
    /// consumer is slower than the producer. This prevents silent data loss
    /// that occurred with `try_send` (#1059).
    async fn handle_response(
        pending: &Arc<Mutex<HashMap<u64, PendingRequest>>>,
        resp: AgentResponse,
    ) {
        // Send streaming data without holding the mutex (send().await may yield)
        if let Some(data) = resp.data {
            let data_tx = {
                let pending = pending.lock().unwrap();
                pending.get(&resp.id).map(|req| req.data_tx.clone())
            };
            if let Some(tx) = data_tx {
                // send().await blocks until the consumer drains a slot, providing
                // backpressure instead of silently dropping data.
                if tx.send(data).await.is_err() {
                    // Receiver was dropped — this is unexpected since callers
                    // should hold data_rx until the stream ends. Clean up the
                    // pending entry to avoid leaking the dead request.
                    warn!("request {}: data receiver dropped mid-stream", resp.id);
                    let mut pending = pending.lock().unwrap();
                    pending.remove(&resp.id);
                    return;
                }
            }
        }

        // Handle final result/error
        if resp.result.is_some() || resp.error.is_some() {
            let mut pending = pending.lock().unwrap();
            if let Some(req) = pending.remove(&resp.id) {
                let outcome = if let Some(result) = resp.result {
                    req.result_tx.send(Ok(result))
                } else if let Some(error) = resp.error {
                    req.result_tx.send(Err(error))
                } else {
                    // resp matched the outer condition (result or error is Some)
                    // but neither branch fired — unreachable by construction.
                    return;
                };
                match outcome {
                    Ok(()) => {}
                    Err(_) => {
                        // Receiver was dropped — this is unexpected since
                        // callers should hold result_rx until they get a result.
                        warn!("request {}: result receiver dropped", resp.id);
                    }
                }
            }
        }
    }

    /// Check if the channel is connected.
    ///
    /// Also false once the read/write tasks are gone. They ride on a runtime
    /// owned by the session keepalive, so closing or deleting a remote
    /// workspace drops that runtime and takes the tasks — and with them the
    /// receiving end of `write_tx` — along with it. Nothing can be serviced
    /// after that, so requests must fail fast rather than be submitted into a
    /// carrier that no longer has anyone at the other end.
    pub fn is_connected(&self) -> bool {
        self.connected.load(Ordering::SeqCst) && !self.write_tx.is_closed()
    }

    /// Replace the underlying transport with a new reader/writer pair.
    ///
    /// This is used for reconnection: after establishing a new SSH connection,
    /// call this method to feed the new stdin/stdout to the existing read/write
    /// tasks. The tasks will resume processing and `is_connected()` will return
    /// `true` once the first successful read/write completes.
    ///
    /// The `connected` flag is set to `true` by the read task after it has
    /// received the new reader and drained stale pending requests. This
    /// ensures no race between draining and new request submission.
    pub async fn replace_transport<R, W>(&self, reader: R, writer: W)
    where
        R: AsyncBufRead + Unpin + Send + 'static,
        W: AsyncWrite + Unpin + Send + 'static,
    {
        // Send new transports to the tasks. Order matters: send writer first
        // so the write task is ready before the read task marks connected
        // (which allows new requests to flow).
        // Send can only fail if the task exited (AgentChannel dropped).
        if self.new_writer_tx.send(Box::new(writer)).await.is_err() {
            warn!("replace_transport: write task is gone, cannot reconnect");
            return;
        }
        if self.new_reader_tx.send(Box::new(reader)).await.is_err() {
            warn!("replace_transport: read task is gone, cannot reconnect");
        }
        // The carrier was just hot-swapped back in: wake anyone watching for a
        // reconnect (the editor's forwarder → `AsyncMessage::RemoteReconnected`,
        // which respawns embedded terminals that died with the old carrier).
        // Fired here rather than when `connected` flips true because the
        // terminal respawn opens its own fresh carrier and doesn't depend on
        // the agent channel's drain completing.
        //
        // `notify_one` (not `notify_waiters`) so a swap that lands in the gap
        // between the forwarder's send and its next `notified()` still stores a
        // permit and is delivered — reconnect events can't be dropped. Multiple
        // swaps coalesce to one permit, which is fine: reattach is idempotent.
        self.reconnect_notify.notify_one();
        // Note: connected is set to true by the read task after it drains
        // stale pending requests and switches to the new reader.
    }

    /// Stable identity for this channel (see the `id` field).
    pub fn id(&self) -> u64 {
        self.id
    }

    /// A handle that is notified once per successful transport hot-swap. The
    /// editor awaits it to drive event-driven reconnect handling.
    pub fn reconnect_notify(&self) -> Arc<tokio::sync::Notify> {
        self.reconnect_notify.clone()
    }

    /// Have the reconnect task try now rather than when its wait is over.
    /// Nothing while the channel is connected.
    pub fn ask_retry(&self) {
        if !self.is_connected() {
            self.retry_asked.notify_one();
        }
    }

    /// [`Self::ask_retry`] was called since the last attempt.
    pub(crate) async fn retry_asked(&self) {
        self.retry_asked.notified().await;
    }

    /// The channel is connected again: nothing is asked for any more.
    pub(crate) async fn forget_retry(&self) {
        tokio::select! {
            biased;
            _ = self.retry_asked.notified() => {}
            _ = std::future::ready(()) => {}
        }
        *self.retry_failure.lock().unwrap() = None;
    }

    /// The attempt asked for failed, for `why`.
    pub(crate) fn retry_failed(&self, why: String) {
        *self.retry_failure.lock().unwrap() = Some(why);
    }

    /// Why the attempt [`Self::ask_retry`] asked for failed, once.
    pub fn take_retry_failure(&self) -> Option<String> {
        self.retry_failure.lock().unwrap().take()
    }

    /// Replace the underlying transport (blocking version for non-async contexts).
    ///
    /// Sends the new transport to the tasks and waits until the channel is
    /// marked as connected (i.e., the read task has drained stale requests
    /// and is ready to receive responses on the new reader).
    pub fn replace_transport_blocking<R, W>(&self, reader: R, writer: W)
    where
        R: AsyncBufRead + Unpin + Send + 'static,
        W: AsyncWrite + Unpin + Send + 'static,
    {
        if self
            .block_on_request(self.replace_transport(reader, writer))
            .is_err()
        {
            warn!("replace_transport_blocking: no runtime to drive the swap");
            return;
        }

        // Yield until the read task has processed the new reader.
        // This is typically immediate since the channel send above wakes
        // the read task's select!, which drains pending and sets connected.
        // `is_connected` also covers the tasks having gone away with their
        // runtime (a closed or deleted remote session), so a swap onto a
        // torn-down carrier leaves this loop instead of spinning forever
        // waiting for a `connected` flag nobody is left to set.
        while !self.is_connected() {
            if self.write_tx.is_closed() {
                warn!("replace_transport_blocking: transport tasks are gone");
                return;
            }
            std::thread::yield_now();
        }
    }

    /// Set the request timeout duration.
    ///
    /// Requests that don't receive a response within this duration will fail
    /// with `ChannelError::Timeout` and the connection will be marked as
    /// disconnected.
    pub fn set_request_timeout(&self, timeout: Duration) {
        self.request_timeout_ms
            .store(timeout.as_millis() as u64, Ordering::SeqCst);
    }

    /// Get the current request timeout duration.
    fn request_timeout(&self) -> Duration {
        Duration::from_millis(self.request_timeout_ms.load(Ordering::SeqCst))
    }

    /// Send a request and wait for the final result (ignoring streaming data)
    pub async fn request(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<serde_json::Value, ChannelError> {
        let (mut data_rx, result_rx) = self.request_streaming(method, params).await?;

        let timeout = self.request_timeout();

        // Drain streaming data and wait for final result, with timeout.
        let result = tokio::time::timeout(timeout, async {
            while data_rx.recv().await.is_some() {}
            result_rx
                .await
                .map_err(|_| ChannelError::ChannelClosed)?
                .map_err(ChannelError::Remote)
        })
        .await;

        match result {
            Ok(inner) => inner,
            Err(_elapsed) => {
                warn!("request '{}' timed out after {:?}", method, timeout);
                self.connected.store(false, Ordering::SeqCst);
                Err(ChannelError::Timeout)
            }
        }
    }

    /// Send a request that may stream data
    pub async fn request_streaming(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<
        (
            mpsc::Receiver<serde_json::Value>,
            oneshot::Receiver<Result<serde_json::Value, String>>,
        ),
        ChannelError,
    > {
        let (_id, data_rx, result_rx) = self.request_streaming_id(method, params).await?;
        Ok((data_rx, result_rx))
    }

    /// [`Self::request_streaming`], plus the request's id, so a consumer that
    /// stops reading can cancel the producer. Dropping the receivers only works
    /// as backpressure, which a quiet remote never feels.
    pub async fn request_streaming_id(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<StreamingRequest, ChannelError> {
        if !self.is_connected() {
            return Err(ChannelError::ChannelClosed);
        }

        let id = self.next_id.fetch_add(1, Ordering::SeqCst);

        // Create channels for response
        let (data_tx, data_rx) = mpsc::channel(self.data_channel_capacity);
        let (result_tx, result_rx) = oneshot::channel();

        // Register pending request
        {
            let mut pending = self.pending.lock().unwrap();
            pending.insert(id, PendingRequest { data_tx, result_tx });
        }

        // Build and send request
        let req = AgentRequest::new(id, method, params);
        self.write_tx
            .send(req.to_json_line())
            .await
            .map_err(|_| ChannelError::ChannelClosed)?;

        Ok((id, data_rx, result_rx))
    }

    /// Tell the agent to stop producing for `request_id`, without waiting for
    /// an answer. [`Self::cancel`] waits ten seconds for an ack, which is wrong
    /// when the machine is the one not answering. Best-effort.
    pub fn cancel_detached(&self, request_id: u64) {
        use crate::services::remote::protocol::cancel_params;
        let id = self.next_id.fetch_add(1, Ordering::SeqCst);
        let req = AgentRequest::new(id, "cancel", cancel_params(request_id));
        if self.write_tx.try_send(req.to_json_line()).is_err() {
            debug!("remote channel: could not post a cancel for request {request_id}");
        }
    }

    /// Block on `fut` from a synchronous context, safe to call whether or not
    /// the caller is already inside a Tokio runtime.
    ///
    /// The future is driven on a private, single-use `current_thread` runtime
    /// rather than the runtime the channel's read/write tasks ride on. Two
    /// separate hazards force that shape:
    ///
    /// * The blocking wrappers (`request_blocking`, …) are reached from the
    ///   plugin thread, which drives its own `current_thread` runtime while
    ///   servicing a synchronous plugin call (e.g. a remote `read_dir` from
    ///   the Orchestrator dock). Blocking there panics with "Cannot start a
    ///   runtime from within a runtime" — the crash reported when arrowing
    ///   onto an unreachable SSH workspace. When an ambient runtime is
    ///   detected, the work moves to a scratch OS thread that carries no
    ///   runtime context of its own and the caller just waits on the join.
    /// * The transport runtime belongs to the session keepalive, which is
    ///   dropped the instant the session goes away — closing a remote window,
    ///   or deleting an SSH workspace from the Orchestrator dock. A blocking
    ///   request still in flight on a background thread (the git-index
    ///   resolver, say) would then poll its timeout `Sleep` on a runtime that
    ///   is mid-shutdown, and tokio answers that with a panic: "A Tokio 1.x
    ///   context was found, but it is being shutdown." (#3299). A timer of
    ///   our own cannot be pulled out from under us that way.
    ///
    /// Only the read/write tasks actually need the transport runtime. The
    /// `tokio::sync` channels these futures wait on are runtime-agnostic, so
    /// a torn-down transport runtime surfaces as `ChannelError::ChannelClosed`
    /// — its tasks, and with them both ends of every pending request, are
    /// gone — instead of taking the calling thread down with a panic.
    fn block_on_request<F, T>(&self, fut: F) -> Result<T, ChannelError>
    where
        F: std::future::Future<Output = T> + Send,
        T: Send,
    {
        // Naming `Handle` only to ask whether this thread is inside a
        // runtime at all — a question about the caller, not a runtime we
        // intend to put work on, so there is nothing here to keep alive.
        #[allow(clippy::disallowed_types)]
        let inside_a_runtime = tokio::runtime::Handle::try_current().is_ok();
        if inside_a_runtime {
            std::thread::scope(|scope| {
                scope
                    .spawn(|| Self::block_on_private_runtime(fut))
                    .join()
                    .expect("remote channel block_on scratch thread panicked")
            })
        } else {
            Self::block_on_private_runtime(fut)
        }
    }

    /// Drive `fut` on a throwaway `current_thread` runtime owned by this call.
    ///
    /// Timers are the only driver enabled: the blocking-path futures hold no
    /// I/O resources of their own, they only wait on `tokio::sync` channels
    /// and their own timeout, so there is no reactor to set up and building
    /// the runtime costs about a microsecond — nothing against a round trip
    /// to the remote host.
    ///
    /// Must not be called from a thread that already carries a runtime
    /// context; `block_on_request` is what guarantees that.
    fn block_on_private_runtime<F, T>(fut: F) -> Result<T, ChannelError>
    where
        F: std::future::Future<Output = T>,
    {
        match tokio::runtime::Builder::new_current_thread()
            .enable_time()
            .build()
        {
            Ok(runtime) => Ok(runtime.block_on(fut)),
            Err(e) => {
                warn!("remote channel: could not build a runtime to block on: {e}");
                Err(ChannelError::Io(e))
            }
        }
    }

    /// Send a request synchronously (blocking).
    ///
    /// Safe to call from within or outside a Tokio runtime (see
    /// [`Self::block_on_request`]).
    pub fn request_blocking(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<serde_json::Value, ChannelError> {
        self.block_on_request(self.request(method, params))?
    }

    /// Send a request and collect all streaming data along with the final result
    pub async fn request_with_data(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<(Vec<serde_json::Value>, serde_json::Value), ChannelError> {
        let (mut data_rx, result_rx) = self.request_streaming(method, params).await?;

        // Idle deadline, reset on every chunk — NOT a cap on total transfer
        // time. A large file streaming over a slow link (e.g. a bandwidth-
        // throttled SSH host) makes steady progress but can take minutes in
        // total; a single `timeout(total)` around the whole collection killed
        // those healthy reads at the first deadline (and flipped `connected`
        // to false, falsely marking the session dead). Here the timeout only
        // fires when *no* chunk arrives for `idle_timeout` — a genuine stall.
        let idle_timeout = self.request_timeout();

        // Collect all streaming data, bounding each await on progress.
        let mut data = Vec::new();
        loop {
            match tokio::time::timeout(idle_timeout, data_rx.recv()).await {
                Ok(Some(chunk)) => {
                    data.push(chunk);

                    // Test hook: simulate slow consumer for backpressure testing.
                    // Zero-cost in production (atomic load + branch-not-taken).
                    let delay_us = TEST_RECV_DELAY_US.load(Ordering::Relaxed);
                    if delay_us > 0 {
                        tokio::time::sleep(tokio::time::Duration::from_micros(delay_us)).await;
                    }
                }
                Ok(None) => break, // stream closed: all data received
                Err(_elapsed) => {
                    warn!("streaming request stalled: no data for {:?}", idle_timeout);
                    self.connected.store(false, Ordering::SeqCst);
                    return Err(ChannelError::Timeout);
                }
            }
        }

        // Wait for the final result, also bounded by the idle deadline: once
        // the stream has closed the result should follow promptly, so a hang
        // here is a stall, not slow progress.
        match tokio::time::timeout(idle_timeout, result_rx).await {
            Ok(result) => {
                let result = result
                    .map_err(|_| ChannelError::ChannelClosed)?
                    .map_err(ChannelError::Remote)?;
                Ok((data, result))
            }
            Err(_elapsed) => {
                warn!(
                    "streaming request stalled awaiting result after {:?}",
                    idle_timeout
                );
                self.connected.store(false, Ordering::SeqCst);
                Err(ChannelError::Timeout)
            }
        }
    }

    /// Send a request with streaming data, synchronously (blocking).
    ///
    /// Safe to call from within or outside a Tokio runtime (see
    /// [`Self::block_on_request`]).
    pub fn request_with_data_blocking(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<(Vec<serde_json::Value>, serde_json::Value), ChannelError> {
        self.block_on_request(self.request_with_data(method, params))?
    }

    /// Send a streaming request synchronously, returning receivers for
    /// incremental processing.
    ///
    /// Unlike `request_with_data_blocking` which collects all data into
    /// memory, this returns the raw receivers so callers can process each
    /// chunk as it arrives (e.g., for `walk_files` where the server sends
    /// file paths in batches).
    ///
    /// Use `data_rx.blocking_recv()` to receive chunks from a sync context.
    #[allow(clippy::type_complexity)]
    pub fn request_streaming_blocking(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<
        (
            mpsc::Receiver<serde_json::Value>,
            oneshot::Receiver<Result<serde_json::Value, String>>,
        ),
        ChannelError,
    > {
        self.block_on_request(self.request_streaming(method, params))?
    }

    /// [`Self::request_streaming_blocking`], with the request's id.
    pub fn request_streaming_id_blocking(
        &self,
        method: &str,
        params: serde_json::Value,
    ) -> Result<StreamingRequest, ChannelError> {
        self.block_on_request(self.request_streaming_id(method, params))?
    }

    /// Cancel a request
    pub async fn cancel(&self, request_id: u64) -> Result<(), ChannelError> {
        use crate::services::remote::protocol::cancel_params;
        self.request("cancel", cancel_params(request_id)).await?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    // Tests are in the tests module to allow integration testing with mock agent
}
