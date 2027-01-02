//! Terminals: a PTY on the workspace's host, and its raw output.
//!
//! The server spawns the host's shell on a PTY (through the workspace's
//! [`Authority`](crate::workspace_server::host::authority::Authority), so
//! the same code serves a local shell, an SSH session or a devcontainer) and
//! streams the bytes. Each client runs its own terminal emulator on them
//! (xterm.js, the editor's) to draw it; the server keeps the screen too,
//! without scrollback, to read what the program shows and to answer what
//! the program asks its terminal (where the cursor is, what terminal it is,
//! its colors): one answer, given whether or not a client is looking, and
//! the clients give none. A replay buffer of recent output lets a client
//! that attaches late, or reconnects, rebuild the screen: every chunk
//! carries its offset in the stream, and the replay says where it ends, so
//! nothing is shown twice.
//!
//! The colors a workspace's terminals are drawn in are the workspace's:
//! each client says its theme's ([`Terms::set_colors`]), and those of the
//! client in use ([`Terms::in_use`]) are the workspace's. A program may set
//! its own (OSC 4/10/11), over them, for its terminal. Every client draws
//! each terminal in its colors ([`Output::recolor`]), so what a program is
//! told of them is what shows.
//!
//! A terminal may run a command instead of an interactive shell: an **agent
//! session** (a coding agent's CLI, or any long-running program). The server
//! watches every terminal for what the orchestrator shows at a glance: the
//! title a program sets (OSC 0/2), the bell, shell integration's marks, a
//! question on its screen, and when output last came, from which a
//! terminal's state is read ([`State`]) by the process's rules
//! ([`Detection`]). Every client shows that one reading.

use crate::services::terminal::{PaneColors, Relay, ShellPlace, TerminalColors, TerminalState};
use crate::workspace_server::host::detection::{Detection, Question, Rules};
use crate::workspace_server::host::hub::Room;
use crate::workspace_server::protocol::msg;
use anyhow::{anyhow, Result};
use base64::Engine;
use portable_pty::{native_pty_system, ChildKiller, MasterPty, PtySize};
use serde_json::{json, Value};
use std::collections::{HashMap, VecDeque};
use std::io::{Read, Write};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

/// How much recent output is kept for replay.
const REPLAY_BYTES: usize = 1 << 20;

/// Output this soon after the terminal was resized, or told its window
/// gained or lost focus, from a terminal that was quiet, is the program
/// redrawing for it, not working.
const NUDGE_GRACE: Duration = Duration::from_millis(1500);

/// What a terminal is doing, as read from its stream and its screen (the
/// rules and timings: [`Detection`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum State {
    /// Output within the idle window, or shell integration (OSC 133, OSC
    /// 9;4) says a command runs.
    Working,
    /// Quiet, and one of its screen's last lines asks the user something.
    Waiting,
    /// Quiet after work nobody has seen yet (`workspace.seen` sees it).
    Done,
    /// Quiet.
    Idle,
    /// No output yet.
    Unknown,
    /// Its program ended.
    Exited,
}

impl State {
    pub fn as_str(self) -> &'static str {
        match self {
            State::Working => "working",
            State::Waiting => "waiting",
            State::Done => "done",
            State::Idle => "idle",
            State::Unknown => "unknown",
            State::Exited => "exited",
        }
    }

    /// The order a workspace's terminals decide its state in: the first
    /// of them that any terminal is in.
    pub const RANK: [State; 6] = [
        State::Waiting,
        State::Working,
        State::Done,
        State::Idle,
        State::Unknown,
        State::Exited,
    ];
}

fn now_ms() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_millis() as u64)
}

/// When output came, as the state is read from it.
struct Activity {
    last_output: Option<Instant>,
    /// The same, as a time of day (ms since the epoch), for clients.
    last_output_ms: Option<u64>,
    /// When the current run of output began.
    burst: Instant,
    /// A run of output since the user last looked was work.
    worked: bool,
    /// When the terminal was last resized or told of focus.
    nudged: Option<Instant>,
}

impl Activity {
    fn new(now: Instant) -> Self {
        Activity {
            last_output: None,
            last_output_ms: None,
            burst: now,
            worked: false,
            nudged: None,
        }
    }

    fn quiet(&self, now: Instant, rules: &Rules) -> bool {
        self.last_output
            .is_none_or(|t| now.duration_since(t) >= rules.idle_after)
    }

    /// Output came at `now`.
    fn output(&mut self, now: Instant, rules: &Rules) {
        if self.quiet(now, rules) {
            // A redraw for a resize or focus is not work starting.
            if self
                .nudged
                .is_some_and(|n| now.duration_since(n) < NUDGE_GRACE)
            {
                return;
            }
            self.burst = now;
        }
        if now.duration_since(self.burst) >= rules.work_min {
            self.worked = true;
        }
        self.last_output = Some(now);
        self.last_output_ms = Some(now_ms());
    }
}

/// What a terminal's screen and output say, read at one moment.
struct Reading {
    state: State,
    question: Option<Question>,
    /// The screen's last lines with anything on them, from the cursor's
    /// down, read once it is quiet (none while it works).
    lines: Vec<String>,
}

fn read(
    screen: &TerminalState,
    a: &Activity,
    exited: bool,
    now: Instant,
    rules: &Rules,
) -> Reading {
    let state = |state| Reading {
        state,
        question: None,
        lines: Vec::new(),
    };
    if exited {
        return state(State::Exited);
    }
    let osc = screen.osc_activity();
    if osc == Some(true) {
        return state(State::Working);
    }
    let Some(last) = a.last_output else {
        return state(State::Unknown);
    };
    if osc != Some(false) && now.duration_since(last) < rules.idle_after {
        return state(State::Working);
    }
    let lines = screen_tail(screen, rules.recent_lines);
    let question = rules.question(&lines);
    let state = if question.is_some() {
        State::Waiting
    } else if a.worked {
        State::Done
    } else {
        State::Idle
    };
    Reading {
        state,
        question,
        lines,
    }
}

/// The last `n` lines with anything on them of what the program shows where
/// it waits for input ([`TerminalState::input_lines`]), trimmed.
fn screen_tail(screen: &TerminalState, n: usize) -> Vec<String> {
    let mut lines: Vec<String> = screen
        .input_lines()
        .iter()
        .map(|l| l.trim())
        .filter(|l| !l.is_empty())
        .rev()
        .take(n)
        .map(str::to_string)
        .collect();
    lines.reverse();
    lines
}

struct Output {
    /// The last [`REPLAY_BYTES`] bytes, ending at stream offset `end`.
    replay: VecDeque<u8>,
    end: u64,
    exited: bool,
    /// The screen, as the program draws it.
    screen: TerminalState,
    activity: Activity,
    /// The colors its clients were last told it is drawn in.
    colors: msg::TermPaneColors,
}

/// The colors `screen` is drawn in, as its clients are told them.
fn colors_of(screen: &TerminalState) -> msg::TermPaneColors {
    let rgb = |(r, g, b): (u8, u8, u8)| [r, g, b];
    let pane = screen.pane_colors();
    msg::TermPaneColors {
        foreground: rgb(pane.foreground),
        background: rgb(pane.background),
        palette: screen.palette().map(rgb).to_vec(),
    }
}

impl Output {
    /// Read `bytes` of its output: what the program asked of its terminal,
    /// answered, to be written back to it.
    fn scan(&mut self, bytes: &[u8], now: Instant, rules: &Rules) -> Vec<String> {
        self.screen.process_output(bytes);
        // What it copies is for the clients' own clipboards: each reads
        // the stream itself.
        self.screen.drain_clipboard_queue();
        self.activity.output(now, rules);
        // A program waits on its terminal's answers (Windows' ConPTY asks
        // where the cursor is before it shows anything at all), so this
        // screen, always here, the PTY's size and seeing every byte, gives
        // them, with no client looking too. The clients do not answer for
        // the server's terminals, or the program would read each answer
        // twice, the second as typed input.
        self.screen.drain_pty_write_queue()
    }

    /// Its colors, where they changed since its clients were last told
    /// them: the workspace's, or those its program set.
    fn recolor(&mut self) -> Option<msg::TermPaneColors> {
        let colors = colors_of(&self.screen);
        (colors != self.colors).then(|| {
            self.colors = colors.clone();
            colors
        })
    }
}

/// A terminal's cells' size in pixels, from its size in pixels where its
/// client said it (unknown otherwise): what a program that asks it
/// (`CSI 16 t`, `CSI 14 t`, to lay out its images) is told.
fn cell_pixels(screen: &TerminalState, size: PtySize) {
    if size.cols > 0 && size.rows > 0 {
        screen
            .graphics_host()
            .set_cell_size(size.pixel_width / size.cols, size.pixel_height / size.rows);
    }
}

/// Write `answers` to a terminal's program.
fn answer(writer: &Mutex<Box<dyn Write + Send>>, answers: &[String]) {
    if answers.is_empty() {
        return;
    }
    let mut w = writer.lock().unwrap();
    let written = answers
        .iter()
        .try_for_each(|a| w.write_all(a.as_bytes()))
        .and_then(|()| w.flush());
    if let Err(e) = written {
        // Its program is gone, and so is what it asked.
        tracing::debug!("terminal: an answer was not written: {e}");
    }
}

/// What runs in a terminal (see [`Terms::processes`]).
#[derive(Debug, Default)]
pub struct TermProcesses {
    #[cfg(unix)]
    pub foreground: Option<libc::pid_t>,
    #[cfg(unix)]
    pub tty: Option<std::path::PathBuf>,
    /// Its PTY master's descriptor, in the server's process (a client in
    /// the same process reads the foreground process group from it).
    #[cfg(unix)]
    pub master_fd: Option<std::os::unix::io::RawFd>,
    pub pid: Option<u32>,
}

struct Term {
    out: Arc<Mutex<Output>>,
    /// Its program's input: what its clients type, and what the server
    /// answers it.
    writer: Arc<Mutex<Box<dyn Write + Send>>>,
    /// Its PTY's master; none once its program ended on Windows, where
    /// the PTY is closed for its output to end (see [`Terms::open_command`]).
    master: Arc<Mutex<Option<Box<dyn MasterPty + Send>>>>,
    /// Stops its program; the thread waiting for the program holds it.
    killer: Box<dyn ChildKiller + Send + Sync>,
    pid: Option<u32>,
    /// The thread that waits for its program to end.
    waiter: Option<std::thread::JoinHandle<()>>,
    size: PtySize,
    /// The name it was opened with.
    name: String,
    /// The command it runs, `None` for an interactive shell.
    command: Option<String>,
    /// The command that takes an agent up again where it left off (its
    /// conversation), to run when the server starts again.
    resume: Option<String>,
    /// Where its shell runs: its program, or a client reaching it.
    place: ShellPlace,
}

impl Term {
    fn snapshot(&self, id: u64, now: Instant, rules: &Rules) -> Snapshot {
        let o = self.out.lock().unwrap();
        let r = read(&o.screen, &o.activity, o.exited, now, rules);
        Snapshot {
            id,
            name: self.name.clone(),
            command: self.command.clone(),
            resume: self.resume.clone(),
            relay: self.place.relay().cloned(),
            title: self.title(&o.screen),
            state: r.state,
            bells: o.screen.bells(),
            question: r.question,
            lines: r.lines,
            output_at: o.activity.last_output_ms,
            osc: o.screen.osc_activity(),
            worked: o.activity.worked,
        }
    }

    /// What runs, as its tab reads: the program in the foreground (for a
    /// shell elsewhere, its place), and the title it set (the editor's
    /// terminal tabs read the same, [`ShellPlace::tab_title`]).
    fn title(&self, screen: &TerminalState) -> String {
        use crate::services::terminal_title::sanitize_title;
        #[cfg(unix)]
        let program = self
            .place
            .is_here()
            .then(|| {
                self.master
                    .lock()
                    .unwrap()
                    .as_ref()
                    .and_then(|m| m.as_raw_fd())
            })
            .flatten()
            .and_then(crate::services::terminal::manager::foreground_process_name)
            .map(|n| sanitize_title(&n))
            .filter(|n| !n.is_empty());
        #[cfg(not(unix))]
        let program: Option<String> = None;
        let osc = Some(sanitize_title(screen.title())).filter(|t| !t.is_empty());
        self.place
            .tab_title(program.as_deref(), osc.as_deref())
            .unwrap_or_default()
    }
}

/// A terminal as it is now: its name, the agent command it runs (none: a
/// shell), how to resume it, its title, state and bells rung, and what the
/// state was read from.
pub struct Snapshot {
    pub id: u64,
    pub name: String,
    pub command: Option<String>,
    pub resume: Option<String>,
    /// Where its shell runs, when its program is a client reaching it.
    pub relay: Option<Relay>,
    pub title: String,
    pub state: State,
    pub bells: u64,
    /// The line on screen that asks the user, and the rule that read it so.
    pub question: Option<Question>,
    /// The screen's last lines, once it is quiet.
    pub lines: Vec<String>,
    /// When it last printed (ms since the epoch).
    pub output_at: Option<u64>,
    /// Shell integration's word: a command runs, or the last one ended.
    pub osc: Option<bool>,
    /// It did work nobody has seen.
    pub worked: bool,
}

impl Snapshot {
    /// Whether it runs an agent (not a shell).
    pub fn agent(&self) -> bool {
        self.command.is_some()
    }

    /// As `term.list` and the workspace status give it.
    pub fn json(&self) -> Value {
        json!({
            "id": self.id, "name": self.name, "command": self.command, "agent": self.agent(),
            "resume": self.resume, "relay": self.relay,
            "title": self.title, "state": self.state.as_str(), "bells": self.bells,
            "question": self.question.as_ref().map(Question::json),
            "lines": self.lines, "output_at": self.output_at, "osc": self.osc,
            "worked": self.worked,
        })
    }
}

/// The last terminal id a workspace gave: shared by every workspace started
/// under its id, so an id names one terminal for the server's life.
pub type TermIds = Arc<AtomicU64>;

pub struct Terms {
    map: Mutex<HashMap<u64, Term>>,
    next: TermIds,
    detection: Arc<Detection>,
    /// The workspace's colors, which every one of them is drawn in and
    /// answers with (where its program set none of its own): one value for
    /// all, shared by their screens.
    colors: TerminalColors,
    /// Each client's colors, and which client is in use.
    clients: Mutex<Clients>,
}

/// The colors each client's theme draws terminals in, and the client in use,
/// whose are the workspace's.
#[derive(Default)]
struct Clients {
    colors: HashMap<u64, PaneColors>,
    in_use: Option<u64>,
}

/// A command line as a terminal's name: itself, cut to 32 characters.
fn short(command: &str) -> String {
    let c = command.split_whitespace().collect::<Vec<_>>().join(" ");
    if c.chars().count() <= 32 {
        c
    } else {
        format!("{}…", c.chars().take(31).collect::<String>())
    }
}

fn b64(bytes: &[u8]) -> String {
    base64::engine::general_purpose::STANDARD.encode(bytes)
}

fn not_found(id: u64) -> anyhow::Error {
    crate::workspace_server::host::error::err(
        crate::workspace_server::host::error::Code::NotFound,
        format!("no terminal {id}"),
    )
}

impl Terms {
    pub fn new(detection: Arc<Detection>, next: TermIds) -> Self {
        Terms {
            map: Mutex::default(),
            next,
            detection,
            colors: TerminalColors::new(),
            clients: Mutex::default(),
        }
    }

    /// The colors terminal `id` is drawn in.
    pub fn colors(&self, id: u64) -> Result<msg::TermPaneColors> {
        let m = self.map.lock().unwrap();
        let t = m.get(&id).ok_or_else(|| not_found(id))?;
        let colors = t.out.lock().unwrap().colors.clone();
        Ok(colors)
    }

    /// `client`'s theme draws terminals in `colors`. They become the
    /// workspace's while it is the client in use, or when none has been.
    pub fn set_colors(&self, room: &Room, client: u64, colors: PaneColors) {
        let mut clients = self.clients.lock().unwrap();
        clients.colors.insert(client, colors);
        if clients.in_use.is_none_or(|c| c == client) {
            drop(clients);
            self.draw_in(room, colors);
        }
    }

    /// `client` is the one in use now (it typed in a terminal, or its
    /// window has the focus): its colors become the workspace's.
    pub fn in_use(&self, room: &Room, client: u64) {
        let mut clients = self.clients.lock().unwrap();
        if clients.in_use == Some(client) {
            return;
        }
        clients.in_use = Some(client);
        let colors = clients.colors.get(&client).copied();
        drop(clients);
        if let Some(colors) = colors {
            self.draw_in(room, colors);
        }
    }

    /// `client` is gone. The colors stay as they are until another client
    /// is in use or says its own.
    pub fn drop_client(&self, client: u64) {
        let mut clients = self.clients.lock().unwrap();
        clients.colors.remove(&client);
        if clients.in_use == Some(client) {
            clients.in_use = None;
        }
    }

    /// The workspace's colors are `colors`: every terminal is drawn in them
    /// (where its program set none of its own), and its program is told.
    /// A program that asked to be told when they turn light or dark
    /// (`CSI ? 2031 h`) is.
    fn draw_in(&self, room: &Room, colors: PaneColors) {
        if !self.colors.set(colors) {
            return;
        }
        for (id, t) in self.map.lock().unwrap().iter() {
            let (answers, recolored) = {
                let mut o = t.out.lock().unwrap();
                // Unchanged where its program set its own.
                let recolored = o.recolor();
                if recolored.is_some() {
                    o.screen.colors_changed();
                }
                (o.screen.drain_pty_write_queue(), recolored)
            };
            answer(&t.writer, &answers);
            if let Some(colors) = recolored {
                room.broadcast(&json!({"ev": "term.colors", "term": id, "colors": colors}));
            }
        }
    }

    /// The rules terminals are read by.
    pub fn rules(&self) -> Arc<Rules> {
        self.detection.rules()
    }

    /// A terminal running `builder` (its program, arguments, folder and
    /// environment): `command`, a command line it runs in the user's shell
    /// (none: the shell, or a program run as it is), with `resume`, the
    /// command that takes it up again later. `name` labels it (default: the
    /// command, or "Terminal"); `place`, where its shell runs.
    #[allow(clippy::too_many_arguments)]
    pub fn open_command(
        &self,
        room: Room,
        builder: portable_pty::CommandBuilder,
        place: ShellPlace,
        size: PtySize,
        name: Option<&str>,
        command: Option<&str>,
        resume: Option<&str>,
    ) -> Result<u64> {
        // Its program as this machine finds it: on Windows the PTY would
        // look it up on the registry's `PATH`, not this process's.
        let mut builder = builder;
        crate::services::terminal::manager::find_program_on_this_machine(&mut builder);
        let pair = native_pty_system()
            .openpty(size)
            .map_err(|e| anyhow!("{e}"))?;
        let mut child = pair
            .slave
            .spawn_command(builder)
            .map_err(|e| anyhow!("{e}"))?;
        drop(pair.slave);
        let mut reader = pair.master.try_clone_reader().map_err(|e| anyhow!("{e}"))?;
        let writer = Arc::new(Mutex::new(
            pair.master.take_writer().map_err(|e| anyhow!("{e}"))?,
        ));
        let master = Arc::new(Mutex::new(Some(pair.master)));
        let (killer, pid) = (child.clone_killer(), child.process_id());
        // Its output ends (the reader below reaches its end) when the PTY
        // hangs up. On Unix that is when the program and what it started
        // let the PTY go; a Windows pseudoconsole keeps its output open
        // after the program ends, until the PTY itself is closed, so there
        // it is closed once the program has ended.
        let waiter = {
            #[cfg(windows)]
            let master = master.clone();
            std::thread::spawn(move || {
                if let Err(e) = child.wait() {
                    tracing::warn!("terminal: waiting for its program: {e}");
                }
                #[cfg(windows)]
                drop(master.lock().unwrap().take());
            })
        };
        let id = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        let mut screen = TerminalState::screen_only(size.cols, size.rows);
        screen.set_colors(self.colors.clone());
        cell_pixels(&screen, size);
        let colors = colors_of(&screen);
        let out = Arc::new(Mutex::new(Output {
            replay: VecDeque::new(),
            end: 0,
            exited: false,
            screen,
            activity: Activity::new(Instant::now()),
            colors,
        }));
        {
            let out = out.clone();
            let writer = writer.clone();
            let detection = self.detection.clone();
            std::thread::spawn(move || {
                let mut buf = [0u8; 32768];
                loop {
                    match reader.read(&mut buf) {
                        Ok(0) | Err(_) => break,
                        Ok(n) => {
                            // Recorded and sent under one lock, so the offsets
                            // the clients see are in order.
                            let mut o = out.lock().unwrap();
                            let at = o.end;
                            o.replay.extend(&buf[..n]);
                            let over = o.replay.len().saturating_sub(REPLAY_BYTES);
                            o.replay.drain(..over);
                            o.end += n as u64;
                            let answers = o.scan(&buf[..n], Instant::now(), &detection.rules());
                            room.broadcast(
                                &json!({"ev": "term.data", "term": id, "at": at, "data": b64(&buf[..n])}),
                            );
                            // Its program set its own colors.
                            if let Some(colors) = o.recolor() {
                                room.broadcast(
                                    &json!({"ev": "term.colors", "term": id, "colors": colors}),
                                );
                            }
                            drop(o);
                            answer(&writer, &answers);
                        }
                    }
                }
                out.lock().unwrap().exited = true;
                room.broadcast(&json!({"ev": "term.exit", "term": id}));
            });
        }
        let name = name
            .map(str::to_string)
            .or_else(|| command.map(short))
            .unwrap_or_else(|| "Terminal".into());
        self.map.lock().unwrap().insert(
            id,
            Term {
                out,
                writer,
                master,
                killer,
                pid,
                waiter: Some(waiter),
                size,
                name,
                command: command.map(str::to_string),
                resume: resume.map(str::to_string),
                place,
            },
        );
        Ok(id)
    }

    /// The replay buffer, the stream offset it ends at, and what the
    /// terminal is.
    pub fn attach(&self, id: u64) -> Result<Value> {
        let m = self.map.lock().unwrap();
        let t = m.get(&id).ok_or_else(|| not_found(id))?;
        let mut v = t.snapshot(id, Instant::now(), &self.rules()).json();
        let o = t.out.lock().unwrap();
        let (a, b) = o.replay.as_slices();
        let mut bytes = a.to_vec();
        bytes.extend_from_slice(b);
        v["data"] = json!(b64(&bytes));
        v["end"] = json!(o.end);
        v["exited"] = json!(o.exited);
        v["cols"] = json!(t.size.cols);
        v["rows"] = json!(t.size.rows);
        v["colors"] = json!(o.colors);
        Ok(v)
    }

    /// The process group in the foreground of terminal `id`'s PTY (the
    /// shell, or what it runs), its PTY's device, and the shell's pid: what
    /// an editor in this process reads of its terminals (their titles,
    /// folders, programs to resume).
    pub fn processes(&self, id: u64) -> Result<TermProcesses> {
        let m = self.map.lock().unwrap();
        let t = m.get(&id).ok_or_else(|| not_found(id))?;
        #[cfg(unix)]
        let master = t.master.lock().unwrap();
        Ok(TermProcesses {
            #[cfg(unix)]
            foreground: master.as_ref().and_then(|m| m.process_group_leader()),
            #[cfg(unix)]
            tty: master.as_ref().and_then(|m| m.tty_name()),
            #[cfg(unix)]
            master_fd: master.as_ref().and_then(|m| m.as_raw_fd()),
            pid: t.pid,
        })
    }

    pub fn input(&self, id: u64, data: &[u8]) -> Result<()> {
        let mut m = self.map.lock().unwrap();
        let t = m.get_mut(&id).ok_or_else(|| not_found(id))?;
        // Focus in or out: the program may redraw for it.
        if data == b"\x1b[I" || data == b"\x1b[O" {
            t.out.lock().unwrap().activity.nudged = Some(Instant::now());
        }
        let mut w = t.writer.lock().unwrap();
        w.write_all(data)?;
        w.flush()?;
        Ok(())
    }

    /// Size the PTY (in cells, and in pixels where the client knows them:
    /// programs that draw images read them). With several clients
    /// attached, the last to resize wins, as with a shared tmux window.
    pub fn resize(&self, room: &Room, id: u64, size: PtySize) -> Result<()> {
        let mut m = self.map.lock().unwrap();
        let t = m.get_mut(&id).ok_or_else(|| not_found(id))?;
        if t.size != size {
            if let Some(master) = t.master.lock().unwrap().as_ref() {
                master.resize(size).map_err(|e| anyhow!("{e}"))?;
            }
            let cells = (t.size.cols, t.size.rows) != (size.cols, size.rows);
            t.size = size;
            let mut o = t.out.lock().unwrap();
            cell_pixels(&o.screen, size);
            if cells {
                o.screen.resize(size.cols, size.rows);
                o.activity.nudged = Some(Instant::now());
                drop(o);
                let (cols, rows) = (size.cols, size.rows);
                room.broadcast(&json!({"ev": "term.size", "term": id, "cols": cols, "rows": rows}));
            }
        }
        Ok(())
    }

    pub fn close(&self, id: u64) {
        let term = self.map.lock().unwrap().remove(&id);
        if let Some(mut t) = term {
            // The local end: the shell (or the `ssh`/`docker` client
            // reaching it, whose PTY hangs up the shell on the host).
            let _ = t.killer.kill();
            if let Some(waiter) = t.waiter.take() {
                let _ = waiter.join();
            }
        }
    }

    /// Send `signal` to every terminal's process group (each shell leads
    /// one, with what it runs): how many groups it reached. One it cannot
    /// signal does not keep it from the others; when none was reached, the
    /// first failure is the answer.
    pub fn signal(&self, signal: &str) -> Result<usize> {
        let pids: Vec<u32> = self
            .map
            .lock()
            .unwrap()
            .values()
            .filter_map(|t| t.pid)
            .collect();
        let mut sent = 0;
        let mut failed: Option<anyhow::Error> = None;
        for pid in pids {
            match crate::services::remote::signal_group(pid, signal) {
                Ok(true) => sent += 1,
                Ok(false) => {}
                Err(e) => {
                    tracing::warn!("terminal process group {pid}: {signal} not sent: {e}");
                    failed.get_or_insert(anyhow!(e));
                }
            }
        }
        match failed {
            Some(e) if sent == 0 => Err(e),
            _ => Ok(sent),
        }
    }

    pub fn close_all(&self) {
        for id in self.ids() {
            self.close(id);
        }
    }

    /// The user has seen what every terminal did: finished work is idle.
    pub fn seen(&self) {
        for t in self.map.lock().unwrap().values() {
            t.out.lock().unwrap().activity.worked = false;
        }
    }

    pub fn ids(&self) -> Vec<u64> {
        let mut v: Vec<u64> = self.map.lock().unwrap().keys().copied().collect();
        v.sort();
        v
    }

    /// Every terminal, in the order opened: `{id, name, command, agent,
    /// title, state, bells}`.
    /// Every terminal as it is now, by id.
    pub fn snapshots(&self) -> Vec<Snapshot> {
        let now = Instant::now();
        let rules = self.rules();
        let m = self.map.lock().unwrap();
        let mut ids: Vec<&u64> = m.keys().collect();
        ids.sort();
        ids.into_iter()
            .map(|id| m[id].snapshot(*id, now, &rules))
            .collect()
    }

    pub fn list(&self) -> Vec<Value> {
        self.snapshots().iter().map(Snapshot::json).collect()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct T {
        screen: TerminalState,
        a: Activity,
        rules: Rules,
    }

    impl T {
        fn new() -> Self {
            T {
                screen: TerminalState::screen_only(40, 6),
                a: Activity::new(Instant::now()),
                rules: Rules::builtin(),
            }
        }
        fn out(&mut self, bytes: &[u8], at: Instant) {
            self.screen.process_output(bytes);
            self.a.output(at, &self.rules);
        }
        fn state(&self, at: Instant) -> State {
            read(&self.screen, &self.a, false, at, &self.rules).state
        }
    }

    /// The server's screen answers what the program asks of its terminal,
    /// with no client looking: where the cursor is (what Windows' ConPTY
    /// asks before it shows anything at all), and its colors, which are the
    /// workspace's terminals' colors, as every client draws them.
    #[test]
    fn the_screen_answers_what_the_program_asks() {
        let colors = TerminalColors::new();
        colors.set(PaneColors {
            foreground: (1, 2, 3),
            background: (250, 250, 250),
            ..PaneColors::default()
        });
        let mut screen = TerminalState::screen_only(40, 6);
        screen.set_colors(colors.clone());
        let mut o = Output {
            replay: VecDeque::new(),
            end: 0,
            exited: false,
            colors: colors_of(&screen),
            screen,
            activity: Activity::new(Instant::now()),
        };
        let (now, rules) = (Instant::now(), Rules::builtin());
        assert_eq!(o.scan(b"ab\x1b[6n", now, &rules), vec!["\x1b[1;3R"]);
        let background = o.scan(b"\x1b]11;?\x07", now, &rules);
        assert!(
            background.len() == 1 && background[0].starts_with("\x1b]11;rgb:fafa/fafa/fafa"),
            "{background:?}"
        );
        // Light or dark: asked, and told when it changes once the program
        // asked to be.
        assert_eq!(o.scan(b"\x1b[?996n", now, &rules), vec!["\x1b[?997;2n"]);
        assert!(o.scan(b"\x1b[?2031h", now, &rules).is_empty());
        colors.set(PaneColors {
            foreground: (250, 250, 250),
            background: (0, 0, 0),
            ..PaneColors::default()
        });
        o.screen.colors_changed();
        assert_eq!(o.screen.drain_pty_write_queue(), vec!["\x1b[?997;1n"]);
        assert_eq!(o.recolor().map(|c| c.background), Some([0, 0, 0]));
        assert_eq!(o.recolor(), None);
    }

    /// The ANSI colors a client says are what programs are told and what the
    /// other clients draw; a client that says none has the standard ones.
    #[test]
    fn a_clients_ansi_colors_are_the_terminals() {
        let colors = TerminalColors::new();
        let mut screen = TerminalState::screen_only(40, 6);
        screen.set_colors(colors.clone());
        let mut o = Output {
            replay: VecDeque::new(),
            end: 0,
            exited: false,
            colors: colors_of(&screen),
            screen,
            activity: Activity::new(Instant::now()),
        };
        let ansi: Vec<[u8; 3]> = (0..16).map(|n| [n, 2, 3]).collect();
        let said = json!({"foreground": [9, 9, 9], "background": [0, 0, 0], "ansi": ansi});
        let set: msg::TermColorsSet = serde_json::from_value(said).unwrap();
        colors.set(set.pane());
        let told = o.recolor().expect("its clients are told");
        assert_eq!(told.palette[..16], ansi[..]);
        assert_eq!(told.pane(), set.pane());
        let answers = o.scan(b"\x1b]4;5;?\x07", Instant::now(), &Rules::builtin());
        assert_eq!(answers, vec!["\x1b]4;5;rgb:0505/0202/0303\x07"]);

        let said = json!({"foreground": [9, 9, 9], "background": [0, 0, 0]});
        let set: msg::TermColorsSet = serde_json::from_value(said).unwrap();
        assert_eq!(set.pane().ansi, PaneColors::default().ansi);
    }

    /// Colors a program sets for its own terminal are what it is drawn in
    /// and what it is told, over the workspace's, until it resets them; it
    /// is told when they turn it light or dark, and its clients are told
    /// them.
    #[test]
    fn a_programs_own_colors_are_its_terminals() {
        let colors = TerminalColors::new();
        colors.set(PaneColors {
            foreground: (250, 250, 250),
            background: (0, 0, 0),
            ..PaneColors::default()
        });
        let mut screen = TerminalState::screen_only(40, 6);
        screen.set_colors(colors);
        let mut o = Output {
            replay: VecDeque::new(),
            end: 0,
            exited: false,
            colors: colors_of(&screen),
            screen,
            activity: Activity::new(Instant::now()),
        };
        let (now, rules) = (Instant::now(), Rules::builtin());
        assert!(o.scan(b"\x1b[?2031h", now, &rules).is_empty());
        // Light background, and red changed, then both asked in one go.
        let answers = o.scan(
            b"\x1b]11;rgb:ff/ff/ff\x07\x1b]4;1;rgb:12/34/56\x07\x1b]11;?\x07\x1b]4;1;?\x07",
            now,
            &rules,
        );
        assert_eq!(answers.len(), 3, "{answers:?}");
        assert!(
            answers[0].starts_with("\x1b]11;rgb:ffff/ffff/ffff"),
            "{answers:?}"
        );
        assert!(
            answers[1].starts_with("\x1b]4;1;rgb:1212/3434/5656"),
            "{answers:?}"
        );
        assert_eq!(answers[2], "\x1b[?997;2n");
        let told = o.recolor().expect("its clients are told");
        assert_eq!(
            (told.background, told.palette[1]),
            ([255, 255, 255], [0x12, 0x34, 0x56])
        );
        // Reset: the workspace's again.
        assert_eq!(o.scan(b"\x1b]111\x07", now, &rules), vec!["\x1b[?997;1n"]);
        assert_eq!(o.recolor().map(|c| c.background), Some([0, 0, 0]));
    }

    #[test]
    fn the_screen_tells_title_bells_and_questions() {
        let mut t = T::new();
        let now = Instant::now();
        t.out(b"\x1b]0;build: running\x07$ ", now);
        assert_eq!((t.screen.title(), t.screen.bells()), ("build: running", 0));
        t.out(b"\x1b[31mred\x1b[0m\x07\x07", now);
        assert_eq!(t.screen.bells(), 2);
        // What a full-screen program shows, wherever it parks its cursor.
        t.out(
            b"\x1b[2J\x1b[4;1H\x1b[1mDo you want to proceed?\x1b[0m\r\n\xe2\x9d\xaf 1. Yes\x1b[1;1H",
            now,
        );
        let r = read(
            &t.screen,
            &t.a,
            false,
            now + Duration::from_secs(6),
            &t.rules,
        );
        assert_eq!(r.state, State::Waiting);
        assert_eq!(r.question.unwrap().line, "\u{276f} 1. Yes");
        assert_eq!(r.lines, ["Do you want to proceed?", "\u{276f} 1. Yes"]);
        // A shell's question, answered: history above the prompt.
        let mut t = T::new();
        t.out(b"$ read -p 'Continue (y/n) ' x\r\nContinue (y/n) ", now);
        let later = now + Duration::from_secs(6);
        assert_eq!(t.state(later), State::Waiting);
        t.out(b"y\r\n$ ", now);
        assert_eq!(t.state(later), State::Idle);
    }

    #[test]
    fn states_follow_output_work_and_shell_integration() {
        let t0 = Instant::now();
        let at = |ms: u64| t0 + Duration::from_millis(ms);
        let mut t = T::new();
        assert_eq!(t.state(at(0)), State::Unknown);
        // A prompt: output, but no run of work.
        t.out(b"$ ", at(0));
        assert_eq!(t.state(at(100)), State::Working);
        assert_eq!(t.state(at(6000)), State::Idle);
        // Output for two seconds: work; quiet after it, done until seen.
        for ms in (7000..=9000).step_by(500) {
            t.out(b"x", at(ms));
        }
        assert_eq!(t.state(at(9500)), State::Working);
        assert_eq!(t.state(at(15000)), State::Done);
        t.a.worked = false;
        assert_eq!(t.state(at(15000)), State::Idle);
        // A redraw for a resize, while quiet, is not work.
        t.a.nudged = Some(at(16000));
        t.out(b"\x1b[Hredraw", at(16100));
        assert_eq!(t.state(at(16200)), State::Idle);
        // Shell integration: a running command works while silent; a
        // finished one is quiet at once.
        t.out(b"\x1b]133;C\x07", at(20000));
        assert_eq!(t.state(at(60000)), State::Working);
        t.out(b"\x1b]133;D;0\x07", at(60000));
        assert_eq!(t.state(at(60001)), State::Idle);
        t.out(b"\x1b]9;4;1;50\x07", at(61000));
        assert_eq!(t.state(at(90000)), State::Working);
        t.out(b"\x1b]9;4;0;0\x07", at(90000));
        assert_eq!(t.state(at(90001)), State::Idle);
        assert_eq!(
            read(&t.screen, &t.a, true, at(90001), &t.rules).state,
            State::Exited
        );
    }
}
