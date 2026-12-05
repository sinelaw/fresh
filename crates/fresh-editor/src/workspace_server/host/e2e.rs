//! End to end: the server over HTTP on a real port, with two kinds of
//! clients — the protocol's own client (as a browser speaks it), and the
//! terminal editor working through its workspace-server authority, down to
//! an `Editor` editing a shared document next to another client.
//!
//! The agent (files and one-shot processes for the editor) needs `python3`
//! on this machine, as it does on any host the editor reaches.

use crate::model::ot::Prim;
use crate::services::env_provider::EnvProvider;
use crate::services::workspace_trust::WorkspaceTrust;
use crate::workspace_server::host::authority::HostSpec;
use crate::workspace_server::host::orchestrator::{Open, Orchestrator};
use crate::workspace_server::protocol::client::Client;
use crate::workspace_server::protocol::msg::{self, Event, Route};
use fresh_editor_core::model::host_path::AsHostPath;
use fresh_editor_core::model::journal::apply_prims;
use std::path::PathBuf;
use std::sync::Arc;
use std::time::{Duration, Instant};

/// A server on a port of its own, serving one workspace: a folder holding
/// `files`.
struct Server {
    addr: String,
    root: PathBuf,
    _orch: Arc<Orchestrator>,
    _dir: tempfile::TempDir,
}

impl Server {
    fn start(files: &[(&str, &str)]) -> Server {
        let dir = tempfile::tempdir().unwrap();
        for (name, text) in files {
            std::fs::write(dir.path().join(name), text).unwrap();
        }
        let root = dir.path().canonicalize().unwrap();
        let orch = Arc::new(Orchestrator::new(false, None));
        orch.open(&Open::new(HostSpec::Local, root.to_str().unwrap(), true))
            .unwrap();
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        listener.set_nonblocking(true).unwrap();
        // As the server prints it: with its token.
        let addr =
            crate::workspace_server::http::address(&listener.local_addr().unwrap().to_string());
        let o = orch.clone();
        std::thread::spawn(move || {
            let rt = tokio::runtime::Builder::new_multi_thread()
                .worker_threads(2)
                .enable_all()
                .build()
                .unwrap();
            rt.block_on(async move {
                let l = tokio::net::TcpListener::from_std(listener).unwrap();
                axum::serve(l, crate::workspace_server::http::router(o))
                    .await
                    .unwrap();
            });
        });
        Server {
            addr,
            root,
            _orch: orch,
            _dir: dir,
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    /// The editor's authority for this server's workspace.
    fn editor_authority(
        &self,
    ) -> (
        crate::services::authority::Authority,
        crate::workspace_server::editor_client::Keepalive,
    ) {
        crate::workspace_server::editor_client::connect(
            &self.addr,
            &self.root,
            Arc::new(WorkspaceTrust::permissive()),
            Arc::new(EnvProvider::inactive()),
        )
        .expect("the editor reaches the workspace through the server")
    }
}

fn runtime() -> tokio::runtime::Runtime {
    tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .enable_all()
        .build()
        .unwrap()
}

/// Wait (up to 15 s) until `f` holds; whether it did.
fn until(mut f: impl FnMut() -> bool) -> bool {
    let end = Instant::now() + Duration::from_secs(15);
    while Instant::now() < end {
        if f() {
            return true;
        }
        std::thread::sleep(Duration::from_millis(20));
    }
    false
}

/// A protocol client's whole text of document `doc`.
async fn text_of(c: &Client, doc: u64) -> String {
    let len = c
        .request("doc.info", serde_json::json!({ "doc": doc }))
        .await
        .unwrap()["len"]
        .as_u64()
        .unwrap() as usize;
    c.call(&msg::DocText {
        doc,
        start: 0,
        end: len,
    })
    .await
    .unwrap()
    .text
    .to_str_lossy()
    .into_owned()
}

#[test]
fn two_clients_edit_one_document_concurrently_and_converge() {
    let s = Server::start(&[("a.txt", "hello\n")]);
    runtime().block_on(async {
        let (a, _) = Client::connect(&s.addr, None).await.unwrap();
        let (b, _) = Client::connect(&s.addr, None).await.unwrap();
        let path = s.path("a.txt").to_string_lossy().into_owned();
        let open = msg::DocOpen {
            path: Some(path),
            untitled: None,
        };
        let da = a.call(&open).await.unwrap();
        let db = b.call(&open).await.unwrap();
        assert_eq!(da.doc, db.doc, "one document, held by both");
        let mut seen = a.follow(Route::Doc(da.doc));
        // Both edit the same version at once.
        let v = da.version;
        let ea = msg::DocEdit {
            doc: da.doc,
            base: v,
            ops: vec![Prim::Ins {
                pos: 0,
                text: "A".into(),
            }],
        };
        let eb = msg::DocEdit {
            doc: db.doc,
            base: v,
            ops: vec![Prim::Ins {
                pos: 5,
                text: "B".into(),
            }],
        };
        let (ra, rb) = tokio::join!(a.call(&ea), b.call(&eb));
        ra.unwrap();
        rb.unwrap();
        let text = text_of(&a, da.doc).await;
        assert_eq!(text, "AhelloB\n");
        // Every client sees the same edits in the same order, and applying
        // them gives the server's text.
        let mut replica = "hello\n".to_string();
        for _ in 0..2 {
            let ev = tokio::time::timeout(Duration::from_secs(10), seen.recv())
                .await
                .unwrap()
                .unwrap();
            let Event::DocOps(o) = ev else {
                panic!("{ev:?}")
            };
            replica = apply_prims(&replica, &o.ops);
        }
        assert_eq!(replica, text);
    });
}

#[test]
fn a_piped_process_echoes_and_ends() {
    let s = Server::start(&[]);
    runtime().block_on(async {
        use tokio::io::{AsyncBufReadExt, AsyncWriteExt};
        let (c, _) = Client::connect(&s.addr, None).await.unwrap();
        let mut pipe = c
            .open_pipe(&msg::ProcPipe {
                program: "cat".into(),
                args: vec![],
                cwd: None,
                env: vec![],
            })
            .await
            .unwrap();
        pipe.stdin.write_all(b"ping\n").await.unwrap();
        let mut out = tokio::io::BufReader::new(pipe.stdout);
        let mut line = String::new();
        tokio::time::timeout(Duration::from_secs(10), out.read_line(&mut line))
            .await
            .unwrap()
            .unwrap();
        assert_eq!(line, "ping\n");
        // Its input ends: so does cat, with its code.
        pipe.stdin.shutdown().await.unwrap();
        drop(pipe.stdin);
        let code = tokio::time::timeout(Duration::from_secs(10), pipe.exit)
            .await
            .unwrap()
            .unwrap();
        assert_eq!(code, Some(0));
    });
}

#[test]
fn the_editors_authority_reaches_files_processes_and_servers_through_the_server() {
    let s = Server::start(&[("a.txt", "hello\n")]);
    let (auth, _keep) = s.editor_authority();
    // Files, through the editor's agent the server runs.
    let path = s.path("a.txt");
    assert_eq!(
        auth.filesystem.read_file(path.as_host()).unwrap(),
        b"hello\n"
    );
    let rt = runtime();
    // One-shot processes, through the agent.
    let out = rt
        .block_on(auth.process_spawner.spawn(
            "sh".into(),
            vec!["-c".into(), "echo hi; pwd".into()],
            Some(s.root.to_string_lossy().into_owned()),
        ))
        .unwrap();
    assert_eq!(out.stdout, format!("hi\n{}\n", s.root.display()));
    // A language server's pipe: what is written comes back.
    rt.block_on(async {
        use tokio::io::{AsyncBufReadExt, AsyncWriteExt};
        let mut child = auth
            .long_running_spawner
            .spawn_stdio("cat", &[], Vec::new(), Some(&s.root), None)
            .await
            .unwrap();
        let mut stdin = child.take_stdin().unwrap();
        let mut stdout = tokio::io::BufReader::new(child.take_stdout().unwrap());
        stdin.write_all(b"Content-Length: 2\r\n").await.unwrap();
        stdin.flush().await.unwrap();
        let mut line = String::new();
        tokio::time::timeout(Duration::from_secs(10), stdout.read_line(&mut line))
            .await
            .unwrap()
            .unwrap();
        assert_eq!(line, "Content-Length: 2\r\n");
        assert!(!child.spawned_locally());
        child.kill().await.unwrap();
    });
}

#[test]
fn the_editors_terminals_run_on_the_server() {
    use std::io::Read;
    let s = Server::start(&[]);
    let (auth, _keep) = s.editor_authority();
    let pty = auth
        .terminal_wrapper
        .pty
        .clone()
        .expect("terminals open on the server");
    let pair = pty
        .0
        .openpty(portable_pty::PtySize {
            rows: 24,
            cols: 80,
            pixel_width: 0,
            pixel_height: 0,
        })
        .unwrap();
    let mut cmd = portable_pty::CommandBuilder::new("sh");
    cmd.args(["-c", "echo from-the-server; sleep 30"]);
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    let mut reader = pair.master.try_clone_reader().unwrap();
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut seen = String::new();
        let mut buf = [0u8; 4096];
        while let Ok(n) = reader.read(&mut buf) {
            if n == 0 {
                break;
            }
            seen.push_str(&String::from_utf8_lossy(&buf[..n]));
            if seen.contains("from-the-server") {
                let _ = tx.send(());
                break;
            }
        }
    });
    rx.recv_timeout(Duration::from_secs(15))
        .expect("the terminal's output arrives");
    child.kill().unwrap();
    child.wait().unwrap();
}

/// The terminal editor and another client (as a browser) edit one file:
/// each sees the other's edits, the editor's undo undoes only its own, and
/// saving writes what both made.
#[test]
fn the_editor_and_another_client_share_a_document() {
    use crate::input::keybindings::Action;
    use crate::test_api::EditorTestApi;
    let s = Server::start(&[("a.txt", "hello\n")]);
    let (auth, _keep) = s.editor_authority();
    let state_dir = tempfile::tempdir().unwrap();
    let mut ed = crate::app::Editor::for_test(
        fresh_editor_core::config::Config::default(),
        80,
        24,
        Some(s.root.clone()),
        crate::config_io::DirectoryContext::for_testing(state_dir.path()),
        crate::view::color_support::ColorCapability::TrueColor,
        Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
        None,
        None,
        false,
        false,
        false,
    )
    .unwrap();
    let window = ed.active_window_id();
    ed.set_session_authority(window, auth);
    let path = s.path("a.txt");
    ed.open_file(&path).unwrap();
    assert_eq!(ed.buffer_text(), "hello\n");
    let tick = |ed: &mut crate::app::Editor| {
        crate::app::editor_tick(ed, || Ok(())).unwrap();
    };

    // The other client.
    let rt = runtime();
    let (other, _) = rt.block_on(Client::connect(&s.addr, None)).unwrap();
    let doc = rt
        .block_on(other.call(&msg::DocOpen {
            path: Some(path.to_string_lossy().into_owned()),
            untitled: None,
        }))
        .unwrap()
        .doc;
    let server_text = |rt: &tokio::runtime::Runtime| rt.block_on(text_of(&other, doc));

    // Typed in the editor: the server has it.
    ed.dispatch(Action::InsertChar('X'));
    assert!(
        until(|| {
            tick(&mut ed);
            server_text(&rt) == "Xhello\n"
        }),
        "the server has the editor's edit: {:?}",
        server_text(&rt)
    );

    // Typed elsewhere: the editor has it.
    let version = rt
        .block_on(other.request("doc.info", serde_json::json!({ "doc": doc })))
        .unwrap()["version"]
        .as_u64()
        .unwrap();
    rt.block_on(other.call(&msg::DocEdit {
        doc,
        base: version,
        ops: vec![Prim::Ins {
            pos: 7,
            text: "world\n".into(),
        }],
    }))
    .unwrap();
    assert!(
        until(|| {
            tick(&mut ed);
            ed.buffer_text() == "Xhello\nworld\n"
        }),
        "the editor has the other client's edit: {:?}",
        ed.buffer_text()
    );

    // Undo undoes the editor's own edit, not the other's.
    ed.dispatch(Action::Undo);
    assert!(
        until(|| {
            tick(&mut ed);
            server_text(&rt) == "hello\nworld\n"
        }),
        "undo reaches the server: {:?}",
        server_text(&rt)
    );
    assert_eq!(ed.buffer_text(), "hello\nworld\n");

    // Saving is the server's: the file has both clients' text.
    ed.dispatch(Action::Save);
    assert!(
        until(|| {
            tick(&mut ed);
            std::fs::read_to_string(&path).unwrap() == "hello\nworld\n"
        }),
        "saved: {:?}",
        std::fs::read_to_string(&path)
    );
}
