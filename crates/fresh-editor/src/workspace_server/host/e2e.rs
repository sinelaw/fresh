//! End to end: the server over HTTP on a real port, with two kinds of
//! clients — the protocol's own client (as a browser speaks it), and the
//! terminal editor working through its workspace-server authority, down to
//! an `Editor` editing a shared document next to another client.
//!
use crate::model::ot::Prim;
use crate::services::env_provider::EnvProvider;
use crate::services::workspace_trust::{TrustLevel, WorkspaceTrust};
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
    /// Its workspace, which every request names.
    workspace: msg::WindowId,
    _orch: Arc<Orchestrator>,
    _dir: tempfile::TempDir,
}

impl Server {
    fn start(files: &[(&str, &str)]) -> Server {
        Self::start_as(files, true)
    }

    /// [`Server::start`], its workspace opened `trusted` or restricted.
    fn start_as(files: &[(&str, &str)], trusted: bool) -> Server {
        let dir = tempfile::tempdir().unwrap();
        for (name, text) in files {
            std::fs::write(dir.path().join(name), text).unwrap();
        }
        let root = dir.path().canonicalize().unwrap();
        let orch = Arc::new(Orchestrator::new(None));
        let (opened, _) = orch
            .open(&Open::new(HostSpec::Local, root.to_str().unwrap(), trusted))
            .unwrap();
        let workspace = opened.id.clone();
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
            workspace,
            _orch: orch,
            _dir: dir,
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.root.join(name)
    }

    /// A client of this server, its requests naming the workspace.
    async fn client(&self) -> Client {
        let (c, _) = Client::connect(&self.addr).await.unwrap();
        c.in_workspace(self.workspace.clone())
    }

    /// The editor's authority for this server's workspace.
    fn editor_authority(
        &self,
    ) -> (
        crate::services::authority::Authority,
        crate::workspace_server::editor_client::Keepalive,
    ) {
        self.editor_authority_trusting(WorkspaceTrust::permissive())
    }

    /// [`Server::editor_authority`], of an editor whose trust is `trust`.
    fn editor_authority_trusting(
        &self,
        trust: WorkspaceTrust,
    ) -> (
        crate::services::authority::Authority,
        crate::workspace_server::editor_client::Keepalive,
    ) {
        crate::workspace_server::editor_client::connect(
            &self.addr,
            &self.root,
            Arc::new(trust),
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
        let a = s.client().await;
        let b = s.client().await;
        let path = s.path("a.txt").to_string_lossy().into_owned();
        let open = msg::DocOpen {
            path: Some(path),
            untitled: None,
            full_load: false,
            followed: false,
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
        let c = s.client().await;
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
    // Files: each call made by the workspace's filesystem (`fs.call`).
    let fs = &auth.filesystem;
    let path = s.path("a.txt");
    assert_eq!(fs.read_file(path.as_host()).unwrap(), b"hello\n");
    assert_eq!(fs.read_range(path.as_host(), 1, 3).unwrap(), b"ell");
    assert_eq!(fs.metadata(path.as_host()).unwrap().size, 6);
    assert_eq!(
        fs.metadata(s.path("none").as_host()).unwrap_err().kind(),
        std::io::ErrorKind::NotFound
    );
    assert!(fs.remote_connection_info().is_some());
    // A file written through a writer the server keeps open; a name
    // already taken refuses an exclusive create, as the filesystem does.
    {
        use std::io::Write;
        let mut w = fs.create_new_file(s.path("b.txt").as_host()).unwrap();
        w.write_all(b"written").unwrap();
        w.sync_all().unwrap();
    }
    assert_eq!(std::fs::read(s.path("b.txt")).unwrap(), b"written");
    assert_eq!(
        fs.create_new_file(s.path("b.txt").as_host())
            .err()
            .unwrap()
            .kind(),
        std::io::ErrorKind::AlreadyExists
    );
    {
        use std::io::{Read, Seek};
        let mut r = fs.open_file(s.path("b.txt").as_host()).unwrap();
        r.seek(std::io::SeekFrom::Start(4)).unwrap();
        let mut rest = String::new();
        r.read_to_string(&mut rest).unwrap();
        assert_eq!(rest, "ten");
    }
    let names: Vec<String> = fs
        .read_dir(s.root.as_host())
        .unwrap()
        .into_iter()
        .map(|e| e.name)
        .collect();
    let never = std::sync::atomic::AtomicBool::new(false);
    let mut walked = Vec::new();
    fs.walk_files(s.root.as_host(), &[], &never, &mut |_, rel| {
        walked.push(rel.to_string());
        true
    })
    .unwrap();
    for name in ["a.txt", "b.txt"] {
        assert!(names.iter().any(|n| n == name), "{names:?}");
        assert!(walked.iter().any(|n| n == name), "{walked:?}");
    }
    // A walk stopped by its caller ends there.
    let mut seen = 0;
    fs.walk_files(s.root.as_host(), &[], &never, &mut |_, _| {
        seen += 1;
        false
    })
    .unwrap();
    assert_eq!(seen, 1);
    let rt = runtime();
    // One-shot processes, run by the server: piped (bytes) and to their
    // end.
    let out = rt
        .block_on(auth.programs().process_spawner.spawn(
            "sh".into(),
            vec!["-c".into(), "echo hi; echo > ran-here".into()],
            Some(s.root.to_string_lossy().into_owned()),
        ))
        .unwrap();
    assert_eq!(out.stdout, "hi\n");
    // In the folder it was given.
    assert!(s.root.join("ran-here").is_file());
    let (_keep_running, never_killed) = tokio::sync::oneshot::channel();
    let out = rt
        .block_on(auth.programs().process_spawner.spawn_cancellable(
            "sh".into(),
            vec!["-c".into(), "echo out; echo err >&2; exit 3".into()],
            None,
            None,
            never_killed,
        ))
        .unwrap();
    assert_eq!(
        (out.stdout.as_str(), out.stderr.as_str(), out.exit_code),
        ("out\n", "err\n", 3)
    );
    // A language server's pipe: what is written comes back.
    rt.block_on(async {
        use tokio::io::{AsyncBufReadExt, AsyncWriteExt};
        let mut child = auth
            .programs()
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

/// A restricted workspace gives an editor that does not trust it its
/// files, and runs only what Restricted allows anywhere: a program from
/// `$PATH`, not one of the project's own, and no `sudo`.
#[test]
fn a_restricted_workspace_gives_the_editor_files_and_runs_only_what_is_safe() {
    let s = Server::start_as(
        &[("a.txt", "hello\n"), ("tool.sh", "#!/bin/sh\necho ran\n")],
        false,
    );
    let (auth, _keep) = s.editor_authority_trusting(WorkspaceTrust::new(
        Some(s.root.clone()),
        TrustLevel::Restricted,
    ));
    let fs = &auth.filesystem;
    assert_eq!(fs.read_file(s.path("a.txt").as_host()).unwrap(), b"hello\n");
    fs.write_file(s.path("b.txt").as_host(), b"b").unwrap();
    assert_eq!(std::fs::read(s.path("b.txt")).unwrap(), b"b");
    let refused = fs
        .sudo_write(s.path("c.txt").as_host(), b"c", None, None)
        .unwrap_err();
    assert!(refused.to_string().contains("restricted"), "{refused}");
    assert!(!s.path("c.txt").exists());
    let ran = runtime()
        .block_on(auth.programs().process_spawner.spawn(
            "sh".into(),
            vec!["-c".into(), "echo safe".into()],
            None,
        ))
        .unwrap();
    assert_eq!(ran.stdout, "safe\n");
    let refused = runtime()
        .block_on(auth.programs().process_spawner.spawn(
            s.path("tool.sh").to_string_lossy().into_owned(),
            vec![],
            None,
        ))
        .unwrap_err();
    assert!(
        refused.to_string().contains("from inside the project"),
        "{refused}"
    );
}

#[test]
fn the_editors_terminals_run_on_the_server() {
    use std::io::Read;
    let s = Server::start(&[]);
    let (auth, _keep) = s.editor_authority();
    let pty = auth
        .programs()
        .terminal_wrapper
        .pty
        .clone()
        .expect("terminals open on the server");
    let (pair, _colors) = pty
        .0
        .openpty(
            portable_pty::PtySize {
                rows: 24,
                cols: 80,
                pixel_width: 0,
                pixel_height: 0,
            },
            std::sync::Arc::new(|| {}),
            &crate::services::terminal::ShellPlace::Here,
        )
        .unwrap();
    let mut cmd = portable_pty::CommandBuilder::new("sh");
    cmd.args(["-c", "echo from-the-server; sleep 30"]);
    let mut child = pair.slave.spawn_command(cmd).unwrap();
    let mut reader = pair.master.try_clone_reader().unwrap();
    // The server answers what the program asks of its terminal (Windows'
    // ConPTY shows nothing until it is told where the cursor is), so this
    // test, its client, only reads.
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
        crate::workspace_server::editor_client::start_server(
            &crate::config_io::DirectoryContext::for_testing(state_dir.path()).data_dir,
        ),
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
    ed.open_remote_window(
        Arc::new(crate::services::authority::Connection::plain(auth)),
        s.root.clone(),
        crate::services::authority::SessionAuthoritySpec::Local,
    );
    let path = s.path("a.txt");
    ed.open_file(&path).unwrap();
    assert_eq!(ed.buffer_text(), "hello\n");
    let tick = |ed: &mut crate::app::Editor| {
        crate::app::editor_tick(ed, || Ok(())).unwrap();
    };

    // The other client.
    let rt = runtime();
    let other = rt.block_on(s.client());
    let doc = rt
        .block_on(other.call(&msg::DocOpen {
            path: Some(path.to_string_lossy().into_owned()),
            untitled: None,
            full_load: false,
            followed: false,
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
