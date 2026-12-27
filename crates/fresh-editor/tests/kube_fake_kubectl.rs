//! End-to-end K8s tests against a fake `kubectl` — no cluster, no root.
//!
//! The K8s authority is, at bottom, "spawn `kubectl exec … -- <cmd>` and speak
//! to it." `tests/fixtures/fake-kube/kubectl` makes that runnable locally: it
//! runs the post-`--` command on this machine (the "pod") and returns canned
//! success for the management verbs. So these tests drive the *real*
//! production code paths — the real `kubectl_exec_argv`, the real agent
//! bootstrap, the real `RemoteFileSystem` / `RemoteProcessSpawner` /
//! `KubectlLongRunningSpawner` — with only the cluster substituted.
//!
//! The "pod workspace" is a real local temp dir, so the agent's absolute paths
//! resolve without any chroot.

use fresh_editor_core::model::host_path::AsHostPath;
use std::path::PathBuf;
use std::sync::Arc;

use fresh::model::filesystem::FileSystem;
use fresh::services::authority::{connect_kube_authority, RemoteAgentSpec};
use fresh::services::env_provider::EnvProvider;
use fresh::services::remote::{KubeConnection, KubeTarget, RemoteFileSystem};
use fresh::services::workspace_trust::WorkspaceTrust;

/// Put the fake-kubectl fixtures dir in front of PATH until the returned
/// pin drops, so `Command::new("kubectl")` resolves to the shim. PATH is
/// process-global and every test file runs in the one `all_tests` binary,
/// so this goes through the same pin as every other shim instead of a
/// permanent prepend.
fn fake_kubectl_on_path() -> crate::common::global_state::PathPin {
    let dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/fake-kube");
    assert!(
        dir.join("kubectl").exists(),
        "fake kubectl shim missing at {}",
        dir.display()
    );
    crate::common::global_state::pin_path_with_dir_first(&dir)
}

fn python3_available() -> bool {
    let Some(path) = std::env::var_os("PATH") else {
        return false;
    };
    std::env::split_paths(&path).any(|d| d.join("python3").exists())
}

fn multi_thread_rt() -> tokio::runtime::Runtime {
    tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .enable_all()
        .build()
        .expect("runtime")
}

fn target(workspace: &std::path::Path) -> KubeTarget {
    KubeTarget {
        context: Some("fake-ctx".to_string()),
        namespace: "test".to_string(),
        pod: "fake-pod".to_string(),
        container: None,
        workspace: Some(workspace.to_string_lossy().into_owned()),
    }
}

#[test]
fn kube_connection_round_trips_a_file_through_fake_kubectl() {
    let _path = fake_kubectl_on_path();
    if !python3_available() {
        eprintln!("skipping: python3 not found on PATH");
        return;
    }

    let workspace = tempfile::tempdir().expect("tempdir");
    let ws = workspace.path().to_path_buf();
    let rt = multi_thread_rt();

    // The real connect: real argv, real agent bootstrap, real channel — only
    // the cluster is faked.
    let connection = rt
        .block_on(KubeConnection::connect(target(&ws)))
        .expect("KubeConnection::connect over fake kubectl");
    assert!(connection.is_connected(), "agent channel is live");

    // A write+read round-trip over the real RemoteFileSystem exercises the
    // whole transport: kubectl_exec_argv → fake kubectl → local python agent →
    // AgentChannel → filesystem protocol.
    let fs = RemoteFileSystem::new(connection.channel(), "k8s:test/fake-pod".to_string());
    let file = ws.join("hello.txt");
    fs.write_file(file.as_host(), b"cloud workspace")
        .expect("write_file over the agent channel");
    assert_eq!(
        fs.read_file(file.as_host())
            .expect("read_file over the agent channel"),
        b"cloud workspace"
    );
    // The bytes really landed on the local "pod" filesystem.
    assert_eq!(std::fs::read(&file).unwrap(), b"cloud workspace");
    assert!(fs.exists(file.as_host()));

    drop(connection);
}

/// Repro for the "Channel closed right after attach" bug: the agent channel
/// must survive the editor's per-instance runtime being dropped — which is
/// exactly what the attach-restart does (installing the authority restarts the
/// editor, dropping its runtime). The keepalive has to own the runtime the
/// channel runs on; if the channel instead rides the runtime the *caller*
/// attached on, dropping that runtime kills the channel and every file op
/// fails with "channel closed".
///
/// RED on the current code (channel binds to the caller's runtime; the
/// keepalive owns no runtime); GREEN once the keepalive owns a dedicated one.
#[test]
fn agent_channel_survives_dropping_the_attach_runtime() {
    let _path = fake_kubectl_on_path();
    if !python3_available() {
        eprintln!("skipping: python3 not found on PATH");
        return;
    }
    let workspace = tempfile::tempdir().expect("tempdir");
    let ws = workspace.path().to_path_buf();
    let f = ws.join("survive.txt");

    // `editor_rt` models the editor's per-instance runtime: the attach runs on
    // it, and the attach-restart then drops it.
    let editor_rt = multi_thread_rt();
    let (authority, _keepalive) = editor_rt
        .block_on(connect_kube_authority(
            target(&ws),
            vec![],
            Arc::new(WorkspaceTrust::permissive()),
            Arc::new(EnvProvider::inactive()),
            None,
        ))
        .expect("connect over fake kubectl");

    // Channel is live right after connect.
    authority
        .filesystem
        .write_file(f.as_host(), b"alive")
        .expect("write before the simulated restart");

    // Simulate the editor restart: drop the editor's runtime while KEEPING the
    // keepalive (production parks it in session_keepalive across the rebuild).
    // The channel must keep working — that is the keepalive's entire job.
    drop(editor_rt);

    // After the drop, a bound-to-the-dropped-runtime channel makes `read_file`
    // either return Err (channel closed) or panic (`block_on` on a dropped
    // runtime). Catch both so the failure is a clean, descriptive RED.
    let read = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        authority.filesystem.read_file(f.as_host())
    }));
    match read {
        Ok(Ok(bytes)) => assert_eq!(bytes, b"alive"),
        Ok(Err(e)) => panic!(
            "agent channel closed after the editor runtime was dropped: {e} \
             — the keepalive must own the runtime the channel runs on"
        ),
        Err(_) => panic!(
            "read_file panicked after the editor runtime was dropped (block_on \
             on a dropped runtime) — the keepalive must own the channel's runtime"
        ),
    }
}

#[test]
fn attach_spec_payload_parses_and_connects_through_fake_kubectl() {
    let _path = fake_kubectl_on_path();
    if !python3_available() {
        eprintln!("skipping: python3 not found on PATH");
        return;
    }

    let workspace = tempfile::tempdir().expect("tempdir");
    let ws = workspace.path().to_path_buf();

    // The exact JSON the k8s-workspace plugin emits and the
    // `attachRemoteAgent` op parses — driven through the real
    // parse → connect path `handle_attach_remote_agent` runs (minus the
    // editor's runtime/bridge hop, which is trivial plumbing).
    let json = serde_json::json!({
        "transport": {
            "kind": "kubectl-exec",
            "context": "fake-ctx",
            "namespace": "test",
            "pod": "fake-pod",
            "workspace": ws.to_string_lossy(),
        },
        "base_env": [["E2E_BASE", "base"]],
    });
    let spec: RemoteAgentSpec = serde_json::from_value(json).expect("attach spec parses");
    let (target, base_env) = spec.into_kube_target();

    let rt = multi_thread_rt();
    let (authority, _keepalive) = rt
        .block_on(connect_kube_authority(
            target,
            base_env,
            Arc::new(WorkspaceTrust::permissive()),
            Arc::new(EnvProvider::inactive()),
            None,
        ))
        .expect("connect from parsed attach spec");

    assert!(authority.programs().display_label.starts_with("k8s:"));
    assert_eq!(authority.programs().terminal_wrapper.command, "kubectl");

    // The connected authority's filesystem works end to end.
    let f = ws.join("spec.txt");
    authority.filesystem.write_file(f.as_host(), b"via-spec").unwrap();
    assert_eq!(authority.filesystem.read_file(f.as_host()).unwrap(), b"via-spec");
}

#[test]
fn kube_authority_spawns_one_shot_and_lsp_through_fake_kubectl() {
    let _path = fake_kubectl_on_path();
    if !python3_available() {
        eprintln!("skipping: python3 not found on PATH");
        return;
    }

    let workspace = tempfile::tempdir().expect("tempdir");
    let ws = workspace.path().to_path_buf();
    let rt = multi_thread_rt();

    let trust = std::sync::Arc::new(WorkspaceTrust::permissive());
    let env = std::sync::Arc::new(EnvProvider::inactive());

    // Assemble the full authority over the fake cluster. `base_env` is the
    // captured in-pod probe applied to LSP spawns / command_exists.
    let (authority, _keepalive) = rt
        .block_on(connect_kube_authority(
            target(&ws),
            vec![("E2E_BASE".to_string(), "base".to_string())],
            std::sync::Arc::clone(&trust),
            std::sync::Arc::clone(&env),
            None,
        ))
        .expect("connect_kube_authority over fake kubectl");

    // The authority is shaped correctly.
    assert_eq!(authority.programs().terminal_wrapper.command, "kubectl");
    assert!(authority.programs().display_label.starts_with("k8s:"));

    // Filesystem (agent channel).
    let f = ws.join("a.txt");
    authority.filesystem.write_file(f.as_host(), b"hi").unwrap();
    assert_eq!(authority.filesystem.read_file(f.as_host()).unwrap(), b"hi");

    // One-shot process spawn routes through the agent's `exec` (i.e. runs in
    // the "pod"). Use `sh -c` so it's robust across systems.
    let r = rt
        .block_on(authority.programs().process_spawner.spawn(
            "sh".to_string(),
            vec!["-c".to_string(), "printf one-shot-ok".to_string()],
            None,
        ))
        .expect("one-shot spawn");
    assert_eq!(r.exit_code, 0);
    assert_eq!(r.stdout, "one-shot-ok");

    // command_exists routes through a separate `kubectl exec` (the LSP
    // spawner), replaying base_env so PATH matches what a server would see.
    assert!(
        rt.block_on(authority.programs().long_running_spawner.command_exists("sh")),
        "sh resolves in the pod"
    );
    assert!(
        !rt.block_on(
            authority
                .programs()
                .long_running_spawner
                .command_exists("definitely-not-a-real-binary-xyz")
        ),
        "missing binary reported absent"
    );

    // Long-running (LSP-style) stdio spawn: env (base + per-call) and cwd must
    // be applied via the `sh -lc` wrapper, and stdin↔stdout must round-trip.
    let mut child = rt
        .block_on(authority.programs().long_running_spawner.spawn_stdio(
            "sh",
            &[
                "-c".to_string(),
                "echo \"$E2E_VAR|$E2E_BASE|$(pwd)\"; cat".to_string(),
            ],
            vec![("E2E_VAR".to_string(), "call".to_string())],
            Some(ws.as_path()),
            None,
        ))
        .expect("spawn_stdio");

    let mut stdin = child.take_stdin().expect("stdin piped");
    let stdout = child.take_stdout().expect("stdout piped");

    let (header, echoed) = rt.block_on(async move {
        use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};
        let mut reader = BufReader::new(stdout);
        let mut header = String::new();
        reader
            .read_line(&mut header)
            .await
            .expect("read header line");
        // Round-trip through `cat`, then close stdin so it drains and exits.
        stdin.write_all(b"pong\n").await.expect("write stdin");
        stdin.flush().await.expect("flush stdin");
        drop(stdin);
        let mut echoed = String::new();
        reader
            .read_line(&mut echoed)
            .await
            .expect("read echoed line");
        (header, echoed)
    });

    // per-call env, base env, and cwd all honored:
    assert!(header.contains("call"), "per-call env applied: {header:?}");
    assert!(header.contains("|base|"), "base_env applied: {header:?}");
    assert!(
        header.contains(ws.to_string_lossy().as_ref()),
        "cwd applied: {header:?} (ws={})",
        ws.display()
    );
    // stdin→cat→stdout round-trip:
    assert_eq!(echoed, "pong\n");

    rt.block_on(child.kill()).ok();
}

/// A machine opened only to be read (`openMachine` with no window behind it)
/// gets `TrustLevel::Blocked`: it can read the disk and run nothing.
#[test]
fn a_blocked_authority_reads_the_machine_but_runs_nothing_on_it() {
    let _path = fake_kubectl_on_path();
    if !python3_available() {
        eprintln!("skipping: python3 not found on PATH");
        return;
    }

    let workspace = tempfile::tempdir().expect("tempdir");
    let ws = workspace.path().to_path_buf();
    std::fs::write(ws.join("transcript.jsonl"), b"{\"cwd\":\"/srv\"}\n").expect("seed a transcript");

    let rt = multi_thread_rt();
    let (authority, _keepalive) = rt
        .block_on(connect_kube_authority(
            target(&ws),
            vec![],
            // What `start_remote_connect(.., for_machine = true)` passes.
            Arc::new(WorkspaceTrust::new(
                None,
                fresh::services::workspace_trust::TrustLevel::Blocked,
            )),
            Arc::new(EnvProvider::inactive()),
            None,
        ))
        .expect("connect over fake kubectl");

    assert_eq!(
        authority
            .filesystem
            .read_file(ws.join("transcript.jsonl").as_host())
            .expect("a blocked authority still reads files"),
        b"{\"cwd\":\"/srv\"}\n"
    );

    // The refusal is the trust gate, not a missing binary: `true` exists.
    let spawned = rt.block_on(authority.programs().process_spawner.spawn(
        "true".to_string(),
        Vec::new(),
        None,
    ));
    assert!(
        spawned.is_err(),
        "a machine opened only to be read must refuse to run commands, got {:?}",
        spawned.map(|o| o.exit_code)
    );
}
