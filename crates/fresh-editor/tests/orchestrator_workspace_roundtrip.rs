//! Property tests for workspace capture → restore round-tripping
//! (issue #2056, Stage 1 safety net).
//!
//! The invariant: saving a window's workspace and restoring it into a
//! fresh editor reproduces the same set of open files. This pins the
//! "faithful per-window restore" half of the spec and de-risks the
//! Stage 1 refactor (moving capture/restore onto `Window`): the
//! observable round-trip behavior must not change.
//!
//! Also hosts the [`stable_id`] suite for durable workspace identity.

use fresh::config::Config;
use fresh::config_io::DirectoryContext;
use fresh::model::filesystem::StdFileSystem;
use proptest::prelude::*;
use std::collections::BTreeSet;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use fresh::model::filesystem::Canonical;

fn editor_in(project: &Path, dir_context: &DirectoryContext) -> fresh::app::Editor {
    let filesystem: Arc<dyn fresh::model::filesystem::FileSystem + Send + Sync> =
        Arc::new(StdFileSystem);
    let config = Config {
        check_for_updates: false,
        ..Config::default()
    };
    fresh::app::Editor::for_test(
        config,
        80,
        24,
        Some(project.to_path_buf()),
        fresh::workspace_server::editor_client::start_server(&dir_context.data_dir),
        dir_context.clone(),
        fresh::view::color_support::ColorCapability::TrueColor,
        filesystem,
        None,
        None,
        false,
        false,
        false,
    )
    .unwrap()
}

/// Open file paths in the active window, as a sorted set.
fn open_paths(editor: &fresh::app::Editor) -> BTreeSet<PathBuf> {
    editor.active_window().buffers.paths().into_iter().collect()
}

/// A file's stem as the round-trip draws it: an ordinary name, never one
/// of Windows' device names (`prn.txt` is the printer there, whatever its
/// extension, and its path comes back in its `\\?\` form).
fn file_stem() -> impl Strategy<Value = String> {
    "[a-z][a-z0-9]{2,7}".prop_filter("not a Windows device name", |n| {
        let device = matches!(n.as_str(), "con" | "prn" | "aux" | "nul")
            || ((n.starts_with("com") || n.starts_with("lpt"))
                && n.len() == 4
                && n.as_bytes()[3].is_ascii_digit()
                && n.as_bytes()[3] != b'0');
        !device
    })
}

proptest! {
    #![proptest_config(ProptestConfig { cases: 40, ..ProptestConfig::default() })]

    /// Any set of opened files round-trips through save → restore.
    #[test]
    fn open_files_roundtrip_through_workspace(
        names in prop::collection::btree_set(file_stem(), 1..=5),
        // a few external (out-of-project) files exercise the
        // `external_files` path specifically.
        ext_names in prop::collection::btree_set(file_stem(), 0..=3),
    ) {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        let external = sandbox.path().join("external");
        let data_home = sandbox.path().join("data-home");
        std::fs::create_dir_all(&project).unwrap();
        std::fs::create_dir_all(&external).unwrap();
        std::fs::create_dir_all(&data_home).unwrap();
        let project = project.canonical().unwrap();
        let external = external.canonical().unwrap();

        // Materialize the files and collect their absolute paths.
        let mut expected: BTreeSet<PathBuf> = BTreeSet::new();
        for n in &names {
            let p = project.join(format!("{n}.txt"));
            std::fs::write(&p, "x").unwrap();
            expected.insert(p);
        }
        for n in &ext_names {
            let p = external.join(format!("{n}.txt"));
            std::fs::write(&p, "y").unwrap();
            expected.insert(p);
        }

        let dir_context = DirectoryContext::for_testing(&data_home);

        // editor 1: open every file, then save the workspace.
        {
            let mut e1 = editor_in(&project, &dir_context);
            for p in &expected {
                e1.open_file(p).unwrap();
            }
            // The opened set should be exactly `expected` (plus possibly
            // the initial [No Name] scratch, which has no path so isn't
            // in paths()).
            prop_assert_eq!(open_paths(&e1), expected.clone());
            e1.save_workspace().unwrap();
        }

        // editor 2: fresh editor in the same project + data dir; restore.
        let mut e2 = editor_in(&project, &dir_context);
        let restored = e2.try_restore_workspace().unwrap();
        prop_assert!(restored, "a workspace was saved, so restore must report success");

        prop_assert_eq!(
            open_paths(&e2),
            expected,
            "restored window must reopen exactly the files that were saved"
        );
    }
}

/// Durable workspace identity (`stable_id`).
///
/// A workspace's on-disk snapshot is keyed by an identity minted once at
/// window creation — `workspaces/<encoded-root>.<stable_id>.json` — with
/// the encoded root serving only as a filename-level locator. These tests
/// pin the identity lifecycle: it survives save → restore cycles without
/// spawning sibling files, legacy root-keyed files (no id) are adopted and
/// re-keyed on the next save, duplicate files claiming one directory
/// resolve to the freshest snapshot, and delete removes every variant.
///
/// (Lives in this binary rather than its own `tests/*.rs` target: each
/// integration-test binary links a full editor executable, which is real
/// CI disk and link time.)
mod stable_id {
    use fresh::config::Config;
    use fresh::config_io::DirectoryContext;
    use fresh::model::filesystem::StdFileSystem;
    use fresh::workspace::{
        encode_path_for_filename, find_workspace_file_by_root, get_workspaces_dir, Workspace,
    };
    use std::path::{Path, PathBuf};
    use std::sync::Arc;
    use fresh::model::filesystem::Canonical;

    fn editor_in(project: &Path, dir_context: &DirectoryContext) -> fresh::app::Editor {
        let filesystem: Arc<dyn fresh::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(StdFileSystem);
        let config = Config {
            check_for_updates: false,
            ..Config::default()
        };
        fresh::app::Editor::for_test(
            config,
            80,
            24,
            Some(project.to_path_buf()),
            fresh::workspace_server::editor_client::start_server(&dir_context.data_dir),
            dir_context.clone(),
            fresh::view::color_support::ColorCapability::TrueColor,
            filesystem,
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap()
    }

    /// All workspace files in the (process-global) workspaces dir whose name
    /// starts with `project`'s encoded root. Unique temp roots per test keep
    /// parallel tests from seeing each other's files.
    fn files_for_root(project: &Path) -> Vec<PathBuf> {
        let canonical = project.canonical().unwrap();
        let prefix = encode_path_for_filename(&canonical);
        let dir = get_workspaces_dir().unwrap();
        match std::fs::read_dir(dir) {
            Ok(entries) => entries
                .flatten()
                .map(|e| e.path())
                .filter(|p| {
                    p.file_name()
                        .and_then(|n| n.to_str())
                        .is_some_and(|n| n.starts_with(&*prefix) && n.ends_with(".json"))
                })
                .collect(),
            Err(_) => Vec::new(),
        }
    }

    fn read_stable_id(path: &Path) -> Option<String> {
        let val: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).ok()?).ok()?;
        val.get("stable_id")
            .and_then(|v| v.as_str())
            .map(str::to_owned)
    }

    #[test]
    fn stable_id_survives_restart_without_file_proliferation() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();
        std::fs::write(project.join("a.txt"), "x").unwrap();
        // Saves and boot discovery in one data dir, as in a real run.
        let (dir_context, _pin) =
            crate::common::global_state::isolated_dir_context(&sandbox.path().join("data-home"));

        // Editor 1: open a file, save twice (a checkpoint plus a quit save).
        let first_id;
        {
            let mut e1 = editor_in(&project, &dir_context);
            e1.open_file(&project.join("a.txt")).unwrap();
            e1.save_workspace().unwrap();
            e1.save_workspace().unwrap();
            let files = files_for_root(&project);
            assert_eq!(files.len(), 1, "repeated saves reuse one file: {files:?}");
            first_id = read_stable_id(&files[0]).expect("saved workspace carries a stable_id");
        }

        // Editor 2 ("restart"): restore, then save again — the identity must
        // continue, not fork a sibling file with a freshly minted id.
        let mut e2 = editor_in(&project, &dir_context);
        assert!(e2.try_restore_workspace().unwrap());
        assert_eq!(
            e2.active_window().id.as_str(),
            first_id,
            "the restored window adopts the persisted identity"
        );
        e2.save_workspace().unwrap();

        let files = files_for_root(&project);
        assert_eq!(
            files.len(),
            1,
            "a restart must not mint a sibling workspace file: {files:?}"
        );
        assert_eq!(
            read_stable_id(&files[0]).as_deref(),
            Some(first_id.as_str())
        );
    }

    #[test]
    fn legacy_root_keyed_file_is_adopted_and_rekeyed_on_save() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();
        std::fs::write(project.join("legacy.txt"), "x").unwrap();
        let dir_context = DirectoryContext::for_testing(&sandbox.path().join("data-home"));

        // A pre-stable-id workspace file at the legacy root-keyed name,
        // produced by capturing a real layout and stripping the id.
        let legacy_path = {
            let mut e = editor_in(&project, &dir_context);
            e.open_file(&project.join("legacy.txt")).unwrap();
            let mut ws = e.capture_workspace();
            ws.stable_id = None;
            ws.label = Some("legacy-label".to_string());
            ws.save().unwrap();
            let files = files_for_root(&project);
            assert_eq!(files.len(), 1);
            assert_eq!(
                files[0],
                fresh::workspace::get_workspace_path(&project).unwrap(),
                "an id-less snapshot lands at the legacy root-keyed name"
            );
            files[0].clone()
        };

        // A fresh editor finds the legacy file by root...
        let mut e = editor_in(&project, &dir_context);
        assert!(e.try_restore_workspace().unwrap());
        let adopted = e.active_window().id.to_string();
        assert!(!adopted.is_empty());

        // ...and the next save re-keys it: the id-keyed file appears, the
        // legacy file is retired, and lookup keeps resolving.
        e.save_workspace().unwrap();
        assert!(
            !legacy_path.exists(),
            "the superseded legacy file is retired on save"
        );
        let files = files_for_root(&project);
        assert_eq!(
            files.len(),
            1,
            "exactly the re-keyed file remains: {files:?}"
        );
        assert_eq!(read_stable_id(&files[0]).as_deref(), Some(adopted.as_str()));

        let loaded = Workspace::load(&project)
            .unwrap()
            .expect("loadable by root");
        assert_eq!(
            loaded.stable_id.as_ref().map(|id| id.as_str()),
            Some(adopted.as_str()),
            "the re-keyed snapshot carries the adopted identity"
        );
    }

    #[test]
    fn duplicate_files_for_one_root_resolve_to_freshest_snapshot() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();

        let dir = get_workspaces_dir().unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        let encoded = encode_path_for_filename(&project);

        let mut old = Workspace::new(project.clone());
        old.label = Some("old".to_string());
        old.saved_at = 100;
        std::fs::write(
            dir.join(format!("{encoded}.json")),
            serde_json::to_vec(&old).unwrap(),
        )
        .unwrap();

        let mut new = Workspace::new(project.clone());
        new.label = Some("new".to_string());
        new.saved_at = 200;
        new.stable_id = Some(fresh_core::WindowId::from_string("ws-test-1"));
        std::fs::write(
            dir.join(format!("{encoded}.ws-test-1.json")),
            serde_json::to_vec(&new).unwrap(),
        )
        .unwrap();

        let loaded = Workspace::load(&project).unwrap().expect("resolvable");
        assert_eq!(
            loaded.label.as_deref(),
            Some("new"),
            "arbitration picks the freshest snapshot, not the stale legacy file"
        );

        // Deleting the workspace removes every variant, so a killed workspace
        // can't resurrect from the stale duplicate.
        Workspace::delete(&project).unwrap();
        assert!(files_for_root(&project).is_empty());
        assert!(find_workspace_file_by_root(&project).unwrap().is_none());
    }

    /// An encoded root that is a *prefix* of another's (`/a` vs `/a.b`) must
    /// not cross-match: lookup verifies the `working_dir` recorded inside each
    /// candidate, so `a.b`'s files never count for `a`.
    #[test]
    fn prefix_colliding_roots_do_not_cross_match() {
        let sandbox = tempfile::tempdir().unwrap();
        let short = sandbox.path().join("proj");
        let long = sandbox.path().join("proj.aux");
        std::fs::create_dir_all(&short).unwrap();
        std::fs::create_dir_all(&long).unwrap();
        let short = short.canonical().unwrap();
        let long = long.canonical().unwrap();

        let mut ws_long = Workspace::new(long.clone());
        ws_long.label = Some("long-root".to_string());
        ws_long.stable_id = Some(fresh_core::WindowId::from_string("ws-test-long"));
        ws_long.save().unwrap();

        assert!(
            Workspace::load(&short).unwrap().is_none(),
            "the short root must not resolve to the longer root's file"
        );
        let loaded = Workspace::load(&long).unwrap().expect("long root loads");
        assert_eq!(loaded.label.as_deref(), Some("long-root"));
    }

    /// `save` retires the legacy root-keyed file it re-keys away from, but
    /// leaves id-keyed **co-tenant** siblings alone — several workspaces may
    /// now share one root (a tab extracted into its own window), each its own
    /// durable identity, so a sibling id-file is a live peer, not a duplicate.
    #[test]
    fn save_retires_legacy_but_keeps_co_tenant_siblings() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();

        let dir = get_workspaces_dir().unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        let encoded = encode_path_for_filename(&project);

        // A live co-tenant workspace at this root (its own durable id)...
        let mut peer = Workspace::new(project.clone());
        peer.label = Some("peer".to_string());
        peer.saved_at = 100;
        peer.stable_id = Some(fresh_core::WindowId::from_string("ws-peer"));
        std::fs::write(
            dir.join(format!("{encoded}.ws-peer.json")),
            serde_json::to_vec(&peer).unwrap(),
        )
        .unwrap();
        // ...plus a legacy root-keyed file this saver will re-key away from.
        let mut legacy = Workspace::new(project.clone());
        legacy.label = Some("legacy".to_string());
        legacy.saved_at = 50;
        std::fs::write(
            dir.join(format!("{encoded}.json")),
            serde_json::to_vec(&legacy).unwrap(),
        )
        .unwrap();
        assert_eq!(files_for_root(&project).len(), 2);

        // A second window saves under its own id.
        let mut current = Workspace::new(project.clone());
        current.label = Some("current".to_string());
        current.saved_at = 200;
        current.stable_id = Some(fresh_core::WindowId::from_string("ws-current"));
        current.save().unwrap();

        // The legacy file is retired; both co-tenant id-files survive.
        let ids: std::collections::BTreeSet<String> = files_for_root(&project)
            .iter()
            .filter_map(|p| read_stable_id(p))
            .collect();
        assert_eq!(
            ids,
            ["ws-current".to_string(), "ws-peer".to_string()]
                .into_iter()
                .collect(),
            "co-tenant siblings must survive a save; only legacy is retired"
        );
        assert!(
            !dir.join(format!("{encoded}.json")).exists(),
            "the legacy root-keyed file must be retired"
        );

        Workspace::delete(&project).unwrap();
    }

    /// `delete_by_id` removes only the named identity's file; co-tenant
    /// workspaces sharing the root survive (closing one session must not kill
    /// its peers).
    #[test]
    fn delete_by_id_keeps_co_tenant_siblings() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();

        let dir = get_workspaces_dir().unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        let encoded = encode_path_for_filename(&project);

        for id in ["ws-a", "ws-b"] {
            let mut ws = Workspace::new(project.clone());
            ws.stable_id = Some(fresh_core::WindowId::from_string(id));
            std::fs::write(
                dir.join(format!("{encoded}.{id}.json")),
                serde_json::to_vec(&ws).unwrap(),
            )
            .unwrap();
        }
        assert_eq!(files_for_root(&project).len(), 2);

        Workspace::delete_by_id(&project, &fresh_core::WindowId::from_string("ws-a")).unwrap();

        let survivors: Vec<Option<String>> = files_for_root(&project)
            .iter()
            .map(|p| read_stable_id(p))
            .collect();
        assert_eq!(
            survivors,
            vec![Some("ws-b".to_string())],
            "only the named identity is deleted; the co-tenant survives"
        );
        // Deleting an already-absent identity is a no-op success.
        Workspace::delete_by_id(&project, &fresh_core::WindowId::from_string("ws-a")).unwrap();

        Workspace::delete(&project).unwrap();
    }

    /// `delete` removes *every* file claiming the root — id-keyed and legacy —
    /// so a killed workspace can't resurrect from a surviving duplicate.
    #[test]
    fn delete_removes_every_variant() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();

        let dir = get_workspaces_dir().unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        let encoded = encode_path_for_filename(&project);

        let variants: [(String, Option<&str>, u64); 3] = [
            (format!("{encoded}.json"), None, 50),
            (format!("{encoded}.ws-a.json"), Some("ws-a"), 100),
            (format!("{encoded}.ws-b.json"), Some("ws-b"), 200),
        ];
        for (name, id, at) in &variants {
            let mut ws = Workspace::new(project.clone());
            ws.saved_at = *at;
            ws.stable_id = id.map(fresh_core::WindowId::from_string);
            std::fs::write(dir.join(name), serde_json::to_vec(&ws).unwrap()).unwrap();
        }
        assert_eq!(files_for_root(&project).len(), 3);

        Workspace::delete(&project).unwrap();

        assert!(
            files_for_root(&project).is_empty(),
            "delete must remove every variant claiming the root"
        );
        assert!(find_workspace_file_by_root(&project).unwrap().is_none());
    }

    /// `load_by_id` targets one exact co-tenant, unlike `load`, which returns
    /// the freshest file for the root. Each window restores its own identity.
    #[test]
    fn load_by_id_targets_the_specific_co_tenant() {
        let sandbox = tempfile::tempdir().unwrap();
        let project = sandbox.path().join("project");
        std::fs::create_dir_all(&project).unwrap();
        let project = project.canonical().unwrap();

        let dir = get_workspaces_dir().unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        let encoded = encode_path_for_filename(&project);

        // Two co-tenants; ws-b is fresher, so plain `load` would pick it.
        for (id, at, label) in [("ws-a", 100u64, "alpha"), ("ws-b", 200, "beta")] {
            let mut ws = Workspace::new(project.clone());
            ws.stable_id = Some(fresh_core::WindowId::from_string(id));
            ws.saved_at = at;
            ws.label = Some(label.to_string());
            std::fs::write(
                dir.join(format!("{encoded}.{id}.json")),
                serde_json::to_vec(&ws).unwrap(),
            )
            .unwrap();
        }

        // `load` returns the freshest (ws-b / "beta")...
        assert_eq!(
            Workspace::load(&project).unwrap().unwrap().label.as_deref(),
            Some("beta")
        );
        // ...but `load_by_id` returns each specific identity.
        assert_eq!(
            Workspace::load_by_id(&project, &fresh_core::WindowId::from_string("ws-a"), &fresh::services::authority::Machine::ThisComputer)
                .unwrap()
                .unwrap()
                .label
                .as_deref(),
            Some("alpha")
        );
        assert_eq!(
            Workspace::load_by_id(&project, &fresh_core::WindowId::from_string("ws-b"), &fresh::services::authority::Machine::ThisComputer)
                .unwrap()
                .unwrap()
                .label
                .as_deref(),
            Some("beta")
        );

        Workspace::delete(&project).unwrap();
    }
}

/// Recent Files's list is saved with the workspace: files under the
/// root relative to it, others absolute, most recently closed first — and
/// it comes back unchanged on restore. Files open at save time are tabs,
/// not closed files.
#[test]
fn closed_files_roundtrip_relative_inside_absolute_outside() {
    let sandbox = tempfile::tempdir().unwrap();
    let project = sandbox.path().join("project");
    let external = sandbox.path().join("external");
    let data_home = sandbox.path().join("data-home");
    for dir in [&project, &external, &data_home] {
        std::fs::create_dir_all(dir).unwrap();
    }
    let project = project.canonical().unwrap();
    let external = external.canonical().unwrap();
    std::fs::create_dir_all(project.join("src")).unwrap();
    let inside = project.join("src/main.rs");
    let outside = external.join("notes.txt");
    let still_open = project.join("open.txt");
    for p in [&inside, &outside, &still_open] {
        std::fs::write(p, "x").unwrap();
    }
    let dir_context = DirectoryContext::for_testing(&data_home);

    let saved = {
        let mut e1 = editor_in(&project, &dir_context);
        for p in [&inside, &outside] {
            let id = e1.open_file(p).unwrap();
            e1.close_buffer(id).unwrap();
        }
        e1.open_file(&still_open).unwrap();
        e1.save_workspace().unwrap();
        e1.capture_workspace().closed_files
    };
    assert_eq!(saved, vec![outside.clone(), PathBuf::from("src/main.rs")]);

    let mut e2 = editor_in(&project, &dir_context);
    assert!(e2.try_restore_workspace().unwrap());
    assert_eq!(e2.capture_workspace().closed_files, saved);
}
