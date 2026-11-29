//! E2E coverage for attaching Orchestrator sessions to *existing*
//! git worktrees — both ways the feature surfaces:
//!
//! 1. **Discovery**: opening the Orchestrator Open dialog scans the
//!    worktrees of every known project (`git worktree list`, run
//!    per repo) and lists the ones that aren't open yet as `· on-disk`
//!    rows. The user can dive one to open a session there without
//!    creating it by hand.
//!
//! 2. **Form attach hint**: pointing the New Workspace form's Project
//!    Path at an existing linked worktree surfaces an "existing
//!    worktree" hint, signalling that submitting will attach to it
//!    (managed) rather than fork a fresh worktree.
//!
//! Both behaviours are new: on the pre-change plugin the dialog only
//! ever listed live windows, and the form had no notion of an
//! existing worktree, so these screens never appeared.

#![cfg(feature = "plugins")]

use crate::common::harness::{copy_plugin, copy_plugin_lib, EditorTestHarness};
use crossterm::event::{KeyCode, KeyModifiers};
use portable_pty::{native_pty_system, PtySize};
use std::path::{Path, PathBuf};
use std::process::Command;

fn pty_available() -> bool {
    native_pty_system()
        .openpty(PtySize {
            rows: 1,
            cols: 1,
            pixel_width: 0,
            pixel_height: 0,
        })
        .is_ok()
}

/// Canonicalize a path to the form git and the editor both accept.
///
/// `std::fs::canonicalize` returns a `\\?\C:\…` *verbatim* path on
/// Windows; git refuses it (`git worktree add` can't create leading
/// directories under `//?/C:/…`). Strip the verbatim prefix so we get
/// a plain `C:\…` path. On Unix this is just `canonicalize` (which
/// also resolves the macOS `/var → /private/var` symlink so the test
/// path matches what `git rev-parse` reports).
fn canonical_dir(p: &Path) -> PathBuf {
    let c = std::fs::canonicalize(p).expect("canonicalize tempdir");
    #[cfg(windows)]
    {
        // Tempdirs are always local-disk, so the verbatim form is
        // `\\?\C:\…`; dropping the 4-char prefix yields `C:\…`.
        if let Some(rest) = c.to_str().and_then(|s| s.strip_prefix(r"\\?\")) {
            return PathBuf::from(rest);
        }
    }
    c
}

/// Run a git subcommand in `cwd`, panicking with stderr on failure.
fn git(cwd: &Path, args: &[&str]) {
    let out = Command::new("git")
        .args(args)
        .current_dir(cwd)
        .output()
        .unwrap_or_else(|e| panic!("failed to spawn git {:?}: {}", args, e));
    assert!(
        out.status.success(),
        "git {:?} failed: {}",
        args,
        String::from_utf8_lossy(&out.stderr)
    );
}

/// Build a git repo with one extra linked worktree on branch
/// `feature-x`, plus the orchestrator plugin installed in the repo's
/// `plugins/` dir. Returns (tempdir guard, repo path, worktree path).
/// The worktree is a sibling of the repo so it sits outside the
/// editor's working dir (discovery finds it via git, not the tree).
fn set_up_repo_with_worktree() -> (tempfile::TempDir, PathBuf, PathBuf) {
    fresh::i18n::set_locale("en");

    let temp = tempfile::tempdir().unwrap();
    let root = canonical_dir(temp.path());
    let repo = root.join("mainrepo");
    std::fs::create_dir(&repo).unwrap();

    git(&repo, &["init", "-q"]);
    git(&repo, &["config", "user.name", "Test User"]);
    git(&repo, &["config", "user.email", "test@example.com"]);
    git(&repo, &["config", "commit.gpgsign", "false"]);
    std::fs::write(repo.join("file.txt"), "hello\n").unwrap();
    git(&repo, &["add", "file.txt"]);
    git(&repo, &["commit", "-qm", "init"]);
    git(&repo, &["branch", "feature-x"]);

    let worktree = root.join("existing-wt");
    git(
        &repo,
        &["worktree", "add", worktree.to_str().unwrap(), "feature-x"],
    );

    let plugins_dir = repo.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");

    (temp, repo, worktree)
}

/// Like `set_up_repo_with_worktree` but adds two linked worktrees
/// (`feature-x`, `feature-y`) so multi-select / bulk flows have more
/// than one discovered row to work with. Returns (guard, repo, wt1,
/// wt2).
fn set_up_repo_with_two_worktrees() -> (tempfile::TempDir, PathBuf, PathBuf, PathBuf) {
    fresh::i18n::set_locale("en");

    let temp = tempfile::tempdir().unwrap();
    let root = canonical_dir(temp.path());
    let repo = root.join("mainrepo");
    std::fs::create_dir(&repo).unwrap();

    git(&repo, &["init", "-q"]);
    git(&repo, &["config", "user.name", "Test User"]);
    git(&repo, &["config", "user.email", "test@example.com"]);
    git(&repo, &["config", "commit.gpgsign", "false"]);
    std::fs::write(repo.join("file.txt"), "hello\n").unwrap();
    git(&repo, &["add", "file.txt"]);
    git(&repo, &["commit", "-qm", "init"]);
    git(&repo, &["branch", "feature-x"]);
    git(&repo, &["branch", "feature-y"]);

    let wt1 = root.join("existing-wt-x");
    git(
        &repo,
        &["worktree", "add", wt1.to_str().unwrap(), "feature-x"],
    );
    let wt2 = root.join("existing-wt-y");
    git(
        &repo,
        &["worktree", "add", wt2.to_str().unwrap(), "feature-y"],
    );

    let plugins_dir = repo.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");

    (temp, repo, wt1, wt2)
}

fn wait_for_command(harness: &mut EditorTestHarness, name: &str) {
    let owned = name.to_string();
    harness
        .wait_until(|h| {
            let reg = h.editor().command_registry().read().unwrap();
            reg.get_all()
                .iter()
                .any(|c| c.get_localized_name() == owned)
        })
        .unwrap();
}

fn open_orchestrator_dialog(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Orchestrator: Open").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Orchestrator: Open"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("ORCHESTRATOR :: Workspaces"))
        .unwrap();
}

/// Discovered on-disk worktrees are hidden by default; flip the "Show
/// all worktrees" toggle on via its Alt+T chord so the worktree-
/// dependent assertions have rows to find. Idempotent — a no-op when
/// the toggle already reads checked (`[v]`).
fn ensure_worktrees_shown(harness: &mut EditorTestHarness) {
    if harness
        .screen_to_string()
        .contains("[ ] Show all worktrees")
    {
        harness
            .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
            .unwrap();
        harness.tick_and_render().ok();
    }
}

fn open_new_session_form(harness: &mut EditorTestHarness) {
    crate::common::launch_form::open_new_workspace_form(harness);
    // The form opens on the agent; these tests type into its Folder field.
    crate::common::launch_form::focus_stop(harness, "Folder:");
}

/// Move the list highlight down onto the discovered on-disk worktree
/// row (which now sorts after the live sessions). ↓ first walks focus
/// down the picker's controls to the Filter field (an arrow a control does
/// not use moves focus by position), and from the filter it moves the
/// list. Each ↓ is let settle before the next is judged, so a slow
/// re-render cannot make the walk overshoot the row. Stops once the
/// on-disk preview pane is showing.
fn navigate_to_discovered_row(harness: &mut EditorTestHarness) {
    for _ in 0..12 {
        if harness.screen_to_string().contains("On-disk worktree") {
            return;
        }
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
        harness.wait_until_stable(|_| true).unwrap();
    }
    harness
        .wait_until(|h| h.screen_to_string().contains("On-disk worktree"))
        .unwrap_or_else(|_| {
            panic!(
                "could not navigate to the discovered on-disk row.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Opening the dialog discovers the on-disk `feature-x` worktree and
/// lists it as an on-disk row labelled with its branch — even though no
/// session was ever opened there.
#[test]
fn open_dialog_discovers_existing_worktree() {
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);

    // The discovered worktree row carries the `· on-disk` tag and its
    // branch name. The async per-project `git worktree list` scan
    // lands a beat after the dialog opens, so wait for it.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && s.contains("· on-disk")
        })
        .unwrap_or_else(|_| {
            panic!(
                "Open dialog should discover the on-disk `feature-x` worktree as a \
                 `· on-disk` row.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Selecting the discovered worktree row shows the on-disk preview
/// panel — the "On-disk worktree" header and the "click / Enter to
/// open" affordance — rather than a live window embed.
#[test]
fn discovered_worktree_preview_offers_open() {
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("· on-disk"))
        .unwrap();

    // The discovered row sorts after the live sessions now; navigate
    // onto it and confirm its preview pane describes the open-by-attach
    // flow.
    navigate_to_discovered_row(&mut harness);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("On-disk worktree") && s.contains("to open this worktree as a workspace")
        })
        .unwrap_or_else(|_| {
            panic!(
                "Discovered-worktree preview pane should describe the open-by-attach \
                 flow.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Diving a discovered worktree opens a real session there: the
/// `· on-disk` row is replaced by a live session row at the worktree
/// (no `⇄` shared badge — it's managed as the worktree it is).
/// Reproduces the headline "attach to existing worktree" flow.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // attach spawns a Unix shell terminal.
fn diving_discovered_worktree_attaches_managed_session() {
    if !pty_available() {
        eprintln!("skipping: no PTY available in this environment");
        return;
    }
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    // Discovered worktrees now sort *after* the live sessions, so the
    // `· on-disk` row isn't the default selection. Wait for it, then
    // move the highlight down onto it (Down routes to the list even
    // though focus sits on a button) until its on-disk preview shows.
    harness
        .wait_until(|h| h.screen_to_string().contains("· on-disk"))
        .unwrap();
    navigate_to_discovered_row(&mut harness);
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Attach is async (`createWindowWithTerminal`). Synchronize on the
    // new window existing before reopening so the dialog's one-shot
    // discovery scan sees the worktree as live, not on-disk.
    harness
        .wait_until(|h| h.editor().session_count() >= 2)
        .unwrap();

    // Reopen the dialog. The worktree is now a live session, so the
    // discovery scan no longer surfaces it as a `· on-disk` row.
    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && !s.contains("· on-disk")
        })
        .unwrap_or_else(|_| {
            panic!(
                "After diving the discovered worktree it should appear as a live \
                 (non-`· on-disk`) session.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });

    // The attached worktree is managed, not shared: no `⇄` badge.
    let screen = harness.screen_to_string();
    let feature_line = screen
        .lines()
        .find(|l| l.contains("feature-x") && l.contains("[ ]"))
        .unwrap_or("");
    assert!(
        !feature_line.contains('⇄'),
        "attached worktree session must not be flagged shared (`⇄`).\nRow: {}\nScreen:\n{}",
        feature_line,
        screen,
    );
}

/// Pointing the New Workspace form's Folder field at an existing linked
/// worktree surfaces the "existing worktree" attach hint.
#[test]
fn new_session_form_hints_existing_worktree() {
    let (_temp, repo, wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: New Workspace");

    open_new_session_form(&mut harness);

    // Type the worktree path into the focused Folder field field. The
    // debounced probe classifies it as a linked worktree and renders
    // the attach hint.
    harness.type_text(wt.to_str().unwrap()).unwrap();

    // Typing an existing directory opens the path-completion popup, whose
    // candidate rows overlay the lines directly under Folder field — where the
    // attach hint now sits. Wait until either the hint is already visible OR
    // the popup is up (its `┌─…─┐` box), THEN close the popup. Gating the
    // Esc on the popup actually being open is load-bearing: pressing Esc before
    // the popup renders (a race on a slow/loaded CI runner) would cancel the
    // whole dialog instead of just the popup, and the hint would never appear.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("existing worktree")
                || crate::e2e::plugins::orchestrator_new_dialog::screen_has_completion_box(&s)
        })
        .unwrap();
    if !harness.screen_to_string().contains("existing worktree") {
        // Popup is overlaying the hint — dismiss it (the form stays open, since
        // the popup is confirmed up), revealing the persistent hint below.
        harness.send_key(KeyCode::Esc, KeyModifiers::NONE).unwrap();
    }

    harness
        .wait_until(|h| h.screen_to_string().contains("existing worktree"))
        .unwrap_or_else(|_| {
            panic!(
                "New Workspace form should hint that Folder field is an existing \
                 worktree.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// The session list sorts by a *stable* key: the project's own checkout
/// (the `mainrepo` base) sits above its linked worktrees, then rows are
/// alphabetical. This grouping is by `root == projectPath`, NOT by
/// live/discovered state — so a worktree keeps its place when opened (see
/// `dock_opening_worktree_keeps_its_row_position`) instead of jumping into
/// a "live" group. Here the `mainrepo` base row stays above the discovered
/// `feature-x` worktree. The base row is identified by its `[ ]` checkbox
/// and the absence of the `· on-disk` tag (which marks the worktree).
#[test]
fn rows_sort_stably_main_checkout_above_worktrees() {
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| h.screen_to_string().contains("· on-disk"))
        .unwrap();

    let screen = harness.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();
    let base_idx = lines
        .iter()
        .position(|l| l.contains("[ ]") && l.contains("mainrepo") && !l.contains("· on-disk"));
    let disc_idx = lines.iter().position(|l| l.contains("· on-disk"));
    assert!(
        base_idx.is_some() && disc_idx.is_some() && base_idx < disc_idx,
        "main checkout (mainrepo) must sort above its worktrees, independent \
         of live/discovered state.\nbase_idx={:?} disc_idx={:?}\nScreen:\n{}",
        base_idx,
        disc_idx,
        screen
    );
}

/// Space-selecting two rows shows the dedicated bulk selection bar
/// (Layout B) with per-action counts. Uses the two discovered
/// worktree rows (selectable, no PTY needed). Space is the rebindable
/// `orchestrator_toggle_select` mode chord, so it fires regardless of
/// which control holds focus.
#[test]
fn space_selects_rows_and_shows_bulk_bar() {
    let (_temp, repo, _wt1, _wt2) = set_up_repo_with_two_worktrees();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    // Wait for both discovered worktrees to land.
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && s.contains("feature-y") && s.contains("· on-disk")
        })
        .unwrap();

    // Highlight the first discovered row and check it; move down and
    // check the second.
    navigate_to_discovered_row(&mut harness);
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("Bulk actions") && s.contains("2 selected") && s.contains("Delete (2)")
        })
        .unwrap_or_else(|_| {
            panic!(
                "Selecting two rows should show the bulk bar with `Delete (2)`.\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Bulk-deleting two checked discovered worktrees runs `git worktree
/// remove` on both, so their directories disappear from disk. Drives
/// the selection → Delete (2) → Confirm Delete flow entirely from the
/// keyboard.
#[test]
fn bulk_delete_removes_selected_worktrees() {
    let (_temp, repo, wt1, wt2) = set_up_repo_with_two_worktrees();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && s.contains("feature-y") && s.contains("· on-disk")
        })
        .unwrap();

    // Check both discovered rows.
    navigate_to_discovered_row(&mut harness);
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Delete (2)"))
        .unwrap();

    // Entering bulk mode lands focus on `Archive`; Tab to `Delete`
    // (Stop is disabled for discovered rows, so it's out of the Tab
    // cycle), Enter to open the confirm panel.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Confirm Delete"))
        .unwrap_or_else(|_| {
            panic!(
                "Delete (2) should open the bulk Confirm Delete panel.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });

    // Confirm panel defaults focus to Cancel; Tab to `Confirm Delete`
    // and activate.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // Both worktree directories should be removed from disk.
    harness
        .wait_until(|_| !wt1.exists() && !wt2.exists())
        .unwrap_or_else(|_| {
            panic!(
                "bulk delete should `git worktree remove` both worktrees.\n\
                 wt1.exists()={} wt2.exists()={}\nScreen:\n{}",
                wt1.exists(),
                wt2.exists(),
                harness.screen_to_string()
            )
        });
}

/// Build a repo with `n` linked worktrees `feat-1..feat-n`, plus the
/// orchestrator plugin installed. Used to overflow the session list so
/// it grows a scrollbar.
/// Lets the parked fake probes of [`bulk_delete_kills_probes_parked_in_the_worktrees`]
/// exit when the test ends, pass or fail, so none outlive it.
#[cfg(unix)]
struct ReleaseParkedProbes(PathBuf);

#[cfg(unix)]
impl Drop for ReleaseParkedProbes {
    fn drop(&mut self) {
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::write(&self.0, ""); // best effort: a panic is already being reported
    }
}

#[cfg(unix)]
fn write_executable(path: &Path, body: &str) {
    use std::os::unix::fs::PermissionsExt;
    std::fs::write(path, body).unwrap();
    std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755)).unwrap();
}

/// The dock's background `git status` probes run with their cwd inside each
/// worktree, and Windows will not delete a directory a live process is
/// sitting in: a probe still running in the second row of a bulk Delete
/// failed it with "deleted 1/2; … Permission denied". Delete has to stop a
/// worktree's probes before it removes the worktree.
///
/// Unix deletes a process's cwd without complaint, so the Windows rule is put
/// on `$PATH`: a fake `git` whose `status` parks in its cwd until the test
/// ends, and that refuses `worktree remove` on a directory a parked `status`
/// is still alive in. (The PR probe runs in the main checkout; its `gh` just
/// fails here.)
#[test]
#[cfg(unix)]
fn bulk_delete_kills_probes_parked_in_the_worktrees() {
    let (temp, repo, wt1, wt2) = set_up_repo_with_two_worktrees();
    let real_git = std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default())
        .map(|dir| dir.join("git"))
        .find(|p| p.is_file())
        .expect("git on PATH");
    let park = temp.path().join("park");
    let bin = temp.path().join("bin");
    std::fs::create_dir(&park).unwrap();
    std::fs::create_dir(&bin).unwrap();
    let park_s = park.display();
    // PATH is the process's: only this test's own probes park.
    let root_s = repo.parent().unwrap().display();
    write_executable(&bin.join("gh"), "#!/bin/sh\nexit 1\n");
    write_executable(
        &bin.join("git"),
        &format!(
            "#!/bin/sh\n\
             if [ \"$1\" = status ] && case \"$PWD\" in \"{root_s}\"/*) true;; *) false;; esac; then\n\
             \x20 echo $$ > \"{park_s}/$$.tmp\" && mv \"{park_s}/$$.tmp\" \"{park_s}/$(basename \"$PWD\").pid\"\n\
             \x20 while [ ! -e \"{park_s}/release\" ] && [ -d \"{park_s}\" ]; do sleep 0.05; done\n\
             \x20 exit 1\n\
             fi\n\
             if [ \"$1\" = -C ] && [ \"$3\" = worktree ] && [ \"$4\" = remove ]; then\n\
             \x20 for target; do :; done\n\
             \x20 pidfile=\"{park_s}/$(basename \"$target\").pid\"\n\
             \x20 case \"$target\" in \"{root_s}\"/*) ;; *) pidfile=/nonexistent;; esac\n\
             \x20 if [ -e \"$pidfile\" ] && kill -0 \"$(cat \"$pidfile\")\" 2>/dev/null; then\n\
             \x20   echo \"error: failed to delete '$target': Permission denied\" >&2\n\
             \x20   exit 128\n\
             \x20 fi\n\
             fi\n\
             exec \"{}\" \"$@\"\n",
            real_git.display()
        ),
    );
    let _path = crate::common::global_state::pin_path_with_dir_first(&bin);
    let _release = ReleaseParkedProbes(park.join("release"));

    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && s.contains("feature-y") && s.contains("· on-disk")
        })
        .unwrap();
    // Both worktrees have a `git status` probe parked in them.
    let parked =
        |wt: &Path| park.join(format!("{}.pid", wt.file_name().unwrap().to_string_lossy()));
    harness
        .wait_until(|_| parked(&wt1).exists() && parked(&wt2).exists())
        .unwrap();
    let pids: Vec<String> = [&wt1, &wt2]
        .map(|wt| {
            std::fs::read_to_string(parked(wt))
                .unwrap()
                .trim()
                .to_string()
        })
        .to_vec();

    navigate_to_discovered_row(&mut harness);
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Delete (2)"))
        .unwrap();
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Confirm Delete"))
        .unwrap();
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|h| {
            !wt1.exists() && !wt2.exists() && h.screen_to_string().contains("deleted 2")
        })
        .unwrap_or_else(|_| {
            panic!(
                "bulk delete should stop the probes in both worktrees and remove them.\n\
                 wt1.exists()={} wt2.exists()={}\nScreen:\n{}",
                wt1.exists(),
                wt2.exists(),
                harness.screen_to_string()
            )
        });
    // Their probes were stopped, not merely outlived.
    for pid in pids {
        // The shell's own `kill`: not every system has the program.
        let alive = std::process::Command::new("sh")
            .args(["-c", &format!("kill -0 {pid} 2>/dev/null")])
            .status()
            .unwrap();
        assert!(
            !alive.success(),
            "the parked probe {pid} outlived the delete"
        );
    }
}

/// The dock looks up every worktree's PR with one `gh` query per
/// repository, run in its main checkout, rather than a `gh` per row.
#[test]
#[cfg(unix)]
fn pr_probes_for_a_repository_are_one_query() {
    let (temp, repo, _wt1, _wt2) = set_up_repo_with_two_worktrees();
    let bin = temp.path().join("bin");
    std::fs::create_dir(&bin).unwrap();
    let log = temp.path().join("gh.log");
    // Logs each call's directory and branches; answers feature-x with PR 101,
    // feature-y with PR 202, and any other branch with only a fork's PR 303.
    // PATH is the process's: other tests' editors get no answers from it.
    let script = r#"#!/bin/sh
case "$PWD" in "ROOT"/*) ;; *) exit 1;; esac
if [ "$1" = repo ]; then echo '{"name":"app","owner":{"login":"me"}}'; exit 0; fi
out=""
branches=""
for a; do
  case "$a" in
  b[0-9]*=*)
    i=${a%%=*}; i=${i#b}; br=${a#*=}; branches="$branches $br"
    case "$br" in feature-x) n=101;; feature-y) n=202;; *) n=;; esac
    nodes="{\"number\":303,\"state\":\"OPEN\",\"isCrossRepository\":true}"
    if [ -n "$n" ]; then nodes="{\"number\":$n,\"state\":\"OPEN\",\"isCrossRepository\":false}"; fi
    out="$out${out:+,}\"p$i\":{\"nodes\":[$nodes]}";;
  esac
done
echo "cwd=$PWD branches=$branches" >> "LOG"
echo "{\"data\":{\"repository\":{$out}}}"
"#;
    write_executable(
        &bin.join("gh"),
        &script
            .replace("LOG", &log.display().to_string())
            .replace("ROOT", &repo.parent().unwrap().display().to_string()),
    );
    let _path = crate::common::global_state::pin_path_with_dir_first(&bin);

    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");
    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("#101") && s.contains("#202")
        })
        .unwrap();
    // A fork's PR from a branch of the same name isn't this branch's.
    assert!(!harness.screen_to_string().contains("#303"));
    // PATH is the process's, so editors of tests running alongside may log
    // here too: only lines from this repository's main checkout count.
    let calls = std::fs::read_to_string(&log).unwrap();
    let here = format!("cwd={} ", repo.display());
    assert!(
        calls
            .lines()
            .any(|l| l.starts_with(&here) && l.contains(" feature-x") && l.contains(" feature-y")),
        "no one query from the main checkout looked up both branches:\n{calls}"
    );
}

fn set_up_repo_with_many_worktrees(n: usize) -> (tempfile::TempDir, PathBuf) {
    fresh::i18n::set_locale("en");
    let temp = tempfile::tempdir().unwrap();
    let root = canonical_dir(temp.path());
    let repo = root.join("mainrepo");
    std::fs::create_dir(&repo).unwrap();
    git(&repo, &["init", "-q"]);
    git(&repo, &["config", "user.name", "Test User"]);
    git(&repo, &["config", "user.email", "test@example.com"]);
    git(&repo, &["config", "commit.gpgsign", "false"]);
    std::fs::write(repo.join("file.txt"), "hello\n").unwrap();
    git(&repo, &["add", "file.txt"]);
    git(&repo, &["commit", "-qm", "init"]);
    for i in 1..=n {
        let branch = format!("feat-{i}");
        git(&repo, &["branch", &branch]);
        let wt = root.join(format!("wt-{i}"));
        git(&repo, &["worktree", "add", wt.to_str().unwrap(), &branch]);
    }
    let plugins_dir = repo.join("plugins");
    std::fs::create_dir_all(&plugins_dir).unwrap();
    copy_plugin_lib(&plugins_dir);
    copy_plugin(&plugins_dir, "orchestrator");
    (temp, repo)
}

/// The set of `feat-N` labels currently rendered in the Sessions
/// list column (the left pane). At open, nothing is selected so the
/// preview pane shows the base session — `feat-` only appears in the
/// list rows.
fn visible_feats(screen: &str) -> std::collections::BTreeSet<String> {
    let mut out = std::collections::BTreeSet::new();
    for line in screen.lines() {
        // Each "feat-<n>" token followed by a space/non-digit.
        let mut rest = line;
        while let Some(pos) = rest.find("feat-") {
            let after = &rest[pos + "feat-".len()..];
            let digits: String = after.chars().take_while(|c| c.is_ascii_digit()).collect();
            if !digits.is_empty() {
                out.insert(format!("feat-{digits}"));
            }
            rest = &after[digits.len().max(1).min(after.len())..];
        }
    }
    out
}

/// A long session list grows a draggable scrollbar; clicking near the
/// bottom of its track scrolls the list (the canonical `ScrollbarMouse`
/// press path), surfacing rows that were hidden at the top. Runs in a
/// short terminal so the ~16 rows overflow the visible height.
#[test]
fn scrollbar_click_scrolls_the_session_list() {
    let (_temp, repo) = set_up_repo_with_many_worktrees(15);
    // 16 sessions rendered as multi-row cards far exceed the visible
    // height, so the list overflows and a scrollbar is drawn. The
    // terminal is tall enough that a few whole cards (each carrying a
    // `· on-disk` line) are visible to confirm discovery landed.
    let mut harness = EditorTestHarness::with_working_dir(160, 40, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    // Wait for the discovery scan to fold in the on-disk worktrees,
    // and for the screen to settle, so the full set is present before
    // we snapshot.
    harness
        .wait_until_stable(|h| h.screen_to_string().matches("· on-disk").count() >= 3)
        .unwrap();

    let before = visible_feats(&harness.screen_to_string());
    assert!(
        !before.is_empty(),
        "expected discovered feat- rows.\nScreen:\n{}",
        harness.screen_to_string()
    );

    // Locate the Sessions box: its top-border `╮` marks the right
    // edge; the scrollbar sits in the column just inside it. Click one
    // row above the box's bottom border — the bottom of the track.
    let screen = harness.screen_to_string();
    let lines: Vec<&str> = screen.lines().collect();
    let top_border_row = lines
        .iter()
        .position(|l| l.contains("╭─ Workspaces"))
        .expect("Workspaces box top border");
    let border_col = lines[top_border_row]
        .chars()
        .position(|c| c == '╮')
        .expect("Sessions box right corner");
    let bottom_border_row = lines
        .iter()
        .skip(top_border_row + 1)
        .position(|l| l.contains('╰'))
        .map(|p| p + top_border_row + 1)
        .expect("Sessions box bottom border");
    // Scrollbar column = the last content column. The section wraps
    // its child as `│ <content> │` — a 2-column ` │` suffix — so the
    // scrollbar sits at `border_col - 2`, not directly under the
    // border. Click row = last track row (just above the bottom
    // border). (Verified interactively: border `╮` at col N ⇒ thumb at
    // col N-2.)
    let sb_col = (border_col.saturating_sub(2)) as u16;
    let click_row = (bottom_border_row.saturating_sub(1)) as u16;

    harness.mouse_click(sb_col, click_row).unwrap();
    harness
        .wait_until(|h| visible_feats(&h.screen_to_string()) != before)
        .unwrap_or_else(|_| {
            panic!(
                "clicking the scrollbar track (col {sb_col}, row {click_row}) should \
                 scroll the session list to a different set of rows.\n\
                 before={:?}\nScreen:\n{}",
                before,
                harness.screen_to_string()
            )
        });
}

/// On-disk worktrees are hidden by default; the "Show all worktrees"
/// checkbox (unchecked at open) reveals them, and its Alt+T chord
/// toggles it. Verifies the inverted default + rebindable keybinding.
#[test]
fn worktrees_hidden_by_default_until_show_toggled() {
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    // NB: open WITHOUT `ensure_worktrees_shown` — we're testing the
    // default-hidden state here.
    open_orchestrator_dialog(&mut harness);

    // The toggle renders unchecked (`[ ]`), and no on-disk row shows.
    assert!(
        harness
            .screen_to_string()
            .contains("[ ] Show all worktrees"),
        "the worktree toggle should default to unchecked.\nScreen:\n{}",
        harness.screen_to_string()
    );
    // Give the discovery scan time to run; it finds the worktree but
    // the filter keeps it hidden while the toggle is off.
    harness
        .wait_until(|h| h.editor().session_count() >= 1)
        .unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        !harness.screen_to_string().contains("· on-disk"),
        "discovered worktrees must stay hidden while the toggle is off.\nScreen:\n{}",
        harness.screen_to_string()
    );

    // Alt+T (the rebindable `orchestrator_toggle_worktrees`) reveals
    // them, and the toggle flips to checked.
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("· on-disk") && s.contains("[v] Show all worktrees")
        })
        .unwrap_or_else(|_| {
            panic!(
                "Alt+T should reveal the on-disk worktree and check the toggle.\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // Alt+T again hides them.
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| !h.screen_to_string().contains("· on-disk"))
        .unwrap_or_else(|_| {
            panic!(
                "Alt+T again should hide the on-disk worktree.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Toggle the global dock open via the command palette and wait for it
/// to render *and* take keyboard focus (focus is set asynchronously
/// through the plugin→host bridge, so poll `is_dock_focused`).
fn open_dock(harness: &mut EditorTestHarness) {
    harness
        .send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)
        .unwrap();
    harness.wait_for_prompt().unwrap();
    harness.type_text("Orchestrator: Toggle Dock").unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Toggle Dock"))
        .unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("+ New") && h.editor().is_dock_focused())
        .unwrap();
}

/// 0-based screen row containing `needle`, or panic with the screen.
/// Row of the first screen line containing `needle`, tolerant of a
/// transient dock refresh: the discovered-worktree rescan re-keys its
/// synthetic sessions, so a snapshot taken mid-refresh can briefly miss
/// a row that both the preceding wait and the next frame show (observed
/// as a flaky "screen missing 'feature-x'" on CI). Polls until the
/// needle is present and returns its row from that same snapshot.
fn wait_dock_row_of(harness: &mut EditorTestHarness, needle: &str) -> usize {
    let mut row: Option<usize> = None;
    harness
        .wait_until(|h| {
            row = h
                .screen_to_string()
                .lines()
                .position(|l| l.contains(needle));
            row.is_some()
        })
        .unwrap_or_else(|_| panic!("screen missing '{needle}':\n{}", harness.screen_to_string()));
    row.unwrap()
}

/// Positions of two needles taken from the SAME screen snapshot — an
/// ordering assertion must not compare rows from different frames (a
/// dock refresh between two row lookups would skew it). Retries like
/// [`wait_dock_row_of`] until a snapshot shows both.
fn wait_dock_rows_of(harness: &mut EditorTestHarness, a: &str, b: &str) -> (usize, usize) {
    let mut rows: Option<(usize, usize)> = None;
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            let ra = s.lines().position(|l| l.contains(a));
            let rb = s.lines().position(|l| l.contains(b));
            rows = ra.zip(rb);
            rows.is_some()
        })
        .unwrap_or_else(|_| {
            panic!(
                "screen missing '{a}' and/or '{b}':\n{}",
                harness.screen_to_string()
            )
        });
    rows.unwrap()
}

/// Clicking a discovered (on-disk) worktree row in the *dock* opens it
/// directly — it attaches a managed session at that worktree, the same
/// outcome the Open dialog produces. There's no live window to switch
/// to, so a click can't "live-switch" the way it does for a live row;
/// before the fix the click was therefore a silent no-op and visiting an
/// inactive session from the dock did nothing (you had to press Enter or
/// the Visit button). The dock's Enter (`dock_activate`) path still works
/// too — this just makes a click open the worktree without that step.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // attach spawns a Unix shell terminal.
fn dock_click_attaches_discovered_worktree() {
    if !pty_available() {
        eprintln!("skipping: no PTY available in this environment");
        return;
    }
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Toggle Dock");

    open_dock(&mut harness);

    // Alt+T reveals the discovered on-disk worktree in the dock.
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("feature-x"))
        .unwrap_or_else(|_| {
            panic!(
                "dock should reveal the on-disk `feature-x` worktree after Alt+T.\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // A single click on the discovered row opens it — no Enter needed.
    // (Row looked up with retry: a rescan refresh can transiently drop
    // the discovered row between the wait above and this snapshot.)
    let row = wait_dock_row_of(&mut harness, "feature-x") as u16;
    harness.mouse_click(3, row).unwrap();

    // Attach is async (`createWindowWithTerminal`). It opens a live
    // session rooted at the worktree: a second window, still listed as
    // `feature-x`. (The dock marks neither an on-disk nor an idle row with a
    // glyph, so the window count is what says it went live.)
    harness
        .wait_until(|h| {
            h.screen_to_string().contains("feature-x") && h.editor().session_count() >= 2
        })
        .unwrap_or_else(|_| {
            panic!(
                "Clicking the dock's discovered worktree row should attach a live \
                 session.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Arrowing the dock's highlight onto a discovered (on-disk) worktree
/// opens it — keyboard parity with the click path. The dock's live-switch
/// treats the highlighted row as the active session, so for an inactive
/// worktree "becoming active" means attaching a session there. No click
/// and no Enter: just moving the selection onto it with the keyboard.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // attach spawns a Unix shell terminal.
fn dock_arrow_nav_opens_discovered_worktree() {
    if !pty_available() {
        eprintln!("skipping: no PTY available in this environment");
        return;
    }
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Toggle Dock");

    open_dock(&mut harness);

    // Alt+T reveals the discovered on-disk worktree below the base session.
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("feature-x"))
        .unwrap_or_else(|_| {
            panic!(
                "dock should reveal the on-disk `feature-x` worktree after Alt+T.\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // Move the highlight down onto the on-disk row — no click, no Enter.
    // The debounced live-switch then opens it.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();

    harness
        .wait_until(|h| {
            h.screen_to_string().contains("feature-x") && h.editor().session_count() >= 2
        })
        .unwrap_or_else(|_| {
            panic!(
                "Arrowing onto the dock's discovered worktree row should open it \
                 (a second, live window).\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// Opening a discovered worktree from the dock keeps it in the *same row*
/// — the sort is stable. The order is the `mainrepo` base (main checkout)
/// first, then its worktrees alphabetically (`feature-x`, `feature-y`);
/// opening `feature-x` turns it live but it must stay above `feature-y`
/// rather than jumping into a "live" group (the old live-before-discovered
/// sort shuffled rows under you as you navigated).
#[test]
#[cfg_attr(target_os = "windows", ignore)] // attach spawns a Unix shell terminal.
fn dock_opening_worktree_keeps_its_row_position() {
    if !pty_available() {
        eprintln!("skipping: no PTY available in this environment");
        return;
    }
    let (_temp, repo, _wt1, _wt2) = set_up_repo_with_two_worktrees();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Toggle Dock");

    open_dock(&mut harness);
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && s.contains("feature-y")
        })
        .unwrap();

    // Stable lexicographic order before opening: feature-x above feature-y.
    // (Both rows from ONE snapshot, with retry — a rescan refresh can
    // transiently drop the discovered rows between frames.)
    let (fx_before, fy_before) = wait_dock_rows_of(&mut harness, "feature-x", "feature-y");
    assert!(
        fx_before < fy_before,
        "initial order should be lexicographic (feature-x above feature-y).\n\
         Screen:\n{}",
        harness.screen_to_string()
    );

    // Open feature-x by clicking it. Re-resolve the row just before the
    // click so a refresh between the snapshot above and the click can't
    // land it on a shifted row.
    let fx_click = wait_dock_row_of(&mut harness, "feature-x");
    harness.mouse_click(3, fx_click as u16).unwrap();
    harness
        .wait_until(|h| {
            // feature-x is now live (a second window) while feature-y is
            // still discovered.
            h.editor().session_count() >= 2 && h.screen_to_string().contains("feature-y")
        })
        .unwrap_or_else(|_| {
            panic!(
                "clicking feature-x should open it (a second, live window).\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // Stable: feature-x kept its place above feature-y after going live.
    let (fx_after, fy_after) = wait_dock_rows_of(&mut harness, "feature-x", "feature-y");
    assert!(
        fx_after < fy_after,
        "opening feature-x must not reorder it below feature-y — the sort is \
         stable.\nfx_after={fx_after} fy_after={fy_after}\nScreen:\n{}",
        harness.screen_to_string()
    );
}

/// Archiving the *last* session — which is also the launch / in-place
/// session (no dedicated worktree) — must not be refused. Every session
/// is archivable now: the launch workspace is recorded at its own root and,
/// because it's the only live window, a replacement terminal session is
/// opened in its project first so the editor is never left empty.
///
/// Before the fix this was doubly blocked: `enterConfirm` refused both
/// "no worktree to archive" and "last window", so the confirm step never
/// even appeared.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // replacement spawns a Unix shell terminal.
fn archive_last_in_place_session_opens_replacement() {
    archive_the_only_workspace(false);
}

/// The same, after the workspace's folder was moved away (renamed while the
/// editor had it open): the replacement can't open in the project's folder,
/// so it opens in the home folder rather than being refused — a refusal
/// would leave the last window impossible to close, with its row archived
/// out from under it.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // replacement spawns a Unix shell terminal.
fn archive_last_session_whose_folder_moved_still_opens_replacement() {
    archive_the_only_workspace(true);
}

/// Archive the launch workspace — the only window — and expect a replacement
/// terminal session. `move_folder_away` renames its folder first.
fn archive_the_only_workspace(move_folder_away: bool) {
    if !pty_available() {
        eprintln!("skipping: no PTY available in this environment");
        return;
    }
    // Only the launch workspace exists (the on-disk worktree is never
    // attached here) — an in-place session with no dedicated worktree.
    let (_temp, repo, _wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");
    if move_folder_away {
        // Where the replacement goes instead. A real home folder exists; the
        // test harness only names one.
        let home = harness.editor().dir_context().home_dir.clone().unwrap();
        std::fs::create_dir_all(&home).unwrap();
        let mut moved = repo.clone().into_os_string();
        moved.push("-moved");
        std::fs::rename(&repo, &moved).unwrap();
    }

    open_orchestrator_dialog(&mut harness);
    // The launch workspace is a trivial (empty) session, hidden by default;
    // Alt+I reveals it so it can be selected.
    harness
        .send_key(KeyCode::Char('i'), KeyModifiers::ALT)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("launch workspace"))
        .unwrap_or_else(|_| {
            panic!(
                "the launch workspace should be listed after Alt+I.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });

    // Focus opens on Visit; Tab to the Archive button (Stop is disabled
    // for the terminal-less launch workspace, so the cycle skips it:
    // visit -> toggle-details -> archive). Activate it to open the
    // confirm. Without the fix Archive is disabled (dropped from the Tab
    // cycle) and the action is refused, so the confirm never shows.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Confirm Archive"))
        .unwrap_or_else(|_| {
            panic!(
                "archiving the launch workspace should reach the confirm step.\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // Confirm (Cancel is focused first; Tab -> Confirm Archive).
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // The launch workspace is archived; because it was the only window, a
    // replacement terminal session was opened in its project — so the
    // editor still hosts a live session, now a *Terminal*.
    harness
        .wait_until(|h| h.screen_to_string().contains("Terminal"))
        .unwrap_or_else(|_| {
            panic!(
                "archiving the last session should open a replacement terminal \
                 session.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
}

/// End-to-end guard for deleting a *live* worktree session from the dock's
/// right-click menu (arrow onto the worktree to open it, F2 → Delete →
/// Confirm): the row must be removed, the worktree `git worktree remove`d,
/// and — after an explicit re-scan — the row must not reappear.
///
/// Context: `editor.closeWindow` is asynchronous, so the host keeps
/// reporting the window from its snapshot for a beat after the plugin drops
/// the session from its model. `reconcileSessions` (run on every dock
/// refresh) rebuilds the list from that snapshot, so it can resurrect the
/// just-deleted workspace — the reported "deleted item still appears in the
/// list". The `closingWindowIds` tombstone in `orchestrator.ts` stops that
/// re-add. Note: the transient re-add self-heals once the deferred close
/// lands (the `window_closed` hook re-reconciles against the now-updated
/// snapshot), so a virtual-time harness converges to the correct end state
/// with or without the tombstone; the flicker/persistence itself was
/// reproduced and the fix validated interactively via tmux (per
/// CONTRIBUTING's reproduction tip). This test locks in the observable
/// contract of the flow and guards against a regression in the
/// tombstone/reconcile bookkeeping that leaves or resurrects a row.
#[test]
#[cfg_attr(target_os = "windows", ignore)] // attach spawns a Unix shell terminal.
fn deleting_worktree_session_from_dock_does_not_resurrect_it() {
    if !pty_available() {
        eprintln!("skipping: no PTY available in this environment");
        return;
    }
    let (_temp, repo, wt) = set_up_repo_with_worktree();
    let mut harness = EditorTestHarness::with_working_dir(160, 50, repo.clone()).unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Toggle Dock");

    open_dock(&mut harness);

    // Alt+T reveals the discovered on-disk worktree below the base session.
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    // (The dock marks an on-disk row by a blank state cell, not a tag, so
    // the row's name is what shows it was revealed.)
    harness
        .wait_until(|h| h.screen_to_string().contains("feature-x"))
        .unwrap_or_else(|_| {
            panic!(
                "dock should reveal the on-disk `feature-x` worktree after Alt+T.\n\
                 Screen:\n{}",
                harness.screen_to_string()
            )
        });

    // Arrow the highlight onto the on-disk row: the debounced live-switch
    // attaches a managed session there (keeping the dock focused), so the
    // row becomes a live, active `feature-x` session.
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| {
            h.screen_to_string().contains("feature-x") && h.editor().session_count() >= 2
        })
        .unwrap_or_else(|_| {
            panic!(
                "arrowing onto the dock's discovered worktree should open a live \
                 session.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
    // Confirm the attach really opened a second window before deleting it.
    harness
        .wait_until(|h| h.editor().session_count() >= 2)
        .unwrap();

    // Open the row's right-click context menu (F2 is its keyboard
    // equivalent), then pick Delete: Visit / Rename / Move / Pin / Refresh /
    // Archive / Delete, so six Downs land on Delete.
    harness.send_key(KeyCode::F(2), KeyModifiers::NONE).unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Delete"))
        .unwrap_or_else(|_| {
            panic!(
                "F2 on the worktree row should open its context menu with a \
                 Delete action.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });
    for _ in 0..6 {
        harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    }
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Confirm Delete"))
        .unwrap_or_else(|_| {
            panic!(
                "Delete should open the Confirm Delete pane.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });

    // Confirm panel focuses Cancel first; Tab to `Confirm Delete`, activate.
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    // The worktree is removed from disk and its row must be gone from the
    // dock — and stay gone. Without the fix the async-close snapshot lag
    // lets reconcile re-add the row, so it lingers/returns in the list.
    harness
        .wait_until(|h| !wt.exists() && !h.screen_to_string().contains("feature-x"))
        .unwrap_or_else(|_| {
            panic!(
                "after Delete → Confirm the `feature-x` worktree row must be gone \
                 from the dock (wt.exists()={}).\nScreen:\n{}",
                wt.exists(),
                harness.screen_to_string()
            )
        });

    // Belt-and-braces: the row must not resurrect on a later refresh. Poke
    // the dock (Alt+T re-scans worktrees) and confirm it stays absent.
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness
        .send_key(KeyCode::Char('t'), KeyModifiers::ALT)
        .unwrap();
    harness.tick_and_render().unwrap();
    assert!(
        !harness.screen_to_string().contains("feature-x"),
        "the deleted worktree row reappeared in the dock after a refresh.\n\
         Screen:\n{}",
        harness.screen_to_string()
    );
}

/// Like `set_up_repo_with_two_worktrees`, but the repo also has an `origin`: a
/// bare repository on disk, empty, with nothing pushed to it yet. That
/// emptiness is the whole assertion surface — anything Fresh sends to `origin`
/// shows up there as a ref, and the study's fixture never had a remote, which
/// is exactly why the push went unnoticed for so long.
///
/// Two worktrees rather than one because the bulk action bar — the delete path
/// this test drives — appears at two or more checked rows.
/// Returns (guard, repo, wt1, wt2, origin).
fn set_up_repo_with_two_worktrees_and_origin(
) -> (tempfile::TempDir, PathBuf, PathBuf, PathBuf, PathBuf) {
    let (temp, repo, wt1, wt2) = set_up_repo_with_two_worktrees();
    let origin = repo.parent().unwrap().join("origin.git");
    git(&repo, &["init", "--bare", "-q", origin.to_str().unwrap()]);
    git(
        &repo,
        &["remote", "add", "origin", origin.to_str().unwrap()],
    );
    (temp, repo, wt1, wt2, origin)
}

/// Every ref in a repository, as `refs/...` strings.
fn refs_in(repo: &Path) -> Vec<String> {
    let out = Command::new("git")
        .args([
            "-C",
            repo.to_str().unwrap(),
            "for-each-ref",
            "--format=%(refname)",
        ])
        .output()
        .expect("git for-each-ref");
    String::from_utf8_lossy(&out.stdout)
        .lines()
        .filter(|l| !l.is_empty())
        .map(str::to_string)
        .collect()
}

/// Deleting workspaces leaves the user's repository and its `origin` alone.
///
/// Fresh used to keep a session list on a `<user>/fresh-sessions` branch,
/// maintained through a `.sync-workspace` worktree inside the user's own
/// repository, and push it to `origin` on every archive and delete — under the
/// user's git identity, with no way to decline and no message when it failed.
/// The whole mechanism is gone. A delete is a local operation on the
/// workspace's own worktree and nothing else.
///
/// So the assertion is the absence of all of it: after deleting two
/// workspaces, `origin` has no refs, the repository has gained no branch
/// beyond the ones the fixture made, and no `.sync-workspace` worktree is
/// registered. The fixture's bare `origin` is the part the original study
/// lacked — with no remote configured, a push cannot be observed either way.
#[test]
fn deleting_a_workspace_touches_neither_the_repo_nor_its_origin() {
    let (temp, repo, wt1, wt2, origin) = set_up_repo_with_two_worktrees_and_origin();
    // Pin the data dir into the temp tree: a stray write under the real user
    // data dir would outlive the test.
    let (dir_context, _data_pin) = crate::common::global_state::isolated_dir_context(temp.path());
    let mut config = fresh::config::Config::default();
    config.editor.line_wrap = false;
    let mut harness =
        EditorTestHarness::with_shared_dir_context(160, 50, config, repo.clone(), dir_context)
            .unwrap();
    harness.tick_and_render().unwrap();
    wait_for_command(&mut harness, "Orchestrator: Open");

    let branches_before = refs_in(&repo);
    assert!(
        refs_in(&origin).is_empty(),
        "fixture precondition: origin starts with no refs, got {:?}",
        refs_in(&origin)
    );

    open_orchestrator_dialog(&mut harness);
    ensure_worktrees_shown(&mut harness);
    harness
        .wait_until(|h| {
            let s = h.screen_to_string();
            s.contains("feature-x") && s.contains("feature-y") && s.contains("· on-disk")
        })
        .unwrap();

    // Check both discovered rows, then Archive → Tab → Delete (2) → Enter.
    navigate_to_discovered_row(&mut harness);
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness.tick_and_render().unwrap();
    harness.send_key(KeyCode::Down, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Char(' '), KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Delete (2)"))
        .unwrap();
    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();
    harness
        .wait_until(|h| h.screen_to_string().contains("Confirm Delete"))
        .unwrap_or_else(|_| {
            panic!(
                "Delete (2) should open the bulk Confirm Delete panel.\nScreen:\n{}",
                harness.screen_to_string()
            )
        });

    // The confirmation must not mention a session-list branch either: the
    // dialog enumerates what the action does, and it no longer does this.
    let confirm_screen = harness.screen_to_string();
    assert!(
        !confirm_screen.contains("fresh-sessions"),
        "the delete confirmation still promises a session-list branch.\n\
         Screen:\n{confirm_screen}"
    );

    harness.send_key(KeyCode::Tab, KeyModifiers::NONE).unwrap();
    harness
        .send_key(KeyCode::Enter, KeyModifiers::NONE)
        .unwrap();

    harness
        .wait_until(|_| !wt1.exists() && !wt2.exists())
        .unwrap_or_else(|_| {
            panic!(
                "delete should `git worktree remove` both worktrees.\n\
                 wt1.exists()={} wt2.exists()={}\nScreen:\n{}",
                wt1.exists(),
                wt2.exists(),
                harness.screen_to_string()
            )
        });

    // Settle: the delete is async, so give the editor a beat past the last
    // observable effect before concluding that nothing further happened.
    harness.wait_until_stable(|_| true).unwrap();

    assert!(
        refs_in(&origin).is_empty(),
        "deleting a workspace wrote to origin; refs there are now: {:?}",
        refs_in(&origin)
    );
    let after: Vec<String> = refs_in(&repo)
        .into_iter()
        .filter(|r| !branches_before.contains(r))
        .collect();
    assert!(
        after.is_empty(),
        "deleting a workspace added refs to the user's repository: {after:?}"
    );
    let worktrees = Command::new("git")
        .args(["-C", repo.to_str().unwrap(), "worktree", "list"])
        .output()
        .expect("git worktree list");
    let worktrees = String::from_utf8_lossy(&worktrees.stdout);
    assert!(
        !worktrees.contains(".sync-workspace"),
        "a `.sync-workspace` worktree was registered in the user's repository:\n{worktrees}"
    );
}
