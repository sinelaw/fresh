//! One owner for each process-global the integration tests share.
//!
//! `EditorTestHarness::create` mutates two process-global registries while
//! building an editor, both keyed off the `Config` it was handed:
//!
//!   * the i18n locale — `fresh::i18n::init_with_config`, which ends in
//!     `fresh_i18n::set_locale`; and
//!   * the user indentation rules — `Editor::for_test` calls
//!     `config::reload_indent_overrides`, which *clears*
//!     `primitives::indent_rules::USER_RULES` and then re-registers only the
//!     `[languages.<id>.indent]` blocks of its own config.
//!
//! Cargo runs the test functions of one binary in parallel threads, so any
//! harness built by any other test overwrites both. A test that pinned `es`
//! observes an English screen a few keystrokes later; a test that registered
//! an `increase_indent_pattern` finds the rule gone by the time it presses
//! Enter and reads back an unindented line. Neither failure is deterministic
//! — it depends on when some unrelated test happens to build its editor —
//! which is exactly the shape of the flakes this module exists to remove.
//! (`indent_rules`' own unit tests already keep a single owner of that
//! global for the same reason, and `Editor::for_test` carries a TODO about
//! the locale half.)
//!
//! The discipline is a reader/writer split, so the cost lands only where it
//! has to:
//!
//!   * every harness takes the **read** side for as long as it lives
//!     ([`lease_config_globals`]) — uncontended in the common case, so
//!     ordinary tests keep building and driving editors in parallel;
//!   * a test that depends on one of these globals holding still takes the
//!     **write** side for its whole body ([`pin_config_globals`]), which
//!     waits for every live harness to drop and keeps new ones out until
//!     the pin drops.
//!
//! The pin is re-entrant for its own thread: a pinned test builds harnesses
//! of its own, and those constructions skip the read side rather than
//! deadlocking against the write guard they are already inside.
//!
//! Under `cargo nextest` (one process per test) the locks are uncontended
//! and this costs nothing; under `cargo test` it is what makes the pinning
//! tests independent of their neighbours.
//!
//! The read side is held for the harness's whole life, not just its
//! construction, because the locale is read at *render* time: `t!()` looks
//! up the process-global locale on every frame. A lease that ended with
//! construction let a test whose editor already existed keep rendering
//! while a pin held `es`, `fr` or `ja`, so an English assertion such as
//! `[Reset]` met `[Restablecer]` — intermittently, only under `cargo test`.
//!
//! The lease is counted per thread, so a test holding two harnesses takes
//! the lock once. That matters: `std`'s `RwLock` may queue a second read
//! behind a waiting writer, and a thread already holding the read side
//! would then wait on a writer that waits on it. A harness holds an `Rc`
//! and never leaves its thread, so the count always drops where it was
//! raised. Taking a pin while this thread still holds a harness would wait
//! on itself; [`pin_config_globals`] panics instead, naming the fix.
//!
//! Two more process-globals live here for the same reason, with their own
//! shapes: the `fresh` data directory ([`pin_data_dir`], a thread-local
//! redirection that needs no lock at all) and `$PATH`
//! ([`pin_path_with_dir_first`], which does need one, because the shim
//! directories under `tests/fixtures/` all provide a program called `ssh`).
//! See their docs below.

use std::cell::{Cell, RefCell};
use std::sync::{RwLock, RwLockReadGuard};

static CONFIG_GLOBALS: RwLock<()> = RwLock::new(());

thread_local! {
    /// Set while this thread holds the write side, so its own harness
    /// constructions skip the (non-reentrant) read acquisition.
    static PINNED_BY_THIS_THREAD: Cell<bool> = const { Cell::new(false) };

    /// The live harness leases on this thread, and the one read guard they
    /// share while there is at least one.
    static HARNESS_LEASES: RefCell<(usize, Option<RwLockReadGuard<'static, ()>>)> =
        const { RefCell::new((0, None)) };
}

/// Pin the config-derived process globals for the rest of the test.
///
/// Take this in any test that either
///
///   * pins a non-English locale (a harness built with
///     `config.locale = LocaleName(Some(..))`, or a direct
///     `fresh::i18n::set_locale`), or
///   * relies on its own `[languages.<id>.indent]` rules still being
///     registered when it exercises indentation.
///
/// The returned guard resets the locale to `"en"` on drop — and the pin
/// itself is taken with the locale already reset — so the next test starts
/// from the default regardless of what this one selected. The workspace
/// server's language table is forgotten at both ends too: it is built once
/// per process from whichever configuration reached it first, so a test
/// that installs languages of its own must neither inherit a neighbour's
/// nor leave its own — built from a directory it is about to delete —
/// behind.
pub fn pin_config_globals() -> impl Drop {
    struct Guard(#[allow(dead_code)] std::sync::RwLockWriteGuard<'static, ()>);
    impl Drop for Guard {
        fn drop(&mut self) {
            fresh::i18n::set_locale("en");
            fresh::workspace_server::host::languages::forget();
            PINNED_BY_THIS_THREAD.with(|p| p.set(false));
        }
    }
    // A poisoned lock means some other test panicked while holding the pin.
    // The globals it left behind are re-initialized by whoever takes the pin
    // next, so the poison carries no information worth failing on.
    assert_eq!(
        HARNESS_LEASES.with(|l| l.borrow().0),
        0,
        "pin_config_globals() must be taken before this test builds any \
         harness: a live harness holds the read side, so the pin would wait \
         on this very thread"
    );
    let guard = CONFIG_GLOBALS.write().unwrap_or_else(|e| e.into_inner());
    PINNED_BY_THIS_THREAD.with(|p| p.set(true));
    fresh::i18n::set_locale("en");
    fresh::workspace_server::host::languages::forget();
    Guard(guard)
}

/// A harness's share of the read side; see [`lease_config_globals`].
#[must_use = "the read side is released as soon as the lease drops"]
pub struct HarnessLease(());

impl Drop for HarnessLease {
    fn drop(&mut self) {
        HARNESS_LEASES.with(|l| {
            let mut l = l.borrow_mut();
            l.0 -= 1;
            if l.0 == 0 {
                l.1 = None;
            }
        });
    }
}

/// Hold the read side for as long as one harness lives.
///
/// Take it before `EditorTestHarness::create` writes the config-derived
/// globals and keep it in the harness, so no pin can change the locale
/// while this editor can still render. Returns `None` — i.e. takes
/// nothing — when this thread is already inside its own
/// [`pin_config_globals`], which is what lets a pinned test build harnesses
/// without deadlocking on its own write guard.
pub fn lease_config_globals() -> Option<HarnessLease> {
    if PINNED_BY_THIS_THREAD.with(|p| p.get()) {
        return None;
    }
    HARNESS_LEASES.with(|l| {
        let mut l = l.borrow_mut();
        if l.0 == 0 {
            l.1 = Some(CONFIG_GLOBALS.read().unwrap_or_else(|e| e.into_inner()));
        }
        l.0 += 1;
    });
    Some(HarnessLease(()))
}

/// The other process-global the harness derives from: the `fresh` **data
/// directory**.
///
/// `Workspace::save`/`load`, `PersistedFileWorkspace` and the recovery store
/// resolve their files through `fresh::input::input_history::get_data_dir`,
/// which reads `$XDG_DATA_HOME` on every call — it is not part of the
/// per-test `DirectoryContext` the harness is built with. Tests that need a
/// private persistence tree (so a session-1 save is what session-2 boot
/// discovery finds) used to point that global at their temp dir with
/// `std::env::set_var("XDG_DATA_HOME", …)`, and each such test file said, in
/// its module docs, that it lived in a test binary of its own for exactly that
/// reason.
///
/// That reason expired when `tests/all_tests.rs` folded every root into one
/// binary: those `set_var`s now run as parallel threads of a single process.
/// A test that saved its workspaces and then read them back could find them
/// gone — an unrelated test had re-pointed the global in between — and a test
/// that never touched the global at all inherited whichever sandbox happened
/// to be installed, then lost it when that sandbox's `TempDir` was deleted.
///
/// [`pin_data_dir`] replaces the env mutation with a *thread-local*
/// redirection, so each test's persistence tree is private to it and no lock
/// is needed: tests keep running in parallel and none of them can move
/// another's store.
///
/// Every [`EditorTestHarness`](crate::common::harness::EditorTestHarness) pins
/// its own `DirectoryContext::data_dir` for as long as it lives, so an editor's
/// workspace saves land in the store its boot discovery reads, as they do in a
/// real run (where both are the one frozen data directory). Unpinned, a
/// harness saved to the user's real data directory while discovering in its
/// own temp dir: a relaunch then never found its window, minted a new id, and
/// restored whichever file for the folder looked freshest.
///
/// Pins nest as a per-thread stack: the innermost live pin is the data
/// directory, and a pin that drops takes only its own entry away, whatever
/// order pins drop in — two harnesses alive at once may go in either order.
///
/// Hold the guard for as long as the editor it isolates is alive.
#[must_use = "the data dir reverts as soon as the guard is dropped"]
pub struct DataDirPin {
    id: u64,
}

thread_local! {
    /// This thread's live pins, innermost last, and the override that was in
    /// place before the first of them (restored when the last one goes).
    static DATA_DIR_PINS: std::cell::RefCell<(Vec<(u64, std::path::PathBuf)>, Option<std::path::PathBuf>)> =
        const { std::cell::RefCell::new((Vec::new(), None)) };
}

impl Drop for DataDirPin {
    fn drop(&mut self) {
        DATA_DIR_PINS.with(|pins| {
            let mut pins = pins.borrow_mut();
            let (stack, base) = &mut *pins;
            stack.retain(|(id, _)| *id != self.id);
            let now = match stack.last() {
                Some((_, dir)) => Some(dir.clone()),
                None => base.take(),
            };
            let _ = fresh::input::input_history::set_data_dir_override(now);
        });
    }
}

/// Point this test's `fresh` data directory at `dir` until the guard drops.
///
/// `dir` is the `fresh` directory itself (the thing that used to be
/// `$XDG_DATA_HOME/fresh`), so `dir.join("workspaces")` is where
/// `Workspace::save` writes. Pass the same path as the `DirectoryContext`'s
/// `data_dir` and boot discovery agrees with what was saved.
pub fn pin_data_dir(dir: impl Into<std::path::PathBuf>) -> DataDirPin {
    static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
    let dir = dir.into();
    // Created eagerly: a save writes into `<dir>/workspaces`, but a *read*
    // (boot discovery) of a directory that was never created should look like
    // "no sessions", which it does either way. Creating it up front keeps the
    // pin's contract ("this directory is your data dir") true for callers that
    // plant fixtures into it before building an editor.
    std::fs::create_dir_all(&dir).expect("create pinned data dir");
    let id = NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    DATA_DIR_PINS.with(|pins| {
        let mut pins = pins.borrow_mut();
        let previous = fresh::input::input_history::set_data_dir_override(Some(dir.clone()));
        let (stack, base) = &mut *pins;
        if stack.is_empty() {
            *base = previous;
        }
        stack.push((id, dir));
    });
    DataDirPin { id }
}

/// A `DirectoryContext` whose `data_dir` is the pinned data dir, both under
/// `base`.
///
/// This is the shape every persistence round-trip test needs: `Workspace::save`
/// resolves through [`pin_data_dir`] while boot discovery reads
/// `DirectoryContext::data_dir`, so the two must name one directory or a
/// session-1 save is not what session-2 discovery finds. Five test roots each
/// carried a private copy of this (all setting `$XDG_DATA_HOME`); it lives here
/// so there is one place that keeps the two halves in step.
///
/// Hold the returned pin for the whole test — it is what keeps the editor's
/// persistence inside `base`.
#[must_use = "the returned pin must outlive the editors it isolates"]
pub fn isolated_dir_context(
    base: &std::path::Path,
) -> (fresh::config_io::DirectoryContext, DataDirPin) {
    // `xdg-data/fresh` rather than `data/`: the layout these tests plant
    // fixtures into (`<data_dir>/orchestrator/windows.json`, `workspaces/`) is
    // unchanged from when this was `$XDG_DATA_HOME/fresh`, and keeping the
    // name keeps those paths readable next to the real ones.
    let data_dir = base.join("xdg-data").join("fresh");
    let pin = pin_data_dir(data_dir.clone());
    let dir_context = fresh::config_io::DirectoryContext {
        data_dir,
        config_dir: base.join("config"),
        home_dir: Some(base.join("home")),
        documents_dir: None,
        downloads_dir: None,
        config_file: None,
    };
    (dir_context, pin)
}

/// Serializes every test that shadows a binary on `$PATH`.
///
/// Held by [`PathPin`] for the body of such a test, so exactly one shim
/// directory is installed at a time. A test that also takes
/// [`pin_config_globals`] takes this first: harnesses take the config
/// globals after it, so the opposite order can deadlock against them.
fn path_env_lock() -> &'static std::sync::Mutex<()> {
    static LOCK: std::sync::OnceLock<std::sync::Mutex<()>> = std::sync::OnceLock::new();
    LOCK.get_or_init(|| std::sync::Mutex::new(()))
}

/// Restores `$PATH` (and any extra variables registered with
/// [`PathPin::set_env`]) when it drops, and releases [`path_env_lock`].
#[must_use = "the shim leaves $PATH as soon as the guard is dropped"]
pub struct PathPin {
    previous_path: Option<std::ffi::OsString>,
    extra: Vec<(&'static str, Option<std::ffi::OsString>)>,
    _lock: std::sync::MutexGuard<'static, ()>,
}

impl PathPin {
    /// Set an additional process-global variable for the life of the pin,
    /// restoring its previous value on drop.
    ///
    /// The fake-ssh shims are configured this way (`FAKE_SSH_SLOW_*`), and
    /// leaving those set is as damaging as leaving the shim on `$PATH`: they
    /// tell a *later* test's shim to stall on a gate file whose temp directory
    /// has already been deleted.
    pub fn set_env(&mut self, key: &'static str, value: impl AsRef<std::ffi::OsStr>) {
        self.extra.push((key, std::env::var_os(key)));
        std::env::set_var(key, value);
    }

    /// Put another directory in front of `$PATH` for the rest of the pin's
    /// life. The drop restores the `$PATH` from before the pin, so this one
    /// goes too.
    ///
    /// For a test that already holds a pin (through
    /// [`EditorTestHarness::fake_devcontainer_env`](super::harness::EditorTestHarness::fake_devcontainer_env),
    /// say) and needs one more shim: taking a second pin would wait on the
    /// lock the first one holds.
    pub fn prepend_dir(&mut self, dir: &std::path::Path) {
        let mut joined = std::ffi::OsString::from(dir);
        if let Some(existing) = std::env::var_os("PATH") {
            joined.push(if cfg!(windows) { ";" } else { ":" });
            joined.push(existing);
        }
        std::env::set_var("PATH", joined);
    }
}

impl Drop for PathPin {
    fn drop(&mut self) {
        for (key, previous) in self.extra.drain(..).rev() {
            match previous {
                Some(v) => std::env::set_var(key, v),
                None => std::env::remove_var(key),
            }
        }
        match self.previous_path.take() {
            Some(p) => std::env::set_var("PATH", p),
            None => std::env::remove_var("PATH"),
        }
    }
}

/// Set process-global environment variables until the returned guard drops.
///
/// The same lock and the same exact-restore discipline as
/// [`pin_path_with_dir_first`]; `$PATH` is just the variable that needed it
/// first. This is for a test whose subject reads the *process* environment
/// rather than the editor's [`fresh::config_io::DirectoryContext`]: the
/// plugin API's `editor.getEnv` is `std::env::var`, so anything a plugin
/// resolves out of `$HOME` reads the home directory of whoever happens to be
/// running the suite until a test pins one of its own.
pub fn pin_env(vars: &[(&'static str, &std::path::Path)]) -> PathPin {
    let lock = path_env_lock().lock().unwrap_or_else(|e| e.into_inner());
    // `$PATH` itself is left alone: captured so the drop restores it
    // unchanged, which keeps one guard type for both kinds of pin.
    let mut pin = PathPin {
        previous_path: std::env::var_os("PATH"),
        extra: Vec::new(),
        _lock: lock,
    };
    for (key, value) in vars {
        pin.set_env(key, value);
    }
    pin
}

/// Pin `$SHELL` to a POSIX shell until the returned guard drops.
///
/// A terminal the editor opens runs `services::terminal::detect_shell()`,
/// which reads `$SHELL` before anything else — so a test that types shell
/// syntax into a terminal is otherwise handed whatever login shell the
/// person running the suite happens to use. `for i in $(seq 1 100)` and
/// `R=$(stty size)` are both syntax errors in fish, and in any non-POSIX
/// shell the output the test is waiting for simply never arrives: it then
/// waits for a screen that cannot come and fails on that machine, every
/// time, while every CI runner (bash) stays green. That shape gets reported
/// as a flake on master, which is what it looks like from the outside.
///
/// Only for tests that are already `#[cfg(not(windows))]` — on Windows
/// `detect_shell` would take `/bin/sh` from here in preference to the shell
/// it picks for the platform.
pub fn pin_posix_shell() -> PathPin {
    pin_env(&[("SHELL", std::path::Path::new("/bin/sh"))])
}

/// Put `dir` at the front of `$PATH` until the returned guard drops.
///
/// `$PATH` is process-global, and the shim directories under
/// `tests/fixtures/` deliberately collide: `fake-ssh` fails to connect,
/// `fake-ssh-hang` never completes the handshake, `fake-ssh-slow` connects and
/// then stalls — all of them provide a program called `ssh`. They used to be
/// prepended once each, permanently, under a `Once`; whichever ran last then
/// answered for *every* test in the process, including the ones that were
/// written against a different one. A test asking for the never-connecting
/// host and served the slow-but-working one waits on a screen that will never
/// appear, which is an unbounded `wait_until` — a hang, not a failure.
///
/// One lock and an exact restore make the shim mean what the test asked for:
/// only one is installed at a time, and `$PATH` goes back to what it was.
pub fn pin_path_with_dir_first(dir: &std::path::Path) -> PathPin {
    let lock = path_env_lock().lock().unwrap_or_else(|e| e.into_inner());
    let previous_path = std::env::var_os("PATH");
    let mut joined = std::ffi::OsString::from(dir);
    if let Some(existing) = &previous_path {
        joined.push(if cfg!(windows) { ";" } else { ":" });
        joined.push(existing);
    }
    std::env::set_var("PATH", joined);
    PathPin {
        previous_path,
        extra: Vec::new(),
        _lock: lock,
    }
}
