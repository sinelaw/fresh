// EditorTestHarness - Virtual terminal environment for E2E testing

use anyhow::Result as AnyhowResult;

// Common initialization (non-plugin related). An `unsafe fn` is the form both
// ctor 0.6 and 1.x (which Debian ships) accept: 1.x requires the ctor to be
// marked unsafe, and 0.6 rejects its `#[ctor(unsafe)]` spelling.
#[ctor::ctor]
unsafe fn init_test_environment() {
    // Force Linux-style keybindings (Ctrl/Alt/Shift instead of ⌘/⌥/⇧)
    // to ensure consistent visual test output across platforms
    fresh::input::keybindings::set_force_linux_keybindings(true);

    // Install signal handlers for debugging hangs (dumps JS + Rust stack traces on Ctrl+C)
    fresh::services::signal_handler::install_signal_handlers();

    // Enable panicking on JS errors so plugin bugs surface immediately in tests
    #[cfg(feature = "plugins")]
    fresh_plugin_runtime::backend::set_panic_on_js_errors(true);
}

use crossterm::event::{KeyCode, KeyModifiers, MouseButton, MouseEvent, MouseEventKind};

/// Terminal layout constants
/// The editor uses a fixed layout with reserved rows for UI elements
pub mod layout {
    /// Menu bar is always at row 0
    pub const MENU_BAR_ROW: usize = 0;

    /// Tab bar is at row 1 (within the main content area)
    pub const TAB_BAR_ROW: usize = 1;

    /// Content starts at row 2 (after menu bar and tab bar)
    pub const CONTENT_START_ROW: usize = 2;

    /// Number of rows reserved at the bottom (status bar + prompt line)
    pub const BOTTOM_RESERVED_ROWS: usize = 2;

    /// Total reserved rows (menu bar at top, status bar + prompt at bottom)
    pub const TOTAL_RESERVED_ROWS: usize = 4;

    /// Get the status bar row for a given terminal height
    #[inline]
    pub const fn status_bar_row(terminal_height: usize) -> usize {
        terminal_height - 2
    }

    /// Get the prompt line row for a given terminal height
    #[inline]
    pub const fn prompt_line_row(terminal_height: usize) -> usize {
        terminal_height - 1
    }

    /// Get the content end row (exclusive) for a given terminal height
    #[inline]
    pub const fn content_end_row(terminal_height: usize) -> usize {
        terminal_height - BOTTOM_RESERVED_ROWS
    }

    /// Get the number of content rows for a given terminal height
    #[inline]
    pub const fn content_row_count(terminal_height: usize) -> usize {
        terminal_height.saturating_sub(TOTAL_RESERVED_ROWS)
    }
}
use fresh::config_io::DirectoryContext;
use fresh::model::filesystem::{FileSystem, StdFileSystem};
use fresh::primitives::highlight_engine::{HighlightEngine, HighlightStats};
use fresh::services::fs::{BackendMetrics, SlowFileSystem, SlowFsConfig};
use fresh::services::time_source::{SharedTimeSource, TestTimeSource};
use fresh::{app::Editor, config::Config};
use ratatui::{backend::TestBackend, Terminal};
use std::fs;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
use std::sync::Arc;
use tempfile::TempDir;

/// Copy a plugin and its i18n file (if exists) from the main plugins directory to a test plugins directory.
///
/// # Arguments
/// * `plugins_dir` - The destination plugins directory in the test project
/// * `plugin_name` - The plugin name without extension (e.g., "vi_mode", "todo_highlighter")
///
/// # Example
/// ```ignore
/// let plugins_dir = project_root.join("plugins");
/// fs::create_dir_all(&plugins_dir).unwrap();
/// copy_plugin(&plugins_dir, "vi_mode");
/// copy_plugin(&plugins_dir, "todo_highlighter");
/// ```
pub fn copy_plugin(plugins_dir: &Path, plugin_name: &str) {
    // Use CARGO_MANIFEST_DIR to find plugins regardless of current working directory
    let source_dir = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("plugins");

    // Copy its source: TypeScript, or annotated JavaScript (`diff_nav.js`).
    let ext = if source_dir.join(format!("{plugin_name}.js")).is_file() {
        "js"
    } else {
        "ts"
    };
    let src = source_dir.join(format!("{plugin_name}.{ext}"));
    let dest = plugins_dir.join(format!("{plugin_name}.{ext}"));
    fs::copy(&src, &dest).unwrap_or_else(|e| panic!("Failed to copy {plugin_name}.{ext}: {e}"));

    // Copy the sidecars that exist.
    for sidecar in ["i18n.json", "manifest.json"] {
        let src = source_dir.join(format!("{plugin_name}.{sidecar}"));
        if src.exists() {
            let dest = plugins_dir.join(format!("{plugin_name}.{sidecar}"));
            fs::copy(&src, &dest)
                .unwrap_or_else(|e| panic!("Failed to copy {plugin_name}.{sidecar}: {e}"));
        }
    }

    // A plugin split into modules keeps them in a folder of its own name
    // (`plugins/orchestrator/` next to `orchestrator.ts`).
    let modules = source_dir.join(plugin_name);
    if modules.is_dir() {
        copy_dir(&modules, &plugins_dir.join(plugin_name));
    }
}

fn copy_dir(src: &Path, dst: &Path) {
    fs::create_dir_all(dst).unwrap();
    for entry in fs::read_dir(src).unwrap() {
        let entry = entry.unwrap();
        let target = dst.join(entry.file_name());
        if entry.path().is_dir() {
            copy_dir(&entry.path(), &target);
        } else {
            fs::copy(entry.path(), &target).unwrap();
        }
    }
}

/// Copy the plugins/lib directory (contains TypeScript declarations like fresh.d.ts)
pub fn copy_plugin_lib(plugins_dir: &Path) {
    // Use CARGO_MANIFEST_DIR to find plugins regardless of current working directory
    let lib_src = std::path::PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("plugins/lib");
    let lib_dest = plugins_dir.join("lib");
    if lib_src.exists() {
        fs::create_dir_all(&lib_dest).unwrap();
        for entry in fs::read_dir(&lib_src).unwrap() {
            let entry = entry.unwrap();
            let dest_path = lib_dest.join(entry.file_name());
            fs::copy(entry.path(), dest_path).unwrap();
        }
    }
}

/// Put this test process in a job that kills whatever is left in it when the
/// process exits, so the editor's child processes end with the test.
///
/// The editor starts children for plugins and features (`git`, `dotnet`, an
/// LSP server, …) that a short test can return before they finish, and
/// Windows hands every child the test's inheritable stdout/stderr pipes. A
/// child still running after the test keeps those pipes open, which nextest
/// reports as a LEAK. As a member of a kill-on-close job, the whole tree goes
/// when the test process does. The job handle is never closed and is not
/// inheritable: the process exiting is what closes it.
#[cfg(windows)]
fn end_children_with_test_process() {
    use std::sync::Once;
    use windows_sys::Win32::Foundation::CloseHandle;
    use windows_sys::Win32::System::JobObjects::{
        AssignProcessToJobObject, CreateJobObjectW, JobObjectExtendedLimitInformation,
        SetInformationJobObject, JOBOBJECT_EXTENDED_LIMIT_INFORMATION,
        JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE,
    };
    use windows_sys::Win32::System::Threading::GetCurrentProcess;

    static JOIN: Once = Once::new();
    JOIN.call_once(|| {
        // SAFETY: plain Win32 calls on a handle this function owns; `info` is
        // a zeroed plain-data struct whose size is passed alongside it.
        unsafe {
            let job = CreateJobObjectW(std::ptr::null(), std::ptr::null());
            if job.is_null() {
                eprintln!(
                    "harness: could not create a kill-on-close job: {}",
                    std::io::Error::last_os_error()
                );
                return;
            }
            let mut info: JOBOBJECT_EXTENDED_LIMIT_INFORMATION = std::mem::zeroed();
            info.BasicLimitInformation.LimitFlags = JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
            let joined = SetInformationJobObject(
                job,
                JobObjectExtendedLimitInformation,
                std::ptr::from_ref(&info).cast(),
                std::mem::size_of::<JOBOBJECT_EXTENDED_LIMIT_INFORMATION>() as u32,
            ) != 0
                && AssignProcessToJobObject(job, GetCurrentProcess()) != 0;
            if !joined {
                eprintln!(
                    "harness: could not join a kill-on-close job: {}",
                    std::io::Error::last_os_error()
                );
                CloseHandle(job);
            }
        }
    });
}

/// While alive, has a watchdog name the wait it marks on stderr every
/// [`StallReport::INTERVAL`] — for a harness wait that blocks inside the
/// editor and so cannot report itself.
///
/// A test stuck there is killed by nextest's slow-timeout with nothing in its
/// output to say where, and on Windows there is no stack dump either. One
/// watchdog thread per process serves every live report; entries are keyed by
/// thread, since plain `cargo test` runs tests side by side in one process.
struct StallReport {
    thread: std::thread::ThreadId,
}

type StallEntries = Vec<(std::thread::ThreadId, &'static str, std::time::Instant)>;

impl StallReport {
    const INTERVAL: std::time::Duration = std::time::Duration::from_secs(10);

    fn entries() -> &'static std::sync::Mutex<StallEntries> {
        static ENTRIES: std::sync::OnceLock<std::sync::Mutex<StallEntries>> =
            std::sync::OnceLock::new();
        ENTRIES.get_or_init(|| {
            std::thread::Builder::new()
                .name("harness-stall-watchdog".into())
                .spawn(|| loop {
                    std::thread::sleep(Self::INTERVAL);
                    let entries = Self::entries().lock().unwrap_or_else(|e| e.into_inner());
                    for (_, what, since) in entries.iter() {
                        if since.elapsed() >= Self::INTERVAL {
                            eprintln!(
                                "{what}: still waiting after {:.1}s",
                                since.elapsed().as_secs_f64()
                            );
                        }
                    }
                })
                .expect("spawn the harness stall watchdog");
            std::sync::Mutex::new(Vec::new())
        })
    }

    fn start(what: &'static str) -> Self {
        let thread = std::thread::current().id();
        Self::entries()
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .push((thread, what, std::time::Instant::now()));
        Self { thread }
    }
}

impl Drop for StallReport {
    fn drop(&mut self) {
        let mut entries = Self::entries().lock().unwrap_or_else(|e| e.into_inner());
        if let Some(i) = entries.iter().rposition(|(t, ..)| *t == self.thread) {
            entries.remove(i);
        }
    }
}

/// Recursively copy `<src>` into `<dst>`, creating `<dst>` if missing.
/// Existing files at the destination are overwritten (for re-runs).
fn mirror_plugins_dir(src: &Path, dst: &Path) -> std::io::Result<()> {
    if !src.is_dir() {
        return Ok(());
    }
    fs::create_dir_all(dst)?;
    for entry in fs::read_dir(src)? {
        let entry = entry?;
        let src_path = entry.path();
        let dst_path = dst.join(entry.file_name());
        if src_path.is_dir() {
            mirror_plugins_dir(&src_path, &dst_path)?;
        } else {
            fs::copy(&src_path, &dst_path)?;
        }
    }
    Ok(())
}

/// Configuration options for creating an EditorTestHarness.
///
/// Use the builder pattern to configure the harness:
/// ```ignore
/// let harness = EditorTestHarness::create(
///     HarnessOptions::new(80, 24)
///         .with_config(my_config)
///         .with_project_root()
/// )?;
/// ```
#[derive(Default)]
pub struct HarnessOptions {
    /// Editor configuration (defaults to Config::default() with test-friendly settings)
    pub config: Option<Config>,
    /// Explicit working directory. If None, uses a temp directory.
    pub working_dir: Option<PathBuf>,
    /// Create a "project_root" subdirectory for deterministic paths in snapshots.
    /// When true, `project_dir()` returns this subdirectory path.
    pub create_project_root: bool,
    /// Disable plugin loading (embedded + user) for test isolation.
    /// Defaults to true. Set to false (via `without_empty_plugins_dir()`)
    /// for tests that exercise plugin behavior — they then either pre-
    /// populate `<working_dir>/plugins/` (which the harness mirrors into
    /// `<config_dir>/plugins/`) or rely on the embedded plugins fallback.
    ///
    /// (Field name kept for source-compat with existing callers; the
    /// historical "create empty plugins dir" mechanism is gone — see
    /// issue #1722.)
    pub create_empty_plugins_dir: bool,
    /// Shared DirectoryContext. If None, creates a new one for test isolation.
    pub dir_context: Option<DirectoryContext>,
    /// The workspace server the editor is a client of, when the test stands
    /// for one program running several editors (another harness's, see
    /// [`EditorTestHarness::workspace_server`]). If None, the harness is a
    /// program run of its own and starts its server.
    pub workspace_server: Option<Arc<fresh::workspace_server::host::orchestrator::Orchestrator>>,
    /// Slow filesystem configuration for performance testing.
    pub slow_fs_config: Option<SlowFsConfig>,
    /// Custom filesystem backend. If provided, overrides slow_fs_config.
    pub filesystem: Option<Arc<dyn FileSystem + Send + Sync>>,
    /// Preserve the keybinding map from the config (don't force "default").
    /// Set this when testing a specific keymap like emacs.
    pub preserve_keybinding_map: bool,
    /// Use full grammar registry with syntax highlighting support.
    /// Defaults to false (uses empty registry for fast test startup).
    /// Set to true only for tests that need syntax highlighting or shebang detection.
    pub use_full_grammar_registry: bool,
    /// Force the embedded-plugins fallback to fire regardless of whether
    /// the test created `<working_dir>/plugins/`. The harness's normal
    /// "directory presence == user controls plugins" rule is for test
    /// isolation; tests reproducing user-visible plugin behavior (e.g.
    /// the #1722 regression test) need to override it to match
    /// production semantics. Defaults to false.
    pub force_embedded_plugins: bool,
    /// Build the editor in Orchestrator mode (a bare `fresh`). Defaults to false.
    pub orchestrator_mode: bool,
    /// The colour depth the editor paints for; `None` is truecolor. A test of
    /// what a 256-colour terminal is sent sets `Color256`, and the frame's
    /// cells then hold the palette entries the terminal would draw.
    pub color_capability: Option<fresh::view::color_support::ColorCapability>,
    /// Keep the dock column the host holds open at startup for the plugin's
    /// `ready` mount (`Editor::dock_reserved`). Off by default: the harness
    /// fires no startup hooks, so the column would otherwise sit empty for
    /// the test's whole life. A test that fires `ready` itself turns it on.
    pub startup_chrome: bool,
    /// Per-test fake-devcontainer state. Set by [`HarnessOptions::with_fake_devcontainer`];
    /// moved into the harness on `create()` so the lock + tempdir live as long as the test.
    /// Needs the `test-fakes` feature, which builds the fake CLI.
    #[cfg(feature = "test-fakes")]
    pub fake_devcontainer: Option<FakeDevcontainerHandle>,
}

impl HarnessOptions {
    /// Create new options with default settings.
    /// - `create_empty_plugins_dir`: true (disables plugin loading for isolation)
    /// - `create_project_root`: false
    pub fn new() -> Self {
        Self {
            config: None,
            working_dir: None,
            create_project_root: false,
            create_empty_plugins_dir: true,
            dir_context: None,
            workspace_server: None,
            slow_fs_config: None,
            filesystem: None,
            preserve_keybinding_map: false,
            use_full_grammar_registry: false,
            force_embedded_plugins: false,
            orchestrator_mode: false,
            color_capability: None,
            startup_chrome: false,
            #[cfg(feature = "test-fakes")]
            fake_devcontainer: None,
        }
    }

    /// Force the embedded-plugins fallback to fire regardless of test
    /// fixtures under `<working_dir>/plugins/`. Use only when reproducing
    /// production plugin-loading behavior in a test (e.g. issue #1722
    /// regression).
    pub fn with_forced_embedded_plugins(mut self) -> Self {
        self.force_embedded_plugins = true;
        self
    }

    /// Build the editor in Orchestrator mode (a bare `fresh`).
    pub fn with_orchestrator_mode(mut self) -> Self {
        self.orchestrator_mode = true;
        self
    }

    /// See [`HarnessOptions::color_capability`].
    pub fn with_color_capability(
        mut self,
        capability: fresh::view::color_support::ColorCapability,
    ) -> Self {
        self.color_capability = Some(capability);
        self
    }

    /// See [`HarnessOptions::startup_chrome`].
    pub fn with_startup_chrome(mut self) -> Self {
        self.startup_chrome = true;
        self
    }

    /// Set a custom editor configuration.
    pub fn with_config(mut self, config: Config) -> Self {
        self.config = Some(config);
        self
    }

    /// Set an explicit working directory.
    /// The editor will use this directory for file operations and plugin loading.
    pub fn with_working_dir(mut self, dir: PathBuf) -> Self {
        self.working_dir = Some(dir);
        self
    }

    /// Create a "project_root" subdirectory for deterministic test paths.
    /// Use `harness.project_dir()` to get the path.
    pub fn with_project_root(mut self) -> Self {
        self.create_project_root = true;
        // Tests using project_root often install their own plugin fixtures
        // and need plugin loading enabled; opt them out of the no-plugins
        // default.
        self.create_empty_plugins_dir = false;
        self
    }

    /// Disable plugin loading for the test (default for isolation). Method
    /// name kept for source-compat with existing tests.
    pub fn with_empty_plugins_dir(mut self) -> Self {
        self.create_empty_plugins_dir = true;
        self
    }

    /// Enable plugin loading for the test (embedded plugins fire, and any
    /// fixtures in `<working_dir>/plugins/` are mirrored into the editor's
    /// scanned `<config_dir>/plugins/`). Method name kept for source-compat
    /// with existing tests.
    pub fn without_empty_plugins_dir(mut self) -> Self {
        self.create_empty_plugins_dir = false;
        self
    }

    /// Share a DirectoryContext with other harness instances.
    /// Useful for session restore tests.
    pub fn with_shared_dir_context(mut self, dir_context: DirectoryContext) -> Self {
        self.dir_context = Some(dir_context);
        self
    }

    /// Make the editor a client of `server`, another editor's: the two
    /// editors are one program's (see [`HarnessOptions::workspace_server`]).
    pub fn with_workspace_server(
        mut self,
        server: Arc<fresh::workspace_server::host::orchestrator::Orchestrator>,
    ) -> Self {
        self.workspace_server = Some(server);
        self
    }

    /// Configure a slow filesystem backend for performance testing.
    pub fn with_slow_fs(mut self, config: SlowFsConfig) -> Self {
        self.slow_fs_config = Some(config);
        self
    }

    /// Set a custom filesystem backend.
    pub fn with_filesystem(mut self, fs: Arc<dyn FileSystem + Send + Sync>) -> Self {
        self.filesystem = Some(fs);
        self
    }

    /// Preserve the keybinding map from the config (don't force "default").
    /// Use this when testing a specific keymap like emacs or vscode.
    pub fn with_preserved_keybinding_map(mut self) -> Self {
        self.preserve_keybinding_map = true;
        self
    }

    /// Use full grammar registry with syntax highlighting support.
    /// By default, tests use an empty registry for fast startup.
    /// Only enable this for tests that need syntax highlighting or shebang detection.
    pub fn with_full_grammar_registry(mut self) -> Self {
        self.use_full_grammar_registry = true;
        self
    }

    /// Wire the test process so that `devcontainer` and `docker` resolve
    /// to the fake CLI (`src/bin/fake_devcontainer.rs`), the same program on
    /// every platform. The options carry a per-test state directory and a
    /// [`PathPin`](super::global_state::PathPin), so concurrent tests don't
    /// clobber each other's `$PATH` or `FAKE_DEVCONTAINER_STATE`.
    ///
    /// The fake's state is reachable via
    /// [`EditorTestHarness::fake_devcontainer_state`].
    ///
    /// Sets `FAKE_DC_UP_DELAY_MS=0` so build-progress lines are emitted
    /// without sleeps; tests that want to exercise streaming should
    /// override the env var explicitly after this call.
    ///
    /// On Windows the fake runs "container" commands in Git for Windows'
    /// POSIX userland (`FAKE_DC_POSIX_BIN`), as a real dev container is
    /// Linux whatever the host.
    #[cfg(feature = "test-fakes")]
    pub fn with_fake_devcontainer(mut self) -> Self {
        let temp = TempDir::new().expect("tempdir for fake-devcontainer state");
        let bin = temp.path().join("bin");
        let state_path = temp.path().join("state");
        std::fs::create_dir_all(&bin).expect("fake-devcontainer bin dir");
        std::fs::create_dir_all(&state_path).expect("fake-devcontainer state dir");
        install_fake_devcontainer(&bin);

        // `$PATH` and `FAKE_DEVCONTAINER_STATE` are process-global, so this
        // takes the same pin as every other test that shadows a binary on
        // `$PATH`: one at a time, and both restored when the harness drops.
        // (With a lock of its own, a test pinning `$PATH` concurrently could
        // restore the `$PATH` it saw before the fake was prepended, and the
        // attach would find no `devcontainer`.)
        let mut pin = super::global_state::pin_path_with_dir_first(&bin);
        pin.set_env("FAKE_DEVCONTAINER_STATE", &state_path);
        pin.set_env("FAKE_DC_UP_DELAY_MS", "0");
        #[cfg(windows)]
        pin.set_env("FAKE_DC_POSIX_BIN", git_posix_userland());

        self.fake_devcontainer = Some(FakeDevcontainerHandle {
            _pin: pin,
            _temp: temp,
            state_path,
        });
        self
    }
}

/// `path` as a test writes it into a devcontainer.json command, which runs
/// in the fake's POSIX userland and must also be a valid JSON string. On
/// Windows that is `C:/…`: forward slashes, without the verbatim `\\?\`
/// prefix `canonicalize` adds. Elsewhere the path unchanged.
pub fn shell_path(path: &Path) -> String {
    let text = path.to_string_lossy();
    if cfg!(windows) {
        text.strip_prefix(r"\\?\")
            .unwrap_or(&text)
            .replace('\\', "/")
    } else {
        text.into_owned()
    }
}

/// Put the fake CLI into `bin` as `devcontainer` and `docker`: it takes its
/// personality from the name it runs under. Symlinks on Unix (a copy being
/// written while another test thread forks could make exec'ing it fail
/// with "text file busy"); copies on Windows, where symlinks need
/// privileges.
#[cfg(feature = "test-fakes")]
fn install_fake_devcontainer(bin: &Path) {
    let fake = Path::new(env!("CARGO_BIN_EXE_fake-devcontainer"));
    for name in ["devcontainer", "docker"] {
        let target = bin.join(format!("{name}{}", std::env::consts::EXE_SUFFIX));
        #[cfg(unix)]
        std::os::unix::fs::symlink(fake, &target)
            .unwrap_or_else(|e| panic!("linking fake {name} at {target:?}: {e}"));
        #[cfg(not(unix))]
        std::fs::copy(fake, &target)
            .unwrap_or_else(|e| panic!("copying fake {name} to {target:?}: {e}"));
    }
}

/// Git for Windows' `usr\bin` (`sh`, `bash`, `env`, `cat`, `touch`, …):
/// the POSIX userland the fake runs "container" commands in on Windows.
/// Found from `git` on `PATH` (`<root>\cmd\git.exe` or
/// `<root>\bin\git.exe`).
#[cfg(all(windows, feature = "test-fakes"))]
fn git_posix_userland() -> PathBuf {
    let git = which::which("git").expect("the dev-container tests need Git for Windows on PATH");
    let root = git
        .parent()
        .and_then(Path::parent)
        .unwrap_or_else(|| panic!("unexpected git location {git:?}"));
    let usr_bin = root.join("usr").join("bin");
    assert!(
        usr_bin.join("sh.exe").is_file(),
        "no sh.exe in {usr_bin:?} (from git at {git:?})"
    );
    usr_bin
}

/// State directory + `$PATH` pin for a single harness's fake-devcontainer
/// session. Kept inside `EditorTestHarness` so dropping the harness
/// drops the pin (restoring `$PATH` and the fake's variables, and letting
/// the next test pin them) and the tempdir (cleaning up state files).
#[cfg(feature = "test-fakes")]
pub struct FakeDevcontainerHandle {
    /// Held for the harness's lifetime so concurrent tests can't race
    /// on `$PATH` or the global `FAKE_DEVCONTAINER_STATE` env var.
    _pin: super::global_state::PathPin,
    /// Tempdir kept alive for the harness's lifetime.
    _temp: TempDir,
    /// The fake's state directory (`<temp>/state`).
    pub state_path: PathBuf,
}

/// A wrapper that captures CrosstermBackend output for vt100 parsing
struct CaptureBuffer {
    data: Vec<u8>,
}

impl CaptureBuffer {
    fn new() -> Self {
        Self { data: Vec::new() }
    }

    fn take(&mut self) -> Vec<u8> {
        std::mem::take(&mut self.data)
    }
}

impl Write for CaptureBuffer {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        self.data.extend_from_slice(buf);
        Ok(buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

/// Strip OSC 8 hyperlink escape sequences from a string.
///
/// Removes both `ESC ] 8 ; params ; url BEL` sequences and the
/// variant without ESC prefix (as seen in ratatui cell symbols after
/// post-render OSC 8 application).
///
/// # Examples
/// ```
/// assert_eq!(strip_osc8("\x1b]8;;https://example.com\x07Click\x1b]8;;\x07"), "Click");
/// assert_eq!(strip_osc8("plain text"), "plain text");
/// ```
pub fn strip_osc8(s: &str) -> String {
    let mut result = String::with_capacity(s.len());
    // Walk by string slices rather than bytes: a cell symbol is UTF-8 and
    // pushing `bytes[i] as char` mojibakes every multi-byte glyph (`×`
    // became `Ã` + U+0097, which also inflated the caller's byte-length
    // "is this a multi-cell chunk?" test and made it eat the next column).
    // The OSC 8 markers are all ASCII, so the byte indices `find` returns
    // are always char boundaries.
    let mut rest = s;
    while let Some(start) = rest.find("\x1b]8;") {
        result.push_str(&rest[..start]);
        let after = &rest[start + "\x1b]8;".len()..];
        match after.find('\x07') {
            Some(bel) => rest = &after[bel + 1..],
            // Unterminated sequence: everything after the marker is
            // escape payload, so drop it.
            None => return result,
        }
    }
    result.push_str(rest);
    result
}

/// Find `text` in the row formed by joining `cell_symbols` and return the
/// **cell column** (not byte offset) where the match starts.
///
/// `str::find` returns a byte offset into the joined row, but a single
/// cell can hold a multi-byte symbol (e.g. `│` is 3 UTF-8 bytes). Casting
/// the byte offset directly to a column would yield values past the
/// buffer width whenever the row contains box-drawing or other non-ASCII
/// glyphs, which then causes `Buffer::index_of` to panic with
/// "index outside of buffer".
pub fn find_text_in_row<'a, I: IntoIterator<Item = &'a str>>(
    cell_symbols: I,
    text: &str,
) -> Option<u16> {
    let mut row_text = String::new();
    let mut byte_to_col: Vec<u16> = Vec::new();
    for (col, sym) in cell_symbols.into_iter().enumerate() {
        let col = u16::try_from(col).ok()?;
        for _ in 0..sym.len() {
            byte_to_col.push(col);
        }
        row_text.push_str(sym);
    }
    let byte_offset = row_text.find(text)?;
    Some(byte_to_col[byte_offset])
}

/// Virtual editor environment for testing
/// Captures all rendering output without displaying to actual terminal
pub struct EditorTestHarness {
    /// The editor instance. Dropped by hand in `Drop`, so a stalled
    /// teardown can say whether it was the editor (plugin thread, async
    /// runtime) or the temp dir that hung.
    editor: std::mem::ManuallyDrop<Editor>,

    /// The workspace server of the program run this harness stands for:
    /// started with the editor, its client, and shut down by
    /// [`Self::shutdown`] as the program does at exit.
    workspace_server: Arc<fresh::workspace_server::host::orchestrator::Orchestrator>,

    /// Virtual terminal backend
    terminal: Terminal<TestBackend>,

    /// Optional temp directory (kept alive for the duration of the test)
    _temp_dir: Option<TempDir>,

    /// Optional fake-devcontainer state (kept alive for the duration
    /// of the test). The `Drop` of this field releases the global lock
    /// so the next test can claim it.
    /// Needs `test-fakes`: see [`HarnessOptions::with_fake_devcontainer`].
    #[cfg(feature = "test-fakes")]
    fake_devcontainer: Option<FakeDevcontainerHandle>,

    /// Optional metrics for slow filesystem backend
    fs_metrics: Option<Arc<BackendMetrics>>,

    /// Tokio runtime for async operations (needed for TypeScript plugins)
    _tokio_runtime: Option<tokio::runtime::Runtime>,

    /// Test time source for controllable time in tests
    /// All harness constructors use TestTimeSource for fast, deterministic testing
    time_source: Arc<TestTimeSource>,

    /// Shadow string that mirrors editor operations for validation
    /// This helps catch discrepancies between piece tree and simple string operations
    shadow_string: String,

    /// Shadow cursor position
    shadow_cursor: usize,

    /// Whether to enable shadow buffer validation (off by default)
    /// Enable this only in tests that focus on simple text editing operations
    enable_shadow_validation: bool,

    /// Shadow undo stack: (content_before, undo_cursor, redo_cursor)
    /// undo_cursor = cursor position after undoing (accounts for adjust_for_edit)
    /// redo_cursor = cursor position after redoing (post-action cursor)
    shadow_undo_stack: Vec<(String, usize, usize)>,

    /// Shadow redo stack: (content_after, redo_cursor, undo_cursor)
    shadow_redo_stack: Vec<(String, usize, usize)>,

    /// Where the run of typing the next typed character may join ends, as
    /// the editor's `EventLog::append_typed` joins it (one undo step a word).
    shadow_typing_end: Option<usize>,

    /// VT100 parser for testing real ANSI terminal output
    /// This simulates how a real terminal would interpret the escape sequences
    vt100_parser: vt100::Parser,

    /// Terminal dimensions for vt100
    term_width: u16,
    term_height: u16,

    /// Reports a teardown that stalls after the editor is gone. Armed by
    /// `Drop`, and declared after `_temp_dir` so it is still registered
    /// while that drops.
    _teardown_stall: Option<StallReport>,

    /// This harness's share of the config-globals read side, so a locale
    /// pin cannot change what this editor renders. Declared last: it is
    /// released only once the editor is gone.
    _globals_lease: Option<crate::common::global_state::HarnessLease>,

    /// This editor's data directory, pinned for the editor's life
    /// (`global_state::pin_data_dir`): its workspace saves go where its boot
    /// discovery looks, its `DirectoryContext::data_dir`, as one data
    /// directory serves both in a real run.
    _data_dir_pin: crate::common::global_state::DataDirPin,
}

impl Drop for EditorTestHarness {
    fn drop(&mut self) {
        // Windows CI hangs here now and then until the 180s kill, in tests
        // that have nothing in common; name the phase so the next one says
        // which half it was.
        {
            let _stall = StallReport::start(
                "EditorTestHarness teardown: dropping the editor (plugin thread join, async runtime shutdown)",
            );
            // SAFETY: `editor` is not used again: this is `drop`, and no
            // field's own drop reaches it.
            unsafe { std::mem::ManuallyDrop::drop(&mut self.editor) };
        }
        // The temp dir is this test's scratch space, not its subject, and
        // on Windows CI its removal is where the teardown hangs: observed
        // still waiting at 157s and 167s, past nextest's 180s kill. Every
        // harness has one, which is why the casualties have nothing in
        // common — a test whose assertions have all passed is reported as a
        // timeout, with no failure of its own to point at, and the rest of
        // the shard's output goes down with it.
        //
        // So the removal gets a thread and a bounded wait. The directory is
        // still removed, and waited for, in the normal case (milliseconds
        // everywhere this has been measured). When it stalls we say what was
        // left behind and carry on, rather than let a finished test's
        // verdict depend on how long the OS takes to unlink scratch files.
        //
        // This bounds the symptom. It is not the cause: on Windows a
        // directory cannot be removed while a handle inside it is open, so a
        // stall here means something outlived the editor that was dropped
        // just above — a child process that was not stopped, most likely
        // (CONTRIBUTING.md Code Guidelines §14). The message names the path
        // so that can be chased rather than forgotten.
        if let Some(dir) = self._temp_dir.take() {
            let _stall = StallReport::start("EditorTestHarness teardown: removing the temp dir");
            let path = dir.path().to_path_buf();
            let (done, finished) = std::sync::mpsc::channel();
            // Detached deliberately: if the removal is wedged in the kernel
            // there is nothing to join, and process exit reclaims it.
            let spawned = std::thread::Builder::new()
                .name("harness-temp-dir-removal".into())
                .spawn(move || {
                    drop(dir);
                    let _ = done.send(());
                });
            match spawned {
                Ok(_) => {
                    if finished
                        .recv_timeout(Self::TEMP_DIR_REMOVAL_BUDGET)
                        .is_err()
                    {
                        eprintln!(
                            "EditorTestHarness teardown: gave up removing {} after {:.0}s and \
                             left it behind. On Windows that means a handle inside it is still \
                             open, so something outlived the editor.",
                            path.display(),
                            Self::TEMP_DIR_REMOVAL_BUDGET.as_secs_f64()
                        );
                    }
                }
                // No thread to be had: fall back to removing it here.
                Err(e) => eprintln!(
                    "EditorTestHarness teardown: could not spawn the removal thread ({e}); \
                     leaving {} behind.",
                    path.display()
                ),
            }
        }
        self._teardown_stall = Some(StallReport::start(
            "EditorTestHarness teardown: releasing the config-globals lease",
        ));
    }
}

impl EditorTestHarness {
    /// How long [`Drop`] waits for the temp dir to be removed before
    /// leaving it behind and saying so.
    ///
    /// Generous next to the milliseconds the removal actually takes, and
    /// well short of the 60s at which nextest calls a test slow — a stall
    /// here should be reported as one, not grow into a killed run.
    const TEMP_DIR_REMOVAL_BUDGET: std::time::Duration = std::time::Duration::from_secs(30);

    // =========================================================================
    // Unified constructor
    // =========================================================================

    /// Create a test harness with full configuration control.
    ///
    /// This is the unified constructor that all other constructors delegate to.
    /// Use `HarnessOptions` builder to configure the harness behavior.
    ///
    /// # Example
    /// ```ignore
    /// let harness = EditorTestHarness::create(80, 24, HarnessOptions::new()
    ///     .with_project_root()
    ///     .with_config(my_config)
    /// )?;
    /// ```
    pub fn create(width: u16, height: u16, options: HarnessOptions) -> anyhow::Result<Self> {
        // Always install the tracing subscriber (idempotent via `Once`):
        // `wait_until` dumps the stuck screen through `tracing::warn!`
        // every 10s, but that diagnostic is lost for any test that never
        // called `init_tracing_from_env` itself — which made CI-only
        // timeouts (a wait that never resolves killed externally by the
        // nextest 180s slow-timeout) undebuggable from the logs alone.
        crate::common::tracing::init_tracing_from_env();
        #[cfg(windows)]
        end_children_with_test_process();
        // Construction waits inside the editor (the plugin thread's first
        // round trip, the project root's file watch) and cannot report a
        // stall itself; Windows CI has hung here until the 180s kill.
        let _stall = StallReport::start("EditorTestHarness::create");
        let mut t = crate::common::timing::Timer::start("harness::create");
        // Create temp directory if we don't have a shared dir_context
        let temp_dir = if options.dir_context.is_none() || options.create_project_root {
            Some(TempDir::new()?)
        } else {
            None
        };
        t.phase("temp_dir");

        // Determine the base path for our temp directory
        let temp_base = temp_dir.as_ref().map(|d| d.path().to_path_buf());

        // Determine working directory
        let working_dir = if let Some(dir) = options.working_dir {
            dir
        } else if options.create_project_root {
            let project_root = temp_base
                .as_ref()
                .expect("temp_dir must exist when create_project_root is true")
                .join("project_root");
            std::fs::create_dir(&project_root)?;
            project_root
        } else {
            temp_base
                .clone()
                .expect("temp_dir must exist when no working_dir provided")
        };

        t.phase("working_dir_setup");
        // Plugin loading. Historically the harness created an empty
        // `<working_dir>/plugins/` so the editor would scan it and
        // skip the embedded fallback (suppression by directory
        // presence). The editor no longer scans `<working_dir>/plugins/`
        // (issue #1722), but the harness keeps the directory-presence
        // contract for tests:
        //
        //   * `<working_dir>/plugins/` exists       → user controls the
        //     plugin set; embedded fallback is off, and any contents
        //     are mirrored into `<config_dir>/plugins/` (which the
        //     editor does scan).
        //   * `<working_dir>/plugins/` doesn't exist → embedded loads
        //     normally (used by tests that exercise bundled plugins).
        //
        // The default `create_empty_plugins_dir = true` continues to
        // mean "auto-create the dir to opt out of embedded". The plugin
        // runtime is always active so tests can introspect it via
        // `plugin_manager().state_snapshot_handle()` etc.
        let working_plugins_path = working_dir.join("plugins");
        if options.create_empty_plugins_dir && !working_plugins_path.exists() {
            std::fs::create_dir(&working_plugins_path)?;
        }
        let user_controls_plugins = working_plugins_path.is_dir();
        let working_plugins_populated = working_plugins_path
            .read_dir()
            .map(|mut it| it.next().is_some())
            .unwrap_or(false);
        let enable_plugins_for_editor = true;

        t.phase("plugin_dir_setup");

        // Get or create DirectoryContext
        let dir_context = options.dir_context.unwrap_or_else(|| {
            DirectoryContext::for_testing(
                temp_base
                    .as_ref()
                    .expect("temp_dir must exist when no dir_context provided"),
            )
        });
        t.phase("dir_context");
        // Before the editor exists: building it already reads the store.
        let data_dir_pin = crate::common::global_state::pin_data_dir(dir_context.data_dir.clone());

        // Create TestTimeSource for controllable time in tests
        let test_time_source = Arc::new(TestTimeSource::new());
        let time_source: SharedTimeSource = test_time_source.clone();

        // Prepare config with test-friendly defaults
        // If no config provided, use defaults; if config provided, respect its settings
        let config_was_provided = options.config.is_some();
        let mut config = options.config.unwrap_or_default();
        // Only override auto_indent/auto_close/animations if no config was
        // explicitly provided. Animations span multiple render ticks, so
        // tests that drive the UI via single `render()` calls and then
        // inspect the screen would see mid-slide frames instead of the
        // settled result. Tests that want to exercise the animation
        // layer pass their own Config with `animations: true`.
        if !config_was_provided {
            config.editor.auto_indent = false; // Disable for simpler testing
            config.editor.auto_close = false; // Disable for simpler testing
                                              // Auto-surround is a distinct behaviour (typing a delimiter over a
                                              // selection wraps it) and has to be turned off explicitly. It used
                                              // to be disabled as a side effect of `auto_close = false`, because
                                              // the surround path resolved its pair through the auto-close
                                              // table; it no longer does.
            config.editor.auto_surround = false; // Disable for simpler testing
            config.editor.animations = false;
        }
        // Always force the prompt line to be visible in tests so layout-
        // sensitive assertions (scrolling, scrollbar invariants, status bar
        // positioning, content_area_rows) stay stable. The user-facing
        // default is auto-hide (show_prompt_line=false); tests that need
        // to exercise the auto-hide path do so via the runtime toggle
        // (`editor.active_window_mut().toggle_prompt_line()`) or the Settings UI rather than
        // by passing a config, so the override here never gets in their
        // way.
        config.editor.show_prompt_line = true;
        // Keep terminal tabs on their static `*Terminal N*` names in tests so
        // assertions don't depend on the host's shell / foreground process.
        // The tmux-style auto-naming (default on for users) is exercised by
        // tests that opt back in via `set_config` after construction.
        config.editor.terminal_auto_title = false;
        // Force "default" keybinding map for consistent test behavior across platforms
        // (Config::default() uses platform-specific keymaps which breaks test assumptions)
        // Skip this if the test explicitly wants to preserve its keymap (e.g., testing emacs bindings)
        if !options.preserve_keybinding_map {
            config.active_keybinding_map = fresh::config::KeybindingMapName("default".to_string());
        }
        config.check_for_updates = false; // Disable update checking in tests

        // From here to `Editor::for_test` below we write the two
        // *process-global* registries the editor derives from config — the
        // i18n locale (`fresh_i18n::set_locale`) and the user indentation
        // rules (`config::reload_indent_overrides`, which clears
        // `indent_rules::USER_RULES` before re-registering its own). Cargo
        // runs the test functions of one binary in parallel threads, so
        // without a discipline around them a harness built here flips the
        // locale out from under a test asserting on Spanish UI, or wipes
        // the `[languages.<id>.indent]` rule a config-indent test just
        // registered — both intermittent, both depending only on when some
        // unrelated test happens to build its editor.
        //
        // The read side is what every harness takes, and it keeps it for as
        // long as it lives: the locale is read on every frame, so a pin
        // taken after construction would still change what this editor
        // renders. Tests that need one of those globals to hold still take
        // the write side for their whole body
        // (`common::global_state::pin_config_globals`). Readers do not
        // exclude each other, so ordinary tests still build editors in
        // parallel.
        let globals_lease = crate::common::global_state::lease_config_globals();

        // Initialize i18n with the config's locale before creating the editor
        // This ensures menu defaults are created with the correct translations.
        fresh::i18n::init_with_config(config.locale.as_option());
        config.editor.double_click_time_ms = 10; // Fast double-click for faster tests
        t.phase("config_and_i18n");

        // Create filesystem backend (custom, slow, or default)
        let (filesystem, fs_metrics): (Arc<dyn FileSystem + Send + Sync>, _) =
            if let Some(fs) = options.filesystem {
                (fs, None)
            } else if let Some(slow_config) = options.slow_fs_config {
                let std_fs: Arc<dyn FileSystem + Send + Sync> = Arc::new(StdFileSystem);
                let slow_fs = SlowFileSystem::new(std_fs, slow_config);
                let metrics = slow_fs.metrics().clone();
                (Arc::new(slow_fs), Some(metrics))
            } else {
                (Arc::new(StdFileSystem), None)
            };

        t.phase("filesystem");

        // Create terminal
        let backend = TestBackend::new(width, height);
        let terminal = Terminal::new(backend)?;
        t.phase("terminal");

        // Create grammar registry if requested (slow, only for tests that need syntax highlighting)
        let grammar_registry = if options.use_full_grammar_registry {
            Some(fresh::primitives::grammar::GrammarRegistry::for_editor(
                dir_context.config_dir.clone(),
            ))
        } else {
            None // Use empty registry for fast test startup
        };

        // Mirror any plugins the test pre-populated under
        // `<working_dir>/plugins/` into `<config_dir>/plugins/` (which the
        // editor scans). Tests historically set up plugin fixtures via
        // `copy_plugin()` against `working_dir/plugins/`; the editor no
        // longer scans that path (issue #1722), so we forward the fixtures
        // here to keep the test API working without touching every caller.
        //
        // When the test pre-populated its own plugins, treat that as an
        // explicit "use exactly these" request and disable the embedded
        // plugin fallback so the bundled set doesn't leak in. This matches
        // the pre-#1722 behavior, where any `working_dir/plugins/` (even
        // empty) suppressed embedded loading.
        t.phase("grammar_registry");

        if working_plugins_populated {
            let target = dir_context.config_dir.join("plugins");
            mirror_plugins_dir(&working_plugins_path, &target)?;
        }
        t.phase("mirror_plugins");
        // Embedded loads only when the test isn't taking control. The
        // `force_embedded_plugins` escape hatch overrides this for tests
        // that need production plugin-loading semantics (see #1722).
        let enable_embedded_plugins = options.force_embedded_plugins || !user_controls_plugins;

        // The program run's workspace server (one of its own unless the
        // test shares another editor's), and its editor.
        let workspace_server = options.workspace_server.clone().unwrap_or_else(|| {
            fresh::workspace_server::editor_client::start_server(&dir_context.data_dir)
        });
        let mut editor = Editor::for_test(
            config,
            width,
            height,
            Some(working_dir),
            workspace_server.clone(),
            dir_context.clone(),
            options
                .color_capability
                .unwrap_or(fresh::view::color_support::ColorCapability::TrueColor),
            filesystem,
            Some(time_source),
            grammar_registry,
            enable_plugins_for_editor,
            enable_embedded_plugins,
            options.orchestrator_mode,
        )?;

        t.phase("Editor::for_test");

        // No `ready` fires unless the test fires it, so the startup column
        // is handed back now unless the test asked to keep it.
        if !options.startup_chrome {
            editor.release_startup_dock_reservation();
        }

        // Process any pending plugin commands
        editor.process_async_messages();
        t.phase("process_async_messages");

        // A slow filesystem's tests count its calls: let startup's workspace
        // environment probe (a few root `exists` checks) finish first.
        if fs_metrics.is_some() {
            let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
            while editor.env_probe_pending() && std::time::Instant::now() < deadline {
                std::thread::sleep(std::time::Duration::from_millis(5));
                editor.process_async_messages();
            }
        }

        let h = EditorTestHarness {
            editor: std::mem::ManuallyDrop::new(editor),
            workspace_server,
            terminal,
            _temp_dir: temp_dir,
            #[cfg(feature = "test-fakes")]
            fake_devcontainer: options.fake_devcontainer,
            fs_metrics,
            _tokio_runtime: None,
            time_source: test_time_source,
            shadow_string: String::new(),
            shadow_cursor: 0,
            enable_shadow_validation: false,
            shadow_undo_stack: Vec::new(),
            shadow_redo_stack: Vec::new(),
            shadow_typing_end: None,
            vt100_parser: vt100::Parser::new(height, width, 0),
            term_width: width,
            term_height: height,
            _teardown_stall: None,
            _globals_lease: globals_lease,
            _data_dir_pin: data_dir_pin,
        };
        t.finish();
        Ok(h)
    }

    // =========================================================================
    // Convenience constructors (delegate to create())
    // =========================================================================

    /// Create new test harness with virtual terminal.
    /// Uses a temporary directory and prevents embedded plugin loading.
    pub fn new(width: u16, height: u16) -> anyhow::Result<Self> {
        Self::create(width, height, HarnessOptions::new())
    }

    /// Create with custom config.
    pub fn with_config(width: u16, height: u16, config: Config) -> anyhow::Result<Self> {
        Self::create(width, height, HarnessOptions::new().with_config(config))
    }

    /// Create harness with an isolated temporary project directory.
    /// Creates a "project_root" subdirectory for deterministic paths in snapshots.
    /// Does NOT create a plugins directory inside project_root (use `.with_empty_plugins_dir()` if needed).
    pub fn with_temp_project(width: u16, height: u16) -> anyhow::Result<Self> {
        Self::create(width, height, HarnessOptions::new().with_project_root())
    }

    /// Create a test harness with a temporary project directory and custom config.
    pub fn with_temp_project_and_config(
        width: u16,
        height: u16,
        config: Config,
    ) -> anyhow::Result<Self> {
        Self::create(
            width,
            height,
            HarnessOptions::new()
                .with_project_root()
                .with_config(config),
        )
    }

    /// Same as [`with_temp_project`] but with TypeScript plugin loading
    /// disabled. Reserved for tests whose code paths provably do not
    /// observe plugin behavior — every plugin-loading test boundary is
    /// ~440 ms of TS transpile + QuickJS evaluation, so the suite-wide
    /// savings are large.
    ///
    /// **Don't reach for this casually.** Disabling plugins removes any
    /// hooks they install (`editor_initialized`, buffer-changed
    /// reactions, command registrations). Currently used only by
    /// scenarios whose contract guarantees no plugin interaction:
    /// `BufferScenario` (text + caret only, dispatched through core
    /// `Action`s) and `TraceScenario` (forward + undo trace on the same
    /// core dispatch). Other scenario runners (Input, Modal, Layout,
    /// etc.) keep plugins enabled so their tests preserve coverage of
    /// any plugin-side effect that could reach the asserted state.
    pub fn with_temp_project_no_plugins(width: u16, height: u16) -> anyhow::Result<Self> {
        Self::create(
            width,
            height,
            HarnessOptions::new()
                .with_project_root()
                .with_empty_plugins_dir(),
        )
    }

    /// Same as [`with_temp_project_and_config`] but with plugins
    /// disabled. See [`with_temp_project_no_plugins`] for when this is
    /// safe to use.
    pub fn with_temp_project_and_config_no_plugins(
        width: u16,
        height: u16,
        config: Config,
    ) -> anyhow::Result<Self> {
        Self::create(
            width,
            height,
            HarnessOptions::new()
                .with_project_root()
                .with_empty_plugins_dir()
                .with_config(config),
        )
    }

    /// Create with explicit working directory, using default config.
    pub fn with_working_dir(width: u16, height: u16, working_dir: PathBuf) -> anyhow::Result<Self> {
        let config = Config::default();
        Self::with_config_and_working_dir(width, height, config, working_dir)
    }

    /// Create with custom config and explicit working directory.
    pub fn with_config_and_working_dir(
        width: u16,
        height: u16,
        config: Config,
        working_dir: PathBuf,
    ) -> anyhow::Result<Self> {
        Self::create(
            width,
            height,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(working_dir)
                .without_empty_plugins_dir(), // Don't create plugins in user-provided dir
        )
    }

    /// Create new test harness with line wrapping disabled.
    pub fn new_no_wrap(width: u16, height: u16) -> anyhow::Result<Self> {
        let mut config = Config::default();
        config.editor.line_wrap = false;
        Self::with_config(width, height, config)
    }

    /// Create with custom config, working directory, and shared DirectoryContext.
    /// Useful for session restore tests that need to share state directories.
    pub fn with_shared_dir_context(
        width: u16,
        height: u16,
        config: Config,
        working_dir: PathBuf,
        dir_context: DirectoryContext,
    ) -> anyhow::Result<Self> {
        Self::create(
            width,
            height,
            HarnessOptions::new()
                .with_config(config)
                .with_working_dir(working_dir)
                .with_shared_dir_context(dir_context)
                .without_empty_plugins_dir(),
        )
    }

    /// Create a test harness with a slow filesystem backend for performance testing.
    pub fn with_slow_fs(
        width: u16,
        height: u16,
        slow_config: SlowFsConfig,
    ) -> anyhow::Result<Self> {
        Self::create(
            width,
            height,
            HarnessOptions::new().with_slow_fs(slow_config),
        )
    }

    /// Advance the test time source by the given duration (instant, no real wait).
    ///
    /// Use this for time-based editor logic like:
    /// - Auto-save intervals
    /// - Debounce timers that check elapsed time
    /// - Rate limiting based on time
    ///
    /// Do NOT use this for waiting on async I/O operations (file changes, LSP responses).
    /// For those, use `wait_until` or real `std::thread::sleep`.
    pub fn advance_time(&self, duration: std::time::Duration) {
        self.time_source.advance(duration);
    }

    /// Sleep using the test time source (instant logical time advancement).
    ///
    /// This is equivalent to `advance_time` - it advances logical time without
    /// actually waiting. Use this to replace `thread::sleep` in tests that are
    /// waiting for time-based editor logic.
    ///
    /// # When to use this vs `std::thread::sleep`:
    /// - Use `sleep()` for time-based editor logic (debounce, rate limiting, auto-save)
    /// - Use `std::thread::sleep()` for waiting on real async I/O (file changes, LSP, plugins)
    pub fn sleep(&self, duration: std::time::Duration) {
        self.advance_time(duration);
    }

    /// Get the test time source.
    pub fn time_source(&self) -> &Arc<TestTimeSource> {
        &self.time_source
    }

    /// Get filesystem metrics (if using slow filesystem backend)
    pub fn fs_metrics(&self) -> Option<&Arc<BackendMetrics>> {
        self.fs_metrics.as_ref()
    }

    /// Get total filesystem calls count
    pub fn get_fs_total_calls(&self) -> Option<usize> {
        self.fs_metrics.as_ref().map(|m| m.total_calls())
    }

    /// Get the path to the temp project directory (if created with with_temp_project)
    /// Returns the "project_root" subdirectory path for deterministic naming
    pub fn project_dir(&self) -> Option<PathBuf> {
        self._temp_dir
            .as_ref()
            .map(|d| d.path().join("project_root"))
    }

    /// Path to the per-test fake-devcontainer state directory, set up
    /// by [`HarnessOptions::with_fake_devcontainer`]. Returns `None`
    /// for harnesses that didn't opt into the fake CLI. Tests use this
    /// to read `last_id`, container `logs` files, etc.
    /// Needs `test-fakes`: see [`HarnessOptions::with_fake_devcontainer`].
    #[cfg(feature = "test-fakes")]
    pub fn fake_devcontainer_state(&self) -> Option<&Path> {
        self.fake_devcontainer
            .as_ref()
            .map(|h| h.state_path.as_path())
    }

    /// The `$PATH` pin [`HarnessOptions::with_fake_devcontainer`] holds, for
    /// a test that sets one of the fake's knobs (`FAKE_DC_*`) or puts another
    /// shim on `$PATH`. Whatever is set through it is undone when the harness
    /// drops, including when the test panics, so a failed test cannot hand
    /// its knobs to the next one.
    ///
    /// Panics for a harness that didn't opt into the fake CLI.
    /// Needs `test-fakes`: see [`HarnessOptions::with_fake_devcontainer`].
    #[cfg(feature = "test-fakes")]
    pub fn fake_devcontainer_env(&mut self) -> &mut super::global_state::PathPin {
        &mut self
            .fake_devcontainer
            .as_mut()
            .expect("harness created without with_fake_devcontainer()")
            ._pin
    }

    /// Get the recovery directory path for this test harness: the one store
    /// every editor writes, whatever its project (list it with
    /// `fresh::services::recovery::all_entries`, or one project's with
    /// `entries_for_root`).
    pub fn recovery_dir(&self) -> Option<PathBuf> {
        self._temp_dir
            .as_ref()
            .map(|d| d.path().join("data").join("recovery"))
    }

    /// Take ownership of the temp directory, preventing it from being cleaned up
    /// when the harness is dropped. This is useful for tests that need to access
    /// the recovery directory after dropping the harness.
    /// Returns the TempDir which should be kept alive until the test ends.
    pub fn take_temp_dir(&mut self) -> Option<TempDir> {
        self._temp_dir.take()
    }

    /// Borrow the harness's temp directory path. Used by
    /// `PersistenceScenario` to write fixture files the editor will
    /// then open. None if the harness wasn't created with a
    /// project root.
    pub fn temp_dir_path(&self) -> Option<&Path> {
        self._temp_dir.as_ref().map(|t| t.path())
    }

    /// Enable software-cursor-only mode (no hardware cursor).
    /// Use this in tests that need REVERSED cell styling on cursor positions,
    /// e.g. when verifying that cursor styling doesn't bleed through overlays.
    pub fn set_software_cursor_only(&mut self, enabled: bool) {
        self.editor.set_software_cursor_only(enabled);
    }

    /// Enable shadow buffer validation
    /// Call this at the start of tests that focus on simple text editing operations
    /// where you want to validate that the piece tree matches simple string operations
    pub fn enable_shadow_validation(&mut self) {
        self.enable_shadow_validation = true;
    }

    /// Open a file in the editor
    pub fn open_file(&mut self, path: &Path) -> anyhow::Result<()> {
        let mut t = crate::common::timing::Timer::start("harness::open_file");
        {
            let _stall = StallReport::start("EditorTestHarness::open_file");
            self.editor.open_file(path)?;
        }
        t.phase("editor.open_file");
        self.render()?;
        t.phase("render");

        // Initialize shadow string with the file content (if available)
        // For large files with lazy loading, shadow validation is not supported
        self.shadow_string = self.get_buffer_content().unwrap_or_default();
        self.shadow_cursor = self.cursor_position();
        t.phase("shadow_init");
        t.finish();
        Ok(())
    }

    /// Load text content into the editor by creating a temporary file and opening it
    /// This is much faster than type_text() for large amounts of text in tests
    /// Returns a TestFixture that must be kept alive for the duration of the test
    pub fn load_buffer_from_text(
        &mut self,
        content: &str,
    ) -> anyhow::Result<crate::common::fixtures::TestFixture> {
        self.load_buffer_from_text_named("test_buffer.txt", content)
    }

    /// Like [`load_buffer_from_text`], but the on-disk fixture uses
    /// the given filename. Choose the extension to drive
    /// language-detection — `"x.rs"` → Rust, `"x.py"` → Python,
    /// `"x.yaml"` → YAML, etc. Needed for theorems whose behavior
    /// depends on the buffer's language (toggle-comment prefix,
    /// auto-close of quote chars, etc.).
    pub fn load_buffer_from_text_named(
        &mut self,
        filename: &str,
        content: &str,
    ) -> anyhow::Result<crate::common::fixtures::TestFixture> {
        let fixture = crate::common::fixtures::TestFixture::new(filename, content)?;
        self.open_file(&fixture.path)?;
        Ok(fixture)
    }

    /// Create a new empty buffer
    pub fn new_buffer(&mut self) -> anyhow::Result<()> {
        self.editor.new_buffer();
        self.render()?;
        Ok(())
    }

    /// Simulate a key press
    pub fn send_key(&mut self, code: KeyCode, modifiers: KeyModifiers) -> AnyhowResult<()> {
        // Update shadow string to mirror the operation (only if validation is enabled)
        if self.enable_shadow_validation {
            self.update_shadow_for_key(code, modifiers);
        }

        // Delegate to the editor's handle_key method (just like main.rs does)
        {
            let _stall = StallReport::start("EditorTestHarness::send_key: handling the key");
            self.editor.handle_key(code, modifiers)?;
        }
        // Drain async work this key kicked off before returning.
        // The editor dispatches mode bindings (e.g. `Home` ->
        // `search_replace_home`) as plugin actions that run on a
        // separate plugin thread via `execute_action_async` — a
        // single `process_async_messages` call only sees results
        // that have already arrived in the queue, not work still
        // in-flight on the plugin thread.
        //
        // Without this drain, a test sequence like
        // `send_key(Home); send_key(Right, SHIFT)` could observe
        // the synchronous-bypass `Shift+Right` run *before* the
        // mode-bound `Home` finishes — leaving the selection
        // anchored at the wrong cursor position. That's the
        // Windows CI flake source for the Stage 1 widget Text
        // tests. Production `handle_key` runs in a frame loop
        // where multiple frames naturally pump everything; tests
        // do not get that for free.
        self.drain_async_work();

        // After undo/redo, sync shadow cursor from the real editor.
        // The redo algorithm may replay MoveCursor events from independent user movements,
        // making cursor position hard to predict in the shadow model. Content is validated
        // independently, so syncing cursor here still catches content bugs.
        if self.enable_shadow_validation {
            let is_undo =
                modifiers.contains(KeyModifiers::CONTROL) && matches!(code, KeyCode::Char('z'));
            let is_redo =
                modifiers.contains(KeyModifiers::CONTROL) && matches!(code, KeyCode::Char('y'));
            if is_undo || is_redo {
                self.shadow_cursor = self.editor.active_cursors().primary().position;
            }
        }

        // Render to make state changes visible
        self.render()?;

        Ok(())
    }

    /// Deliver a key **without** draining the async work it kicks off.
    ///
    /// [`Self::send_key`] settles all plugin work before returning, which is
    /// what most tests want — but it also makes every plugin command look
    /// atomic, so a test can never express "the user pressed the key again
    /// before the first press finished". Real frames don't wait: the editor
    /// pumps input and plugin completions on the same loop, so two presses a
    /// few milliseconds apart both reach the plugin thread while the first
    /// command is still awaiting a host round-trip.
    ///
    /// Use this to reproduce re-entrancy bugs (e.g. #2953, opening the
    /// Search & Replace panel twice), then settle with `wait_until` /
    /// `wait_for_async_quiescence` and assert on the rendered screen.
    pub fn send_key_without_drain(
        &mut self,
        code: KeyCode,
        modifiers: KeyModifiers,
    ) -> AnyhowResult<()> {
        self.editor.handle_key(code, modifiers)?;
        Ok(())
    }

    /// Send the same key press multiple times without rendering after each one
    /// This is optimized for tests that need to send many keys in a row (e.g., scrolling)
    /// Only renders once at the end, which is much faster than calling send_key() in a loop
    pub fn send_key_repeat(
        &mut self,
        code: KeyCode,
        modifiers: KeyModifiers,
        count: usize,
    ) -> anyhow::Result<()> {
        for _ in 0..count {
            // Call handle_key directly without rendering (unlike send_key which renders every time)
            self.editor.handle_key(code, modifiers)?;
        }
        // Drain any async plugin actions and bridge messages
        // before returning — see `send_key` for the rationale.
        self.drain_async_work();
        // Render once at the end instead of after every key press
        self.render()?;
        Ok(())
    }

    /// Simulate typing a string of text
    /// Optimized to avoid rendering after each character - only renders once at the end
    pub fn type_text(&mut self, text: &str) -> anyhow::Result<()> {
        for ch in text.chars() {
            // Update shadow string (only if validation is enabled)
            if self.enable_shadow_validation {
                self.shadow_string.insert(self.shadow_cursor, ch);
                self.shadow_cursor += ch.len_utf8();
            }

            // Call handle_key directly without rendering (unlike send_key which renders every time)
            self.editor
                .handle_key(KeyCode::Char(ch), KeyModifiers::NONE)?;
        }
        // Drain any async plugin actions and bridge messages
        // before returning — see `send_key` for the rationale.
        self.drain_async_work();
        // Render once at the end instead of after every character
        self.render()?;
        Ok(())
    }

    /// Drain async plugin work to a fixed point. Called by
    /// `send_key` / `type_text` / `send_key_repeat` so each
    /// keypress's full ripple effect (plugin actions on the
    /// plugin thread, follow-on `WidgetCommand` messages on the
    /// async bridge, the host's response to those commands) has
    /// fully applied by the time the call returns. Without this,
    /// tests can race when interleaving keys whose mode binding
    /// dispatches a plugin action (e.g. `Home`,  `Backspace`,
    /// printable chars) with keys handled synchronously by a
    /// host-side bypass (e.g. `Shift+arrow`, `Ctrl+C/V`).
    ///
    /// We need all three:
    ///  (1) `pending_plugin_actions` to be empty — the plugin
    ///      thread has started every action queued by this
    ///      keypress and any follow-on dispatch the action
    ///      itself triggered.
    ///  (2) the plugin runtime to be at rest — see
    ///      `Editor::sync_plugin_runtime`. (1) alone is not it:
    ///      it only means the handler was called, not that it
    ///      finished.
    ///  (3) the async bridge to be quiet for one extra
    ///      iteration — to catch the `WidgetCommand` that a
    ///      completed plugin action just pushed.
    ///
    /// (1) is waited out indefinitely, per CONTRIBUTING.md Testing §3:
    /// wait for the state change, and let `cargo nextest` bound the test
    /// from outside. It carried a cap of its own twice — ~200 ms, then
    /// 10 s — and both were a *timeout inside a test* hidden behind every
    /// `send_key`/`type_text`. On a loaded CI runner an action that
    /// needed longer than the cap left the drain early, so the caller's
    /// next assertion sampled a pre-action frame: a key that "did
    /// nothing", a click whose effect never applied, and then a
    /// `wait_until` for a state that could no longer arrive — a 3-minute
    /// kill whose screen dump shows a plausible-looking stale frame and
    /// says nothing about why. Raising the cap only made that rarer,
    /// which is worse: the same flake, harder to catch.
    ///
    /// A genuinely stuck plugin callback now hangs this test until
    /// nextest kills it, and says so on stderr every
    /// `STUCK_REPORT_INTERVAL` while it waits — the one channel that
    /// survives into a killed test's output. That is a loud, correct
    /// failure in place of a quiet, wrong assertion.
    ///
    /// (2) asks the plugin thread rather than sampling the channel. (3)
    /// used to carry that on its own, and could not: two quiet iterations a
    /// millisecond apart is a timer — the plugin thread had to turn a
    /// round-trip around in 2 ms — and on a loaded runner it lost, so
    /// `send_key` returned mid-handler and the test delivered the next key
    /// into a half-applied state.
    ///
    /// (3) keeps a short bound of its own, and that one is not a
    /// timeout: legitimately continuous message sources — PTY output,
    /// timer-driven plugin polls — never go quiet, so it bounds a wait
    /// for silence that may never come rather than one for a state
    /// change that must.
    fn drain_async_work(&mut self) {
        const SLEEP_PER_ITER: std::time::Duration = std::time::Duration::from_millis(1);
        /// How often an in-flight action reports itself while (1) waits.
        const STUCK_REPORT_INTERVAL: std::time::Duration = std::time::Duration::from_secs(10);
        /// Iterations of (3) to tolerate before concluding the source is
        /// continuous rather than settling.
        const TAIL_ITERS: usize = 200;
        const QUIET_ITERS: usize = 2;

        let start = std::time::Instant::now();
        let mut last_report = start;
        let mut quiet_iters = 0;
        let mut tail_iters = 0;
        loop {
            let mut had_messages = self.editor.process_async_messages();

            if !self.editor.pending_plugin_actions_is_empty() {
                quiet_iters = 0;
                tail_iters = 0;
                if last_report.elapsed() >= STUCK_REPORT_INTERVAL {
                    last_report = std::time::Instant::now();
                    // stderr, not just tracing: CI runs with tracing
                    // disabled, and this is the only channel that
                    // survives into a failed/killed test's output.
                    eprintln!(
                        "drain_async_work: plugin actions still in-flight after {:.1}s — \
                         still waiting.",
                        start.elapsed().as_secs_f64()
                    );
                    tracing::warn!(
                        elapsed_s = start.elapsed().as_secs_f64(),
                        "drain_async_work still waiting on plugin actions"
                    );
                }
                // Give the plugin thread time to actually run the
                // queued action(s) before re-checking. This is
                // real wall-clock — there's no fake-time path for
                // cross-thread receivers.
                std::thread::sleep(SLEEP_PER_ITER);
                continue;
            }

            // (2) The pass above may have answered a host call the plugin
            //     was waiting on; whatever its continuation asks for next
            //     only arrives afterwards, so an empty command channel
            //     right now means nothing. A handler parked on
            //     `editor.getNextKey()` counts as at rest, so this never
            //     waits for a key the test has not sent.
            had_messages |= {
                // Spins inside the editor until the plugin thread answers,
                // so it cannot report a stall the way (1) does.
                let _stall = StallReport::start("drain_async_work: syncing the plugin runtime");
                self.editor.sync_plugin_runtime()
            };

            if had_messages {
                // Messages are still flowing: keep draining at full
                // speed rather than pacing, so a terminal's PTY output
                // doesn't add a sleep to every keypress.
                quiet_iters = 0;
            } else {
                quiet_iters += 1;
                if quiet_iters >= QUIET_ITERS {
                    return;
                }
                std::thread::sleep(SLEEP_PER_ITER);
            }
            tail_iters += 1;
            if tail_iters >= TAIL_ITERS {
                return;
            }
        }
    }

    /// Simulate a mouse event
    pub fn send_mouse(&mut self, mouse_event: MouseEvent) -> anyhow::Result<()> {
        // Delegate to the editor's handle_mouse method (just like main.rs does)
        self.editor.handle_mouse(mouse_event)?;
        Ok(())
    }

    /// Send a mouse event and report **whether the editor asked for a
    /// frame** — without drawing one.
    ///
    /// Every other input helper on this harness ends in `self.render()`, and
    /// that is a lie the real editor never tells. `main.rs` repaints only when
    /// `Editor::handle_mouse` returns `true`; a frame nobody asked for is a
    /// frame that never happens. Because the suite always renders, it can
    /// assert what a frame *contains* and is structurally blind to the whole
    /// class of "the state changed and nothing requested a repaint" — the bug
    /// where the pixels are right in the test and stale on the user's screen.
    ///
    /// Three of those have shipped on the retained-UI migration alone: a
    /// described panel's hover, a `widgets::List`'s own hover write (which
    /// produces no message, so `Dispatched::changed` computed from
    /// `!msgs.is_empty()` missed it), and `update_lsp_hover_state` dismissing
    /// a tooltip and reporting nothing. Every one of them passed the suite.
    ///
    /// So this helper deliberately does **not** render: the answer is the
    /// assertion. Existing helpers keep their `render()` — a test that wants
    /// the screen should keep using them.
    pub fn send_mouse_reporting_render(&mut self, mouse_event: MouseEvent) -> anyhow::Result<bool> {
        self.editor.handle_mouse(mouse_event)
    }

    /// [`Self::send_mouse_reporting_render`] for a bare pointer motion — the
    /// gesture that carries hover, and therefore the one the missing-repaint
    /// bugs all hid in.
    pub fn mouse_move_reporting_render(&mut self, col: u16, row: u16) -> anyhow::Result<bool> {
        self.send_mouse_reporting_render(MouseEvent {
            kind: MouseEventKind::Moved,
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        })
    }

    /// Simulate a mouse click at specific coordinates
    pub fn mouse_click(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        self.mouse_click_with(col, row, KeyModifiers::empty())
    }

    /// A left click — press and release — with `modifiers` held, then the
    /// async work it kicked off drained (same rationale as `send_key`'s
    /// drain) and a frame rendered.
    pub fn mouse_click_with(
        &mut self,
        col: u16,
        row: u16,
        modifiers: KeyModifiers,
    ) -> anyhow::Result<()> {
        for kind in [
            MouseEventKind::Down(MouseButton::Left),
            MouseEventKind::Up(MouseButton::Left),
        ] {
            self.send_mouse(MouseEvent {
                kind,
                column: col,
                row,
                modifiers,
            })?;
        }
        self.drain_async_work();
        self.render()?;
        Ok(())
    }

    /// A click with a frame drawn between the press and the release, as the
    /// real loop does.
    ///
    /// `mouse_click` sends both halves back to back, which no running editor
    /// ever does — the main loop repaints whenever a press changed anything.
    /// That gap matters for any surface whose press and release are handled
    /// separately: the tree is rebuilt in between, so a handler closing over
    /// state from the frame the press landed on is holding a stale answer by
    /// the time the release arrives. Use this to test such a pair.
    pub fn mouse_click_with_repaint(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        self.send_mouse(MouseEvent {
            kind: MouseEventKind::Down(MouseButton::Left),
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        })?;
        self.render()?;
        self.send_mouse(MouseEvent {
            kind: MouseEventKind::Up(MouseButton::Left),
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        })?;
        self.drain_async_work();
        self.render()?;
        Ok(())
    }

    /// Simulate a shift+click at specific coordinates (for extending selection)
    pub fn mouse_shift_click(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        self.mouse_click_with(col, row, KeyModifiers::SHIFT)
    }

    /// Simulate an Alt+click at specific coordinates (adds or removes a
    /// cursor at the click)
    pub fn mouse_alt_click(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        self.mouse_click_with(col, row, KeyModifiers::ALT)
    }

    /// Simulate a right-click at specific coordinates
    pub fn mouse_right_click(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        let mouse_down = MouseEvent {
            kind: MouseEventKind::Down(MouseButton::Right),
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_down)?;
        let mouse_up = MouseEvent {
            kind: MouseEventKind::Up(MouseButton::Right),
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_up)?;
        self.render()?;
        Ok(())
    }

    /// Simulate a middle-click at specific coordinates
    pub fn mouse_middle_click(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        self.send_mouse(MouseEvent {
            kind: MouseEventKind::Down(MouseButton::Middle),
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        })?;
        self.send_mouse(MouseEvent {
            kind: MouseEventKind::Up(MouseButton::Middle),
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        })?;
        // Same drain as `mouse_click`: a close can kick off async work.
        self.drain_async_work();
        self.render()?;
        Ok(())
    }

    /// Simulate a mouse move (hover) at specific coordinates
    pub fn mouse_move(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        let mouse_event = MouseEvent {
            kind: MouseEventKind::Moved,
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_event)?;
        self.render()?;
        Ok(())
    }

    /// Simulate a mouse scroll up at specific coordinates
    pub fn mouse_scroll_up(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        let mouse_event = MouseEvent {
            kind: MouseEventKind::ScrollUp,
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_event)?;
        self.render()?;
        Ok(())
    }

    /// Simulate a mouse scroll down at specific coordinates
    pub fn mouse_scroll_down(&mut self, col: u16, row: u16) -> anyhow::Result<()> {
        let mouse_event = MouseEvent {
            kind: MouseEventKind::ScrollDown,
            column: col,
            row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_event)?;
        self.render()?;
        Ok(())
    }

    /// Simulate a mouse drag from one position to another
    pub fn mouse_drag(
        &mut self,
        start_col: u16,
        start_row: u16,
        end_col: u16,
        end_row: u16,
    ) -> anyhow::Result<()> {
        // Send initial press
        let mouse_down = MouseEvent {
            kind: MouseEventKind::Down(MouseButton::Left),
            column: start_col,
            row: start_row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_down)?;

        // Interpolate intermediate positions for smooth dragging
        let steps = ((end_row as i32 - start_row as i32).abs())
            .max((end_col as i32 - start_col as i32).abs())
            .max(1);
        for i in 1..=steps {
            let t = i as f32 / steps as f32;
            let col = start_col as f32 + (end_col as f32 - start_col as f32) * t;
            let row = start_row as f32 + (end_row as f32 - start_row as f32) * t;

            let mouse_drag_event = MouseEvent {
                kind: MouseEventKind::Drag(MouseButton::Left),
                column: col as u16,
                row: row as u16,
                modifiers: KeyModifiers::empty(),
            };
            self.send_mouse(mouse_drag_event)?;
        }

        // Send final release
        let mouse_up = MouseEvent {
            kind: MouseEventKind::Up(MouseButton::Left),
            column: end_col,
            row: end_row,
            modifiers: KeyModifiers::empty(),
        };
        self.send_mouse(mouse_up)?;
        self.render()?;
        Ok(())
    }

    /// Apply an event directly to the active buffer
    pub fn apply_event(&mut self, event: fresh::model::event::Event) -> anyhow::Result<()> {
        self.editor.apply_event_to_active_buffer(&event);
        Ok(())
    }

    /// Deliver a terminal-initiated bracketed paste, exactly as the
    /// event loop does for `crossterm::event::Event::Paste` — the
    /// single-`Event::Paste` path the terminal uses (distinct from the
    /// per-key `type_text` path and from `Ctrl+V`). Routes through the
    /// editor's real `handle_input_event` so floating-panel / dock
    /// paste routing is exercised.
    /// Deliver a raw key event through the editor's real
    /// `handle_input_event`, preserving its [`KeyEventKind`].
    ///
    /// Unlike [`Self::send_key`], which calls `handle_key` directly, this goes
    /// through the same dispatch the event loops use — so it exercises the
    /// press/repeat/release gate that decides whether a key event is a
    /// keystroke at all. Tests that feed terminal bytes through `InputParser`
    /// must use this; `send_key` cannot express a release.
    pub fn send_key_event(&mut self, key_event: crossterm::event::KeyEvent) -> anyhow::Result<()> {
        self.editor
            .handle_input_event(fresh::session_daemon::input_parser::Event::key(key_event))?;
        self.drain_async_work();
        self.render()?;
        Ok(())
    }

    /// Deliver a full [`KeyPress`], so a test can supply the keyboard-layout
    /// character a non-US terminal reports alongside the physical chord.
    pub fn send_key_press(
        &mut self,
        press: fresh::session_daemon::input_parser::KeyPress,
    ) -> anyhow::Result<()> {
        self.editor
            .handle_input_event(fresh::session_daemon::input_parser::Event::Key(press))?;
        self.drain_async_work();
        self.render()?;
        Ok(())
    }

    pub fn send_paste(&mut self, text: &str) -> anyhow::Result<()> {
        self.editor
            .handle_input_event(fresh::session_daemon::input_parser::Event::Paste(
                text.to_string(),
            ))?;
        self.drain_async_work();
        self.render()?;
        Ok(())
    }

    /// Force a render cycle and capture output
    pub fn render(&mut self) -> anyhow::Result<()> {
        let _stall = StallReport::start("EditorTestHarness::render");
        let before = fresh::test_api::frame_counters();
        self.terminal.draw(|frame| {
            self.editor.render(frame);
        })?;
        // As the terminal frontends do: a frame that drew its carets into the
        // cells hides the hardware cursor, which is then parked at the caret.
        if let Some(caret) = self.editor.hidden_caret() {
            self.terminal.set_cursor_position(caret)?;
        }
        // A visible text pane is placed once, formatted once, and has its
        // rows built once per frame — the invariant the retained-mode
        // migration rests on (`split_rendering::instrument`). Asserted on
        // every frame the corpus renders.
        let frame = fresh::test_api::frame_counters().since(before);
        assert_eq!(
            frame.view_data_builds,
            frame.buffer_layouts + frame.composite_builds,
            "a frame built a pane's rows more than once: {frame:?}"
        );
        assert_eq!(
            frame.buffer_layouts, frame.pane_placements,
            "a frame formatted a pane it did not place, or placed one it did not format: {frame:?}"
        );
        // **The provenance gate** (design §3.7.9): the only painter-written
        // cells are inside host leaves. Asserted on every frame the corpus
        // renders, so a painter that is not a leaf's cannot come back.
        let provenance = self.editor.cells_provenance();
        assert!(
            provenance.painter_outside_hosts.is_empty(),
            "a painter wrote cells outside every host leaf: {:?}; the frame's hosts were {:?}",
            &provenance.painter_outside_hosts[..provenance.painter_outside_hosts.len().min(8)],
            provenance.hosts
        );
        Ok(())
    }

    /// Render through the real CrosstermBackend and parse with vt100
    /// This tests the actual ANSI escape sequences, not just the buffer contents
    /// Returns the screen content as parsed by a real terminal emulator
    pub fn render_real(&mut self) -> anyhow::Result<()> {
        // Generate ANSI escape sequences manually

        // First render to TestBackend to get the buffer
        self.render()?;

        // Now manually generate ANSI sequences from the buffer
        // This simulates what CrosstermBackend would do without needing a real terminal
        let buffer = self.terminal.backend().buffer();
        let mut ansi_output = Vec::new();

        // Clear screen and move to home position
        ansi_output.extend_from_slice(b"\x1b[2J\x1b[H");

        // Render each cell
        for y in 0..buffer.area.height {
            // Move to start of line
            ansi_output.extend_from_slice(format!("\x1b[{};1H", y + 1).as_bytes());

            for x in 0..buffer.area.width {
                let idx = buffer.index_of(x, y);
                if let Some(cell) = buffer.content.get(idx) {
                    let symbol = cell.symbol();
                    ansi_output.extend_from_slice(symbol.as_bytes());
                }
            }
        }

        // Feed to vt100 parser
        self.vt100_parser.process(&ansi_output);

        Ok(())
    }

    /// Alternative: Render using ratatui's diff-based rendering to capture incremental updates
    /// This more closely matches what happens in the real application
    pub fn render_real_incremental(&mut self) -> anyhow::Result<()> {
        use ratatui::backend::CrosstermBackend;

        // Create a buffer to capture ANSI output
        let mut capture = CaptureBuffer::new();

        // Use a scope to ensure backend is dropped before we take the buffer
        {
            // Create CrosstermBackend with our capture buffer
            // Note: This may fail if crossterm tries to query terminal state
            let mut backend = CrosstermBackend::new(&mut capture);

            // Manually render cells without using Terminal::draw which does extra setup
            let buffer = self.terminal.backend().buffer();

            // Write clear screen
            use std::io::Write;
            write!(backend, "\x1b[2J\x1b[H")?;

            // Write each cell manually
            for y in 0..buffer.area.height {
                write!(backend, "\x1b[{};1H", y + 1)?;
                for x in 0..buffer.area.width {
                    let idx = buffer.index_of(x, y);
                    if let Some(cell) = buffer.content.get(idx) {
                        write!(backend, "{}", cell.symbol())?;
                    }
                }
            }
            backend.flush()?;
        }

        // Get the captured output and feed to vt100
        let ansi_output = capture.take();
        self.vt100_parser.process(&ansi_output);

        // Also render to TestBackend
        self.render()?;

        Ok(())
    }

    /// Get the screen content as parsed by vt100 (simulating real terminal)
    /// This is what a real terminal would show after processing ANSI sequences
    pub fn vt100_screen_to_string(&self) -> String {
        let screen = self.vt100_parser.screen();
        let mut result = String::new();

        for row in 0..self.term_height {
            for col in 0..self.term_width {
                let cell = screen.cell(row, col);
                if let Some(cell) = cell {
                    result.push_str(cell.contents());
                } else {
                    result.push(' ');
                }
            }
            if row < self.term_height - 1 {
                result.push('\n');
            }
        }

        result
    }

    /// Compare TestBackend output with vt100-parsed output
    /// Returns a list of differences if any, or empty vec if they match
    pub fn compare_test_vs_real(&self) -> Vec<String> {
        let test_screen = self.screen_to_string();
        let vt100_screen = self.vt100_screen_to_string();

        let test_lines: Vec<&str> = test_screen.lines().collect();
        let vt100_lines: Vec<&str> = vt100_screen.lines().collect();

        let mut differences = Vec::new();

        for (row, (test_line, vt100_line)) in test_lines.iter().zip(vt100_lines.iter()).enumerate()
        {
            if test_line != vt100_line {
                differences.push(format!(
                    "Row {}: TestBackend vs VT100 mismatch:\n  Test:  {:?}\n  VT100: {:?}",
                    row, test_line, vt100_line
                ));

                // Character-by-character comparison for debugging
                let test_chars: Vec<char> = test_line.chars().collect();
                let vt100_chars: Vec<char> = vt100_line.chars().collect();
                for (col, (tc, vc)) in test_chars.iter().zip(vt100_chars.iter()).enumerate() {
                    if tc != vc {
                        differences.push(format!("    Col {}: '{}' vs '{}'", col, tc, vc));
                    }
                }
            }
        }

        differences
    }

    /// Assert that TestBackend and vt100 show the same content
    /// This catches bugs in ANSI escape sequence generation
    pub fn assert_test_matches_real(&self) {
        let differences = self.compare_test_vs_real();
        if !differences.is_empty() {
            panic!(
                "TestBackend and VT100 output differ!\n{}\n\nTestBackend:\n{}\n\nVT100:\n{}",
                differences.join("\n"),
                self.screen_to_string(),
                self.vt100_screen_to_string()
            );
        }
    }

    /// Get a specific cell from the vt100-parsed screen
    pub fn vt100_get_cell(&self, col: u16, row: u16) -> Option<String> {
        let screen = self.vt100_parser.screen();
        screen
            .cell(row, col)
            .map(|cell| cell.contents().to_string())
    }

    /// Cursor position the vt100 parser sees, as `(col, row)`. Used
    /// by the scenario framework's `RoundTripGrid` observable
    /// (Phase 8 / TerminalIoScenario).
    pub fn vt100_cursor_position(&self) -> Option<(u16, u16)> {
        let (row, col) = self.vt100_parser.screen().cursor_position();
        eprintln!(
            "[DEBUG vt100_cursor_position] raw=(row={row}, col={col}), bounds=({}x{})",
            self.term_height, self.term_width
        );
        if row >= self.term_height || col >= self.term_width {
            None
        } else {
            Some((col, row))
        }
    }

    /// True if the vt100 backend's current screen state has the
    /// hardware cursor hidden (`\x1b[?25l` was the last cursor-
    /// visibility command). After `render_real()`, this reflects
    /// the production `cursor_obscured_by_overlay` decision: when a
    /// popup is drawn over the cell `Frame::set_cursor_position`
    /// would target, the editor omits the `set_cursor_position`
    /// call and ratatui's `Terminal::draw` ends the frame by
    /// emitting `hide_cursor` instead.
    ///
    /// Use this in semantic scenarios that need to observe
    /// "the cursor was hidden by an overlay" without using the
    /// harness-direct `render_observing_cursor` sentinel trick.
    pub fn vt100_cursor_hidden(&self) -> bool {
        self.vt100_parser.screen().hide_cursor()
    }

    /// Get the current terminal buffer (what would be displayed)
    pub fn buffer(&self) -> &ratatui::buffer::Buffer {
        self.terminal.backend().buffer()
    }

    /// Get the editor's config
    pub fn config(&self) -> &fresh::config::Config {
        self.editor.config()
    }

    /// Get text at specific cell position
    pub fn get_cell(&self, x: u16, y: u16) -> Option<String> {
        let buffer = self.buffer();
        let pos = Self::cell_index(buffer, x, y)?;
        buffer
            .content
            .get(pos)
            .map(|cell| cell.symbol().to_string())
    }

    /// Get the style (color, modifiers) of a specific cell
    pub fn get_cell_style(&self, x: u16, y: u16) -> Option<ratatui::style::Style> {
        let buffer = self.buffer();
        let pos = Self::cell_index(buffer, x, y)?;
        buffer.content.get(pos).map(|cell| cell.style())
    }

    /// The buffer offset of a cell, or `None` when the cell is off screen.
    ///
    /// **`Buffer::index_of` panics off the area**, so the two accessors above
    /// could not answer `None` for a cell outside the screen even though their
    /// signatures promise to: they reached the `content.get(pos)` that would
    /// have said so only for coordinates that were already in range. A test
    /// walking outward from a border it found on screen — "the cells just past
    /// the panel's right edge" — therefore aborted with a ratatui panic
    /// instead of reading the one cell that was actually there
    /// (`code_tour_dock::test_selection_highlight_stays_inside_the_panel`).
    ///
    /// Off-screen is a real answer here, not an error: a cell the terminal
    /// does not have cannot carry a style, and `is_scrollbar_thumb_at` and its
    /// siblings already read that `None` as "no".
    fn cell_index(buffer: &ratatui::buffer::Buffer, x: u16, y: u16) -> Option<usize> {
        let area = buffer.area;
        let inside = x >= area.x
            && y >= area.y
            && x < area.x.saturating_add(area.width)
            && y < area.y.saturating_add(area.height);
        inside.then(|| buffer.index_of(x, y))
    }

    /// Check if a cell at the given position is a scrollbar thumb.
    ///
    /// Since the scrollbar is rendered using background colors (not characters),
    /// this checks if the cell has a background color matching scrollbar thumb colors.
    pub fn is_scrollbar_thumb_at(&self, x: u16, y: u16) -> bool {
        self.get_cell_style(x, y)
            .map(crate::common::scrollbar::is_scrollbar_thumb_style)
            .unwrap_or(false)
    }

    /// Check if a cell at the given position is a scrollbar track.
    ///
    /// Since the scrollbar is rendered using background colors (not characters),
    /// this checks if the cell has a background color matching scrollbar track colors.
    pub fn is_scrollbar_track_at(&self, x: u16, y: u16) -> bool {
        self.get_cell_style(x, y)
            .map(crate::common::scrollbar::is_scrollbar_track_style)
            .unwrap_or(false)
    }

    /// Check if any scrollbar (thumb or track) is visible at the given column.
    ///
    /// Scans the content area rows at the specified column for scrollbar cells.
    pub fn has_scrollbar_at_column(&self, col: u16) -> bool {
        let (first_row, last_row) = self.content_area_rows();
        for row in first_row..=last_row {
            if self.is_scrollbar_thumb_at(col, row as u16)
                || self.is_scrollbar_track_at(col, row as u16)
            {
                return true;
            }
        }
        false
    }

    /// Get the text content of a specific screen row
    pub fn get_row_text(&self, y: u16) -> String {
        let buffer = self.buffer();
        let width = buffer.area.width;
        let mut row_text = String::new();

        for x in 0..width {
            let pos = buffer.index_of(x, y);
            if let Some(cell) = buffer.content.get(pos) {
                row_text.push_str(cell.symbol());
            }
        }

        row_text
    }

    /// Get entire screen as string (for debugging)
    pub fn screen_to_string(&self) -> String {
        let buffer = self.buffer();
        let (width, height) = (buffer.area.width, buffer.area.height);
        let mut result = String::new();

        for y in 0..height {
            for x in 0..width {
                let pos = buffer.index_of(x, y);
                if let Some(cell) = buffer.content.get(pos) {
                    result.push_str(cell.symbol());
                }
            }
            if y < height - 1 {
                result.push('\n');
            }
        }

        result
    }

    /// Read a screen row as clean text, stripping OSC 8 hyperlink sequences.
    ///
    /// This reads cells directly from the ratatui buffer and strips any
    /// OSC 8 escape sequences, producing clean text suitable for assertions.
    /// Unlike `screen_to_string()`, this handles the 2-char chunking used
    /// for OSC 8 rendering without garbling the output.
    pub fn screen_row_text(&self, row: u16) -> String {
        let buffer = self.buffer();
        let width = buffer.area.width;
        let mut s = String::new();
        let mut col = 0u16;
        while col < width {
            let pos = buffer.index_of(col, row);
            if let Some(cell) = buffer.content.get(pos) {
                let sym = cell.symbol();
                let stripped = strip_osc8(sym);
                if stripped.chars().count() > 1 {
                    // This is a multi-char OSC 8 chunk — it contains chars
                    // from this cell and the next cell(s). Push the stripped
                    // content and skip the extra cells.
                    let char_count = stripped.chars().count();
                    s.push_str(&stripped);
                    col += char_count as u16;
                } else {
                    s.push_str(&stripped);
                    col += 1;
                }
            } else {
                col += 1;
            }
        }
        s.trim_end().to_string()
    }

    /// Verify text appears on screen
    pub fn assert_screen_contains(&self, text: &str) {
        let screen = self.screen_to_string();
        assert!(
            screen.contains(text),
            "Expected screen to contain '{text}'\nScreen content:\n{screen}"
        );
    }

    /// Verify text does not appear on screen
    pub fn assert_screen_not_contains(&self, text: &str) {
        let screen = self.screen_to_string();
        assert!(
            !screen.contains(text),
            "Expected screen to not contain '{text}'\nScreen content:\n{screen}"
        );
    }

    /// Find the position of text on screen, returning (col, row) of the first match.
    /// Returns None if text is not found.
    pub fn find_text_on_screen(&self, text: &str) -> Option<(u16, u16)> {
        let buffer = self.buffer();
        let (width, height) = (buffer.area.width, buffer.area.height);

        for y in 0..height {
            let symbols = (0..width).map(|x| {
                buffer
                    .content
                    .get(buffer.index_of(x, y))
                    .map(|cell| cell.symbol())
                    .unwrap_or("")
            });
            if let Some(col) = find_text_in_row(symbols, text) {
                return Some((col, y));
            }
        }
        None
    }

    /// Assert that no plugin errors have occurred
    /// This checks the accumulated error messages from plugin execution
    /// Call this at key points in tests to catch plugin errors early
    pub fn assert_no_plugin_errors(&self) {
        let errors = self.editor.get_plugin_errors();
        if !errors.is_empty() {
            let screen = self.screen_to_string();
            panic!(
                "Plugin error(s) occurred:\n{}\n\nScreen content:\n{}",
                errors.join("\n"),
                screen
            );
        }
    }

    /// Get any accumulated plugin errors
    pub fn get_plugin_errors(&self) -> &[String] {
        self.editor.get_plugin_errors()
    }

    /// Get the buffer content (not screen, actual buffer text)
    /// Returns None for large files with unloaded regions (lazy loading)
    pub fn get_buffer_content(&self) -> Option<String> {
        self.editor.active_state().buffer.to_string()
    }

    /// Verify buffer content matches expected
    /// Panics if buffer has unloaded regions (large file mode)
    pub fn assert_buffer_content(&self, expected: &str) {
        let actual = self
            .get_buffer_content()
            .expect("Cannot assert buffer content: buffer has unloaded regions (large file mode)");

        // Also verify shadow string matches to catch discrepancies (only if validation is enabled)
        if self.enable_shadow_validation {
            assert_eq!(
                self.shadow_string, expected,
                "Shadow string mismatch (bug in test harness shadow tracking)\nExpected: {expected:?}\nShadow: {:?}",
                self.shadow_string
            );
        }

        assert_eq!(
            actual, expected,
            "Buffer content mismatch\nExpected: {expected:?}\nActual: {actual:?}",
        );
    }

    /// Record that a person trusted the folder at `root`, as the trust
    /// dialog's "Trust" does. A window opened on `root` (or on a worktree
    /// of it) after this call starts Trusted, so programs that need trust,
    /// such as git, run there without the editor asking. Call it before
    /// the window is created: a window reads the record when it opens.
    pub fn trust_folder(&self, root: &Path) {
        // Keyed as the editor keys a window's root: resolved through links
        // (macOS's `/var` → `/private/var`), also for a folder not made yet.
        let root = fresh::model::filesystem::canonical_path(root).unwrap_or_else(|_| {
            match (root.parent(), root.file_name()) {
                (Some(parent), Some(name)) => fresh::model::filesystem::canonical_path(parent)
                    .map(|p| p.join(name))
                    .unwrap_or_else(|_| root.to_path_buf()),
                _ => root.to_path_buf(),
            }
        });
        fresh::services::workspace_trust::store_for_workspace(
            self.editor.dir_context(),
            &StdFileSystem,
            &root,
        )
        .record(fresh::services::workspace_trust::TrustLevel::Trusted)
        .expect("record folder trust");
    }

    /// Access the editor directly (for advanced testing)
    pub fn editor(&self) -> &Editor {
        &self.editor
    }

    /// Access the editor mutably (for advanced testing)
    pub fn editor_mut(&mut self) -> &mut Editor {
        &mut self.editor
    }

    /// Access the editor through the semantic test API.
    ///
    /// This is the entry point used by theorem-style tests under
    /// `tests/semantic/`. Those tests deliberately do not use
    /// `editor_mut()` or any other internal accessor — see
    /// `docs/internal/e2e-test-migration-design.md` §2.1.
    pub fn api_mut(&mut self) -> &mut dyn fresh::test_api::EditorTestApi {
        &mut *self.editor
    }

    /// Check if editor wants to quit
    pub fn should_quit(&self) -> bool {
        self.editor.should_quit()
    }

    // =========================================================================
    // Session lifecycle helpers — mirrors the real startup/shutdown flows
    // in main.rs so tests exercise the actual production code paths.
    // =========================================================================

    /// The workspace server the editor is a client of.
    pub fn workspace_server(
        &self,
    ) -> &Arc<fresh::workspace_server::host::orchestrator::Orchestrator> {
        &self.workspace_server
    }

    /// Perform a clean shutdown as the program does at exit: the editor
    /// saves through [`Editor::persist_on_exit`] (the call the
    /// `run_event_loop_common` quit path makes, so the harness cannot drift
    /// from production), then the workspace server writes its registry and
    /// stops what its workspaces started.
    pub fn shutdown(&mut self, workspace_enabled: bool) -> anyhow::Result<()> {
        let saved = {
            let _stall = StallReport::start("EditorTestHarness::shutdown: persisting on exit");
            self.editor.persist_on_exit(workspace_enabled)
        };
        let _stall =
            StallReport::start("EditorTestHarness::shutdown: stopping the workspace server");
        self.workspace_server.shutdown();
        saved
    }

    /// Perform startup, mirroring `handle_first_run_setup` in main.rs.
    ///
    /// Restores the workspace (if enabled), queues CLI file opens, processes
    /// them, schedules hot-exit recovery, and runs crash recovery — all in the
    /// same order as production.  Returns whether workspace restore succeeded.
    pub fn startup(
        &mut self,
        workspace_enabled: bool,
        cli_files: &[std::path::PathBuf],
    ) -> anyhow::Result<bool> {
        self.startup_with_force_restore(workspace_enabled, false, cli_files)
    }

    /// Variant of [`Self::startup`] that can force workspace restore even
    /// when `editor.restore_previous_session` is disabled — mirrors the
    /// `--restore` CLI flag in `main.rs`.
    pub fn startup_with_force_restore(
        &mut self,
        workspace_enabled: bool,
        force_restore: bool,
        cli_files: &[std::path::PathBuf],
    ) -> anyhow::Result<bool> {
        let _stall = StallReport::start("EditorTestHarness::startup");
        let restore_full_session = workspace_enabled
            && (force_restore || self.editor.config().editor.restore_previous_session);
        let mut restored = false;
        if restore_full_session {
            restored = self.editor.try_restore_workspace().unwrap_or(false);
        } else {
            // Session restore opted out, but hot-exit content (unsaved
            // modified files + unnamed buffers with content) is still
            // restored — matches production behaviour in `main.rs`.
            let _ = self.editor.try_restore_hot_exit_buffers();
        }

        let has_cli_files = !cli_files.is_empty();
        for path in cli_files {
            self.editor
                .queue_file_open(path.clone(), None, None, None, None, None, None);
        }

        if has_cli_files {
            self.editor.schedule_hot_exit_recovery();
        }

        // Process pending file opens (in production this happens on first
        // iteration of the event loop).
        self.editor.process_pending_file_opens();

        self.editor.start_recovery_session()?;

        self.render()?;
        Ok(restored)
    }

    /// Update shadow string to mirror key operations, and whether a run of
    /// typing goes on past the key: a typed character continues it, a cursor
    /// key or any edit ends it, and a key the editor logs nothing for (a
    /// delete at the end, a line that cannot move) leaves it as it was.
    fn update_shadow_for_key(&mut self, code: KeyCode, modifiers: KeyModifiers) {
        let typed = matches!(code, KeyCode::Char(_))
            && !modifiers.intersects(KeyModifiers::CONTROL | KeyModifiers::ALT);
        let run = self.shadow_typing_end;
        let before = (
            self.shadow_undo_stack.len(),
            self.shadow_cursor,
            self.shadow_string.len(),
        );
        self.update_shadow_text_for_key(code, modifiers);
        if !typed {
            let navigation = matches!(
                code,
                KeyCode::Left
                    | KeyCode::Right
                    | KeyCode::Up
                    | KeyCode::Down
                    | KeyCode::Home
                    | KeyCode::End
                    | KeyCode::PageUp
                    | KeyCode::PageDown
            ) && !modifiers.contains(KeyModifiers::ALT);
            let changed = before
                != (
                    self.shadow_undo_stack.len(),
                    self.shadow_cursor,
                    self.shadow_string.len(),
                );
            // An undo or redo with nothing to take back is as quiet.
            let quiet = !navigation && !changed;
            self.shadow_typing_end = if quiet { run } else { None };
        }
    }

    /// Update shadow string to mirror key operations
    /// This helps catch discrepancies between piece tree and simple string operations
    fn update_shadow_text_for_key(&mut self, code: KeyCode, modifiers: KeyModifiers) {
        // Handle Ctrl combinations: undo, redo, and special navigation
        if modifiers.contains(KeyModifiers::CONTROL) {
            match code {
                KeyCode::Char('z') => {
                    // Undo: restore content, set undo_cursor, push current to redo stack
                    if let Some((content, undo_cursor, redo_cursor)) = self.shadow_undo_stack.pop()
                    {
                        self.shadow_redo_stack.push((
                            self.shadow_string.clone(),
                            redo_cursor,
                            undo_cursor,
                        ));
                        self.shadow_string = content;
                        self.shadow_cursor = undo_cursor;
                    }
                    return;
                }
                KeyCode::Char('y') => {
                    // Redo: restore content, set redo_cursor, push current to undo stack
                    if let Some((content, redo_cursor, undo_cursor)) = self.shadow_redo_stack.pop()
                    {
                        self.shadow_undo_stack.push((
                            self.shadow_string.clone(),
                            undo_cursor,
                            redo_cursor,
                        ));
                        self.shadow_string = content;
                        self.shadow_cursor = redo_cursor;
                    }
                    return;
                }
                KeyCode::Home => {
                    self.shadow_cursor = 0;
                    return;
                }
                KeyCode::End => {
                    self.shadow_cursor = self.shadow_string.len();
                    return;
                }
                _ => {
                    // Ignore other Ctrl combinations
                    return;
                }
            }
        }

        if modifiers.contains(KeyModifiers::ALT) {
            match code {
                KeyCode::Up => {
                    let len = self.shadow_string.len();
                    if len == 0 {
                        return;
                    }
                    let line_start = self.shadow_string[..self.shadow_cursor]
                        .rfind('\n')
                        .map(|pos| pos + 1)
                        .unwrap_or(0);
                    if line_start == 0 || line_start >= len {
                        return;
                    }
                    let line_end = self.shadow_string[self.shadow_cursor..]
                        .find('\n')
                        .map(|pos| self.shadow_cursor + pos)
                        .unwrap_or(len);
                    let prev_line_end = line_start.saturating_sub(1);
                    let prev_line_start = self.shadow_string[..prev_line_end]
                        .rfind('\n')
                        .map(|pos| pos + 1)
                        .unwrap_or(0);
                    let line_has_newline = line_end < len;
                    let line_end_with_sep = if line_has_newline {
                        line_end + 1
                    } else {
                        line_end
                    };

                    let before_prev = &self.shadow_string[..prev_line_start];
                    let prev_line = &self.shadow_string[prev_line_start..prev_line_end];
                    let cur_line = &self.shadow_string[line_start..line_end];
                    let after_cur = &self.shadow_string[line_end_with_sep..];

                    let mut new_string = String::with_capacity(self.shadow_string.len());
                    new_string.push_str(before_prev);
                    new_string.push_str(cur_line);
                    new_string.push('\n');
                    new_string.push_str(prev_line);
                    if line_has_newline {
                        new_string.push('\n');
                    }
                    new_string.push_str(after_cur);

                    let column = self.shadow_cursor.saturating_sub(line_start);
                    let redo_cursor = prev_line_start + column.min(cur_line.len());
                    // Real editor skips when new_text == old_text (no event recorded)
                    if new_string != self.shadow_string {
                        let undo_cursor = self.shadow_cursor;
                        self.shadow_undo_stack.push((
                            self.shadow_string.clone(),
                            undo_cursor,
                            redo_cursor,
                        ));
                        self.shadow_redo_stack.clear();
                    }
                    self.shadow_cursor = redo_cursor;
                    self.shadow_string = new_string;
                    return;
                }
                KeyCode::Down => {
                    let len = self.shadow_string.len();
                    if len == 0 {
                        return;
                    }
                    let line_start = self.shadow_string[..self.shadow_cursor]
                        .rfind('\n')
                        .map(|pos| pos + 1)
                        .unwrap_or(0);
                    let line_end = self.shadow_string[self.shadow_cursor..]
                        .find('\n')
                        .map(|pos| self.shadow_cursor + pos)
                        .unwrap_or(len);
                    if line_end == len {
                        return;
                    }
                    let next_line_start = line_end + 1;
                    // Trailing empty line after final '\n' — real editor treats as no-op
                    if next_line_start >= len {
                        return;
                    }
                    let next_line_end = self.shadow_string[next_line_start..]
                        .find('\n')
                        .map(|pos| next_line_start + pos)
                        .unwrap_or(len);
                    let next_has_newline = next_line_end < len;
                    let next_end_with_sep = if next_has_newline {
                        next_line_end + 1
                    } else {
                        next_line_end
                    };

                    let before_line = &self.shadow_string[..line_start];
                    let cur_line = &self.shadow_string[line_start..line_end];
                    let next_line = &self.shadow_string[next_line_start..next_line_end];
                    let after_next = &self.shadow_string[next_end_with_sep..];

                    let mut new_string = String::with_capacity(self.shadow_string.len());
                    new_string.push_str(before_line);
                    new_string.push_str(next_line);
                    new_string.push('\n');
                    new_string.push_str(cur_line);
                    if next_has_newline {
                        new_string.push('\n');
                    }
                    new_string.push_str(after_next);

                    let column = self.shadow_cursor.saturating_sub(line_start);
                    let new_line_start = line_start + next_line.len() + 1;
                    let redo_cursor = new_line_start + column.min(cur_line.len());
                    // Real editor skips when new_text == old_text (no event recorded)
                    if new_string != self.shadow_string {
                        let undo_cursor = self.shadow_cursor;
                        self.shadow_undo_stack.push((
                            self.shadow_string.clone(),
                            undo_cursor,
                            redo_cursor,
                        ));
                        self.shadow_redo_stack.clear();
                    }
                    self.shadow_cursor = redo_cursor;
                    self.shadow_string = new_string;
                    return;
                }
                _ => {
                    return;
                }
            }
        }

        match code {
            KeyCode::Char(ch) => {
                // Insert: undo_cursor = pre-action, redo_cursor = post-action
                let undo_cursor = self.shadow_cursor;
                let redo_cursor = self.shadow_cursor + ch.len_utf8();
                // Typed straight after the run of typing, and not the space
                // after a word: the same undo step, which now ends here.
                let ends_word = ch.is_whitespace()
                    && self.shadow_string[..self.shadow_cursor]
                        .chars()
                        .next_back()
                        .is_some_and(|c| !c.is_whitespace());
                let joins = self.shadow_typing_end == Some(self.shadow_cursor) && !ends_word;
                match self.shadow_undo_stack.last_mut() {
                    Some(step) if joins => step.2 = redo_cursor,
                    _ => self.shadow_undo_stack.push((
                        self.shadow_string.clone(),
                        undo_cursor,
                        redo_cursor,
                    )),
                }
                self.shadow_redo_stack.clear();
                self.shadow_string.insert(self.shadow_cursor, ch);
                self.shadow_cursor = redo_cursor;
                self.shadow_typing_end = Some(redo_cursor);
            }
            KeyCode::Backspace if self.shadow_cursor > 0 => {
                // Smart backspace dedent: if cursor is preceded only by whitespace
                // on the current line, remove up to tab_size spaces at once.
                let line_start = self.shadow_string[..self.shadow_cursor]
                    .rfind('\n')
                    .map(|pos| pos + 1)
                    .unwrap_or(0);
                let prefix = &self.shadow_string[line_start..self.shadow_cursor];
                let all_whitespace =
                    !prefix.is_empty() && prefix.bytes().all(|b| b == b' ' || b == b'\t');

                let chars_to_remove = if all_whitespace {
                    let last_byte = prefix.as_bytes()[prefix.len() - 1];
                    if last_byte == b'\t' {
                        1
                    } else {
                        let trailing_spaces =
                            prefix.bytes().rev().take_while(|&b| b == b' ').count();
                        let tab_size = 4; // default tab_size
                        trailing_spaces.min(tab_size)
                    }
                } else {
                    1
                };

                let undo_cursor = self.shadow_cursor;
                let redo_cursor = self.shadow_cursor - chars_to_remove;
                self.shadow_undo_stack
                    .push((self.shadow_string.clone(), undo_cursor, redo_cursor));
                self.shadow_redo_stack.clear();
                // Remove chars_to_remove characters before cursor
                self.shadow_string.drain(redo_cursor..self.shadow_cursor);
                self.shadow_cursor = redo_cursor;
            }
            KeyCode::Delete if self.shadow_cursor < self.shadow_string.len() => {
                // Forward delete: undo inserts text back, which shifts cursor right
                // undo_cursor = P + 1 (adjust_for_edit shifts cursor on undo-insert)
                // redo_cursor = P (cursor stays on forward delete)
                let undo_cursor = self.shadow_cursor + 1;
                let redo_cursor = self.shadow_cursor;
                self.shadow_undo_stack
                    .push((self.shadow_string.clone(), undo_cursor, redo_cursor));
                self.shadow_redo_stack.clear();
                self.shadow_string.remove(self.shadow_cursor);
            }
            KeyCode::Enter => {
                // Enter (insert newline): undo_cursor = pre-action, redo_cursor = post-action
                let undo_cursor = self.shadow_cursor;
                let redo_cursor = self.shadow_cursor + 1;
                self.shadow_undo_stack
                    .push((self.shadow_string.clone(), undo_cursor, redo_cursor));
                self.shadow_redo_stack.clear();
                self.shadow_string.insert(self.shadow_cursor, '\n');
                self.shadow_cursor = redo_cursor;
            }
            KeyCode::Left if self.shadow_cursor > 0 => {
                self.shadow_cursor -= 1;
            }
            KeyCode::Right if self.shadow_cursor < self.shadow_string.len() => {
                self.shadow_cursor += 1;
            }
            KeyCode::Home => {
                // Smart home: toggle between first non-whitespace and line start
                let line_start = self.shadow_string[..self.shadow_cursor]
                    .rfind('\n')
                    .map(|pos| pos + 1)
                    .unwrap_or(0);
                let line_end = self.shadow_string[line_start..]
                    .find('\n')
                    .map(|pos| line_start + pos)
                    .unwrap_or(self.shadow_string.len());
                let first_non_ws = self.shadow_string[line_start..line_end]
                    .find(|c: char| c != ' ' && c != '\t')
                    .map(|offset| line_start + offset)
                    .unwrap_or(line_start);
                if self.shadow_cursor == first_non_ws {
                    self.shadow_cursor = line_start;
                } else {
                    self.shadow_cursor = first_non_ws;
                }
            }
            KeyCode::End => {
                // Find end of current line
                let line_end = self.shadow_string[self.shadow_cursor..]
                    .find('\n')
                    .map(|pos| self.shadow_cursor + pos)
                    .unwrap_or(self.shadow_string.len());
                self.shadow_cursor = line_end;
            }
            KeyCode::Up => {
                // Move to previous line, same column position
                let current_line_start = self.shadow_string[..self.shadow_cursor]
                    .rfind('\n')
                    .map(|pos| pos + 1)
                    .unwrap_or(0);
                let column = self.shadow_cursor - current_line_start;

                if current_line_start > 0 {
                    // Find start of previous line
                    let prev_line_end = current_line_start - 1; // The '\n' before current line
                    let prev_line_start = self.shadow_string[..prev_line_end]
                        .rfind('\n')
                        .map(|pos| pos + 1)
                        .unwrap_or(0);
                    let prev_line_len = prev_line_end - prev_line_start;

                    // Move to same column or end of previous line
                    self.shadow_cursor = prev_line_start + column.min(prev_line_len);
                }
            }
            KeyCode::Down => {
                // Move to next line, same column position
                let current_line_start = self.shadow_string[..self.shadow_cursor]
                    .rfind('\n')
                    .map(|pos| pos + 1)
                    .unwrap_or(0);
                let column = self.shadow_cursor - current_line_start;

                // Find next line start
                if let Some(next_line_start_offset) =
                    self.shadow_string[self.shadow_cursor..].find('\n')
                {
                    let next_line_start = self.shadow_cursor + next_line_start_offset + 1;
                    if next_line_start < self.shadow_string.len() {
                        // Find next line end
                        let next_line_end = self.shadow_string[next_line_start..]
                            .find('\n')
                            .map(|pos| next_line_start + pos)
                            .unwrap_or(self.shadow_string.len());
                        let next_line_len = next_line_end - next_line_start;

                        // Move to same column or end of next line
                        self.shadow_cursor = next_line_start + column.min(next_line_len);
                    }
                }
            }
            _ => {
                // Other keys don't modify shadow (e.g., PageUp, PageDown)
            }
        }
    }

    /// Get the primary cursor position
    pub fn cursor_position(&self) -> usize {
        self.editor.active_cursors().primary().position
    }

    /// Get the buffer length in bytes
    pub fn buffer_len(&self) -> usize {
        self.editor.active_state().buffer.len()
    }

    /// Check if the current buffer has a highlighter set up
    pub fn has_highlighter(&self) -> bool {
        !matches!(
            self.editor.active_state().highlighter,
            HighlightEngine::None
        )
    }

    /// Get highlight performance stats (TextMate engine only).
    pub fn highlight_stats(&self) -> Option<&HighlightStats> {
        self.editor.active_state().highlighter.highlight_stats()
    }

    /// Reset highlight performance counters.
    pub fn reset_highlight_stats(&mut self) {
        self.editor
            .active_state_mut()
            .highlighter
            .reset_highlight_stats();
    }

    /// Get the shadow string (for property testing)
    pub fn get_shadow_string(&self) -> &str {
        &self.shadow_string
    }

    /// Get the shadow cursor position (for property testing)
    pub fn get_shadow_cursor(&self) -> usize {
        self.shadow_cursor
    }

    /// Get the number of cursors
    pub fn cursor_count(&self) -> usize {
        self.editor.active_cursors().count()
    }

    /// Count the number of search highlight overlays in the current buffer
    pub fn count_search_highlights(&self) -> usize {
        self.editor
            .active_state()
            .overlays
            .all()
            .iter()
            .filter(|o| {
                o.namespace
                    .as_ref()
                    .map(|ns| ns.as_str().starts_with("search"))
                    .unwrap_or(false)
            })
            .count()
    }

    /// Get the screen cursor position (x, y) from the terminal
    pub fn screen_cursor_position(&mut self) -> (u16, u16) {
        let pos = self.terminal.get_cursor_position().unwrap_or_default();
        (pos.x, pos.y)
    }

    /// Render and report whether the hardware cursor was shown, and where.
    ///
    /// Returns `Some((x, y))` if ratatui's `Terminal::draw` ended the frame
    /// by calling `show_cursor` + `set_cursor_position` — i.e. the editor
    /// populated `Frame::cursor_position`. Returns `None` if `hide_cursor`
    /// was called — i.e. `Frame::cursor_position` was `None`.
    ///
    /// Detection uses a sentinel: before `draw`, we move the backend's
    /// cursor to `(0, 0)`. `Terminal::draw` only updates the backend
    /// position when the frame asked for the cursor to be shown, so if the
    /// position stays at the sentinel afterward, the frame hid it. The
    /// editor never places its hardware cursor at `(0, 0)` (row 0 is the
    /// menu bar), so the sentinel is unambiguous.
    pub fn render_observing_cursor(&mut self) -> anyhow::Result<Option<(u16, u16)>> {
        self.terminal
            .set_cursor_position(ratatui::layout::Position::new(0, 0))?;
        self.render()?;
        self.observed_cursor()
    }

    /// [`Self::send_key`], and where the frame it renders drew the caret, as
    /// [`Self::render_observing_cursor`] reads it: the same signal, from the
    /// key's own frame, without a second render of the same state. A walk
    /// over every byte of a document pays one frame per step, not two.
    pub fn send_key_observing_cursor(
        &mut self,
        code: KeyCode,
        modifiers: KeyModifiers,
    ) -> anyhow::Result<Option<(u16, u16)>> {
        self.terminal
            .set_cursor_position(ratatui::layout::Position::new(0, 0))?;
        self.send_key(code, modifiers)?;
        self.observed_cursor()
    }

    /// Where the last frame drew the caret (see
    /// [`Self::render_observing_cursor`]), the sentinel set before it.
    fn observed_cursor(&mut self) -> anyhow::Result<Option<(u16, u16)>> {
        if self.editor.hidden_caret().is_some() {
            // Parked at the caret by `render`, but hidden.
            return Ok(None);
        }
        let pos = self.terminal.get_cursor_position().unwrap_or_default();
        if pos.x == 0 && pos.y == 0 {
            Ok(None)
        } else {
            Ok(Some((pos.x, pos.y)))
        }
    }

    /// Find all visible cursors on screen
    /// Returns a vec of (x, y, character_at_cursor, is_primary)
    /// Primary cursor is detected at hardware cursor position, when the frame
    /// shows one. With several cursors the editor paints every cursor itself
    /// and hides the hardware cursor, so then none is reported as primary.
    /// Editor-painted cursors are detected by REVERSED style modifier or
    /// inactive cursor background
    pub fn find_all_cursors(&mut self) -> Vec<(u16, u16, String, bool)> {
        use ratatui::style::Modifier;
        let mut cursors = Vec::new();

        // Get hardware cursor position (primary cursor), if the frame shows
        // one. `u16::MAX` never matches a cell below.
        let (hw_x, hw_y) = self
            .render_observing_cursor()
            .ok()
            .flatten()
            .unwrap_or((u16::MAX, u16::MAX));

        // Get the buffer to read cell content
        let theme_inactive_cursor = self.editor.theme().inactive_cursor;
        let buffer = self.terminal.backend().buffer();
        let content_start = layout::CONTENT_START_ROW as u16;
        let content_end = buffer
            .area
            .height
            .saturating_sub(layout::BOTTOM_RESERVED_ROWS as u16);

        // Scrollbar is in the rightmost column - exclude from cursor detection
        let scrollbar_col = buffer.area.width.saturating_sub(1);

        // Add primary cursor at hardware position
        if hw_y >= content_start && hw_y < content_end {
            if let Some(cell) = buffer.content.get(buffer.index_of(hw_x, hw_y)) {
                cursors.push((hw_x, hw_y, cell.symbol().to_string(), true));
            }
        }

        // Inactive cursor bg is taken from the active theme; any cell matching
        // that bg in the content area is treated as a secondary cursor.
        let inactive_cursor_bg = theme_inactive_cursor;

        for y in content_start..content_end {
            for x in 0..buffer.area.width {
                // Skip if this is the hardware cursor position
                if x == hw_x && y == hw_y {
                    continue;
                }

                // Skip scrollbar column - scrollbar uses background colors that overlap
                // with inactive cursor colors (DarkGray, Rgb(180,180,180))
                if x == scrollbar_col {
                    continue;
                }

                let pos = buffer.index_of(x, y);
                if let Some(cell) = buffer.content.get(pos) {
                    let is_reversed = cell.modifier.contains(Modifier::REVERSED);
                    let has_inactive_cursor_bg = cell.bg == inactive_cursor_bg;
                    if is_reversed || has_inactive_cursor_bg {
                        cursors.push((x, y, cell.symbol().to_string(), false));
                    }
                }
            }
        }

        cursors
    }

    /// Get the top line number currently visible in the viewport
    pub fn top_line_number(&mut self) -> usize {
        let top_byte = self.editor.active_window().active_viewport().top_byte();
        self.editor
            .active_state_mut()
            .buffer
            .get_line_number(top_byte)
    }

    /// Get the top byte position of the viewport
    pub fn top_byte(&self) -> usize {
        self.editor.active_window().active_viewport().top_byte()
    }

    /// Get the top view line offset (number of view lines to skip)
    pub fn top_view_line_offset(&self) -> usize {
        self.editor
            .active_window()
            .active_viewport()
            .top_view_line_offset()
    }

    /// The viewport's horizontal scroll offset, in columns.
    pub fn left_column(&self) -> usize {
        self.editor.active_window().active_viewport().left_column
    }

    /// Get the viewport height (number of content lines that can be displayed)
    pub fn viewport_height(&self) -> usize {
        self.editor.active_window().active_viewport().height as usize
    }

    /// Get the content area row range on screen (start_row, end_row inclusive)
    /// This accounts for menu bar, tab bar, status bar, and prompt line
    pub fn content_area_rows(&self) -> (usize, usize) {
        let terminal_height = self.terminal.size().unwrap().height as usize;
        let content_first_row = layout::CONTENT_START_ROW;
        let content_last_row = layout::content_end_row(terminal_height).saturating_sub(1);
        (content_first_row, content_last_row)
    }

    /// Get the terminal height
    pub fn terminal_height(&self) -> usize {
        self.terminal.size().unwrap().height as usize
    }

    /// Get a specific row from the screen as a string
    pub fn get_screen_row(&self, row: usize) -> String {
        let screen = self.screen_to_string();
        screen
            .lines()
            .nth(row)
            .map(|s| s.to_string())
            .unwrap_or_default()
    }

    /// Get the menu bar row content
    pub fn get_menu_bar(&self) -> String {
        self.get_screen_row(layout::MENU_BAR_ROW)
    }

    /// Get the tab bar row content
    pub fn get_tab_bar(&self) -> String {
        self.get_screen_row(layout::TAB_BAR_ROW)
    }

    /// Get the status bar row content
    pub fn get_status_bar(&self) -> String {
        self.get_screen_row(layout::status_bar_row(self.terminal_height()))
    }

    /// Get the prompt line content
    pub fn get_prompt_line(&self) -> String {
        self.get_screen_row(layout::prompt_line_row(self.terminal_height()))
    }

    /// Get the primary cursor's selection range, if any
    pub fn get_selection_range(&self) -> Option<std::ops::Range<usize>> {
        self.editor.active_cursors().primary().selection_range()
    }

    /// Check if there's an active selection
    pub fn has_selection(&self) -> bool {
        !self.editor.active_cursors().primary().collapsed()
    }

    /// Get the selected text (if any)
    pub fn get_selected_text(&mut self) -> String {
        if let Some(range) = self.get_selection_range() {
            self.editor
                .active_state_mut()
                .get_text_range(range.start, range.end)
        } else {
            String::new()
        }
    }

    /// Assert that no selection exists
    pub fn assert_no_selection(&self) {
        assert!(!self.has_selection(), "Expected no selection but found one");
    }

    /// Resize the terminal to new dimensions
    /// This simulates terminal resize events and updates both the virtual terminal
    /// backend and the editor's viewport
    pub fn resize(&mut self, width: u16, height: u16) -> anyhow::Result<()> {
        // Resize the virtual terminal backend
        self.terminal.backend_mut().resize(width, height);
        // Resize the editor's viewports
        self.editor.resize(width, height);
        // Re-render to reflect the new size
        self.render()?;
        Ok(())
    }

    /// Process pending async messages (including file polling) and render
    /// Useful for testing async features like git grep, file explorer, auto-revert, etc.
    pub fn process_async_and_render(&mut self) -> anyhow::Result<()> {
        let _ = self.editor.process_async_messages();
        // Check debounced completion trigger timer (quick suggestions)
        self.editor.check_completion_trigger_timer();
        self.render()?;
        Ok(())
    }

    /// Run a full editor tick (the same work the real event loop performs
    /// between frames) followed by a render.  This includes async message
    /// processing, search-scan progress, search-overlay refresh, and all
    /// other periodic checks that `editor_tick()` handles.
    pub fn tick_and_render(&mut self) -> anyhow::Result<()> {
        {
            let _stall = StallReport::start("EditorTestHarness: an editor tick");
            let _ = fresh::app::editor_tick(&mut self.editor, || Ok(()));
        }
        self.render()?;
        Ok(())
    }
    /// Wait for async operations until the condition is met.
    /// Runs a full editor tick each iteration — the same work the real event
    /// loop performs between frames — so that hover timers, debounced requests,
    /// diagnostic pulls, and all other periodic checks fire naturally.
    ///
    /// Note: Uses a short real wall-clock sleep between iterations to allow
    /// async I/O operations (running on tokio runtime) time to complete.
    ///
    /// The condition is one that *must* arrive, so the wait is generous — but
    /// it is not unbounded, because "must arrive" is exactly the assumption
    /// that breaks. Past [`WAIT_DEADLINE`] it gives up out loud, the way
    /// [`EditorTestHarness::wait_for_async_quiescence`] does: a caller that
    /// waited for something that never came should see a named failure with
    /// the screen it was waiting on, in the test that did the waiting.
    /// Without the bound the test simply hung until nextest killed the run
    /// three slow-timeout periods later (180s), which reads as a broken build
    /// rather than as this one test's unmet condition.
    pub fn wait_until<F>(&mut self, mut condition: F) -> anyhow::Result<()>
    where
        F: FnMut(&Self) -> bool,
    {
        const WAIT_SLEEP: std::time::Duration = std::time::Duration::from_millis(50);
        // Dump the screen periodically so CI logs show what the test sees while stuck
        const SCREEN_DUMP_INTERVAL: std::time::Duration = std::time::Duration::from_secs(10);
        // Twice `.config/nextest.toml`'s 60s slow-timeout period, and well
        // inside the 180s at which it terminates the test: long enough that no
        // healthy wait reaches it, early enough to fail as a test rather than
        // as a killed run.
        const WAIT_DEADLINE: std::time::Duration = std::time::Duration::from_secs(120);

        tracing::info!("waiting...");
        let start = std::time::Instant::now();
        let mut last_dump = start;
        loop {
            self.tick_and_render()?;
            if condition(self) {
                return Ok(());
            }
            let now = std::time::Instant::now();
            if now.duration_since(last_dump) >= SCREEN_DUMP_INTERVAL {
                let elapsed = now.duration_since(start);
                // stderr as well as tracing: CI runs with tracing disabled,
                // and nextest surfaces captured stderr when it terminates a
                // hung test, so this is the only diagnostic that survives a
                // slow-timeout kill.
                eprintln!(
                    "wait_until still pending after {:.1}s — screen:\n{}",
                    elapsed.as_secs_f64(),
                    self.screen_to_string()
                );
                tracing::warn!(
                    "wait_until still pending after {:.1}s",
                    elapsed.as_secs_f64()
                );
                last_dump = now;
            }
            if now.duration_since(start) >= WAIT_DEADLINE {
                anyhow::bail!(
                    "wait_until gave up after {:.0}s — the condition never became true. Screen:\n{}",
                    WAIT_DEADLINE.as_secs_f64(),
                    self.screen_to_string()
                );
            }
            // Sleep for real wall-clock time to allow async I/O operations to complete
            // These run on the tokio runtime and need actual time, not logical time
            std::thread::sleep(WAIT_SLEEP);
            // Also advance test time so time-based features (polling, debounce) continue working
            self.advance_time(WAIT_SLEEP);
        }
    }
    /// Like `wait_until`, but after the condition is met, continues waiting
    /// until the screen stops changing (two consecutive renders produce the
    /// same output).  Use this when the semantic condition can be met before
    /// all async plugin work (conceals, soft-breaks, etc.) has settled.
    pub fn wait_until_stable<F>(&mut self, mut condition: F) -> anyhow::Result<()>
    where
        F: FnMut(&Self) -> bool,
    {
        // Phase 1: wait for the semantic condition
        self.wait_until(&mut condition)?;
        // Phase 2: wait for screen stability
        let mut prev = String::new();
        self.wait_until(|h| {
            let s = h.screen_to_string();
            let stable = s == prev;
            prev = s;
            stable
        })
    }

    /// Drive editor ticks until the editor reports no async work for several
    /// consecutive ticks, i.e. the plugin thread has drained its hook backlog
    /// and emitted all resulting commands.
    ///
    /// Unlike the screen-stability waits, this observes the editor's own
    /// "did work this tick" signal rather than the rendered output. That
    /// matters for plugins whose decorations are produced asynchronously: under
    /// heavy parallel load the plugin thread can fall behind and emit a *run of
    /// identical, still-stale* frames, which satisfies a screen-stability streak
    /// even though the plugin has not yet caught up to the final buffer state.
    /// Waiting for the async pipeline itself to go quiet observes the converged
    /// frame instead.
    ///
    /// `idle_ticks` is the number of consecutive no-work ticks required; with
    /// the ~50ms real sleep per tick this is a window of genuine silence.
    pub fn wait_for_async_quiescence(&mut self, idle_ticks: usize) -> anyhow::Result<()> {
        const WAIT_SLEEP: std::time::Duration = std::time::Duration::from_millis(50);
        // Unlike `drain_async_work`'s wait for a pending action — which is a
        // state change that must arrive, and so waits indefinitely — silence
        // is not guaranteed to come at all: a terminal's PTY output and
        // timer-driven plugin polls keep the pipeline legitimately busy
        // forever (see `terminal.rs`, which waits here). So this stays
        // bounded, and gives up out loud: a caller that wanted quiescence
        // and got the bound instead is about to assert against a frame the
        // plugin has not caught up to, and must be able to see that in the
        // output rather than infer it from a puzzling assertion.
        const MAX_WAIT: std::time::Duration = std::time::Duration::from_secs(30);

        let start = std::time::Instant::now();
        let mut consecutive_idle = 0usize;
        while consecutive_idle < idle_ticks {
            let did_work = fresh::app::editor_tick(&mut self.editor, || Ok(()))?;
            self.render()?;
            if did_work {
                consecutive_idle = 0;
            } else {
                consecutive_idle += 1;
            }
            std::thread::sleep(WAIT_SLEEP);
            self.advance_time(WAIT_SLEEP);
            if start.elapsed() > MAX_WAIT {
                // stderr, not just tracing: CI runs with tracing disabled,
                // and this is the only channel that survives into a
                // failed/killed test's output.
                eprintln!(
                    "wait_for_async_quiescence: pipeline still busy after {:.1}s — \
                     giving up short of {idle_ticks} idle ticks. The next assertion \
                     may observe a frame the plugin has not caught up to.",
                    start.elapsed().as_secs_f64()
                );
                tracing::warn!(
                    idle_ticks,
                    elapsed_s = start.elapsed().as_secs_f64(),
                    "wait_for_async_quiescence gave up before the pipeline went quiet"
                );
                break;
            }
        }
        Ok(())
    }

    // ===== File Explorer Wait Helpers =====

    /// Wait for file explorer to be initialized (has a view)
    pub fn wait_for_file_explorer(&mut self) -> anyhow::Result<()> {
        self.wait_until(|h| h.editor().file_explorer().is_some())
    }

    /// Wait for file explorer to show a specific item by name (in the tree, not tabs)
    /// The file explorer tree uses │ characters, so we check for lines containing both
    /// Also ensures the file_explorer object exists (not taken for async operation)
    pub fn wait_for_file_explorer_item(&mut self, name: &str) -> anyhow::Result<()> {
        let name = name.to_string();
        self.wait_until(move |h| {
            // Ensure file_explorer exists (not None during async operation)
            if h.editor().file_explorer().is_none() {
                return false;
            }
            let screen = h.screen_to_string();
            // Look for the item in a file explorer tree line (contains │ tree connector)
            // or in a line with tree markers like > or ▼
            screen.lines().any(|line| {
                line.contains(&name)
                    && (line.contains("│") || line.contains(">") || line.contains("▼"))
            })
        })
    }

    /// Wait for a prompt to become active
    pub fn wait_for_prompt(&mut self) -> anyhow::Result<()> {
        self.wait_until(|h| h.editor().is_prompting())
    }

    /// Wait for prompt to close (no longer prompting)
    pub fn wait_for_prompt_closed(&mut self) -> anyhow::Result<()> {
        self.wait_until(|h| !h.editor().is_prompting())
    }

    /// Run a command palette command by name, waiting for the palette to
    /// actually offer it before confirming.
    ///
    /// The naive form of this — open palette, `type_text(name)`, `Enter` —
    /// is a race, and one that bites hardest for plugin-registered commands.
    /// Quick Open recomputes its suggestion list only when the *input*
    /// changes (`app/prompt_lifecycle.rs::update_quick_open_suggestions`),
    /// never on a render or an editor tick. So:
    ///
    ///   * Pressing Enter right after typing fires on whichever row happened
    ///     to be selected when the last keystroke was processed. Locally the
    ///     filter resolves in the same frame and it always works; on a loaded
    ///     runner it need not, and some *other* command runs instead.
    ///   * If the command's plugin hasn't finished `registerCommand` by the
    ///     time the last character lands, the row never appears — and because
    ///     no tick re-filters, it never will. A later `wait_until` for that
    ///     row then blocks forever, which is a 180 s nextest timeout with no
    ///     failed assertion to point at.
    ///
    /// So this waits for the command to be *registered and filtered in*
    /// before pressing Enter, retyping the query if the registration landed
    /// late (the retype is what re-runs the filter). The wait is indefinite
    /// per CONTRIBUTING.md Testing §3; a command that is never registered
    /// still times out externally, but its periodic screen dumps show the
    /// palette with the query typed and no matching row — which names the
    /// problem instead of hiding it.
    ///
    /// `name` must be a prefix of the command's displayed title (matching is
    /// on the rendered row, so `"Git Gutter"` finds `"Git Gutter: Refresh"`).
    pub fn run_palette_command(&mut self, name: &str) -> anyhow::Result<()> {
        self.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
        self.wait_for_prompt()?;
        self.type_text(name)?;
        self.wait_for_palette_command(name)?;
        self.send_key(KeyCode::Enter, KeyModifiers::NONE)?;
        Ok(())
    }

    /// Wait until the open command palette lists `name` as a *result*, not
    /// merely as the echoed query.
    ///
    /// The query line echoes what was typed, so "the name is on screen" is
    /// true the moment typing lands, whether or not the palette has filtered
    /// its list yet — a wait that cannot fail and therefore gates nothing
    /// (CONTRIBUTING.md Code §16). Requiring the name *twice* — once as the
    /// query, once as the row Enter is about to activate — is what makes it
    /// a real gate.
    ///
    /// Retypes the last character each time round the loop, because the
    /// suggestion list is only rebuilt on input change: without that, a
    /// command registered by a plugin after the initial `type_text` would
    /// never be filtered in and the wait could not resolve.
    pub fn wait_for_palette_command(&mut self, name: &str) -> anyhow::Result<()> {
        const POLL: std::time::Duration = std::time::Duration::from_millis(50);
        const SCREEN_DUMP_INTERVAL: std::time::Duration = std::time::Duration::from_secs(10);

        let name = name.to_string();
        let last = name.chars().next_back().expect("command name is non-empty");
        let listed = |h: &Self| h.screen_to_string().matches(&name).count() >= 2;

        let start = std::time::Instant::now();
        let mut last_dump = start;
        loop {
            if listed(self) {
                return Ok(());
            }
            // One tick's worth of async progress (plugin loads, command
            // registrations), then re-run the filter against the registry as
            // it stands now — retyping is the only thing that rebuilds the
            // suggestion list.
            self.tick_and_render()?;
            self.send_key(KeyCode::Backspace, KeyModifiers::NONE)?;
            self.type_text(&last.to_string())?;
            if listed(self) {
                return Ok(());
            }

            let now = std::time::Instant::now();
            if now.duration_since(last_dump) >= SCREEN_DUMP_INTERVAL {
                eprintln!(
                    "wait_for_palette_command({name:?}) still pending after {:.1}s — screen:\n{}",
                    now.duration_since(start).as_secs_f64(),
                    self.screen_to_string()
                );
                last_dump = now;
            }
            std::thread::sleep(POLL);
            self.advance_time(POLL);
        }
    }

    /// Wait until the status bar shows `text`. Unlike
    /// `wait_for_screen_contains`, the text elsewhere on screen (in a buffer,
    /// say) does not satisfy it.
    pub fn wait_for_status_bar(&mut self, text: &str) -> anyhow::Result<()> {
        let text = text.to_string();
        self.wait_until(move |h| h.get_status_bar().contains(&text))
    }

    /// Write `source` to `file_name` in the project, open it and run "Load
    /// Plugin from Buffer" on it, waiting for `ready`: the status message the
    /// plugin sets as the last thing it does when it loads.
    ///
    /// The project gets a tsconfig.json, as `fresh --cmd init plugin` gives a
    /// plugin project. Loading a lone file starts a scratch TypeScript
    /// workspace and its language server, and on a machine without
    /// typescript-language-server "not found" lands in the status bar at some
    /// later moment, over whatever the test waits to see there.
    pub fn load_plugin_from_buffer(
        &mut self,
        file_name: &str,
        source: &str,
        ready: &str,
    ) -> anyhow::Result<std::path::PathBuf> {
        let project_dir = self
            .project_dir()
            .ok_or_else(|| anyhow::anyhow!("the harness has no project folder"))?;
        std::fs::write(project_dir.join("tsconfig.json"), "{}\n")?;
        let plugin_file = project_dir.join(file_name);
        std::fs::write(&plugin_file, source)?;
        self.open_file(&plugin_file)?;
        self.render()?;
        self.run_palette_command("Load Plugin from Buffer")?;
        self.wait_for_status_bar(ready)?;
        self.assert_no_plugin_errors();
        Ok(plugin_file)
    }

    /// Open the settings dialog via command palette
    /// This is the preferred way to open settings since Ctrl+, doesn't work reliably in terminals
    pub fn open_settings(&mut self) -> anyhow::Result<()> {
        // Open command palette
        self.send_key(KeyCode::Char('p'), KeyModifiers::CONTROL)?;
        self.wait_for_prompt()?;

        // Type "Settings" and press Enter
        self.type_text("Settings")?;
        self.send_key(KeyCode::Enter, KeyModifiers::NONE)?;

        // Wait for settings to appear
        self.wait_for_screen_contains("Settings")?;
        self.render()?;

        Ok(())
    }

    /// With the settings dialog open and its category tree focused, walk the
    /// tree down until the category row named `name` is under the cursor
    /// (the row carrying the `>` marker a few columns before the name).
    pub fn select_settings_category(&mut self, name: &str) -> anyhow::Result<()> {
        // Look back from the name for the marker: a `>` further left on the
        // line belongs to whatever is drawn behind the dialog.
        let selected = |screen: &str| {
            screen.lines().any(|l| {
                l.find(name).is_some_and(|n| {
                    l[..n]
                        .rfind('>')
                        .is_some_and(|m| l[m..n].chars().count() <= 8)
                })
            })
        };
        for _ in 0..60 {
            if selected(&self.screen_to_string()) {
                return Ok(());
            }
            self.send_key(KeyCode::Down, KeyModifiers::NONE)?;
            self.render()?;
        }
        anyhow::bail!(
            "settings category {name:?} never became selected. Screen:\n{}",
            self.screen_to_string()
        )
    }

    /// Wait for screen to contain specific text
    pub fn wait_for_screen_contains(&mut self, text: &str) -> anyhow::Result<()> {
        let text = text.to_string();
        tracing::info!("wait_for_screen_contains: {:?}", text);
        self.wait_until(move |h| h.screen_to_string().contains(&text))
    }

    /// Wait until the editor has taken in the `language` server's answer to
    /// `initialize` — what it says by showing "LSP (`language`) ready".
    ///
    /// Until then the editor doesn't know what the server can do, so it
    /// sends it no feature request: a code action, a format or a completion
    /// asked for before that goes nowhere. The server's own log is no sign
    /// of it — the server can have answered `initialize` and taken
    /// `didOpen` while the editor has yet to read the answer, and a test that
    /// acts on the log alone then loses its first request.
    ///
    /// Read from the window's own status message, not `get_status_message`:
    /// that prefers a plugin's, and a plugin that has said anything would
    /// hide "ready" for good. (Status messages don't expire.)
    pub fn wait_for_lsp_ready(&mut self, language: &str) -> anyhow::Result<()> {
        let ready = format!("LSP ({language}) ready");
        self.wait_until(move |h| {
            h.editor()
                .active_window()
                .status_message
                .as_ref()
                .is_some_and(|m| m.contains(&ready))
        })
    }

    /// Wait for buffer content to match expected value
    /// Useful for async plugin operations that modify the buffer
    pub fn wait_for_buffer_content(&mut self, expected: &str) -> anyhow::Result<()> {
        let expected = expected.to_string();
        self.wait_until(move |h| h.get_buffer_content() == Some(expected.clone()))
    }

    /// Capture a visual step for regression testing
    /// This takes both a text snapshot (for testing) and generates an SVG (for visualization)
    pub fn capture_visual_step(
        &mut self,
        flow: &mut crate::common::visual_testing::VisualFlow,
        step_name: &str,
        description: &str,
    ) -> anyhow::Result<()> {
        let cursor_pos = self.render_observing_cursor()?;
        flow.step(self.buffer(), cursor_pos, step_name, description)?;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_harness_creation() {
        let harness = EditorTestHarness::new(80, 24).unwrap();
        assert!(!harness.should_quit());
    }

    #[test]
    fn test_harness_render() {
        let mut harness = EditorTestHarness::new(80, 24).unwrap();
        harness.render().unwrap();

        let screen = harness.screen_to_string();
        assert!(!screen.is_empty());
    }

    #[test]
    fn test_strip_osc8() {
        // Plain text unchanged
        assert_eq!(strip_osc8("hello world"), "hello world");

        // Standard OSC 8 link
        assert_eq!(
            strip_osc8("\x1b]8;;https://example.com\x07Click\x1b]8;;\x07"),
            "Click",
        );

        // Multiple OSC 8 links
        assert_eq!(
            strip_osc8(
                "before \x1b]8;;url1\x07A\x1b]8;;\x07 mid \x1b]8;;url2\x07B\x1b]8;;\x07 after"
            ),
            "before A mid B after",
        );

        // 2-char chunk (as produced by apply_osc8_to_cells)
        assert_eq!(strip_osc8("\x1b]8;;#install\x07Qu\x1b]8;;\x07"), "Qu",);

        // Empty OSC 8 (link terminator)
        assert_eq!(strip_osc8("\x1b]8;;\x07"), "");

        // No BEL terminator (malformed) — consumed without output
        assert_eq!(strip_osc8("\x1b]8;;url"), "");

        // Empty string
        assert_eq!(strip_osc8(""), "");
    }

    #[test]
    fn test_buffer_content() {
        let harness = EditorTestHarness::new(80, 24).unwrap();
        let content = harness.get_buffer_content().unwrap();
        assert_eq!(content, ""); // New buffer is empty
    }

    #[test]
    fn find_text_in_row_returns_cell_column_not_byte_offset() {
        // Mixed-width row: 30 box-drawing cells (`│`, 3 bytes each), 70
        // ASCII spaces, then "ALPHA". Joined byte length is 30*3 + 70 + 5
        // = 165 bytes, but ALPHA's cell column is 100 in a 120-cell row.
        // Before the byte→cell translation, callers got byte offset 160
        // back, which then panicked in `Buffer::index_of` because it's
        // past the 120-cell buffer width.
        let mut cells: Vec<&str> = Vec::with_capacity(120);
        cells.extend(std::iter::repeat_n("│", 30));
        cells.extend(std::iter::repeat_n(" ", 70));
        cells.extend(["A", "L", "P", "H", "A"]);
        // Pad out to a 120-wide row so the test mirrors the dashboard's
        // actual buffer width.
        cells.extend(std::iter::repeat_n(" ", 120 - cells.len()));

        let col = find_text_in_row(cells.iter().copied(), "ALPHA");
        assert_eq!(col, Some(100));
    }

    #[test]
    fn find_text_in_row_handles_pure_ascii() {
        // For all-ASCII rows the cell column equals the byte offset, so
        // this just guards against regressions in the simple path.
        let row = ["a", "b", "c", "d", "e", "f"];
        assert_eq!(find_text_in_row(row.iter().copied(), "cd"), Some(2));
        assert_eq!(find_text_in_row(row.iter().copied(), "zz"), None);
    }
}
