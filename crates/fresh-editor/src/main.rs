// On Windows, a GUI-feature build uses the "windows" subsystem so launching
// from Explorer / a Start-Menu shortcut does not flash a console window.
// The TUI build (no `gui` feature) keeps the default "console" subsystem.
#![cfg_attr(all(windows, feature = "gui"), windows_subsystem = "windows")]
#[cfg(all(windows, feature = "gui"))]
use windows_sys::Win32::System::Console::{
    AllocConsole, AttachConsole, FreeConsole, ATTACH_PARENT_PROCESS,
};

use fresh_editor_core::model::host_path::AsHostPath;

use anyhow::{Context, Result as AnyhowResult};
use clap::{CommandFactory, FromArgMatches, Parser};
use crossterm::event::{poll as event_poll, read as event_read};
use fresh::input::key_translator::KeyTranslator;
use fresh::model::filesystem::Canonical;
#[cfg(target_os = "linux")]
use fresh::services::gpm::{gpm_to_crossterm, GpmClient};
use fresh::services::terminal_modes::{self, KeyboardConfig, TerminalModes};
use fresh::services::tracing_setup;
use fresh::{
    app::Editor,
    client, config,
    config_io::DirectoryContext,
    services::release_checker,
    services::remote,
    services::signal_handler,
    services::tracing_setup::TracingHandles,
    session_daemon::{ServerLiveness, SocketPaths},
    workspace,
};
use fresh_input_parser::Event as InputEvent;
use ratatui::Terminal;
use std::{
    io::{self, stdout},
    path::{Path, PathBuf},
    time::Duration,
};

/// English `before_help` banner. Always shown above the auto-generated help so
/// `--locale` is discoverable even when the editor is otherwise running in a
/// language the user can't read. Keep this short, plain ASCII, and English —
/// it is the user's escape hatch when the rest of the help is localized.
const BEFORE_HELP_EN: &str =
    "Tip: use --locale <CODE> to change the interface language (e.g. en, es, fr, ja, zh-CN).";

// All user-visible help strings on `Cli` (struct `about` / `long_about`
// and per-arg `help`) are overridden at runtime by
// `build_localized_cli_command` so they go through the i18n backend.
// The doc comments on `Cli` and its fields are intentionally short and
// only used by the derive — the English `before_help` banner below is
// the user's escape hatch back to a known language.
/// fresh
#[derive(Parser, Debug)]
#[command(name = "fresh")]
#[command(version, propagate_version = true)]
#[command(before_help = BEFORE_HELP_EN)]
struct Cli {
    /// Run a command instead of opening files
    /// Commands: daemon (list|attach|new|kill|open-file), config (show|paths), grammar (list), init, update, script (api|check|run|types), workspace (list), agent (list|get|explain|wait|start), help (tour|script)
    #[arg(long, num_args = 1.., value_name = "COMMAND", allow_hyphen_values = true)]
    cmd: Vec<String>,

    /// Update fresh to the latest release; same as `--cmd update`, and takes
    /// the same flags (`fresh --update --yes`, `fresh --update --check`)
    #[arg(
        long,
        num_args = 0..,
        value_name = "FLAGS",
        allow_hyphen_values = true,
        conflicts_with_all = ["cmd", "files"]
    )]
    update: Option<Vec<String>>,

    /// Print the guide for driving this editor from a shell
    /// The one entry point an agent needs; defaults to the scripting guide.
    /// `require_equals` keeps a bare `--skill` from swallowing the argument
    /// after it, which is otherwise a file to open: `fresh --skill README.md`
    /// prints the guide instead of failing on an unknown topic named
    /// `README.md`. A topic is selected with `=`, as in `--skill=tour`.
    #[arg(
        long,
        value_name = "TOPIC",
        num_args = 0..=1,
        require_equals = true,
        default_missing_value = ""
    )]
    skill: Option<String>,

    /// Files to open (supports file:line:col, ranges, and @"message" syntax)
    #[arg(value_name = "FILES")]
    files: Vec<String>,

    /// Attach to a daemon. Use -a for current dir, -a NAME for a named daemon
    #[arg(short = 'a', long, value_name = "NAME", num_args = 0..=1, default_missing_value = "")]
    attach: Option<String>,

    /// Read content from stdin (alternative to using "-" as filename)
    #[arg(long)]
    stdin: bool,

    /// Disable plugin loading
    #[arg(long)]
    no_plugins: bool,

    /// Skip `~/.config/fresh/init.ts` for this launch
    #[arg(long)]
    no_init: bool,

    /// Safe mode: skip init.ts AND all plugins (recovery from a bad config)
    #[arg(long)]
    safe: bool,

    /// Path to configuration file
    #[arg(long, value_name = "PATH")]
    config: Option<PathBuf>,

    /// Path to log file for editor diagnostics
    #[arg(long, value_name = "PATH")]
    log_file: Option<PathBuf>,

    /// Enable event logging to the specified file
    #[arg(long, value_name = "LOG_FILE")]
    event_log: Option<PathBuf>,

    /// Don't restore previous workspace (only hot-exit content — unsaved
    /// modified files and unnamed buffers with content — is still restored
    /// so in-progress work is not lost)
    #[arg(long, alias = "no-session", conflicts_with = "restore")]
    no_restore: bool,

    /// Accepted for `$EDITOR` / `git config core.editor "fresh --wait"`. Fresh
    /// already returns only once you quit, so there is nothing to wait for
    #[arg(long)]
    wait: bool,

    /// Open just what is named (or an empty buffer), here in this terminal: no
    /// session restored or saved, no dock, no daemon — what `fresh FILE` does,
    /// without needing a file
    #[arg(long, conflicts_with = "restore")]
    simple: bool,

    /// Compare two files side by side, both editable, in one tab: the
    /// differences aligned and highlighted, as `git difftool` expects of a
    /// diff tool
    #[arg(
        long,
        num_args = 2,
        value_names = ["LEFT", "RIGHT"],
        conflicts_with_all = ["files", "attach", "stdin", "web", "cmd"]
    )]
    diff: Option<Vec<PathBuf>>,

    /// Force restore of previous workspace, overriding
    /// `editor.restore_previous_session = false` in the config.  Cannot be
    /// combined with `--no-restore`.
    #[arg(long)]
    restore: bool,

    /// Disable upgrade checking and anonymous telemetry
    #[arg(long)]
    no_upgrade_check: bool,

    /// Set the interface language (e.g., 'en', 'ja', 'zh-CN'), and save it
    /// as the config's `locale` for later starts
    #[arg(long, value_name = "LOCALE")]
    locale: Option<String>,

    // === Hidden internal flags ===
    /// Start as a daemon server (internal)
    #[arg(long, hide = true)]
    server: bool,

    /// Session name for server mode (internal, used by spawn_server_detached)
    #[arg(long, hide = true, value_name = "NAME")]
    session_name: Option<String>,

    /// Boot the daemon as the one a bare `fresh` auto-attaches to (internal,
    /// used by spawn_server_detached). The client knows the launch was a bare
    /// `fresh`; the daemon is a different process and cannot see that.
    #[arg(long, hide = true)]
    orchestrator_mode: bool,

    /// Remote SSH URL for server mode (internal, used by spawn_server_detached
    /// when the client was launched with `ssh://…` or `user@host:path`).  The
    /// server parses this, connects, and installs the result as
    /// `EditorServerConfig.startup_authority`.
    #[arg(long, hide = true, value_name = "URL")]
    ssh_url: Option<String>,

    /// Open the workspace through a workspace server (the address it
    /// printed, `http://host:port/?token=…`, e.g. a running `fresh --web`):
    /// files, processes and language servers on its machine, shared with the
    /// browsers attached to it.
    #[arg(long, value_name = "URL")]
    workspace_server: Option<String>,

    // === Deprecated flags from pre-subcommand CLI (hidden, with warnings) ===
    /// [deprecated: use `fresh config show`]
    #[arg(long, hide = true)]
    dump_config: bool,

    /// [deprecated: use `fresh config paths`]
    #[arg(long, hide = true)]
    show_paths: bool,

    /// Check a plugin (for debugging)
    #[arg(long, hide = true, value_name = "PLUGIN_PATH")]
    check_plugin: Option<PathBuf>,

    /// [deprecated: use `fresh init`]
    #[arg(long, hide = true, value_name = "TYPE")]
    init: Option<Option<String>>,

    /// Launch in GUI mode (native window with GPU rendering)
    #[cfg(feature = "gui")]
    #[arg(long)]
    gui: bool,

    /// Run in the terminal, even as `fresh-gui` (which opens a window)
    #[cfg_attr(feature = "gui", arg(long, conflicts_with = "gui"))]
    #[cfg_attr(not(feature = "gui"), arg(long))]
    no_gui: bool,

    /// Serve the web client: the session daemon on a workspace server, which
    /// browsers reach over HTTP. Optionally give a bind address (default
    /// 127.0.0.1:8137). `fresh -a` in the same directory attaches a terminal
    /// to the same session, sharing its documents with the browsers.
    #[cfg(feature = "web")]
    #[arg(long, value_name = "ADDR", num_args = 0..=1, default_missing_value = "127.0.0.1:8137")]
    web: Option<String>,

    /// Accepted but unavailable: this build was compiled without the `web`
    /// feature. Hidden from `--help` (advertising a flag that cannot work
    /// would be worse than not listing it) and taken only so `--web` fails
    /// with `web_unavailable()`'s explanation of what is missing instead of
    /// clap's bare "unexpected argument '--web' found".
    #[cfg(not(feature = "web"))]
    #[arg(long, value_name = "ADDR", num_args = 0..=1, default_missing_value = "127.0.0.1:8137", hide = true)]
    web: Option<String>,
}

// Internal Args struct - maps from new Cli to format used by rest of codebase
#[derive(Debug)]
#[allow(dead_code)]
struct Args {
    files: Vec<String>,
    stdin: bool,
    no_plugins: bool,
    no_init: bool,
    safe: bool,
    config: Option<PathBuf>,
    log_file: Option<PathBuf>,
    event_log: Option<PathBuf>,
    no_session: bool,
    /// `--simple`: a file launch (see `is_file_launch`) whatever is named.
    simple: bool,
    /// `--diff LEFT RIGHT`: a file launch of those two files, shown side by
    /// side (see `Editor::diff_launch`).
    diff: Option<(PathBuf, PathBuf)>,
    /// Force workspace restore even if `editor.restore_previous_session`
    /// is disabled in the config.
    force_restore: bool,
    no_upgrade_check: bool,
    dump_config: bool,
    show_paths: bool,
    list_grammars: bool,
    /// `fresh update [...]` — check for and install an update.
    update: bool,
    update_check: bool,
    update_yes: bool,
    update_allow_downgrade: bool,
    update_pre: bool,
    update_skip_attestation: bool,
    update_print_command: bool,
    update_download_only: bool,
    update_force: bool,
    update_releases_url: Option<String>,
    update_download_base: Option<String>,
    locale: Option<String>,
    check_plugin: Option<PathBuf>,
    init: Option<Option<String>>,
    server: bool,
    /// Forwarded to the detached daemon by `spawn_server_detached`
    /// when the client saw an `ssh://` / scp-style remote in
    /// `files`.  Populated only for the daemon side.
    ssh_url: Option<String>,
    /// The workspace server to work through (`--workspace-server`).
    workspace_server: Option<String>,
    /// Forwarded to the detached daemon by `spawn_server_detached` when the
    /// client was a bare `fresh` and `auto_attach` was on.  Populated
    /// only for the daemon side.
    orchestrator_mode: bool,
    // Daemon-related fields (set via subcommands or -a shortcut)
    attach: bool,
    list_sessions: bool,
    session_name: Option<String>,
    kill: Option<Option<String>>,
    /// Open files in a daemon without attaching (session_name, files, wait)
    open_files_in_session: Option<(Option<String>, Vec<String>, bool)>,
    /// Launch in GUI mode
    #[cfg(feature = "gui")]
    gui: bool,
    /// Serve the web client on this bind address (`--web [ADDR]`)
    #[cfg(feature = "web")]
    web: Option<String>,
    /// `--web [ADDR]` on a build without the web client — carried only so the
    /// failure can explain itself.
    #[cfg(not(feature = "web"))]
    web: Option<String>,
}

impl From<Cli> for Args {
    fn from(mut cli: Cli) -> Self {
        // `--update [FLAGS]` is `--cmd update [FLAGS]`.
        if let Some(flags) = cli.update.take() {
            cli.cmd = std::iter::once("update".to_string()).chain(flags).collect();
        }

        // Check for grammar list command before the main tuple parsing
        let list_grammars = if !cli.cmd.is_empty() {
            let cmd_args: Vec<&str> = cli.cmd.iter().map(|s| s.as_str()).collect();
            matches!(
                cmd_args.as_slice(),
                ["grammar", "list"] | ["grammars", "list"] | ["grammar", "ls"] | ["grammars"]
            )
        } else {
            false
        };

        // `fresh --cmd update [--check] [--yes] [--allow-downgrade] [--force]
        //  (or `fresh --update ...`)
        //                     [--print-command] [--skip-attestation]
        //                     [--releases-url U] [--download-base U]`
        let update = cli.cmd.first().map(String::as_str) == Some("update");
        let update_check = update && cli.cmd.iter().any(|a| a == "--check");
        let update_yes = update && cli.cmd.iter().any(|a| a == "--yes" || a == "-y");
        let update_allow_downgrade = update && cli.cmd.iter().any(|a| a == "--allow-downgrade");
        let update_print_command = update && cli.cmd.iter().any(|a| a == "--print-command");
        let update_download_only = update && cli.cmd.iter().any(|a| a == "--download-only");
        let update_force = update && cli.cmd.iter().any(|a| a == "--force");
        let update_pre = update && cli.cmd.iter().any(|a| a == "--pre");
        // Verification down to the checksum alone — what `install.sh` does.
        // Only useful when the attestation lookup itself is refused (GitHub's
        // API rate limit), which is why the failure names it and nothing else
        // advertises it.
        let update_skip_attestation = update
            && cli
                .cmd
                .iter()
                .any(|a| a == fresh_update::SKIP_ATTESTATION_FLAG);
        // Value flags: `--flag VALUE`. Point the update at a mirror of the
        // release feed — an air-gapped/enterprise mirror in production, and the
        // way the packaging containers exercise the real install flow in tests.
        let flag_value = |name: &str| -> Option<String> {
            cli.cmd
                .iter()
                .position(|a| a == name)
                .and_then(|i| cli.cmd.get(i + 1))
                .cloned()
        };
        let update_releases_url = if update {
            flag_value("--releases-url")
        } else {
            None
        };
        let update_download_base = if update {
            flag_value("--download-base")
        } else {
            None
        };

        // Parse --cmd arguments to determine command
        let (
            list_sessions,
            kill,
            attach,
            session_name,
            dump_config,
            show_paths,
            init,
            files,
            open_files_in_session,
        ) = if !cli.cmd.is_empty() {
            // Parse command from --cmd arguments
            let cmd_args: Vec<&str> = cli.cmd.iter().map(|s| s.as_str()).collect();
            match cmd_args.as_slice() {
                // Daemon commands. `daemon` is the current term; `session`
                // (and the `s` short form) are kept as non-breaking aliases.
                ["daemon", "list", ..]
                | ["d", "list", ..]
                | ["daemon", "ls", ..]
                | ["d", "ls", ..]
                | ["session", "list", ..]
                | ["s", "list", ..]
                | ["session", "ls", ..]
                | ["s", "ls", ..] => (true, None, false, None, false, false, None, cli.files, None),
                // Open file in a daemon: fresh --cmd daemon open-file <name> <files...> [--wait]
                ["daemon", "open-file", name, files @ ..]
                | ["d", "open-file", name, files @ ..]
                | ["session", "open-file", name, files @ ..]
                | ["s", "open-file", name, files @ ..] => {
                    let session = if *name == "." {
                        None
                    } else {
                        Some((*name).to_string())
                    };
                    let wait = files.contains(&"--wait");
                    let file_list: Vec<String> = files
                        .iter()
                        .filter(|s| **s != "--wait")
                        .map(|s| (*s).to_string())
                        .collect();
                    (
                        false,
                        None,
                        false,
                        None,
                        false,
                        false,
                        None,
                        vec![],
                        Some((session, file_list, wait)),
                    )
                }
                ["daemon", "attach", name, ..]
                | ["d", "attach", name, ..]
                | ["daemon", "a", name, ..]
                | ["d", "a", name, ..]
                | ["session", "attach", name, ..]
                | ["s", "attach", name, ..]
                | ["session", "a", name, ..]
                | ["s", "a", name, ..] => (
                    false,
                    None,
                    true,
                    Some((*name).to_string()),
                    false,
                    false,
                    None,
                    cli.files,
                    None,
                ),
                ["daemon", "attach"]
                | ["d", "attach"]
                | ["daemon", "a"]
                | ["d", "a"]
                | ["session", "attach"]
                | ["s", "attach"]
                | ["session", "a"]
                | ["s", "a"] => (false, None, true, None, false, false, None, cli.files, None),
                ["daemon", "new", name, rest @ ..]
                | ["d", "new", name, rest @ ..]
                | ["daemon", "n", name, rest @ ..]
                | ["d", "n", name, rest @ ..]
                | ["session", "new", name, rest @ ..]
                | ["s", "new", name, rest @ ..]
                | ["session", "n", name, rest @ ..]
                | ["s", "n", name, rest @ ..] => {
                    let files: Vec<String> = rest.iter().map(|s| (*s).to_string()).collect();
                    (
                        false,
                        None,
                        true,
                        Some((*name).to_string()),
                        false,
                        false,
                        None,
                        files,
                        None,
                    )
                }
                ["daemon", "kill", "--all"]
                | ["d", "kill", "--all"]
                | ["daemon", "k", "--all"]
                | ["d", "k", "--all"]
                | ["session", "kill", "--all"]
                | ["s", "kill", "--all"]
                | ["session", "k", "--all"]
                | ["s", "k", "--all"] => (
                    false,
                    Some(Some(KILL_ALL_DAEMONS.to_string())),
                    false,
                    None,
                    false,
                    false,
                    None,
                    cli.files,
                    None,
                ),
                ["daemon", "kill", name, ..]
                | ["d", "kill", name, ..]
                | ["daemon", "k", name, ..]
                | ["d", "k", name, ..]
                | ["session", "kill", name, ..]
                | ["s", "kill", name, ..]
                | ["session", "k", name, ..]
                | ["s", "k", name, ..] => (
                    false,
                    Some(Some((*name).to_string())),
                    false,
                    None,
                    false,
                    false,
                    None,
                    cli.files,
                    None,
                ),
                ["daemon", "kill"]
                | ["d", "kill"]
                | ["daemon", "k"]
                | ["d", "k"]
                | ["session", "kill"]
                | ["s", "kill"]
                | ["session", "k"]
                | ["s", "k"] => (
                    false,
                    Some(None),
                    false,
                    None,
                    false,
                    false,
                    None,
                    cli.files,
                    None,
                ),

                ["daemon", "info", name, ..]
                | ["d", "info", name, ..]
                | ["session", "info", name, ..]
                | ["s", "info", name, ..] => {
                    // Info not fully implemented, treat as list for now
                    let _ = name;
                    (true, None, false, None, false, false, None, cli.files, None)
                }
                ["daemon", "info"] | ["d", "info"] | ["session", "info"] | ["s", "info"] => {
                    (true, None, false, None, false, false, None, cli.files, None)
                }
                // Config commands
                ["config", "show"] | ["config", "dump"] => {
                    (false, None, false, None, true, false, None, cli.files, None)
                }
                ["config", "paths"] => {
                    (false, None, false, None, false, true, None, cli.files, None)
                }
                // Init command
                ["init", pkg_type, ..] => (
                    false,
                    None,
                    false,
                    None,
                    false,
                    false,
                    Some(Some((*pkg_type).to_string())),
                    cli.files,
                    None,
                ),
                ["init"] => (
                    false,
                    None,
                    false,
                    None,
                    false,
                    false,
                    Some(None),
                    cli.files,
                    None,
                ),
                // Grammar commands (handled via list_grammars flag above)
                ["grammar", "list"] | ["grammars", "list"] | ["grammar", "ls"] | ["grammars"] => (
                    false, None, false, None, false, false, None, cli.files, None,
                ),
                // Update command (handled via the update flags above)
                ["update", ..] => (
                    false, None, false, None, false, false, None, cli.files, None,
                ),
                // Unknown command
                _ => {
                    eprintln!("Unknown command: {}", cli.cmd.join(" "));
                    eprintln!("Available commands: daemon (list|attach|new|kill|info|open-file), config (show|paths), grammar (list), init, update, script, command, workspace, agent");
                    std::process::exit(1);
                }
            }
        } else {
            // No --cmd - check for -a shortcut and internal flags
            let attach = cli.attach.is_some();
            let session_name = if attach {
                let name = cli.attach.unwrap();
                if name.is_empty() || name == "." {
                    cli.session_name
                } else {
                    Some(name)
                }
            } else {
                // Use --session-name if provided (for internal --server use)
                cli.session_name
            };

            (
                false,
                None,
                attach,
                session_name,
                cli.dump_config,
                cli.show_paths,
                cli.init,
                cli.files,
                None,
            )
        };

        // Safe mode implies no_plugins and no_init.
        let safe = cli.safe;
        let no_plugins = cli.no_plugins || safe;
        let no_init = cli.no_init || safe;

        Args {
            files,
            stdin: cli.stdin,
            no_plugins,
            no_init,
            safe,
            config: cli.config,
            log_file: cli.log_file,
            event_log: cli.event_log,
            no_session: cli.no_restore,
            simple: cli.simple,
            diff: cli.diff.and_then(|pair| match pair.as_slice() {
                [left, right] => Some((left.clone(), right.clone())),
                _ => None,
            }),
            force_restore: cli.restore,
            no_upgrade_check: cli.no_upgrade_check,
            dump_config,
            show_paths,
            list_grammars,
            update,
            update_check,
            update_yes,
            update_allow_downgrade,
            update_pre,
            update_skip_attestation,
            update_print_command,
            update_download_only,
            update_force,
            update_releases_url,
            update_download_base,
            locale: cli.locale,
            check_plugin: cli.check_plugin,
            init,
            server: cli.server,
            ssh_url: cli.ssh_url,
            workspace_server: cli.workspace_server,
            orchestrator_mode: cli.orchestrator_mode,
            attach,
            list_sessions,
            session_name,
            kill,
            open_files_in_session,
            #[cfg(feature = "gui")]
            gui: cli.gui,
            #[cfg(feature = "web")]
            web: cli.web,
            #[cfg(not(feature = "web"))]
            web: cli.web,
        }
    }
}

/// Parsed file location from CLI argument in file:line:col format
/// Also supports range selections (file:L-EL or file:L:C-EL:EC) and
/// hover messages (file:L@"message").
#[derive(Debug)]
struct FileLocation {
    path: PathBuf,
    line: Option<usize>,
    column: Option<usize>,
    end_line: Option<usize>,
    end_column: Option<usize>,
    message: Option<String>,
}

/// Parsed remote location from CLI argument.
///
/// Accepts two wire forms — both produce the same struct:
///
/// - scp-style: `user@host:path[:line[:col]]`
/// - URL-style: `ssh://[user@]host[:port]/path[:line[:col]]`
///
/// `user` is mandatory in the scp-style form and optional in the URL
/// form (defaults to `$USER` / `$USERNAME`). `port` is only reachable
/// through the URL form.
#[derive(Debug, Clone)]
struct RemoteLocation {
    user: String,
    host: String,
    port: Option<u16>,
    path: String,
    line: Option<usize>,
    column: Option<usize>,
}

/// Either a local or remote file location
#[derive(Debug)]
enum ParsedLocation {
    Local(FileLocation),
    Remote(RemoteLocation),
}

struct IterationOutcome {
    loop_result: AnyhowResult<()>,
    update_result: Option<release_checker::ReleaseCheckResult>,
}

struct SetupState {
    config: config::Config,
    tracing_handles: Option<TracingHandles>,
    terminal: Terminal<ratatui::backend::CrosstermBackend<io::Stdout>>,
    terminal_size: (u16, u16),
    file_locations: Vec<FileLocation>,
    show_file_explorer: bool,
    dir_context: DirectoryContext,
    /// The program's workspace server, on the user's registry: the editor
    /// is its client, and `real_main` shuts it down at exit.
    workspace_server: std::sync::Arc<fresh::workspace_server::host::orchestrator::Orchestrator>,
    current_working_dir: Option<PathBuf>,
    /// Stdin streaming state (if --stdin flag or "-" file was used)
    /// Contains temp file path and background thread handle
    stdin_stream: Option<StdinStreamState>,
    /// Single backend slot for "where does the editor act?".
    ///
    /// The editor always boots with `Authority::local()`. The SSH
    /// startup form (`fresh user@host:path`) replaces it with
    /// `Authority::ssh(...)` here. Devcontainer attach is now a plugin
    /// concern (it calls `editor.setAuthority({...})` from
    /// `plugins/devcontainer.ts` after `devcontainer up` returns) so
    /// startup never blocks on a container.
    authority: fresh::services::authority::Authority,
    /// Remote session resources - must be kept alive for remote editing
    _remote_session: Option<Box<dyn std::any::Any + Send>>,
    /// Key translator for input calibration
    key_translator: KeyTranslator,
    #[cfg(target_os = "linux")]
    gpm_client: Option<GpmClient>,
    #[cfg(not(target_os = "linux"))]
    gpm_client: Option<()>,
    /// Terminal mode state (raw mode, alternate screen, etc.)
    /// Drop impl restores terminal on cleanup
    terminal_modes: TerminalModes,
}

/// State for stdin streaming in background.
///
/// The spool the pipe is drained into has no name — see
/// `services::stdin_spool` — so this is the only handle on it, and the
/// filesystem the buffer must use to read it back travels with it.
pub struct StdinStreamState {
    /// The nameless spool, and the filesystem view that can read it.
    pub spool: std::sync::Arc<fresh::services::stdin_spool::StdinSpool>,
    /// Handle to background thread (None if completed)
    pub thread_handle: Option<std::thread::JoinHandle<anyhow::Result<()>>>,
}

/// Start streaming stdin to the spool in the background.
///
/// Returns immediately; the editor starts while data is still arriving.
/// Must be called BEFORE enabling raw terminal mode, because it reopens
/// stdin from `/dev/tty` once the pipe has been handed to the drain thread.
fn start_stdin_streaming() -> AnyhowResult<StdinStreamState> {
    use std::sync::Arc;

    // Take the pipe before stdin is reopened as the terminal, so the drain
    // thread keeps reading what was piped in.
    let pipe = take_stdin_pipe()?;

    let (spool, mut writer) = fresh::services::stdin_spool::StdinSpool::create()
        .context("Failed to create the stdin spool")?;
    let spool = Arc::new(spool);

    // Reopen stdin from the terminal so crossterm can read keys from it.
    reopen_stdin_from_tty()?;
    tracing::info!("Reopened stdin from /dev/tty for terminal input");

    let thread_handle = std::thread::spawn(move || -> anyhow::Result<()> {
        use std::io::{Read, Write};

        let mut pipe = pipe;
        const CHUNK_SIZE: usize = 64 * 1024;
        let mut buffer = vec![0u8; CHUNK_SIZE];

        loop {
            let bytes_read = match pipe.read(&mut buffer) {
                Ok(0) => break, // EOF
                Ok(n) => n,
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                // A closed pipe is an ordinary end of input, not a failure.
                Err(e) if e.kind() == std::io::ErrorKind::BrokenPipe => break,
                Err(e) => return Err(e.into()),
            };
            writer.write_all(&buffer[..bytes_read])?;
            // Flush each chunk so the editor can show progress while the
            // rest is still arriving.
            writer.flush()?;
        }

        tracing::info!("Stdin streaming complete");
        Ok(())
    });

    Ok(StdinStreamState {
        spool,
        thread_handle: Some(thread_handle),
    })
}

/// Hand back the piped stdin as an owned reader, so it survives stdin being
/// reopened as the terminal.
#[cfg(unix)]
fn take_stdin_pipe() -> AnyhowResult<std::fs::File> {
    use std::os::unix::io::{AsRawFd, FromRawFd};

    let stdin_fd = io::stdin().as_raw_fd();
    // SAFETY: `dup` returns a fresh descriptor for the same pipe, which the
    // `File` below then owns; the original fd is left for `reopen_stdin_from_tty`.
    let pipe_fd = unsafe { libc::dup(stdin_fd) };
    if pipe_fd == -1 {
        anyhow::bail!("Failed to dup stdin: {}", io::Error::last_os_error());
    }
    // SAFETY: `pipe_fd` is a valid descriptor this function just created and
    // hands sole ownership of to the returned `File`.
    Ok(unsafe { std::fs::File::from_raw_fd(pipe_fd) })
}

/// Windows counterpart of [`take_stdin_pipe`].
#[cfg(windows)]
fn take_stdin_pipe() -> AnyhowResult<std::fs::File> {
    use std::os::windows::io::FromRawHandle;
    use windows_sys::Win32::Foundation::{
        DuplicateHandle, DUPLICATE_SAME_ACCESS, HANDLE, INVALID_HANDLE_VALUE,
    };
    use windows_sys::Win32::System::Console::{GetStdHandle, STD_INPUT_HANDLE};
    use windows_sys::Win32::System::Threading::GetCurrentProcess;

    // SAFETY: plain console/handle queries; every failure is checked below.
    let stdin_handle = unsafe { GetStdHandle(STD_INPUT_HANDLE) };
    if stdin_handle == INVALID_HANDLE_VALUE || stdin_handle.is_null() {
        anyhow::bail!("Failed to get stdin handle");
    }

    let mut duplicated: HANDLE = std::ptr::null_mut();
    // SAFETY: duplicating a handle this process owns into this process; the
    // result is checked and then owned by the `File` below.
    let ok = unsafe {
        let me = GetCurrentProcess();
        DuplicateHandle(
            me,
            stdin_handle,
            me,
            &mut duplicated,
            0,
            0, // not inheritable
            DUPLICATE_SAME_ACCESS,
        )
    };
    if ok == 0 {
        anyhow::bail!(
            "Failed to duplicate stdin handle: {}",
            io::Error::last_os_error()
        );
    }

    // SAFETY: `duplicated` is a valid handle this function just created and
    // hands sole ownership of to the returned `File`.
    Ok(unsafe { std::fs::File::from_raw_handle(duplicated.cast()) })
}

/// Whether stdin is the terminal.
///
/// The only question anything here can actually answer. Its opposite is not
/// "there is a pipe with data on it" — a redirect from a file, `/dev/null`,
/// an inherited socket and a closed descriptor all answer the same way — so
/// nothing downstream may assume more than "these bytes, whatever they are,
/// are not keystrokes".
fn stdin_is_terminal() -> bool {
    use std::io::IsTerminal;
    io::stdin().is_terminal()
}

/// Reopen stdin from /dev/tty after reading piped content.
/// This allows crossterm to use the terminal for keyboard input
/// even though the original stdin was a pipe.
#[cfg(unix)]
fn reopen_stdin_from_tty() -> AnyhowResult<()> {
    use std::fs::File;
    use std::os::unix::io::AsRawFd;

    // Open /dev/tty - the controlling terminal. A process without one (a
    // daemon, a `setsid` child, a cron job) cannot get keys from anywhere,
    // so say which device is missing rather than coming up unusable.
    let tty = File::open("/dev/tty").map_err(|e| {
        anyhow::anyhow!("Failed to open /dev/tty (no controlling terminal to read keys from): {e}")
    })?;

    // With fd 0 closed on entry (`fresh file 0<&-`), the open above is handed
    // fd 0 itself. `dup2(0, 0)` is then a no-op that *succeeds*, and dropping
    // `tty` closes fd 0 again — leaving stdin closed while reporting success,
    // which is the same dead descriptor this function exists to replace. There
    // is nothing to duplicate in that case; the terminal is already fd 0 and
    // only has to stop being owned by a `File` that will close it.
    if tty.as_raw_fd() == libc::STDIN_FILENO {
        std::mem::forget(tty);
        return Ok(());
    }

    // Duplicate /dev/tty to stdin (fd 0) using libc
    // SAFETY: dup2 is safe to call with valid file descriptors
    let result = unsafe { libc::dup2(tty.as_raw_fd(), libc::STDIN_FILENO) };

    if result == -1 {
        anyhow::bail!(io::Error::last_os_error());
    }

    Ok(())
}

/// Reopen stdin from CONIN$ on Windows.
/// This allows crossterm to receive keyboard events after stdin was a pipe.
#[cfg(windows)]
fn reopen_stdin_from_tty() -> AnyhowResult<()> {
    use windows_sys::Win32::Foundation::INVALID_HANDLE_VALUE;
    use windows_sys::Win32::Storage::FileSystem::{
        CreateFileW, FILE_GENERIC_READ, FILE_SHARE_READ, OPEN_EXISTING,
    };
    use windows_sys::Win32::System::Console::{SetStdHandle, STD_INPUT_HANDLE};

    // "CONIN$" is the console input device on Windows
    // This is analogous to /dev/tty on Unix
    let conin: Vec<u16> = "CONIN$\0".encode_utf16().collect();

    let conin_handle = unsafe {
        CreateFileW(
            conin.as_ptr(),
            FILE_GENERIC_READ,
            FILE_SHARE_READ,
            std::ptr::null(),
            OPEN_EXISTING,
            0,
            std::ptr::null_mut(),
        )
    };

    if conin_handle == INVALID_HANDLE_VALUE {
        anyhow::bail!("Failed to open CONIN$: {}", io::Error::last_os_error());
    }

    // Replace stdin with the console input handle
    let success = unsafe { SetStdHandle(STD_INPUT_HANDLE, conin_handle) };
    if success == 0 {
        anyhow::bail!(
            "Failed to set stdin to CONIN$: {}",
            io::Error::last_os_error()
        );
    }

    Ok(())
}

/// Refuse to start the terminal UI from mintty (Git Bash, MSYS2, Cygwin).
///
/// mintty hands a native program MSYS pty pipes instead of a console. Rust's
/// `IsTerminal` calls those terminals, so the launch went ahead and the first
/// console call on stdin failed with a bare "os error 6" (#3547). Keys typed
/// into mintty only reach that pipe, so no console handle would get them
/// either: say what is wrong and how to run fresh instead, before any
/// terminal setup happens. Printed and exited like `web_unavailable`: a
/// user error deserves a clean line, not `real_main`'s backtrace.
#[cfg(windows)]
fn require_windows_console() {
    let Some(stream) = fresh_winterm::msys_pty_stream() else {
        return;
    };
    eprintln!(
        "Error: fresh cannot run directly in mintty (the Git Bash / MSYS2 / Cygwin terminal)."
    );
    eprintln!(
        "Its {stream} is an MSYS pty pipe, not a Windows console, so fresh has no console to use."
    );
    eprintln!("Instead, either:");
    eprintln!("  - start it through winpty: winpty fresh ... (keyboard only, no mouse)");
    eprintln!("  - run it in Windows Terminal, PowerShell or cmd (Git Bash works inside Windows Terminal)");
    std::process::exit(1);
}

fn handle_first_run_setup(
    editor: &mut Editor,
    args: &Args,
    file_locations: &[FileLocation],
    show_file_explorer: bool,
    stdin_stream: &mut Option<StdinStreamState>,
    workspace_enabled: bool,
) -> AnyhowResult<()> {
    if let Some(log_path) = &args.event_log {
        tracing::trace!("Event logging enabled: {}", log_path.display());
        editor
            .active_window_mut()
            .enable_event_streaming(log_path)?;
    }
    // The warning-log channel and status-log path are wired up in main.

    // If the user passed any file argument on the command line and the
    // `skip_session_restore_when_files_passed` option is on (default), the
    // launch is a focused "open these files" invocation (`Editor::file_launch`):
    // skip the session restore and recover only those files' hot-exit
    // content. `--restore` (force) is a deliberate user override that wins.
    let cli_overrides_restore = editor.file_launch();
    let explorer =
        fresh::app::workspace::ExplorerOnEntry::for_launch(args.simple, show_file_explorer);

    let restore_full_session = workspace_enabled
        && !cli_overrides_restore
        && (args.force_restore || editor.config().editor.restore_previous_session);

    if restore_full_session {
        // Shared window-restore flow — the same `restore_window` the
        // orchestrator dock's `materialize_window` uses — so the
        // foreground directory applies its persisted explorer visibility.
        // A bare single-directory launch (`show_file_explorer`) then shows
        // the tree unless the user closed it in that directory, which keeps
        // a deliberately-closed explorer closed across relaunches.
        let restored = editor.restore_active_window_on_launch(explorer);
        editor.mark_active_window_focused();
        match restored {
            Ok(true) => {
                tracing::info!("Workspace restored successfully");
            }
            Ok(false) => {
                tracing::debug!("No previous workspace found");
            }
            Err(e) => {
                tracing::warn!("Failed to restore workspace: {}", e);
            }
        }
        // Inactive windows are NOT restored here: only the foreground
        // (CLI-dir) window is materialized eagerly above. Every other
        // discovered session keeps its empty seed layout and is
        // restored from its own per-dir workspace file lazily, on first
        // dive or preview (see `Editor::materialize_window`). This makes
        // startup build exactly one window — deterministic and cheap
        // regardless of how many sessions exist.
    } else {
        if cli_overrides_restore {
            tracing::info!(
                "Skipping workspace restore: file launch (--simple, or files passed with editor.skip_session_restore_when_files_passed)"
            );
        } else if !workspace_enabled {
            tracing::info!("Skipping workspace restore: --no-restore was specified");
        } else {
            tracing::info!(
                "Skipping workspace restore: editor.restore_previous_session is disabled"
            );
        }
        // Session restore opted out, but hot-exit content (unsaved
        // modified files + unnamed buffers with content) is still
        // restored so the user does not lose in-progress work.
        //
        // Not on a file launch: `fresh FILE` (git's `core.editor`, say) is
        // about that file, so it gets that file's own hot-exit content (see
        // `schedule_hot_exit_recovery` below) and no other buffer's. The rest
        // stays stashed for the next session launch to bring back.
        let restored = if cli_overrides_restore {
            Ok(0)
        } else {
            editor.try_restore_hot_exit_buffers()
        };
        match restored {
            Ok(n) if n > 0 => {
                tracing::info!(
                    "Restored {} hot-exit buffer(s) despite skipping session restore",
                    n
                );
            }
            Ok(_) => {}
            Err(e) => {
                tracing::warn!("Failed to restore hot-exit buffers: {}", e);
            }
        }
        // No workspace was restored, so the persisted explorer visibility
        // never loaded — apply the same default the restore flow would, so
        // a bare directory launch still opens the tree (and `--simple`
        // keeps it closed).
        editor.apply_active_window_explorer_default(explorer, false);
    }

    // Handle stdin streaming (takes priority over files)
    // Opens with empty/partial buffer, content streams in background
    if let Some(mut stream_state) = stdin_stream.take() {
        tracing::info!(
            "Opening stdin buffer from spool {:?}",
            stream_state.spool.path()
        );
        editor.open_stdin_buffer(
            std::sync::Arc::clone(&stream_state.spool),
            stream_state.thread_handle.take(),
        )?;
    }

    // Queue CLI files to be opened after the TUI starts
    // This ensures they go through the same code path as interactive file opens,
    // with consistent error handling (e.g., encoding confirmation prompts in the UI)
    let mut has_cli_files = false;
    for loc in file_locations {
        if loc.path.is_dir() {
            continue;
        }
        tracing::info!("[SYNTAX DEBUG] Queueing CLI file for open: {:?}", loc.path);
        editor.queue_file_open(
            loc.path.clone(),
            loc.line,
            loc.column,
            loc.end_line,
            loc.end_column,
            loc.message.clone(),
            None,
        );
        has_cli_files = true;
    }

    // Schedule hot exit recovery for CLI-opened files (not covered by workspace restore)
    if has_cli_files {
        editor.schedule_hot_exit_recovery();
    }

    // The file-explorer default is applied by the restore/no-restore
    // branches above (via `restore_window` / `apply_active_window_explorer_default`),
    // which respect a deliberately-closed explorer rather than re-opening
    // it unconditionally on every relaunch.

    Ok(())
}

/// Parse a file path that may include line/column, range, and message information.
/// Supports formats:
/// - file.txt
/// - file.txt:10
/// - file.txt:10:5
/// - file.txt:13-16           (line range)
/// - file.txt:13:17-21:1      (full range with columns)
/// - file.txt:10@"message"    (position + hover message)
/// - file.txt:13-16@"message" (range + hover message)
/// - /path/to/file.txt:10:5
///
/// For Windows paths like C:\path\file.txt:10:5, we handle the drive letter
/// prefix properly using std::path APIs.
///
/// If the full path exists as a file, it's used as-is (handles files with colons in name).
/// Build FileRequest structs from CLI file arguments, resolving paths relative to `working_dir`.
/// Directories are silently skipped.
fn build_file_requests(
    files: &[String],
    working_dir: &std::path::Path,
) -> Vec<fresh::session_daemon::protocol::FileRequest> {
    use fresh::session_daemon::protocol::FileRequest;
    let mut requests = Vec::new();
    for f in files {
        let loc = parse_file_location(f);
        let abs_path = if loc.path.is_relative() {
            working_dir.join(&loc.path)
        } else {
            loc.path.clone()
        };
        let canonical_path = abs_path.canonical().unwrap_or(abs_path);
        if canonical_path.is_dir() {
            continue;
        }
        requests.push(FileRequest {
            path: canonical_path.to_string_lossy().to_string(),
            line: loc.line,
            column: loc.column,
            end_line: loc.end_line,
            end_column: loc.end_column,
            message: loc.message,
        });
    }
    requests
}

/// Recognise a vim-style `+N` CLI argument.  Returns the line number
/// for `+<digits>` (saturating at `usize::MAX` — the jump clamps to
/// the buffer end anyway, matching `file:huge`), `None` for anything
/// else.  A bare `+` is NOT claimed: it stays an ordinary filename
/// (vim's "+ = last line" has no `file:line` equivalent).
fn parse_plus_line_arg(arg: &str) -> Option<usize> {
    let digits = arg.strip_prefix('+')?;
    if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    Some(digits.parse::<usize>().unwrap_or(usize::MAX))
}

/// Fold vim-style `+N` arguments into the file list, so
/// `fresh +50 file.txt` behaves exactly like `fresh file.txt:50`
/// (#1926).  Previously `+50` was opened as a literal (empty) file
/// named `+50`, and in trailing position that stray buffer also stole
/// focus from the real file.
///
/// Vim-like, the line applies to the first file argument; an explicit
/// `file:line` location on that file wins over the `+N`.  The stdin
/// marker `-` is skipped when picking the target.  A file literally
/// named `+50` can still be opened as `./+50` (same escape hatch vim
/// uses).
fn apply_plus_line_args(files: Vec<String>) -> AnyhowResult<Vec<String>> {
    let mut line: Option<usize> = None;
    let mut plus_count = 0usize;
    let mut rest: Vec<String> = Vec::with_capacity(files.len());
    for f in files {
        match parse_plus_line_arg(&f) {
            Some(n) => {
                plus_count += 1;
                line = Some(n);
            }
            None => rest.push(f),
        }
    }
    let Some(line) = line else {
        return Ok(rest);
    };
    if plus_count > 1 {
        anyhow::bail!("Too many '+<line>' arguments (at most one is allowed)");
    }
    match rest.iter_mut().find(|f| f.as_str() != "-") {
        Some(target) => {
            // Only annotate a file that carries no explicit location
            // yet — `fresh +50 file.txt:10` keeps the explicit 10.
            // Remote specs (`user@host:path`, `ssh://…`) take the
            // same `:line` suffix, so they work too.  A malformed
            // `ssh://` target is left alone; it errors downstream.
            let has_line = match parse_location(target) {
                Ok(ParsedLocation::Local(fl)) => fl.line.is_some(),
                Ok(ParsedLocation::Remote(rl)) => rl.line.is_some(),
                Err(_) => true,
            };
            if !has_line {
                target.push_str(&format!(":{}", line));
            }
            Ok(rest)
        }
        None => anyhow::bail!(
            "'+{line}' requires a file argument (e.g. 'fresh +{line} file.txt', \
             which is equivalent to 'fresh file.txt:{line}')"
        ),
    }
}

fn parse_file_location(input: &str) -> FileLocation {
    use std::path::{Component, Path};

    let empty = FileLocation {
        path: PathBuf::from(input),
        line: None,
        column: None,
        end_line: None,
        end_column: None,
        message: None,
    };

    let full_path = PathBuf::from(input);

    // If the full path exists as a file, use it directly
    // This handles edge cases like files named "foo:10"
    if full_path.is_file() {
        return FileLocation {
            path: full_path,
            ..empty
        };
    }

    // Extract message from @"..." suffix (before parsing positions)
    let (input_no_msg, message) = extract_message_suffix(input);

    // Check if the path has a Windows drive prefix using std::path
    let has_prefix = Path::new(input_no_msg)
        .components()
        .next()
        .map(|c| matches!(c, Component::Prefix(_)))
        .unwrap_or(false);

    // Calculate where to start looking for :line:col
    // For Windows paths with prefix (e.g., "C:"), skip past the drive letter and colon
    let search_start = if has_prefix {
        // Find the first colon (the drive letter separator) and skip it
        input_no_msg.find(':').map(|i| i + 1).unwrap_or(0)
    } else {
        0
    };

    // Find the last colon(s) that could be line:col
    let suffix = &input_no_msg[search_start..];

    // Check if there's a range (contains '-' in the location suffix, not in the path)
    // We need to find the first colon that starts the location suffix, then check for '-'
    if let Some(first_colon) = suffix.find(':') {
        let location_part = &suffix[first_colon + 1..];
        if location_part.contains('-') {
            // Range syntax: try to parse as L-EL or L:C-EL:EC
            let path_part = &suffix[..first_colon];
            let path_str = if has_prefix {
                format!("{}{}", &input_no_msg[..search_start], path_part)
            } else {
                path_part.to_string()
            };

            if let Some(result) =
                parse_range(location_part, PathBuf::from(path_str), message.clone())
            {
                return result;
            }
        }
    }

    // No range — fall back to standard :line or :line:col parsing
    let parts: Vec<&str> = suffix.rsplitn(3, ':').collect();

    match parts.as_slice() {
        [maybe_col, maybe_line, rest] => {
            if let (Ok(line), Ok(col)) = (maybe_line.parse::<usize>(), maybe_col.parse::<usize>()) {
                let path_str = if has_prefix {
                    format!("{}{}", &input_no_msg[..search_start], rest)
                } else {
                    rest.to_string()
                };
                return FileLocation {
                    path: PathBuf::from(path_str),
                    line: Some(line),
                    column: Some(col),
                    message,
                    ..empty
                };
            }
        }
        [maybe_line, rest] => {
            if let Ok(line) = maybe_line.parse::<usize>() {
                let path_str = if has_prefix {
                    format!("{}{}", &input_no_msg[..search_start], rest)
                } else {
                    rest.to_string()
                };
                return FileLocation {
                    path: PathBuf::from(path_str),
                    line: Some(line),
                    message,
                    ..empty
                };
            }
        }
        _ => {}
    }

    // No valid suffix found, treat the whole thing as a path
    FileLocation {
        path: PathBuf::from(input_no_msg),
        message,
        ..empty
    }
}

/// Extract a @"message" suffix from a file location string.
/// Returns (remaining_input, optional_message).
fn extract_message_suffix(input: &str) -> (&str, Option<String>) {
    // Look for @" pattern — the message is everything between the quotes
    if let Some(at_pos) = input.rfind("@\"") {
        if input.ends_with('"') && input.len() > at_pos + 2 {
            let msg = &input[at_pos + 2..input.len() - 1];
            // Unescape \" within the message
            let msg = msg.replace("\\\"", "\"");
            return (&input[..at_pos], Some(msg));
        }
    }
    (input, None)
}

/// Parse a range location suffix like "13-16" or "13:17-21:1".
/// Returns a FileLocation if successful.
fn parse_range(location: &str, path: PathBuf, message: Option<String>) -> Option<FileLocation> {
    let parts: Vec<&str> = location.splitn(2, '-').collect();
    if parts.len() != 2 {
        return None;
    }

    let start_part = parts[0];
    let end_part = parts[1];

    // Parse start: either "L" or "L:C"
    let (start_line, start_col) = parse_line_col(start_part)?;
    // Parse end: either "EL" or "EL:EC"
    let (end_line, end_col) = parse_line_col(end_part)?;

    Some(FileLocation {
        path,
        line: Some(start_line),
        column: start_col,
        end_line: Some(end_line),
        end_column: end_col,
        message,
    })
}

/// Parse "L" or "L:C" into (line, optional_column).
fn parse_line_col(s: &str) -> Option<(usize, Option<usize>)> {
    if let Some((line_str, col_str)) = s.split_once(':') {
        let line = line_str.parse::<usize>().ok()?;
        let col = col_str.parse::<usize>().ok()?;
        Some((line, Some(col)))
    } else {
        let line = s.parse::<usize>().ok()?;
        Some((line, None))
    }
}

/// Split a remote `path[:line[:col]]` tail.  Only strips the numeric
/// suffixes — anything non-numeric keeps the full string as the path
/// (no partial stripping).  Shared between scp-style and `ssh://`
/// parsing so the two forms agree on what counts as a trailing
/// line/column.
fn parse_path_with_line_col(path_and_rest: &str) -> (String, Option<usize>, Option<usize>) {
    let parts: Vec<&str> = path_and_rest.rsplitn(3, ':').collect();
    match parts.as_slice() {
        [maybe_col, maybe_line, rest] => {
            if let (Ok(line), Ok(col)) = (maybe_line.parse::<usize>(), maybe_col.parse::<usize>()) {
                (rest.to_string(), Some(line), Some(col))
            } else {
                (path_and_rest.to_string(), None, None)
            }
        }
        [maybe_line, rest] => {
            if let Ok(line) = maybe_line.parse::<usize>() {
                (rest.to_string(), Some(line), None)
            } else {
                (path_and_rest.to_string(), None, None)
            }
        }
        _ => (path_and_rest.to_string(), None, None),
    }
}

/// Resolve the default SSH user when the `ssh://` URL omits one.
/// Uses `$USER` on Unix, `$USERNAME` on Windows.  Returns `None` when
/// neither is set — the caller treats the URL as malformed in that
/// case.
fn default_ssh_user() -> Option<String> {
    std::env::var("USER")
        .ok()
        .or_else(|| std::env::var("USERNAME").ok())
        .filter(|u| !u.is_empty())
}

/// Parse the part of an `ssh://` URL after the `ssh://` prefix.
/// `default_user` fills in when the URL omits `user@` (normally
/// `default_ssh_user()`; injected so tests don't depend on the
/// runner's environment).  Returns a human-readable reason for any
/// shape we don't recognise (missing `/path`, empty host, bad port,
/// missing user with no fallback) — the caller reports it as a hard
/// error, never as a silent local-path fallback (#2221).
fn parse_ssh_url_rest(rest: &str, default_user: Option<&str>) -> Result<RemoteLocation, String> {
    // Authority and path are separated by the first `/`.  Missing
    // slash means no path, which we reject — consistent with the
    // scp-style branch that requires a non-empty path component.
    let (authority, path_and_rest) = rest
        .split_once('/')
        .filter(|(_, path)| !path.is_empty())
        .ok_or_else(|| {
            "missing remote path (expected ssh://[user@]host[:port]/path)".to_string()
        })?;

    // Optional `user@` prefix on the authority.
    let (user, host_and_port) = match authority.split_once('@') {
        Some((u, rest)) if !u.is_empty() && !u.contains(' ') => (u.to_string(), rest),
        Some(_) => return Err("empty or invalid user before '@'".to_string()),
        None => match default_user {
            Some(u) => (u.to_string(), authority),
            None => {
                return Err("no user given and neither $USER nor $USERNAME is set; \
                     specify one explicitly (ssh://user@host/path)"
                    .to_string());
            }
        },
    };

    // Optional `:port` on the host.
    let (host, port) = match host_and_port.rsplit_once(':') {
        Some((h, p)) => {
            let parsed_port = p
                .parse::<u16>()
                .map_err(|_| format!("invalid port {:?}", p))?;
            (h, Some(parsed_port))
        }
        None => (host_and_port, None),
    };

    if host.is_empty() || host.contains(' ') {
        return Err("empty or invalid host".to_string());
    }

    let (path_tail, line, column) = parse_path_with_line_col(path_and_rest);
    // URL paths are always absolute (we consumed exactly one `/`
    // between authority and path).  Re-add it so callers see the
    // same absolute path they'd get from `ssh://host/etc/hosts`.
    let path = format!("/{}", path_tail);

    Ok(RemoteLocation {
        user,
        host: host.to_string(),
        port,
        path,
        line,
        column,
    })
}

/// Render a `RemoteLocation` back into the canonical `ssh://` URL
/// form (no line/column — that's per-file metadata, not part of the
/// authority).  Used to forward a client-side remote spec to the
/// detached daemon via `spawn_server_detached`.
fn remote_location_to_ssh_url(remote: &RemoteLocation) -> String {
    // Paths on the remote are absolute by convention; if someone
    // gave us a relative one (scp-style allows this) preserve it by
    // dropping any leading `/` duplication.
    let path = remote.path.trim_start_matches('/');
    match remote.port {
        Some(port) => format!("ssh://{}@{}:{}/{}", remote.user, remote.host, port, path),
        None => format!("ssh://{}@{}/{}", remote.user, remote.host, path),
    }
}

/// Scan CLI `files` for remote specs.  Returns `Ok(Some(url))` when
/// every remote entry agrees on user/host/port (passed as
/// `--ssh-url` to the detached daemon), `Ok(None)` when no file is
/// remote, or an error when files straddle hosts.  The check mirrors
/// `initialize_app` in standalone mode so both entry points reject
/// the same bad inputs with the same message.
fn extract_ssh_url_from_files(files: &[String]) -> AnyhowResult<Option<String>> {
    let parsed: Vec<ParsedLocation> = files
        .iter()
        .filter(|f| *f != "-")
        .map(|f| parse_location(f))
        .collect::<AnyhowResult<Vec<_>>>()?;

    let remotes: Vec<&RemoteLocation> = parsed
        .iter()
        .filter_map(|loc| match loc {
            ParsedLocation::Remote(r) => Some(r),
            ParsedLocation::Local(_) => None,
        })
        .collect();

    if remotes.is_empty() {
        return Ok(None);
    }

    let first = remotes[0];
    for r in &remotes[1..] {
        if r.user != first.user || r.host != first.host || r.port != first.port {
            anyhow::bail!(
                "Cannot open files from multiple remote hosts. First: {}@{}, found: {}@{}",
                first.user,
                first.host,
                r.user,
                r.host
            );
        }
    }
    if parsed
        .iter()
        .any(|loc| matches!(loc, ParsedLocation::Local(_)))
    {
        anyhow::bail!(
            "Cannot mix local and remote files. Use either local paths or remote paths (ssh:// or user@host:path)."
        );
    }

    Ok(Some(remote_location_to_ssh_url(first)))
}

/// The paths of remote `files` (`user@host:path`, `ssh://…`) on their host,
/// which a daemon whose authority is that host opens. Parse errors were
/// already surfaced by [`extract_ssh_url_from_files`].
fn remote_paths(files: &[String]) -> Vec<String> {
    files
        .iter()
        .filter_map(|f| match parse_location(f) {
            Ok(ParsedLocation::Remote(r)) => Some(r.path),
            _ => None,
        })
        .collect()
}

/// The folder a remote launch works in, on its host: `path` when it is a
/// folder there, else the folder holding it (a file's, or one that is not
/// there yet). That folder is the project: its trust is recorded for it on
/// that host, and its language servers and programs run in it. A relative
/// path is resolved on the host, where it means something.
fn remote_working_dir(
    fs: &dyn fresh::model::filesystem::FileSystem,
    path: &str,
) -> std::path::PathBuf {
    let given = std::path::PathBuf::from(path);
    // A relative path is the host's home's (as `ssh host:path` reads it),
    // also for a file that is not there yet.
    let given = match fs.home_dir() {
        Ok(home) if given.is_relative() => home.as_path().join(&given),
        _ => given,
    };
    if let Ok(real) = fs.canonicalize(given.as_host()) {
        let real = real.as_path().to_path_buf();
        if fs.is_dir(real.as_host()).unwrap_or(false) {
            return real;
        }
        if let Some(dir) = real.parent().filter(|d| !d.as_os_str().is_empty()) {
            return dir.to_path_buf();
        }
    }
    // Not there yet: the folder that will hold it, resolved there when it
    // is.
    match given.parent().filter(|d| !d.as_os_str().is_empty()) {
        Some(dir) => fs
            .canonicalize(dir.as_host())
            .map(|p| p.as_path().to_path_buf())
            .unwrap_or_else(|_| dir.to_path_buf()),
        None => given,
    }
}

/// Parse a standalone `ssh://…` URL passed via the internal
/// `--ssh-url` flag.  Accepts only the URL form (not scp-style) and
/// the URL must carry a path; anything else is a hard error because
/// this input comes from our own `spawn_server_detached` and a
/// malformed URL there means we corrupted it on the way over.
fn parse_ssh_url_arg(url: &str) -> AnyhowResult<RemoteLocation> {
    let rest = url
        .strip_prefix("ssh://")
        .ok_or_else(|| anyhow::anyhow!("--ssh-url expects an ssh:// URL, got {:?}", url))?;
    parse_ssh_url_rest(rest, default_ssh_user().as_deref()).map_err(|reason| {
        anyhow::anyhow!(
            "--ssh-url is not a valid ssh:// URL ({}): {:?}",
            reason,
            url
        )
    })
}

/// Parse a location that may be local, scp-style remote, or an
/// `ssh://` URL.
///
/// Accepted forms:
/// - local: `file`, `file:line`, `file:line:col`
/// - scp-style remote: `user@host:path[:line[:col]]`
/// - URL-style remote: `ssh://[user@]host[:port]/path[:line[:col]]`
///
/// When `ssh://` omits the user, the current login name (`$USER` /
/// `$USERNAME`) is used.  The URL form is the only way to pass a
/// port.  The path must be non-empty in both remote forms.
///
/// The `ssh://` scheme is claimed exclusively: a malformed `ssh://`
/// argument is a hard error, never a local-path fallback.  Silently
/// opening a local buffer named `ssh://host/...` hid the failure and
/// invited saving to a bogus local path (#2221).  A genuine local
/// file whose name starts with `ssh://` can still be opened as
/// `./ssh://...`.
fn parse_location(input: &str) -> AnyhowResult<ParsedLocation> {
    parse_location_with_default_user(input, default_ssh_user().as_deref())
}

/// `parse_location` with the `$USER`/`$USERNAME` fallback injected,
/// so tests can pin it without mutating the process environment.
fn parse_location_with_default_user(
    input: &str,
    default_user: Option<&str>,
) -> AnyhowResult<ParsedLocation> {
    if let Some(rest) = input.strip_prefix("ssh://") {
        return match parse_ssh_url_rest(rest, default_user) {
            Ok(loc) => Ok(ParsedLocation::Remote(loc)),
            Err(reason) => Err(anyhow::anyhow!(
                "invalid ssh:// URL {:?}: {}. \
                 To open a local file with this name, prefix it with ./",
                input,
                reason
            )),
        };
    }

    // scp-style: user@host:path. Must have @ before the first : to
    // count as remote (skips Windows drive letters like `C:\...`).
    if let Some(at_pos) = input.find('@') {
        let user = &input[..at_pos];
        let after_at = &input[at_pos + 1..];

        if let Some(colon_pos) = after_at.find(':') {
            let host = &after_at[..colon_pos];
            let path_and_rest = &after_at[colon_pos + 1..];

            if !user.is_empty()
                && !host.is_empty()
                && !user.contains(' ')
                && !host.contains(' ')
                && !path_and_rest.is_empty()
            {
                let (path, line, column) = parse_path_with_line_col(path_and_rest);

                return Ok(ParsedLocation::Remote(RemoteLocation {
                    user: user.to_string(),
                    host: host.to_string(),
                    port: None,
                    path,
                    line,
                    column,
                }));
            }
        }
    }

    // Not a remote path, parse as local
    Ok(ParsedLocation::Local(parse_file_location(input)))
}

/// Holds resources needed for remote editing (kept alive for duration of session)
struct RemoteSession {
    /// The SSH connection - dropping this closes the connection
    _connection: remote::SshConnection,
    /// Tokio runtime for async operations
    _runtime: tokio::runtime::Runtime,
    /// Background reconnect task handle - dropping this aborts the task
    _reconnect_handle: tokio::task::JoinHandle<()>,
}

/// Bundle of the startup authority plus any resources that must stay
/// alive for the duration of the session (currently only the SSH
/// connection handle and its reconnect task).
struct StartupAuthority {
    authority: fresh::services::authority::Authority,
    /// What keeps the session's connection alive (SSH, or a workspace
    /// server).
    remote_session: Option<Box<dyn std::any::Any + Send>>,
}

/// Pick the startup authority. Per principle 6, defaults to
/// `Authority::local()`; SSH CLI form constructs the remote authority
/// directly. Devcontainer attach is no longer a core startup concern —
/// the TS plugin handles it post-boot via `editor.setAuthority(...)`.
fn create_startup_authority(
    remote_info: &Option<RemoteLocation>,
    trust: &std::sync::Arc<fresh::services::workspace_trust::WorkspaceTrust>,
    env: &std::sync::Arc<fresh::services::env_provider::EnvProvider>,
) -> AnyhowResult<StartupAuthority> {
    if let Some(remote) = remote_info {
        connect_remote(remote, trust, env)
    } else {
        Ok(StartupAuthority {
            authority: fresh::services::authority::Authority::local(trust.clone(), env.clone()),
            remote_session: None,
        })
    }
}

/// Reach the workspace server at `addr` and open, on its machine, the
/// folder this launch names: the one directory given, else the current
/// directory (the server is usually on this machine, so the path means the
/// same there).
fn connect_workspace_server(
    addr: &str,
    file_locations: &[FileLocation],
    trust: &std::sync::Arc<fresh::services::workspace_trust::WorkspaceTrust>,
    env: &std::sync::Arc<fresh::services::env_provider::EnvProvider>,
) -> AnyhowResult<StartupAuthority> {
    let cwd = std::env::current_dir().context("no current directory")?;
    let root = match file_locations {
        [one] if one.path.is_dir() => cwd.join(&one.path),
        _ => cwd,
    };
    eprintln!(
        "Connecting to the workspace server at {addr} for {}...",
        root.display()
    );
    let (authority, keepalive) =
        fresh::workspace_server::editor_client::connect(addr, &root, trust.clone(), env.clone())
            .with_context(|| format!("cannot use the workspace server at {addr}"))?;
    Ok(StartupAuthority {
        authority,
        remote_session: Some(Box::new(keepalive)),
    })
}

/// Establish SSH connection to remote host and return `Authority::ssh`.
fn connect_remote(
    remote: &RemoteLocation,
    trust: &std::sync::Arc<fresh::services::workspace_trust::WorkspaceTrust>,
    env: &std::sync::Arc<fresh::services::env_provider::EnvProvider>,
) -> AnyhowResult<StartupAuthority> {
    // Create a Tokio runtime for the SSH connection
    let rt = tokio::runtime::Runtime::new()
        .context("Failed to create Tokio runtime for remote connection")?;

    let connection_params = remote::ConnectionParams {
        user: Some(remote.user.clone()),
        host: remote.host.clone(),
        port: remote.port,
        identity_file: None,
        extra_args: Vec::new(),
    };

    match remote.port {
        Some(port) => eprintln!(
            "Connecting via SSH to {}@{}:{}...",
            remote.user, remote.host, port
        ),
        None => eprintln!("Connecting via SSH to {}@{}...", remote.user, remote.host),
    }

    // Establish SSH connection (this is async, so we block on it)
    tracing::debug!(
        user = %remote.user,
        host = %remote.host,
        port = ?remote.port,
        "connect_remote: dialing SSH connection"
    );
    let connection = rt
        .block_on(remote::SshConnection::connect(connection_params))
        .context(format!(
            "Failed to connect to remote host {}@{}",
            remote.user, remote.host
        ))?;
    tracing::debug!("connect_remote: SSH connection established");

    let connection_string = connection.connection_string();
    let channel = connection.channel();
    let reconnect_params = connection.params().clone();

    tracing::info!("Connected to remote host: {}", connection_string);

    tracing::debug!("connect_remote: building remote filesystem + spawners");
    let filesystem = std::sync::Arc::new(remote::RemoteFileSystem::new(
        channel.clone(),
        connection_string,
    ));
    let process_spawner = std::sync::Arc::new(remote::RemoteProcessSpawner::new(
        channel.clone(),
        env.clone(),
        trust.clone(),
    ));
    // LSP and other long-running servers run on the remote host: each gets
    // its own `ssh user@host …` subprocess (see RemoteLongRunningSpawner),
    // rather than the old host-local fallback. Both remote spawners apply the
    // live env provider, captured on the remote host.
    let long_running_spawner = std::sync::Arc::new(remote::RemoteLongRunningSpawner::new(
        reconnect_params.clone(),
        env.clone(),
        trust.clone(),
    ));

    // Spawn background reconnect task on the runtime.
    // We need a runtime context for tokio::spawn inside spawn_reconnect_task.
    tracing::debug!("connect_remote: spawning background reconnect task");
    let reconnect_handle = {
        let _guard = rt.enter();
        remote::spawn_reconnect_task(channel, reconnect_params.clone())
    };
    tracing::debug!("connect_remote: remote authority assembled");

    // SSH authority: leave the display label empty so the status bar
    // falls back to `filesystem.remote_connection_info()`, which knows
    // how to annotate the disconnect state.
    Ok(StartupAuthority {
        authority: fresh::services::authority::Authority::ssh(
            filesystem,
            process_spawner,
            long_running_spawner,
            &reconnect_params,
            Some(remote.path.as_str()),
            trust.clone(),
            env.clone(),
        ),
        remote_session: Some(Box::new(RemoteSession {
            _connection: connection,
            _runtime: rt,
            _reconnect_handle: reconnect_handle,
        })),
    })
}

/// Which locale the UI should use: CLI `--locale` first, then `locale` from
/// the config, then `None` — which leaves `i18n::init_with_config` to detect
/// from `LC_ALL`/`LC_MESSAGES`/`LANG`.
///
/// One function rather than the expression written out per entry point.
/// Every process that renders the UI has to make this decision — the
/// standalone editor in `initialize_app`, the daemon in
/// `run_server_command` — and #3149 was precisely a path that reached the
/// UI without making it. Anything new that boots an editor should call this
/// rather than re-derive the precedence.
fn resolve_locale_override<'a>(args: &'a Args, config: &'a config::Config) -> Option<&'a str> {
    args.locale.as_deref().or(config.locale.as_option())
}

/// `--locale` is a choice, not a one-off: one Fresh has a translation for
/// becomes the configured `locale`, in memory and in the config file, so the
/// next start without the flag comes up in the same language — as choosing
/// it from Select Locale would. An unknown code is used for this run only
/// (falling back as `init_with_config` does) and written nowhere; one the
/// config already names writes nothing.
fn adopt_cli_locale(
    args: &Args,
    config: &mut config::Config,
    dirs: &fresh::config_io::DirectoryContext,
    working_dir: &std::path::Path,
) {
    let Some(locale) = args
        .locale
        .as_deref()
        .and_then(fresh::i18n::supported_locale)
    else {
        return;
    };
    if config.locale.as_option() == Some(locale) {
        return;
    }
    config.locale = config::LocaleName(Some(locale.to_string()));
    if let Err(e) = fresh::app::persist_locale(dirs.clone(), working_dir, locale) {
        tracing::warn!("Could not save --locale {locale} to the config: {e}");
    }
}

fn initialize_app(args: &Args) -> AnyhowResult<SetupState> {
    let log_file = args
        .log_file
        .clone()
        .unwrap_or_else(fresh::services::log_dirs::main_log_path);
    let tracing_handles = tracing_setup::init_global(&log_file);

    // Clean up stale log files from dead processes on startup
    fresh::services::log_dirs::cleanup_stale_logs();

    tracing::info!(
        "Editor starting (v{} {})",
        env!("CARGO_PKG_VERSION"),
        env!("FRESH_GIT_HASH")
    );

    signal_handler::install_signal_handlers();
    tracing::info!("Signal handlers installed");

    let original_hook = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |panic| {
        // Caught where it happens, as an error (a decoder fed a bad image):
        // the editor goes on, so its terminal is left as it is.
        if fresh::services::contained_panic::is_contained() {
            tracing::error!("contained panic: {panic}");
            return;
        }
        terminal_modes::emergency_cleanup();
        original_hook(panic);
    }));

    // **Whatever is on stdin is input, never keystrokes.** `--stdin` and a
    // `-` among the files ask for it explicitly; a bare `fresh` with stdin
    // redirected means the same thing (#3252), since it is the only input
    // there is. That launch used to fall between the cases — `fresh -` reads
    // stdin, a bare `fresh` on a terminal goes to the orchestrator — and kept
    // the redirect on fd 0: its bytes reached the key decoder as keystrokes,
    // and once a pipe's writer closed, `poll` reported `POLLHUP` immediately
    // and forever, without `POLLIN`, which `services::tty_input::poll_readable`
    // reads as a timeout. The editor spun on a full core and never saw another
    // key, Ctrl+Q included.
    //
    // File arguments say what to open, so they leave stdin unread — but that
    // launch had the same dead fd 0 and spun the same way, so it still has to
    // take the terminal; it just has no buffer to make of stdin. Replacing
    // fd 0 drops the last read end, so a writer still filling the pipe gets
    // SIGPIPE rather than blocking on a pipe nobody will read.
    //
    // Only "is stdin the terminal" is asked, so a redirect from a file or
    // `/dev/null` counts too: each left the same unreadable fd 0, and none is
    // a source of keys.
    //
    // All of this runs BEFORE raw mode is enabled: once it is, stdin is the
    // editor's source of terminal events. The reading path streams stdin into
    // the spool on a background thread, so the editor starts while data is
    // still arriving.
    let stdin_asked_for = args.stdin || args.files.iter().any(|f| f == "-");
    let stdin_stream = if stdin_is_terminal() {
        if stdin_asked_for {
            eprintln!("Error: --stdin or \"-\" specified but stdin is a terminal (no piped data)");
            anyhow::bail!(io::Error::new(
                io::ErrorKind::InvalidInput,
                "No data piped to stdin",
            ));
        }
        None
    } else if stdin_asked_for || args.files.is_empty() {
        tracing::info!("Starting background stdin streaming");
        match start_stdin_streaming() {
            Ok(stream_state) => {
                tracing::info!(
                    "Stdin streaming started, spool: {:?}",
                    stream_state.spool.path()
                );
                Some(stream_state)
            }
            Err(e) => {
                eprintln!("Error: Failed to start stdin streaming: {}", e);
                return Err(e);
            }
        }
    } else {
        // Nothing reads stdin here, so it is simply replaced. This fails the
        // launch exactly as the reading path does, and for the same reason:
        // with no controlling terminal there is nowhere to read keys from.
        // Reporting it here is what makes the failure legible — crossterm
        // opens `/dev/tty` itself a moment later in `TerminalModes`, so a
        // launch that carried on regardless still died, just with a bare
        // "No such device or address" naming nothing.
        reopen_stdin_from_tty()?;
        tracing::info!("Reopened stdin from the terminal (file arguments given)");
        None
    };

    // Determine working directory early for config loading
    // Filter out "-" from files list since it's handled via stdin_stream
    // Parse locations which may be local or remote (user@host:path)
    let parsed_locations: Vec<ParsedLocation> = args
        .files
        .iter()
        .filter(|f| *f != "-")
        .map(|f| parse_location(f))
        .collect::<AnyhowResult<Vec<_>>>()?;

    // Check for remote locations - for now, collect them separately
    let remote_locations: Vec<&RemoteLocation> = parsed_locations
        .iter()
        .filter_map(|loc| match loc {
            ParsedLocation::Remote(r) => Some(r),
            ParsedLocation::Local(_) => None,
        })
        .collect();

    // If there are remote locations, validate they're all on the same host
    let remote_info: Option<RemoteLocation> = if !remote_locations.is_empty() {
        let first = remote_locations[0];
        for r in &remote_locations[1..] {
            if r.user != first.user || r.host != first.host {
                anyhow::bail!(
                    "Cannot open files from multiple remote hosts. \
                     First: {}@{}, found: {}@{}",
                    first.user,
                    first.host,
                    r.user,
                    r.host
                );
            }
        }
        // Check that there are no local files mixed with remote
        let has_local = parsed_locations
            .iter()
            .any(|loc| matches!(loc, ParsedLocation::Local(_)));
        if has_local {
            anyhow::bail!(
                "Cannot mix local and remote files. Use either local paths or remote paths (user@host:path)."
            );
        }
        Some(first.clone())
    } else {
        None
    };

    // Convert to FileLocation for downstream code
    let file_locations: Vec<FileLocation> = parsed_locations
        .into_iter()
        .map(|loc| match loc {
            ParsedLocation::Local(fl) => fl,
            ParsedLocation::Remote(rl) => FileLocation {
                path: PathBuf::from(&rl.path),
                line: rl.line,
                column: rl.column,
                end_line: None,
                end_column: None,
                message: None,
            },
        })
        .collect();

    // Pick the startup authority. Per principle 6, this is `local()`
    // by default; SSH CLI form swaps in `Authority::ssh(...)` here.
    // Devcontainer detection is intentionally NOT done here — it moved
    // into the devcontainer TS plugin so container attach runs
    // post-boot (see `plugins/devcontainer.ts` and principle 8).
    // Workspace Trust is born here — before the startup authority — so the
    // same Arc backs the authority's spawners and the server. Rootless for
    // now (rootless ⇒ allows everything, and nothing spawns yet); it's
    // re-anchored to the working dir + persisted level once those are known
    // below.
    let workspace_trust =
        std::sync::Arc::new(fresh::services::workspace_trust::WorkspaceTrust::new(
            None,
            fresh::services::workspace_trust::TrustLevel::Restricted,
        ));
    // Env provider is born alongside trust (inactive until the env-manager
    // plugin activates one via setEnv), shared into the authority's spawners.
    let env_provider = std::sync::Arc::new(fresh::services::env_provider::EnvProvider::inactive());

    tracing::info!("Building startup authority...");
    let StartupAuthority {
        authority,
        remote_session,
    } = match args.workspace_server.as_deref() {
        Some(addr) => {
            connect_workspace_server(addr, &file_locations, &workspace_trust, &env_provider)?
        }
        None => create_startup_authority(&remote_info, &workspace_trust, &env_provider)?,
    };
    tracing::info!("Startup authority ready");

    let mut working_dir = None;
    let mut show_file_explorer = false;

    // Only set working_dir if exactly one parameter is passed and it's a directory
    if file_locations.len() == 1 {
        if let Some(first_loc) = file_locations.first() {
            // Use the filesystem to check if path is a directory
            // This works for both local and remote paths
            let is_directory = authority
                .filesystem
                .is_dir(first_loc.path.as_host())
                .unwrap_or(false);
            if is_directory {
                working_dir = Some(first_loc.path.clone());
                show_file_explorer = true;
            }
        }
    }
    let dir_context = fresh::config_io::DirectoryContext::from_system()?;
    // The program's workspace server, from the start: the launch reads the
    // registry through it, and the editor is its client.
    let workspace_server =
        fresh::workspace_server::editor_client::start_server(&dir_context.data_dir);
    // A bare `fresh` that did not go to the daemon opens where the daemon
    // would have: see `bare_launch_dir`.
    if remote_info.is_none() && is_bare_terminal_launch() {
        let cwd = std::env::current_dir()?;
        let dir = bare_launch_dir(&dir_context, &workspace_server, cwd.clone());
        if dir != cwd {
            working_dir = Some(dir);
        }
    }

    // Load config using the layered config system
    // For remote editing, use current local dir for config (remote doesn't have our config)
    tracing::info!("Loading config...");
    let effective_working_dir = if remote_info.is_some() {
        std::env::current_dir().unwrap_or_default()
    } else {
        working_dir
            .as_ref()
            .cloned()
            .unwrap_or_else(|| std::env::current_dir().unwrap_or_default())
    };

    // An explicit `--config` file overrides the layered system, and is then
    // where saves go (#3851): the returned context records it.
    let (mut config, config_dir_context) = match config::Config::load_for_startup(
        dir_context,
        args.config.as_deref(),
        &effective_working_dir,
    ) {
        Ok(loaded) => loaded,
        Err(e) => {
            if let Some(config_path) = &args.config {
                eprintln!(
                    "Error: Failed to load config from {}: {}",
                    config_path.display(),
                    e
                );
            }
            anyhow::bail!(io::Error::new(io::ErrorKind::InvalidData, e.to_string()));
        }
    };

    tracing::info!("Config loaded");

    // Re-anchor trust to this project now that the working dir is known, and
    // the user's config file with its default trust level (`--config`).
    // `store_for_workspace` keys a linked git worktree on the repo that owns
    // it, so every checkout of one repository shares a single decision. A
    // remote session's project is the folder on the host (`user@host:path`),
    // kept for that host — not the local directory `fresh` was run from,
    // which only the config is read from.
    // A remote file's project is the folder holding it there, which the
    // editor works in too, so the trust it records later
    // (`anchor_workspace_trust`) is this one.
    let trust_root = match &remote_info {
        Some(remote) => {
            let dir = remote_working_dir(authority.filesystem.as_ref(), &remote.path);
            working_dir = Some(dir.clone());
            dir
        }
        None => effective_working_dir.clone(),
    };
    fresh::services::workspace_trust::anchor(
        &workspace_trust,
        &config_dir_context,
        authority.filesystem.as_ref(),
        &trust_root,
    );
    // Attach the project's env recipe store and, when trusted, re-enter the
    // env the user previously activated — so the editor boots already in it
    // and the env-manager plugin's auto-activation finds nothing to do
    // (no setEnv → restart flicker on a re-open, issue #2280).
    env_provider.set_store(
        Some(fresh::services::env_provider::EnvStore::for_project_dir(
            &fresh::config_io::DirectoryContext::project_state_dir_at(
                &config_dir_context.data_dir,
                authority.filesystem.trust_place(),
                &trust_root,
            ),
        )),
        workspace_trust.level() == fresh::services::workspace_trust::TrustLevel::Trusted,
    );
    config.apply_runtime_flags();

    // CLI flag overrides config
    if args.no_upgrade_check {
        config.check_for_updates = false;
    }

    // Initialize i18n with locale: CLI arg > config > environment
    // This ensures menu defaults are created with the correct translations
    adopt_cli_locale(
        args,
        &mut config,
        &config_dir_context,
        &effective_working_dir,
    );
    fresh::i18n::init_with_config(resolve_locale_override(args, &config));

    // Enable terminal modes (raw mode, alternate screen, mouse capture, etc.)
    // This checks support for each mode and tracks what was enabled
    let keyboard_config = KeyboardConfig::from_editor_config(&config.editor);
    // Before the setup, which tells the terminal who reorders bidi text.
    terminal_modes::set_bidi_reordering(config.editor.bidi_reordering);
    tracing::info!("Enabling terminal modes...");
    let terminal_modes = TerminalModes::enable(Some(&keyboard_config))?;
    tracing::info!("Terminal modes enabled");

    #[cfg(target_os = "linux")]
    tracing::info!("Connecting to GPM...");
    #[cfg(target_os = "linux")]
    let gpm_client = match GpmClient::connect() {
        Ok(client) => client,
        Err(e) => {
            tracing::warn!("Failed to connect to GPM: {}", e);
            None
        }
    };
    #[cfg(not(target_os = "linux"))]
    let gpm_client: Option<()> = None;

    if gpm_client.is_some() {
        tracing::info!("Using GPM for mouse capture");
    } else {
        tracing::info!("GPM not in use");
    }

    // Set cursor style from config
    use crossterm::ExecutableCommand;
    // Best-effort cursor style set
    #[allow(clippy::let_underscore_must_use)]
    let _ = stdout().execute(config.editor.cursor_style.to_crossterm_style());
    tracing::info!("Set cursor style to {:?}", config.editor.cursor_style);

    tracing::info!("Initializing terminal backend...");
    let backend = ratatui::backend::CrosstermBackend::new(stdout());
    let mut terminal = Terminal::new(backend)?;
    terminal.clear()?;
    tracing::info!("Terminal backend ready");

    let size = terminal.size()?;
    tracing::info!("Terminal size: {}x{}", size.width, size.height);

    tracing::info!("Loading directory context...");
    let dir_context = config_dir_context;
    tracing::info!("Directory context loaded");
    let current_working_dir = working_dir;

    // Load key translator for input calibration
    tracing::info!("Loading key translator...");
    let key_translator = match KeyTranslator::load_from_config_dir(&dir_context.config_dir) {
        Ok(translator) => translator,
        Err(e) => {
            tracing::warn!("Failed to load key calibration: {}", e);
            KeyTranslator::new()
        }
    };

    tracing::info!("Key translator loaded, returning SetupState");
    Ok(SetupState {
        config,
        tracing_handles,
        terminal,
        terminal_size: (size.width, size.height),
        file_locations,
        show_file_explorer,
        dir_context,
        workspace_server,
        current_working_dir,
        stdin_stream,
        key_translator,
        gpm_client,
        terminal_modes,
        authority,
        _remote_session: remote_session,
    })
}

#[cfg_attr(not(target_os = "linux"), allow(unused_variables))]
fn run_editor_iteration(
    editor: &mut Editor,
    workspace_enabled: bool,
    terminal: &mut Terminal<ratatui::backend::CrosstermBackend<io::Stdout>>,
    key_translator: &KeyTranslator,
    #[cfg(target_os = "linux")] gpm_client: &Option<GpmClient>,
    terminal_modes: &mut TerminalModes,
) -> AnyhowResult<IterationOutcome> {
    #[cfg(target_os = "linux")]
    let loop_result = run_event_loop(
        editor,
        terminal,
        workspace_enabled,
        key_translator,
        gpm_client,
        terminal_modes,
    );
    #[cfg(not(target_os = "linux"))]
    let loop_result = run_event_loop(
        editor,
        terminal,
        workspace_enabled,
        key_translator,
        terminal_modes,
    );

    if let Err(e) = editor.end_recovery_session() {
        tracing::warn!("Failed to end recovery session: {}", e);
    }

    let update_result = editor.get_update_result().cloned();

    Ok(IterationOutcome {
        loop_result,
        update_result,
    })
}

/// Check a plugin by bundling it and printing the output
#[cfg(feature = "plugins")]
fn check_plugin_bundle(plugin_path: &std::path::Path) -> AnyhowResult<()> {
    use fresh_plugin_runtime::fresh_parser_js::{
        bundle_module, has_es_module_syntax, transpile_typescript,
    };

    eprintln!("Checking plugin: {}", plugin_path.display());

    // Read the source
    let source = std::fs::read_to_string(plugin_path)
        .with_context(|| format!("Failed to read plugin file: {}", plugin_path.display()))?;

    eprintln!("Source length: {} bytes", source.len());

    // Check if it needs bundling
    if has_es_module_syntax(&source) {
        eprintln!("Plugin has ES module syntax, bundling...\n");

        match bundle_module(plugin_path) {
            Ok(bundled) => {
                eprintln!("=== BUNDLED OUTPUT ({} bytes) ===\n", bundled.len());
                println!("{}", bundled);
                eprintln!("\n=== END BUNDLED OUTPUT ===");
            }
            Err(e) => {
                eprintln!("ERROR bundling plugin: {}", e);
                return Err(e);
            }
        }
    } else {
        eprintln!("Plugin has no ES module syntax, transpiling directly...\n");

        let filename = plugin_path.to_str().unwrap_or("plugin.ts");
        match transpile_typescript(&source, filename) {
            Ok(transpiled) => {
                eprintln!("=== TRANSPILED OUTPUT ({} bytes) ===\n", transpiled.len());
                println!("{}", transpiled);
                eprintln!("\n=== END TRANSPILED OUTPUT ===");
            }
            Err(e) => {
                eprintln!("ERROR transpiling plugin: {}", e);
                return Err(e);
            }
        }
    }

    Ok(())
}

/// `fresh --cmd init check` — syntax-check ~/.config/fresh/init.ts via oxc.
/// Exits 0 if the file is absent or parses cleanly, 1 on any parse error.
fn init_check_command() -> AnyhowResult<()> {
    let dir_context = fresh::config_io::DirectoryContext::from_system()
        .context("failed to resolve config directory")?;
    let report = fresh::init_script::check(&dir_context.config_dir);

    let path_display = report.path.display();
    if report.ok {
        if report.diagnostics.is_empty() {
            // File may or may not exist — either way, nothing to complain about.
            println!("init.ts: ok ({path_display})");
        } else {
            // Warnings without errors. Still exit 0.
            for d in &report.diagnostics {
                eprintln!(
                    "{path_display}:{}:{}  warning  {}",
                    d.line, d.column, d.message
                );
            }
        }
        return Ok(());
    }

    for d in &report.diagnostics {
        let tag = match d.severity {
            fresh::init_script::CheckSeverity::Error => "error",
            fresh::init_script::CheckSeverity::Warning => "warning",
        };
        eprintln!(
            "{path_display}:{}:{}  {tag}  {}",
            d.line, d.column, d.message
        );
    }
    let errors = report
        .diagnostics
        .iter()
        .filter(|d| d.severity == fresh::init_script::CheckSeverity::Error)
        .count();
    eprintln!(
        "\n{errors} error{}. init.ts will not be evaluated until fixed.",
        if errors == 1 { "" } else { "s" }
    );
    std::process::exit(1);
}

/// Initialize a new Fresh package (plugin, theme, or language pack)
fn init_package_command(package_type: Option<String>) -> AnyhowResult<()> {
    use std::io::{BufRead, Write};

    let stdin = std::io::stdin();
    let mut stdout = std::io::stdout();

    // Helper to prompt for input. End of input (stdin closed or redirected
    // from an empty file) ends the command with an error: read as an empty
    // answer, it re-prompted forever (#3793).
    let mut prompt = |msg: &str| -> String {
        print!("{}", msg);
        // Best-effort flush for interactive prompt
        #[allow(clippy::let_underscore_must_use)]
        let _ = stdout.flush();
        let mut input = String::new();
        match stdin.lock().read_line(&mut input) {
            Ok(0) | Err(_) => {
                println!();
                eprintln!("Error: no input (stdin is closed); nothing was created.");
                std::process::exit(1);
            }
            Ok(_) => input.trim().to_string(),
        }
    };

    if matches!(package_type.as_deref(), Some("-h" | "--help" | "help")) {
        println!("Usage: fresh --cmd init [plugin|theme|language]\n");
        println!("Creates a new package folder in the current directory, asking for");
        println!("its name and details. Without a type, asks which kind to create.");
        return Ok(());
    }

    println!("Fresh Package Initializer");
    println!("=========================\n");

    // Determine package type
    let pkg_type = match package_type.as_deref() {
        Some("plugin") | Some("p") => "plugin",
        Some("theme") | Some("t") => "theme",
        Some("language") | Some("lang") | Some("l") => "language",
        Some(other) => {
            eprintln!(
                "Unknown package type '{}'. Valid types: plugin, theme, language",
                other
            );
            std::process::exit(1);
        }
        None => {
            println!("Package types:");
            println!("  1. plugin   - Extend Fresh with custom commands and functionality");
            println!("  2. theme    - Custom color schemes and styling");
            println!("  3. language - Syntax highlighting, LSP, and language configuration\n");

            loop {
                let choice = prompt("Select type (1/2/3 or plugin/theme/language): ");
                match choice.as_str() {
                    "1" | "plugin" | "p" => break "plugin",
                    "2" | "theme" | "t" => break "theme",
                    "3" | "language" | "lang" | "l" => break "language",
                    "" => {
                        eprintln!("Please select a package type.");
                    }
                    _ => {
                        eprintln!("Invalid choice. Please enter 1, 2, 3, or the type name.");
                    }
                }
            }
        }
    };

    // Get package name
    let default_name = format!("my-fresh-{}", pkg_type);
    let name = loop {
        let input = prompt(&format!("Package name [{}]: ", default_name));
        let name = if input.is_empty() {
            default_name.clone()
        } else {
            input
        };

        // Validate name (lowercase, alphanumeric, dashes)
        if name
            .chars()
            .all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '-')
            && !name.starts_with('-')
            && !name.ends_with('-')
        {
            break name;
        }
        eprintln!("Invalid name. Use lowercase letters, numbers, and dashes only.");
    };

    // Get description
    let description = prompt("Description (optional): ");

    // Get author
    let author = prompt("Author (optional): ");

    // Create directory
    let pkg_dir = PathBuf::from(&name);
    if pkg_dir.exists() {
        eprintln!("Error: Directory '{}' already exists.", name);
        std::process::exit(1);
    }

    std::fs::create_dir_all(&pkg_dir)?;

    // Generate files based on package type
    match pkg_type {
        "plugin" => create_plugin_package(&pkg_dir, &name, &description, &author)?,
        "theme" => create_theme_package(&pkg_dir, &name, &description, &author)?,
        "language" => create_language_package(&pkg_dir, &name, &description, &author)?,
        _ => unreachable!(),
    }

    println!("\nPackage '{}' created successfully!", name);
    if pkg_type == "plugin" {
        println!();
        for line in set_up_plugin_dev(&pkg_dir) {
            println!("  {line}");
        }
    }
    println!("\nNext steps:");
    println!("  1. cd {}", name);
    match pkg_type {
        "plugin" => {
            println!("  2. fresh {name}.ts");
            println!("  3. Ctrl+P, run \"Load Plugin from Buffer\"");
            println!("  4. Ctrl+P, run \"{name}: Say Hello\"");
            println!("  5. Edit, save, and run \"Load Plugin from Buffer\" again to reload");
            println!("  6. Type-check from the shell: npx tsc -p .");
            println!("\nGuide: https://getfresh.dev/docs/plugins/development/setup");
        }
        "theme" => {
            println!("  2. Edit theme.json to customize colors");
            println!("  3. Validate theme: ./validate.sh (requires: pip install jsonschema)");
            println!("  4. Try it: in Fresh, Ctrl+P, run \"Package: Install from URL\" and enter");
            println!("     this directory's full path, then run \"Select Theme\" and pick {name}");
            println!("     (reinstall from the same path to reload after an edit)");
        }
        "language" => {
            println!("  2. Edit grammars/syntax.sublime-syntax (YAML format)");
            println!("  3. Update package.json with file extensions and LSP command");
            println!("     (then set lsp.autoStart to true)");
            println!("  4. Validate manifest: ./validate.sh");
            println!("  5. Test it: in Fresh, Ctrl+P, run \"Package: Install from URL\" and enter");
            println!("     this directory's full path (or copy it to");
            println!("     ~/.config/fresh/languages/packages/{name}/ and restart Fresh)");
        }
        _ => unreachable!(),
    }
    println!("\nTo publish:");
    println!("  1. Push your package to a public Git repository");
    println!("  2. Submit a PR to: https://github.com/sinelaw/fresh-plugins-registry");
    println!("     Add your package to the appropriate registry file:");
    match pkg_type {
        "plugin" => println!("     - plugins.json"),
        "theme" => println!("     - themes.json"),
        "language" => println!("     - languages.json"),
        _ => unreachable!(),
    }
    println!("\nDocumentation: https://github.com/sinelaw/fresh-plugins-registry#readme");

    Ok(())
}

/// Write a validation script that checks package.json against the official schema
fn write_validate_script(dir: &Path) -> AnyhowResult<()> {
    let validate_sh = r#"#!/bin/bash
# Validate package.json against the official Fresh package schema
#
# Prerequisite: pip install jsonschema
curl -sSL https://raw.githubusercontent.com/sinelaw/fresh/main/scripts/validate-package.sh | bash
"#;
    write_script_file(dir, "validate.sh", validate_sh)
}

/// Write a validation script for themes (validates both package.json and theme.json)
fn write_theme_validate_script(dir: &Path) -> AnyhowResult<()> {
    let validate_sh = r#"#!/bin/bash
# Validate Fresh theme package
#
# Prerequisite: pip install jsonschema
set -e

echo "Validating package.json..."
curl -sSL https://raw.githubusercontent.com/sinelaw/fresh/main/scripts/validate-package.sh | bash

echo "Validating theme.json..."
python3 -c "
import json, jsonschema, urllib.request, sys

with open('theme.json') as f:
    data = json.load(f)

schema_url = 'https://raw.githubusercontent.com/sinelaw/fresh/main/crates/fresh-editor/plugins/schemas/theme.schema.json'
try:
    with urllib.request.urlopen(schema_url, timeout=5) as resp:
        schema = json.load(resp)
    jsonschema.validate(data, schema)
    # Fresh ignores a key it doesn't know, so a misspelled or made-up section
    # would otherwise pass: its colors just never show.
    unknown = sorted(set(data) - set(schema.get('properties', {})) - {'\$schema'})
    if unknown:
        print('✗ theme.json has keys Fresh ignores: ' + ', '.join(unknown))
        print('  Colors go in the editor, ui, search, diagnostic and syntax sections.')
        sys.exit(1)
    print('✓ theme.json is valid')
except urllib.error.URLError:
    print('⚠ Could not fetch schema (URL may not exist yet)')
except jsonschema.ValidationError as e:
    print(f'✗ Validation error: {e.message}')
    sys.exit(1)
"
"#;
    write_script_file(dir, "validate.sh", validate_sh)
}

fn write_script_file(dir: &Path, name: &str, content: &str) -> AnyhowResult<()> {
    std::fs::write(dir.join(name), content)?;

    // Make executable on Unix
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mut perms = std::fs::metadata(dir.join(name))?.permissions();
        perms.set_mode(0o755);
        std::fs::set_permissions(dir.join(name), perms)?;
    }

    Ok(())
}

fn write_package_json(
    dir: &Path,
    name: &str,
    description: &str,
    author: &str,
    pkg_type: &str,
    default_description: &str,
    fresh_section: &str,
) -> AnyhowResult<()> {
    let desc = if description.is_empty() {
        default_description
    } else {
        description
    };
    let content = format!(
        r#"{{
  "$schema": "https://raw.githubusercontent.com/sinelaw/fresh/main/crates/fresh-editor/plugins/schemas/package.schema.json",
  "name": "{name}",
  "version": "0.1.0",
  "description": "{desc}",
  "type": "{pkg_type}",
  "author": "{author}",
  "license": "MIT",
  "fresh": {fresh_section}
}}
"#
    );
    std::fs::write(dir.join("package.json"), content)?;
    Ok(())
}

fn create_plugin_package(
    dir: &Path,
    name: &str,
    description: &str,
    author: &str,
) -> AnyhowResult<()> {
    // The runtime names a plugin after its entry file, so name the file after
    // the package: every scaffold writing `plugin.ts` would make them all
    // "plugin".
    let entry = format!("{name}.ts");
    write_package_json(
        dir,
        name,
        description,
        author,
        "plugin",
        "A Fresh plugin",
        &format!(
            r#"{{
    "entry": "{entry}"
  }}"#
        ),
    )?;
    add_typescript_dev_dependency(dir)?;

    // validate.sh
    write_validate_script(dir)?;

    let handler = name.replace('-', "_");
    let plugin_ts = format!(
        r#"// Fresh plugin. Guide: https://getfresh.dev/docs/plugins/development/setup

const editor = getEditor();

// A command. Run it from the command palette (Ctrl+P).
registerHandler("{handler}_hello", () => {{
  editor.setStatus("Hello from {name}!");
}});
editor.registerCommand("{name}: Say Hello", "Show a greeting in the status bar", "{handler}_hello");

// An event handler. `args` is typed from the event name.
editor.on("buffer_activated", (args) => {{
  editor.debug(`{name}: switched to buffer ${{args.buffer_id}}`);
}});
"#
    );
    std::fs::write(dir.join(&entry), plugin_ts)?;

    std::fs::write(dir.join("tsconfig.json"), PLUGIN_TSCONFIG)?;
    std::fs::write(dir.join(".gitignore"), "node_modules/\ntypes\n")?;
    // Project settings: start the TypeScript language server on open.
    std::fs::create_dir_all(dir.join(".fresh"))?;
    std::fs::write(
        dir.join(".fresh").join("config.json"),
        "{\n  \"lsp\": { \"typescript\": { \"auto_start\": true } }\n}\n",
    )?;

    // README.md
    let readme = format!(
        r#"# {}

{}

## Installation

In Fresh, open the command palette (Ctrl+P), run **Package: Install from URL**
and enter this repository's URL, e.g. `https://github.com/YOUR_USERNAME/{}`.

## Usage

This plugin adds the following commands:
- `{}: Say Hello` - Show a greeting in the status bar

## License

MIT
"#,
        name,
        if description.is_empty() {
            "A Fresh plugin."
        } else {
            description
        },
        name,
        name
    );
    std::fs::write(dir.join("README.md"), readme)?;

    Ok(())
}

/// `tsconfig.json` for a plugin package. Matches the plugin runtime (QuickJS:
/// no DOM, no Node types) and the bundled plugins' `.ts` import style.
/// `moduleResolution` must be `bundler`: TypeScript 7 removed `node` (#2872).
const PLUGIN_TSCONFIG: &str = r#"{
  "compilerOptions": {
    "target": "ES2020",
    "module": "ES2020",
    "moduleResolution": "bundler",
    "moduleDetection": "force",
    "allowImportingTsExtensions": true,
    "strict": true,
    "noEmit": true,
    "skipLibCheck": true,
    "lib": ["ES2020"],
    "types": []
  },
  "include": ["*.ts", "lib/**/*.ts", "types/fresh.d.ts", "types/plugins.d.ts"]
}
"#;

/// Add `typescript` as a dev dependency so `npx tsc` and
/// typescript-language-server find a local copy. Pinned to 6: TypeScript 7
/// ships no `tsserver`, which the language server needs.
fn add_typescript_dev_dependency(dir: &Path) -> AnyhowResult<()> {
    let path = dir.join("package.json");
    let text = std::fs::read_to_string(&path)?;
    let text = text
        .trim_end()
        .strip_suffix('}')
        .unwrap_or(&text)
        .trim_end();
    std::fs::write(
        &path,
        format!("{text},\n  \"devDependencies\": {{\n    \"typescript\": \"^6.0.0\"\n  }}\n}}\n"),
    )?;
    Ok(())
}

/// Make a new plugin package ready to develop: link the API types, install
/// TypeScript and trust its folder. It is not installed: the author loads it
/// with "Load Plugin from Buffer". Each step is best-effort; returns one line
/// per step for the summary.
fn set_up_plugin_dev(dir: &Path) -> Vec<String> {
    let mut report = Vec::new();
    let abs_dir =
        fresh::model::filesystem::canonical_path(dir).unwrap_or_else(|_| dir.to_path_buf());
    let dir_context = match fresh::config_io::DirectoryContext::from_system() {
        Ok(d) => d,
        Err(e) => {
            report.push(format!("✗ Could not find the Fresh config folder: {e}"));
            return report;
        }
    };
    let config_dir = &dir_context.config_dir;

    // Types: the same files the editor refreshes on every start, linked so
    // they track the installed Fresh version.
    fresh::init_script::refresh_types_scaffolding(config_dir);
    let types_dir = config_dir.join("types");
    report.push(match link_dir(&types_dir, &dir.join("types")) {
        Ok(()) => format!("✓ Linked API types: types -> {}", types_dir.display()),
        Err(e) => format!(
            "✗ Could not link API types from {}: {e}",
            types_dir.display()
        ),
    });

    // TypeScript, for `npx tsc` and the language server.
    let npm = if cfg!(windows) { "npm.cmd" } else { "npm" };
    let install = std::process::Command::new(npm)
        .args(["install", "--no-audit", "--no-fund"])
        .current_dir(dir)
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .status();
    report.push(match install {
        Ok(status) if status.success() => "✓ Installed TypeScript (npm install)".to_string(),
        Ok(_) => "✗ npm install failed. Run it again in the plugin folder.".to_string(),
        Err(_) => "✗ npm not found. Install Node.js, then run npm install in the plugin folder."
            .to_string(),
    });
    if !fresh::services::lsp::command_exists("typescript-language-server") {
        report.push(
            "! For type checking inside Fresh, run: npm install -g typescript-language-server"
                .to_string(),
        );
    }

    // Trust the folder so the TypeScript language server may run. It holds
    // only what this command just wrote.
    let store = fresh::services::workspace_trust::TrustStore::for_project_dir(
        &dir_context.project_state_dir(&abs_dir),
    );
    if !store.is_decided() {
        report.push(
            match store.record(fresh::services::workspace_trust::TrustLevel::Trusted) {
                Ok(()) => "✓ Trusted the folder, so the language server can run".to_string(),
                Err(e) => format!("✗ Could not trust the folder: {e}"),
            },
        );
    }

    report
}

/// Symlink `link` to the directory `target`.
fn link_dir(target: &Path, link: &Path) -> std::io::Result<()> {
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink(target, link)
    }
    #[cfg(windows)]
    {
        std::os::windows::fs::symlink_dir(target, link)
    }
    #[cfg(not(any(unix, windows)))]
    {
        let _ = (target, link);
        Err(std::io::Error::other("symlinks not supported"))
    }
}

fn create_theme_package(
    dir: &Path,
    name: &str,
    description: &str,
    author: &str,
) -> AnyhowResult<()> {
    write_package_json(
        dir,
        name,
        description,
        author,
        "theme",
        "A Fresh theme",
        r#"{
    "theme": "theme.json"
  }"#,
    )?;

    // validate.sh - validates both package.json and theme.json
    write_theme_validate_script(dir)?;

    // theme.json - a dark theme that overrides a few colors of the built-in
    // one and inherits the rest. Colors live in the `editor`, `ui` and
    // `syntax` sections (see theme.schema.json); a key Fresh doesn't know is
    // ignored, so the scaffold must use the real ones. Its `name` is the
    // package name, which is what Select Theme lists.
    let theme_json = r##"{
  "$schema": "https://raw.githubusercontent.com/sinelaw/fresh/main/crates/fresh-editor/plugins/schemas/theme.schema.json",
  "name": "__NAME__",
  "extends": "builtin://dark",
  "editor": {
    "bg": "#1e1e2e",
    "fg": "#cdd6f4",
    "cursor": "#f5e0dc",
    "selection_bg": "#45475a",
    "current_line_bg": "#313244",
    "line_number_fg": "#6c7086",
    "line_number_bg": "#1e1e2e"
  },
  "ui": {
    "status_bar_bg": "#181825",
    "status_bar_fg": "#cdd6f4"
  },
  "syntax": {
    "keyword": "#cba6f7",
    "string": "#a6e3a1",
    "number": "#fab387",
    "comment": "#6c7086",
    "function": "#89b4fa",
    "type": "#f9e2af",
    "variable": "#cdd6f4",
    "operator": "#89dceb"
  }
}
"##
    .replace("__NAME__", name);
    std::fs::write(dir.join("theme.json"), theme_json)?;

    // README.md
    let readme = format!(
        r#"# {name}

{description}

## Installation

In Fresh, open the command palette (Ctrl+P), run **Package: Install from URL**
and enter this package's Git URL, or the full path of this directory while
you work on it. Reinstall from the same path to reload after an edit.

## Activation

Run **Select Theme** from the command palette and pick `{name}`.

## Customizing

`theme.json` extends the built-in dark theme: it sets a few colors in the
`editor`, `ui` and `syntax` sections and inherits everything else. The
`$schema` link at its top lists every key, and `./validate.sh` checks the
file against it.

## Preview

<!-- Add a screenshot of your theme here -->

## License

MIT
"#,
        name = name,
        description = if description.is_empty() {
            "A Fresh theme."
        } else {
            description
        },
    );
    std::fs::write(dir.join("README.md"), readme)?;

    Ok(())
}

fn create_language_package(
    dir: &Path,
    name: &str,
    description: &str,
    author: &str,
) -> AnyhowResult<()> {
    // Create grammars directory
    std::fs::create_dir_all(dir.join("grammars"))?;

    write_package_json(
        dir,
        name,
        description,
        author,
        "language",
        "Language support for Fresh",
        r#"{
    "grammar": {
      "file": "grammars/syntax.sublime-syntax",
      "extensions": ["ext"]
    },
    "language": {
      "commentPrefix": "//",
      "tabSize": 4,
      "autoIndent": true
    },
    "lsp": {
      "command": "language-server",
      "args": ["--stdio"],
      "autoStart": false
    }
  }"#,
    )?;

    // validate.sh
    write_validate_script(dir)?;

    // Sublime syntax grammar template (YAML format). Its `name` is the
    // package name, which Set Language lists.
    let grammar = r#"%YAML 1.2
---
# Sublime syntax file for your language
# Documentation: https://www.sublimetext.com/docs/syntax.html
name: "__NAME__"
scope: source.__NAME__
file_extensions: [ext]

contexts:
  main:
    - include: comments
    - include: strings
    - include: keywords
    - include: numbers

  comments:
    # Line comments
    - match: //.*$
      scope: comment.line.double-slash

  strings:
    # Double-quoted strings with escape sequences
    - match: '"'
      scope: punctuation.definition.string.begin
      push:
        - meta_scope: string.quoted.double
        - match: \\.
          scope: constant.character.escape
        - match: '"'
          scope: punctuation.definition.string.end
          pop: true

  keywords:
    - match: \b(if|else|while|for|return)\b
      scope: keyword.control

  numbers:
    - match: \b[0-9]+(\.[0-9]+)?\b
      scope: constant.numeric
"#
    .replace("__NAME__", name);
    std::fs::write(dir.join("grammars/syntax.sublime-syntax"), grammar)?;

    // README.md
    let readme = format!(
        r#"# {}

{}

## Features

- Syntax highlighting via Sublime syntax grammar
- Language configuration (comments, indentation)
- LSP integration (if configured)

## Installation

In Fresh, open the command palette (Ctrl+P), run **Package: Install from URL**
and enter this package's Git URL.

## Configuration

This language pack provides:

### Grammar
- File extensions: `.ext` (update in package.json)
- Syntax highlighting rules in `grammars/syntax.sublime-syntax`

### Language Settings
- Comment prefix: `//`
- Tab size: 4 spaces
- Auto-indent: enabled

### LSP Server
- Command: `language-server --stdio` (a placeholder: put your server here)
- Auto-start: off. Set `autoStart` to `true` once `command` names a real
  server; until then Fresh doesn't try to start it.

Update `package.json` to match your language's requirements.

## Development

1. Edit `grammars/syntax.sublime-syntax` for syntax highlighting
2. Update `package.json` with correct file extensions and LSP command
3. Validate the manifest: `./validate.sh`
4. Test it: in Fresh, run **Package: Install from URL** from the command palette
   (Ctrl+P) and enter the full path of this directory. Reinstall from the same
   path to reload after an edit. Or copy the directory to
   `~/.config/fresh/languages/packages/{name}/` and restart Fresh.

**Tip:** Search GitHub for existing `<language> sublime-syntax` files you can adapt.
If using an existing grammar, check its license and include a copy in `grammars/LICENSE`.

## Grammar Attribution

<!-- If you used an existing grammar, add attribution here: -->
<!-- The syntax grammar is derived from [original](https://github.com/user/repo) -->
<!-- by Original Author, licensed under MIT. See `grammars/LICENSE` for details. -->

## Resources

- [Sublime Text Syntax Documentation](https://www.sublimetext.com/docs/syntax.html)
- [Scope Naming Conventions](https://www.sublimetext.com/docs/scope_naming.html)

## License

MIT
"#,
        name,
        if description.is_empty() {
            "Language support for Fresh."
        } else {
            description
        },
    );
    std::fs::write(dir.join("README.md"), readme)?;

    Ok(())
}

// === Session persistence commands ===

/// List active sessions
fn list_grammars_command() -> AnyhowResult<()> {
    let dir_context = fresh::config_io::DirectoryContext::from_system()?;
    let config_dir = dir_context.config_dir.clone();
    let registry = fresh::primitives::grammar::GrammarRegistry::for_editor(config_dir);
    // The unified catalog already includes tree-sitter-only languages
    // (e.g. TypeScript) alongside syntect grammars.
    let grammars = registry.available_grammar_info();

    if grammars.is_empty() {
        println!("No grammars available.");
        return Ok(());
    }

    // Find the longest name and short name for alignment
    let max_name_len = grammars.iter().map(|g| g.name.len()).max().unwrap_or(0);
    let max_short_len = grammars
        .iter()
        .map(|g| g.short_name.as_ref().map_or(0, |s| s.len()))
        .max()
        .unwrap_or(0)
        .max("SHORT NAME".len());

    println!(
        "{:<nw$}  {:<sw$}  {:<12}  EXTENSIONS",
        "GRAMMAR",
        "SHORT NAME",
        "SOURCE",
        nw = max_name_len,
        sw = max_short_len
    );
    println!(
        "{:<nw$}  {:<sw$}  {:<12}  ----------",
        "-------",
        "----------",
        "------",
        nw = max_name_len,
        sw = max_short_len
    );
    for grammar in &grammars {
        let extensions = if grammar.file_extensions.is_empty() {
            String::new()
        } else {
            grammar
                .file_extensions
                .iter()
                .map(|e| format!(".{}", e))
                .collect::<Vec<_>>()
                .join(", ")
        };
        let short = grammar.short_name.as_deref().unwrap_or("");
        println!(
            "{:<nw$}  {:<sw$}  {:<12}  {}",
            grammar.name,
            short,
            grammar.source.to_string(),
            extensions,
            nw = max_name_len,
            sw = max_short_len
        );
    }

    println!("\n{} grammars available.", grammars.len());
    println!("Use the grammar name or short name in config: languages -> <language> -> grammar");
    Ok(())
}

fn list_sessions_command() -> AnyhowResult<()> {
    let socket_dir = SocketPaths::socket_directory()?;

    if !socket_dir.exists() {
        println!("No running daemons.");
        return Ok(());
    }

    let mut sessions = Vec::new();
    let mut stale_cleaned = 0;

    for entry in std::fs::read_dir(&socket_dir)? {
        let entry = entry?;
        let path = entry.path();
        let filename = path.file_name().and_then(|s| s.to_str()).unwrap_or("");

        // Look for control sockets (*.ctrl.sock)
        if let Some(name) = filename.strip_suffix(".ctrl.sock") {
            // Get socket paths for this session to check if server is alive
            let socket_paths = SocketPaths::for_session_name(name)?;

            // A directly launched editor's own control socket, not a daemon:
            // `fresh -a` can't attach to it, so it isn't listed. Its files
            // are still removed once that editor is gone.
            if fresh::session_daemon::local_control::is_local_session_id(name) {
                socket_paths.cleanup_if_stale();
                continue;
            }

            // Check if server is actually running, clean up if stale
            if socket_paths.cleanup_if_stale() {
                stale_cleaned += 1;
                continue;
            }

            // Only show sessions with running servers
            if !socket_paths.is_server_alive() {
                continue;
            }

            // Try to decode the session name (for working-dir based sessions)
            // Only show the decoded path if it looks like a real absolute path
            let display_name = if let Some(decoded_path) = workspace::decode_filename_to_path(name)
            {
                // Only use decoded path if it has more than one component
                // (i.e., not just "/<name>" which happens with simple session names)
                if decoded_path.components().count() > 2 {
                    decoded_path.display().to_string()
                } else {
                    name.to_string()
                }
            } else {
                name.to_string()
            };

            sessions.push((name.to_string(), display_name));
        }
    }

    if stale_cleaned > 0 {
        eprintln!("Cleaned up {} stale daemon(s).", stale_cleaned);
    }

    if sessions.is_empty() {
        println!("No running daemons.");
    } else {
        println!("Running daemons:");
        for (id, display) in &sessions {
            if display != id {
                // Working-directory daemon: show path and usable name
                println!("  {}  (name: {})", display, id);
            } else {
                // Named daemon
                println!("  {}", id);
            }
        }
        println!();
        // Show the most convenient attach form for each daemon type
        if sessions.len() == 1 {
            let (id, display) = &sessions[0];
            if display != id {
                println!("Attach with: fresh -a  (from that directory)");
                println!("         or: fresh -a {}", id);
            } else {
                println!("Attach with: fresh -a {}", id);
            }
        } else {
            println!("Attach with: fresh -a [NAME]");
        }
    }

    Ok(())
}

/// The `daemon kill --all` argument, passed on as the daemon "name".
const KILL_ALL_DAEMONS: &str = "--all";

/// Kill a daemon (terminate the daemon process)
fn kill_session_command(session: Option<&str>, args: &Args) -> AnyhowResult<()> {
    if session == Some(KILL_ALL_DAEMONS) {
        return kill_all_daemons_command();
    }

    let working_dir = std::env::current_dir()?;

    // Determine daemon name: explicit arg > --session-name flag > working dir
    let socket_paths = match session.or(args.session_name.as_deref()) {
        Some(name) => SocketPaths::for_session_name(name)?,
        None => SocketPaths::for_working_dir(&working_dir)?,
    };

    if !socket_paths.data.exists() || !socket_paths.control.exists() {
        eprintln!("No daemon found to kill.");
        return Ok(());
    }

    // A crashed daemon leaves its sockets behind with nothing listening:
    // remove them, as `daemon list` does, instead of failing to connect.
    if socket_paths.cleanup_if_stale() {
        println!("Daemon was not running; removed its stale sockets.");
        return Ok(());
    }

    quit_daemon(&socket_paths)?;
    println!("Daemon terminated.");
    Ok(())
}

/// `daemon kill --all`: terminate every running daemon (not the control
/// sockets of directly launched editors) and remove stale ones.
fn kill_all_daemons_command() -> AnyhowResult<()> {
    let socket_dir = SocketPaths::socket_directory()?;
    let mut killed = 0;
    let mut stale_cleaned = 0;
    if socket_dir.exists() {
        for entry in std::fs::read_dir(&socket_dir)? {
            let path = entry?.path();
            let filename = path.file_name().and_then(|s| s.to_str()).unwrap_or("");
            let Some(name) = filename.strip_suffix(".ctrl.sock") else {
                continue;
            };
            let socket_paths = SocketPaths::for_session_name(name)?;
            if fresh::session_daemon::local_control::is_local_session_id(name) {
                socket_paths.cleanup_if_stale();
                continue;
            }
            if socket_paths.cleanup_if_stale() {
                stale_cleaned += 1;
                continue;
            }
            if !socket_paths.is_server_alive() {
                continue;
            }
            match quit_daemon(&socket_paths) {
                Ok(()) => killed += 1,
                Err(e) => eprintln!("Failed to terminate daemon {}: {}", name, e),
            }
        }
    }

    if stale_cleaned > 0 {
        eprintln!("Cleaned up {} stale daemon(s).", stale_cleaned);
    }
    if killed == 0 {
        println!("No running daemons.");
    } else {
        println!("Terminated {} daemon(s).", killed);
    }
    Ok(())
}

/// Ask the daemon at `socket_paths` to quit, wait for it to close the
/// connection, and remove any socket files it left behind.
fn quit_daemon(socket_paths: &SocketPaths) -> AnyhowResult<()> {
    use fresh::session_daemon::ipc::ClientConnection;
    use fresh::session_daemon::protocol::ClientControl;

    // Connect and send quit command
    let conn = ClientConnection::connect(socket_paths)?;

    // We need to do a minimal handshake first
    use fresh::session_daemon::protocol::{ClientHello, TermSize};
    conn.send_hello(ClientHello::new(TermSize::new(80, 24)))?;

    // Read server response (we don't care about version mismatch here)
    let _ = conn.read_control()?;

    // Send quit command
    let quit_msg = serde_json::to_string(&ClientControl::Quit)?;
    conn.write_control(&quit_msg)?;

    // Wait for server to close the connection (indicates shutdown)
    conn.set_data_nonblocking(false)?;
    let mut buf = [0u8; 1024];
    let timeout = std::time::Duration::from_secs(5);
    let start = std::time::Instant::now();

    // Read until EOF or timeout
    while start.elapsed() < timeout {
        match conn.read_data(&mut buf) {
            Ok(0) => break,    // EOF - server closed connection
            Ok(_) => continue, // Keep draining
            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                std::thread::sleep(std::time::Duration::from_millis(50));
            }
            Err(_) => break, // Error - connection closed
        }
    }

    // Clean up stale socket files if they still exist
    std::thread::sleep(std::time::Duration::from_millis(100));
    if socket_paths.data.exists() {
        // Best-effort cleanup of stale socket files
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&socket_paths.data);
    }
    if socket_paths.control.exists() {
        // Best-effort cleanup of stale socket files
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&socket_paths.control);
    }

    Ok(())
}

/// Point this process's stderr at `fresh-server-<PID>.log`.
#[cfg(unix)]
fn redirect_stderr_to_server_log() {
    use std::os::fd::AsRawFd;
    let path = fresh::services::log_dirs::server_log_path(std::process::id());
    match std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(&path)
    {
        // SAFETY: `dup2` onto fd 2 only swaps what stderr refers to; `file`
        // is open for the duration of the call.
        Ok(file) => unsafe {
            libc::dup2(file.as_raw_fd(), libc::STDERR_FILENO);
        },
        Err(e) => eprintln!("[server] cannot open log {}: {e}", path.display()),
    }
}

/// Wait for a daemon this client just spawned to bind its sockets (the pid
/// file is written after `bind()`); fail, naming its log, if it exits first.
///
/// Any running daemon of the session will do, not only the one spawned
/// here: when another starts for it at the same time, one of the two stands
/// down, but only once the other has written its pid.
fn wait_for_spawned_daemon(socket_paths: &SocketPaths, pid: u32) -> AnyhowResult<()> {
    use fresh::session_daemon::daemon::{is_process_running, spawned_daemon_exited};
    const STARTUP_LIMIT: std::time::Duration = std::time::Duration::from_secs(30);

    #[cfg(unix)]
    let log = format!(
        "; its log is {}",
        fresh::services::log_dirs::server_log_path(pid).display()
    );
    #[cfg(not(unix))]
    let log = String::new();

    let deadline = std::time::Instant::now() + STARTUP_LIMIT;
    loop {
        // Before reading the pid file: a daemon that stood down did so only
        // after the one it stood down for wrote it
        let exited = spawned_daemon_exited(pid);
        if let Ok(Some(ready)) = socket_paths.read_pid() {
            if is_process_running(ready) {
                return Ok(());
            }
        }
        if exited {
            anyhow::bail!("The daemon exited during startup{log}");
        }
        if std::time::Instant::now() >= deadline {
            anyhow::bail!("The daemon did not start within {STARTUP_LIMIT:?}{log}");
        }
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
}

/// Connect to the session's daemon and say hello: the connection and the
/// daemon's reply.
fn open_session(
    socket_paths: &SocketPaths,
    term_size: fresh::session_daemon::protocol::TermSize,
) -> io::Result<(fresh::session_daemon::ipc::ClientConnection, String)> {
    use fresh::session_daemon::protocol::ClientHello;
    let conn = fresh::session_daemon::ipc::ClientConnection::connect(socket_paths)?;
    conn.send_hello(ClientHello::new(term_size))?;
    let response = conn.read_control()?.ok_or_else(|| {
        io::Error::new(
            io::ErrorKind::UnexpectedEof,
            "Server closed connection during handshake",
        )
    })?;
    Ok((conn, response))
}

/// Whether `open_session` failed because nobody (any longer) serves the
/// session, as opposed to being denied the answer (`PermissionDenied`).
fn daemon_went_away(e: &io::Error) -> bool {
    matches!(
        e.kind(),
        io::ErrorKind::ConnectionRefused
            | io::ErrorKind::ConnectionReset
            | io::ErrorKind::ConnectionAborted
            | io::ErrorKind::BrokenPipe
            | io::ErrorKind::UnexpectedEof
    )
}

/// After a daemon taken for live did not answer: wait for it to be gone —
/// its session's files stale, which `cleanup_if_stale` decides and clears —
/// then start one with `spawn` and connect to it. Returns the connection,
/// the daemon's reply, and whether a daemon was started (one may have come
/// up meanwhile, started by another client).
///
/// Never takes the session from a daemon that still holds it: one that does
/// for longer than a shutdown takes is reported, not replaced.
fn wait_out_dying_daemon(
    socket_paths: &SocketPaths,
    term_size: fresh::session_daemon::protocol::TermSize,
    spawn: impl FnOnce() -> io::Result<u32>,
) -> AnyhowResult<(fresh::session_daemon::ipc::ClientConnection, String, bool)> {
    // A `SIGTERM` takes up to the signal handler's dump deadline (2 s).
    const EXIT_LIMIT: std::time::Duration = std::time::Duration::from_secs(5);
    let deadline = std::time::Instant::now() + EXIT_LIMIT;
    loop {
        if socket_paths.cleanup_if_stale() {
            eprintln!("Cleaned up stale daemon.");
        }
        if !socket_paths.is_server_alive() {
            eprintln!("Starting daemon...");
            let pid = spawn()?;
            log_spawned_daemon(pid);
            wait_for_spawned_daemon(socket_paths, pid)?;
            let (conn, response) = open_session(socket_paths, term_size)?;
            return Ok((conn, response, true));
        }
        match open_session(socket_paths, term_size) {
            Ok((conn, response)) => return Ok((conn, response, false)),
            Err(e) if daemon_went_away(&e) => {}
            Err(e) => return Err(e.into()),
        }
        if std::time::Instant::now() >= deadline {
            let pid = socket_paths.read_pid().ok().flatten();
            anyhow::bail!(
                "The daemon for this session{} is running but not accepting connections. \
                 Stop it{} and run fresh again.",
                pid.map(|p| format!(" (pid {p})")).unwrap_or_default(),
                pid.map(|p| format!(" (`kill {p}`)")).unwrap_or_default(),
            );
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// Record, in the client's log, where a daemon it just spawned logs.
fn log_spawned_daemon(pid: u32) {
    #[cfg(unix)]
    tracing::info!(
        "Started daemon {pid}; its log is {}",
        fresh::services::log_dirs::server_log_path(pid).display()
    );
    #[cfg(not(unix))]
    tracing::info!("Started daemon {pid}");
}

/// Run as a daemon server
/// Run the session daemon in this process.
///
/// Two entry points land here, and they run the SAME daemon:
///
///   - `fresh --server` — the detached process a `fresh -a` client spawns
///     when no daemon is live for the working directory. Chatty on stderr,
///     which it points at its own log file.
///   - `fresh --web [ADDR]` (`web_addr = Some`) — the same daemon in the
///     foreground, on a workspace server in the process that it serves to
///     browsers (the web client). Same session, same sockets: `fresh -a` in
///     this working directory attaches a terminal whose documents are the
///     ones the browsers edit, and closing either one leaves the session (and
///     the other) running.
///
/// `web_addr` also picks the console posture. The detached daemon logs at the
/// editor's default level into `fresh-server-<PID>.log`; a foreground `--web`
/// would flood the user's terminal with it, so it logs at `warn` and skips the
/// boot chatter. `RUST_LOG` still overrides either.
fn run_server_command(args: &Args, web_addr: Option<String>) -> AnyhowResult<()> {
    use fresh::session_daemon::{EditorServer, EditorServerConfig};

    let detached = web_addr.is_none();
    // Boot progress, useful in the daemon's log file but noise in a terminal.
    macro_rules! boot {
        ($($arg:tt)*) => {
            if detached {
                eprintln!($($arg)*);
            }
        };
    }

    // A spawned daemon's stdio is /dev/null; give its stderr (tracing, the
    // boot lines above, panics) a log file instead.
    #[cfg(unix)]
    if detached && !std::io::IsTerminal::is_terminal(&std::io::stderr()) {
        redirect_stderr_to_server_log();
    }

    // Initialize tracing to stderr
    use tracing_subscriber::{fmt, EnvFilter};
    let default_filter = if detached {
        fresh::services::tracing_setup::DEFAULT_LOG_FILTER
    } else {
        "warn"
    };
    let filter =
        EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new(default_filter));
    fmt()
        .with_env_filter(filter)
        .with_writer(std::io::stderr)
        .with_ansi(false)
        .init();

    boot!(
        "[server] Starting server process for session {:?}",
        args.session_name
    );

    // Parse the optional `--ssh-url` the client forwarded via
    // `spawn_server_detached`.  If present, we connect here — before
    // building any editor config — so config loading can key off the
    // remote working directory.
    // `fresh --web user@host:path` has no client to forward one: its own
    // files name the host, as they do for `fresh -a` and a plain `fresh`.
    let ssh_url = match (&args.ssh_url, &web_addr) {
        (Some(url), _) => Some(url.clone()),
        (None, Some(_)) => extract_ssh_url_from_files(&args.files)?,
        (None, None) => None,
    };
    let remote_info = match ssh_url.as_deref() {
        Some(url) => Some(parse_ssh_url_arg(url)?),
        None => None,
    };

    // Workspace Trust born before the authority so the same Arc backs both
    // the authority's spawners and the server. Rootless until we know the
    // working dir below.
    let workspace_trust =
        std::sync::Arc::new(fresh::services::workspace_trust::WorkspaceTrust::new(
            None,
            fresh::services::workspace_trust::TrustLevel::Restricted,
        ));
    let env_provider = std::sync::Arc::new(fresh::services::env_provider::EnvProvider::inactive());

    let StartupAuthority {
        authority,
        remote_session,
    } = create_startup_authority(&remote_info, &workspace_trust, &env_provider)?;

    // Working directory: local cwd by default; remote path when the
    // daemon was spawned with an `--ssh-url`.  Config layering is
    // always keyed off the local cwd (the remote host doesn't have
    // our config layout), matching the standalone path.
    let dir_context = fresh::config_io::DirectoryContext::from_system()?;
    let config_dir = std::env::current_dir()?;
    // Load editor config
    boot!("[server] Loading editor config...");
    // With `--config`, saves must go back to that file (#3851).
    let (mut editor_config, dir_context) =
        config::Config::load_for_startup(dir_context, args.config.as_deref(), &config_dir)?;
    boot!("[server] Editor config loaded");

    // The daemon on the workspace server: a server in this process holds the
    // folder's documents, the editor's among them, and `--web` serves it,
    // with the web client, to browsers. The daemon shuts it down at exit.
    let workspace_server = std::sync::Arc::new(daemon_workspace_server(
        &dir_context.data_dir,
        // Its local host is this editor's (a remote session's server keeps
        // one of its own).
        remote_info
            .is_none()
            .then(|| fresh::workspace_server::editor_client::host_env_of(&authority, &dir_context)),
    )?);
    // Every window of the daemon's editor is a workspace of this server
    // (`EditorServerConfig::workspace_server`), and the launch reads the
    // registry through it.
    // A daemon started by a bare `fresh` opens where that `fresh` would.
    let working_dir = match &remote_info {
        Some(remote) => remote_working_dir(authority.filesystem.as_ref(), &remote.path),
        None if args.orchestrator_mode => {
            bare_launch_dir(&dir_context, &workspace_server, std::env::current_dir()?)
        }
        None => std::env::current_dir()?,
    };
    boot!("[server] Working directory: {:?}", working_dir);

    // Re-anchor trust to this project: its persisted level (if any) is
    // adopted, else the user's default level (`--config`'s, recorded by
    // the load above), else Restricted. `store_for_workspace` keys a
    // linked git worktree on the repo that owns it, so every checkout shares
    // one decision.
    fresh::services::workspace_trust::anchor(
        &workspace_trust,
        &dir_context,
        authority.filesystem.as_ref(),
        &working_dir,
    );
    // Attach the project's env recipe store and, when trusted, re-enter the
    // previously-activated env so the editor boots already in it (no
    // auto-activation restart flicker on a re-open, issue #2280). A remote
    // folder's is its host's, as its trust is.
    env_provider.set_store(
        Some(fresh::services::env_provider::EnvStore::for_project_dir(
            &fresh::config_io::DirectoryContext::project_state_dir_at(
                &dir_context.data_dir,
                authority.filesystem.trust_place(),
                &working_dir,
            ),
        )),
        workspace_trust.level() == fresh::services::workspace_trust::TrustLevel::Trusted,
    );

    // Re-init i18n now that the config is known. The only init that has run
    // so far is the pre-clap one, which consults argv and the environment
    // but never the config file — so without this the daemon renders its
    // whole UI in the environment's language and silently ignores `locale`
    // from `config.json` (#3149).
    adopt_cli_locale(args, &mut editor_config, &dir_context, &config_dir);
    fresh::i18n::init_with_config(resolve_locale_override(args, &editor_config));

    editor_config.apply_runtime_flags();

    // `--web` has no client to send an `OpenFiles` after the handshake, so the
    // files from its own command line ride in on the config and are queued once
    // the editor is up. The detached daemon leaves this empty — its `fresh -a`
    // client sends the list itself, `--wait` and all.
    let startup_files = match (&web_addr, &remote_info) {
        (Some(_), Some(_)) => build_file_requests(&remote_paths(&args.files), &working_dir),
        (Some(_), None) => build_file_requests(&args.files, &working_dir),
        (None, _) => Vec::new(),
    };

    let session_keepalive: Option<Box<dyn std::any::Any + Send>> = remote_session;
    // Its first window's workspace is open from the start, not from when a
    // terminal attaches and the editor is built: `--web` has no terminal,
    // and its browsers view (and open their files in) this workspace.
    // It is the workspace kept for the folder that the editor reopens there.
    let reopened = workspace_server
        .reopened_at(&working_dir, &authority.machine)
        .unwrap_or_else(fresh_core::WindowId::generate);
    let startup_authority = fresh::workspace_server::editor_client::serve(
        std::sync::Arc::new(fresh::services::authority::Connection::plain(authority)),
        &workspace_server,
        &working_dir,
        &reopened,
        Some(&editor_config),
    );
    let startup_authority = Some(startup_authority);
    #[cfg(feature = "web")]
    if let Some(addr) = &web_addr {
        fresh::workspace_server::http::serve_in_background(
            workspace_server.clone(),
            addr,
            &dir_context.data_dir,
        )?;
    }

    let config = EditorServerConfig {
        working_dir: working_dir.clone(),
        session_name: args.session_name.clone(),
        // A daemon runs until it is told to quit: with nothing attached it is
        // still holding your workspaces, terminals and agents.
        idle_timeout: None,
        editor_config,
        dir_context,
        workspace_server: workspace_server.clone(),
        plugins_enabled: !args.no_plugins,
        init_enabled: !args.no_init,
        orchestrator_mode: args.orchestrator_mode,
        startup_authority,
        workspace_trust,
        env_provider,
        session_keepalive,
        startup_files,
    };

    boot!("[server] Creating EditorServer...");
    let mut server = match EditorServer::new(config) {
        Ok(s) => {
            boot!("[server] EditorServer created successfully");
            s
        }
        Err(e) => {
            boot!("[server] EditorServer::new failed: {:?}", e);
            return Err(e.into());
        }
    };

    boot!("[server] Server ready at {:?}", server.socket_paths());
    tracing::info!("Editor server started at {:?}", server.socket_paths());
    // The web banner is the foreground path's only startup output: the URL to
    // open, and the `fresh -a` invocation that attaches a terminal to the same
    // session. Sessions are keyed by working directory unless named, which is
    // exactly how `-a` resolves them.
    // Only a build with the web client serves one (`--web` is refused
    // without it).
    #[cfg(feature = "web")]
    if let Some(addr) = &web_addr {
        // In the foreground, Ctrl+C (or `kill`) quits it as a daemon quits.
        fresh::workspace_server::http::stop_on_signal(server.shutdown_handle())?;
        eprintln!(
            "fresh web on {}",
            fresh::workspace_server::http::address(addr)
        );
        match &args.session_name {
            Some(name) => eprintln!("attach a terminal to this session: fresh -a {name}"),
            None => eprintln!(
                "attach a terminal to this session: fresh -a   (in {})",
                working_dir.display()
            ),
        }
    }

    // Run the server (blocking)
    boot!("[server] Entering main loop...");
    server.run()?;

    boot!("[server] Server shutting down");
    // What the browsers started on the workspace server (terminals,
    // processes) ends with the session.
    workspace_server.shutdown();
    Ok(())
}

/// The session daemon's workspace server.
///
/// Its registry (the workspaces, folders and machines the browsers opened) is
/// kept per session, by the session's socket name, so the next daemon for the
/// same directory (or `--session-name`) finds it whatever port it serves on:
/// Fresh Desktop picks a new one every launch. Its workspaces run the
/// language servers, one set for the browsers and the daemon's editor alike
/// (the editor's windows attach to them, its configuration setting up the
/// languages as it adopts its first). Like every workspace server, it reads
/// the editor's configuration for a folder when it needs it, so a setting
/// saved after it started is the browsers' too.
fn daemon_workspace_server(
    data_dir: &std::path::Path,
    host_env: Option<fresh::workspace_server::host::authority::HostEnv>,
) -> AnyhowResult<fresh::workspace_server::host::orchestrator::Orchestrator> {
    use fresh::workspace_server::host::orchestrator::Orchestrator;
    use fresh::workspace_server::host::registry::Registry;
    // The user's registry: the daemon's workspaces are the editor's.
    let registry = Registry::at(
        std::sync::Arc::new(fresh::model::filesystem::StdFileSystem),
        data_dir.to_path_buf(),
    );
    let mut orch = Orchestrator::new(Some(registry));
    if let Some(host_env) = host_env {
        orch = orch.with_host_env(host_env);
    }
    // The workspaces kept last time; one that cannot be reached again is
    // listed as failed, not fatal.
    if let Err(e) = orch.restore() {
        tracing::warn!("workspace server: the kept registry was not restored: {e:#}");
    }
    Ok(orch)
}

/// `fresh --web [ADDR]` on a build compiled without the `web` feature.
///
/// The web UI is opt-in at compile time (see the `web` feature in Cargo.toml),
/// so a default build has no web client to serve. Say that, and say how to get
/// one, rather than letting clap reject `--web` as an unknown argument —
/// nothing in that message hints a build feature is missing. Printed and
/// exited like the "session already running" case in `run_web_command`: a
/// user error deserves a clean line, not `real_main`'s backtrace.
#[cfg(not(feature = "web"))]
fn web_unavailable() -> ! {
    eprintln!("this build of fresh was compiled without the web client");
    eprintln!("rebuild with: cargo build --release --features web");
    eprintln!("(or install a package that ships it)");
    std::process::exit(1);
}

/// `fresh --web [ADDR] [FILES…]` — run the session daemon in the foreground,
/// serving its workspace server to browsers.
///
/// The browsers and every `fresh -a` terminal share the session's documents,
/// so a change made in the browser shows up in an attached terminal (and the
/// other way round), and closing either leaves the session running. Because this binds the ordinary session sockets, a session
/// that is already live here would be shadowed rather than shared — refuse
/// instead, and say what to do about it.
#[cfg(feature = "web")]
fn run_web_command(args: &Args, addr: &str) -> AnyhowResult<()> {
    let socket_paths = resolve_session(args.session_name.as_deref())?;
    // A daemon that died without unlinking its sockets must not block the bind.
    socket_paths.cleanup_if_stale();
    if socket_paths.is_server_alive() {
        // A user error, not a bug — printed clean and exited, the same way
        // `main` special-cases SSH connection failures. Returning an
        // `anyhow::Error` here would hand the user a backtrace instead
        // (`real_main` turns backtraces on so genuine crashes are diagnosable).
        eprintln!(
            "Error: a fresh session is already running here — `fresh -a` attaches a terminal to it."
        );
        eprintln!("To serve a separate session over the web, give it a name:");
        eprintln!("  fresh --web {addr} --session-name NAME");
        std::process::exit(1);
    }
    run_server_command(args, Some(addr.to_string()))
}

/// Resolve a session name to socket paths.
///
/// When `session_name` is `None`, uses the current working directory.
/// When it looks like a filesystem path (absolute or `.`-relative), tries to
/// resolve it as a working-directory session first, falling back to a literal
/// named session.  This lets users pass paths like `/home/user/project` to
/// target sessions that were started with `fresh -a` in that directory.
fn resolve_session(session_name: Option<&str>) -> anyhow::Result<SocketPaths> {
    let working_dir = std::env::current_dir()?;

    match session_name {
        None => Ok(SocketPaths::for_working_dir(&working_dir)?),
        Some(name) => {
            // If the name looks like a path, try working-dir resolution first.
            let path = std::path::Path::new(name);
            if path.is_absolute() || name.contains('/') || name.contains('\\') {
                // Canonicalize so that e.g. `/home/user/project/` and
                // `/home/user/project` both match.
                let canonical = fresh::model::filesystem::canonical_path(path)
                    .unwrap_or_else(|_| path.to_path_buf());
                let by_dir = SocketPaths::for_working_dir(&canonical)?;
                if by_dir.is_server_alive() {
                    return Ok(by_dir);
                }
            }

            // Fall back to literal session name lookup.
            Ok(SocketPaths::for_session_name(name)?)
        }
    }
}

/// Open files in a running daemon without attaching
fn run_open_files_command(
    session_name: Option<&str>,
    files: &[String],
    wait: bool,
    locale: Option<&str>,
    config: Option<&Path>,
) -> AnyhowResult<()> {
    use fresh::session_daemon::protocol::{ClientControl, ServerControl};
    use fresh::session_daemon::spawn_server_detached;

    if files.is_empty() {
        eprintln!("No files specified.");
        return Ok(());
    }

    // Strip any `ssh://` / `user@host:path` specs off the file list
    // before they reach `build_file_requests` — those entries become
    // the daemon's authority, not local path requests.  An existing
    // server keeps its authority; we don't re-attach through a
    // remote URL after the fact.
    let ssh_url = extract_ssh_url_from_files(files)?;
    let local_files: Vec<String> = if ssh_url.is_some() {
        files
            .iter()
            // Parse errors were already surfaced by
            // `extract_ssh_url_from_files` above.
            .filter_map(|f| match parse_location(f) {
                Ok(ParsedLocation::Remote(r)) => Some(r.path),
                _ => None,
            })
            .collect()
    } else {
        files.to_vec()
    };

    let working_dir = std::env::current_dir()?;
    let file_requests = build_file_requests(&local_files, &working_dir);

    if file_requests.is_empty() {
        eprintln!("No files to open (only directories were specified).");
        return Ok(());
    }

    // Determine socket paths based on session name or working directory
    let socket_paths = resolve_session(session_name)?;

    // Clean up stale sockets if server is dead
    socket_paths.cleanup_if_stale();

    // Start server if not running (like nvr does by default)
    let server_was_started = if !socket_paths.is_server_alive() {
        let pid = spawn_server_detached(&fresh::session_daemon::DaemonSpawn {
            session_name,
            ssh_url: ssh_url.as_deref(),
            locale,
            config,
            ..Default::default()
        })?;
        log_spawned_daemon(pid);
        wait_for_spawned_daemon(&socket_paths, pid)?;
        true
    } else {
        false
    };

    // Connect to server
    let conn = fresh::session_daemon::ipc::ClientConnection::connect(&socket_paths)?;

    // Perform handshake; a version mismatch aborts quietly.
    if !client_handshake(&conn)? {
        return Ok(());
    }

    // Send OpenFiles command
    let msg = serde_json::to_string(&ClientControl::OpenFiles {
        files: file_requests.clone(),
        wait,
    })?;
    conn.write_control(&msg)?;

    if server_was_started {
        // We just started the server and already sent the OpenFiles command
        // above.  If we have a controlling terminal, attach interactively so
        // the user can see the editor.  Otherwise (pipes, scripts, non-tty
        // contexts) just report success — the server is running headless and
        // the files have been queued.
        drop(conn);
        if std::io::IsTerminal::is_terminal(&std::io::stdin()) {
            return run_attach(session_name, &[], locale, config, false, false);
        } else {
            eprintln!(
                "Started a new daemon and opened {} file(s). Attach with: fresh -a{}",
                file_requests.len(),
                session_name.map_or(String::new(), |n| format!(" {}", n)),
            );
            return Ok(());
        }
    } else if wait {
        // Existing daemon — block until the daemon sends WaitComplete
        loop {
            match conn.read_control() {
                Ok(Some(line)) => {
                    if let Ok(msg) = serde_json::from_str::<ServerControl>(&line) {
                        match msg {
                            ServerControl::WaitComplete => break,
                            ServerControl::Quit { .. } => break,
                            // Nobody is attached to see the file (a detached
                            // daemon): waiting would hang the caller on an
                            // editor no one can reach. Attach this terminal,
                            // as a freshly started daemon does above, or fail.
                            ServerControl::NoViewer => {
                                drop(conn);
                                if std::io::IsTerminal::is_terminal(&std::io::stdin()) {
                                    return run_attach(
                                        session_name,
                                        &[],
                                        locale,
                                        config,
                                        false,
                                        false,
                                    );
                                }
                                anyhow::bail!(
                                    "the daemon has no terminal attached, so nobody can see {}; \
                                     attach one with: fresh -a{}",
                                    file_requests
                                        .last()
                                        .map_or(String::new(), |f| f.path.clone()),
                                    session_name.map_or(String::new(), |n| format!(" {}", n)),
                                );
                            }
                            _ => {} // Ignore other messages
                        }
                    }
                }
                Ok(None) => break, // Server closed connection
                Err(_) => break,   // Connection error
            }
        }
    } else {
        eprintln!("Opened {} file(s) in the daemon.", file_requests.len());
    }
    Ok(())
}

/// Perform the client side of the handshake on an established connection.
///
/// Sends `Hello` and reads the server's reply. Returns `Ok(true)` when the
/// server accepted the handshake, `Ok(false)` on a version mismatch (the
/// caller should abort quietly — a message has already been printed), and
/// `Err` on a protocol-level error.
fn client_handshake(conn: &fresh::session_daemon::ipc::ClientConnection) -> AnyhowResult<bool> {
    client_handshake_reading(conn, || Ok(conn.read_control()?))
}

/// [`client_handshake`], but with the reply read through a caller-supplied
/// reader. The command-channel client passes a deadline-bounded one so a server
/// that accepts the connection and then goes quiet is an error, not a hang.
fn client_handshake_reading<F>(
    conn: &fresh::session_daemon::ipc::ClientConnection,
    mut read_reply: F,
) -> AnyhowResult<bool>
where
    F: FnMut() -> AnyhowResult<Option<String>>,
{
    use fresh::session_daemon::protocol::{ClientHello, ServerControl, TermSize, PROTOCOL_VERSION};

    // Size doesn't matter — these clients never render.
    conn.send_hello(ClientHello::new(TermSize::new(80, 24)))?;

    let response = read_reply()?
        .ok_or_else(|| anyhow::anyhow!("Server closed connection during handshake"))?;

    match serde_json::from_str::<ServerControl>(&response)? {
        ServerControl::Hello(server_hello) => {
            if server_hello.protocol_version != PROTOCOL_VERSION {
                eprintln!(
                    "Version mismatch: server is v{}",
                    server_hello.server_version
                );
                return Ok(false);
            }
            Ok(true)
        }
        ServerControl::VersionMismatch(mismatch) => {
            eprintln!("Version mismatch: server is v{}", mismatch.server_version);
            Ok(false)
        }
        ServerControl::Error { message } => Err(anyhow::anyhow!("Server error: {}", message)),
        _ => Err(anyhow::anyhow!("Unexpected server response")),
    }
}

/// When launched from inside Fresh's own embedded terminal, forward the
/// file/dir arguments to the parent editor (identified by `FRESH_SESSION`)
/// instead of starting a second editor in the terminal; with nothing to
/// forward, answer "Already in Fresh" (see `already_in_enclosing`).
///
/// Returns:
/// - `Some(Ok(()))` — forwarded, or answered; the caller should exit. A
///   refused launch exits the process with status 1 instead.
/// - `None` — not a nested launch, or the parent socket is unreachable; the
///   caller should launch inline as usual.
fn try_forward_nested(args: &Args) -> Option<AnyhowResult<()>> {
    // `--diff` runs here, in this terminal, the way a diff tool is expected
    // to: `git difftool` deletes its temp files once the tool exits, so
    // handing the pair to the enclosing editor and returning at once would
    // pull them out from under the view.
    if args.diff.is_some() {
        return None;
    }
    // Nothing starts a second editor nested in a Fresh terminal, whatever
    // Auto Attach says: every such terminal, a direct editor's included, is
    // inside an editor it can reach. Everything that reaches here without a
    // file to forward is such a launch: subcommands, `--server`, `-a`,
    // `--web` and `--gui` have all returned before this.
    if args.files.iter().all(|f| f == "-") {
        let session = enclosing_session()?;
        let asked_for_stdin = args.stdin || args.files.iter().any(|f| f == "-");
        if asked_for_stdin && stdin_is_terminal() {
            // Asked for stdin with nothing piped: the ordinary launch reports it.
            return None;
        }
        let nested = if !stdin_is_terminal() {
            // Not supported yet: the input would have to travel to the
            // enclosing editor as a new buffer.
            NestedLaunch::refused("piped input can't be opened in it from here yet")
        } else if args.simple {
            NestedLaunch::refused(
                "`fresh --simple` would start a second editor inside this terminal",
            )
        } else {
            NestedLaunch::Bare
        };
        return already_in_enclosing(&session, nested);
    }

    // Only plain interactive file/dir opens are forwarded. Subcommands,
    // --server and --attach are already handled before we get here;
    // --stdin pipes content into a real editor and can't be forwarded.
    if args.server || args.attach || args.stdin || args.files.is_empty() {
        return None;
    }

    let session = std::env::var("FRESH_SESSION").ok()?;
    if session.trim().is_empty() {
        return None;
    }

    match forward_to_session(&session, &args.files) {
        Ok(true) => Some(Ok(())),
        Ok(false) => None, // unreachable parent → fall back to inline
        Err(e) => {
            // Never fail the launch over a forwarding hiccup: fall back to
            // opening inline, which is exactly the pre-feature behavior.
            tracing::warn!("Nested forward failed ({}); opening inline", e);
            None
        }
    }
}

/// The Fresh editor whose embedded terminal this process runs in, from the
/// `FRESH_SESSION` every such terminal advertises (see `server::local_control`).
fn enclosing_session() -> Option<String> {
    std::env::var("FRESH_SESSION")
        .ok()
        .filter(|s| !s.trim().is_empty())
}

/// A launch typed in a Fresh terminal that would start a second editor
/// inside it (see `already_in_enclosing`).
enum NestedLaunch {
    /// A bare `fresh`, `fresh -a`, or flags without a file: a request to be
    /// in Fresh, which you already are. Succeeds.
    Bare,
    /// A request for a separate editor (`--simple`, piped input,
    /// `fresh -a NAME`) that cannot be met without nesting one: why. Fails.
    /// The hint repeats the command line with `FRESH_SESSION` cleared, unless
    /// `simple_hint` says that would loop (see `NestedLaunch::with_simple_hint`).
    Refused {
        why: &'static str,
        simple_hint: bool,
    },
}

impl NestedLaunch {
    fn refused(why: &'static str) -> Self {
        Self::Refused {
            why,
            simple_hint: false,
        }
    }

    /// Hint `FRESH_SESSION= fresh --simple` instead of the command line: for
    /// a command that, outside Fresh's reach, would attach the enclosing
    /// daemon to itself.
    fn with_simple_hint(self) -> Self {
        match self {
            Self::Refused { why, .. } => Self::Refused {
                why,
                simple_hint: true,
            },
            other => other,
        }
    }
}

/// This command line, as the user would retype it to run it outside the
/// enclosing editor's reach: with `FRESH_SESSION` cleared, which is how a
/// `fresh` decides it is inside Fresh.
fn bypass_command() -> String {
    let args: Vec<String> = std::env::args()
        .skip(1)
        .map(|arg| {
            if !arg.is_empty()
                && arg
                    .chars()
                    .all(|c| c.is_ascii_alphanumeric() || "-_./=:@%+,".contains(c))
            {
                arg
            } else {
                format!("'{}'", arg.replace('\'', "'\\''"))
            }
        })
        .collect();
    let command = format!("FRESH_SESSION= fresh {}", args.join(" "));
    if stdin_is_terminal() {
        command.trim_end().to_string()
    } else {
        format!("… | {}", command.trim_end())
    }
}

/// A launch typed in a Fresh terminal — the daemon's or a direct editor's —
/// that would start a second editor inside that terminal (see
/// [`NestedLaunch`]). Rather than
/// nest one, or move the enclosing editor to another workspace under the
/// prompt you typed at, it leaves the editor exactly as it is and says how to
/// act on it: `fresh FILE` and `fresh DIR` still do.
///
/// `None` when the enclosing editor cannot be reached: the caller launches as
/// it would have before.
fn already_in_enclosing(session: &str, nested: NestedLaunch) -> Option<AnyhowResult<()>> {
    let socket_paths = resolve_session(Some(session)).ok()?;
    socket_paths.cleanup_if_stale();
    if !socket_paths.is_server_alive() {
        return None;
    }
    const HOW: &str = "`fresh FILE` opens a file here, `fresh DIR` opens a workspace.";
    match nested {
        NestedLaunch::Bare => {
            // Not `FRESH_SESSION= fresh` itself: inside the daemon's own
            // terminal that would auto-attach the daemon to itself.
            eprintln!("Already in Fresh. {HOW}");
            eprintln!("To start a separate editor in this terminal: FRESH_SESSION= fresh --simple");
            Some(Ok(()))
        }
        NestedLaunch::Refused { why, simple_hint } => {
            eprintln!("Already in Fresh: {why}. {HOW}");
            if simple_hint {
                eprintln!(
                    "To start a separate editor in this terminal: FRESH_SESSION= fresh --simple"
                );
            } else {
                eprintln!(
                    "To run it in a separate editor in this terminal: {}",
                    bypass_command()
                );
            }
            std::process::exit(1);
        }
    }
}

/// Forward `files` (a mix of files and directories) to the parent session.
///
/// Files open in the parent's current window and the call blocks until the
/// (last) buffer is closed, so `git commit`/`$EDITOR` semantics hold.
/// Directories pop a new orchestrator window each and don't block.
///
/// Returns `Ok(true)` once a connection to the parent was established and
/// the requests were sent; `Ok(false)` if the parent isn't reachable (the
/// caller should open inline instead).
fn forward_to_session(session: &str, files: &[String]) -> AnyhowResult<bool> {
    use fresh::session_daemon::protocol::{ClientControl, ServerControl};

    let socket_paths = resolve_session(Some(session))?;
    socket_paths.cleanup_if_stale();
    if !socket_paths.is_server_alive() {
        return Ok(false);
    }

    // Partition arguments into directories (→ new windows) and files (→
    // buffers in the current window). `build_file_requests` already drops
    // directories, so it yields exactly the file set.
    let working_dir = std::env::current_dir()?;
    let mut dir_paths: Vec<PathBuf> = Vec::new();
    for f in files {
        let loc = parse_file_location(f);
        let abs = if loc.path.is_relative() {
            working_dir.join(&loc.path)
        } else {
            loc.path.clone()
        };
        let canonical = abs.canonical().unwrap_or(abs);
        if canonical.is_dir() {
            dir_paths.push(canonical);
        }
    }
    let file_requests = build_file_requests(files, &working_dir);

    // Establishing the connection is the commit point: once we're talking
    // to the parent we own the request and never fall back (which would
    // double-open). A failure to connect means "no reachable parent".
    let conn = match fresh::session_daemon::ipc::ClientConnection::connect(&socket_paths) {
        Ok(c) => c,
        Err(_) => return Ok(false),
    };
    if !client_handshake(&conn)? {
        // Version mismatch already reported; don't open inline on top of it.
        return Ok(true);
    }

    // Directories first: each becomes a new focused window.
    for dir in dir_paths {
        let msg = ClientControl::OpenWindow {
            path: dir.to_string_lossy().into_owned(),
        };
        conn.write_control(&serde_json::to_string(&msg)?)?;
    }

    // Files: open them and block until the (last) buffer is closed.
    if !file_requests.is_empty() {
        let msg = ClientControl::OpenFiles {
            files: file_requests,
            wait: true,
        };
        conn.write_control(&serde_json::to_string(&msg)?)?;

        loop {
            match conn.read_control() {
                Ok(Some(line)) => {
                    if let Ok(ServerControl::WaitComplete | ServerControl::Quit { .. }) =
                        serde_json::from_str::<ServerControl>(&line)
                    {
                        break;
                    }
                }
                Ok(None) => break, // parent closed the connection
                Err(_) => break,
            }
        }
    }

    Ok(true)
}

// ===========================================================================
// Agent command channel client (`fresh --cmd cmd ...`, `split`, `workspace`)
// ===========================================================================

/// Pull a `--session <id>` override out of a `--cmd` token list.
///
/// The override may appear anywhere among the tokens; the pair is removed and
/// the remaining tokens (verb + operands) are returned in order. A trailing
/// `--session` with no value is ignored (treated as no override).
fn extract_session_flag<'a>(tokens: &[&'a str]) -> (Option<String>, Vec<&'a str>) {
    let mut session: Option<String> = None;
    let mut rest: Vec<&'a str> = Vec::with_capacity(tokens.len());
    let mut i = 0;
    while i < tokens.len() {
        if tokens[i] == "--session" {
            if let Some(val) = tokens.get(i + 1) {
                session = Some((*val).to_string());
                i += 2;
                continue;
            }
            // dangling `--session` with no value: drop it, no override
            i += 1;
            continue;
        }
        rest.push(tokens[i]);
        i += 1;
    }
    (session, rest)
}

/// Resolve the control socket for a command-channel verb.
///
/// The default target is the current workspace, named by `$FRESH_SESSION`;
/// `--session <id>` overrides it. Unlike `run_open_files_command`, this never
/// spawns a daemon — these verbs only make sense against a live editor, so a
/// missing session or dead server is a hard error.
/// The error for "the socket is there, but this process may not reach it".
///
/// Worded so the reader can act: an agent that can re-run outside its sandbox
/// needs to be told that is the fix, and told it in terms it can match on. The
/// injected "Teach Fresh CLI" contract points at this phrasing.
fn socket_denied_error(session: &str, socket_paths: &SocketPaths) -> anyhow::Error {
    anyhow::anyhow!(
        "cannot reach the Fresh editor for session '{}': its control socket ({}) \
         could not be reached because connecting to it was denied. The editor is \
         most likely running — the socket simply lives outside this process's \
         sandbox. Re-run this command outside the sandbox.",
        session,
        socket_paths.control.display(),
    )
}

fn resolve_cmd_socket(session_override: Option<&str>) -> AnyhowResult<SocketPaths> {
    let session = match session_override {
        Some(s) if !s.trim().is_empty() => s.to_string(),
        _ => match std::env::var("FRESH_SESSION") {
            Ok(s) if !s.trim().is_empty() => s,
            // `--session` is one of the `--cmd` tokens, not a flag of its own
            // (`fresh --session <id> --cmd …` is rejected), so show where it
            // goes (#3804).
            _ => anyhow::bail!(
                "not inside a Fresh session; name one after the command, as in \
                 `fresh --cmd agent list --session <id>` (or run inside a Fresh \
                 workspace so $FRESH_SESSION is set)"
            ),
        },
    };

    let socket_paths = resolve_session(Some(&session))?;
    socket_paths.cleanup_if_stale();
    match socket_paths.probe_server() {
        ServerLiveness::Alive => Ok(socket_paths),
        // Denied rather than absent. Say so, and say what to do: a caller that
        // can re-run outside its sandbox (an agent with an escalation path)
        // can act on this, whereas "no running editor" sends it hunting for a
        // stale session that is in fact alive and well.
        ServerLiveness::Unreachable => Err(socket_denied_error(&session, &socket_paths)),
        ServerLiveness::Dead => {
            anyhow::bail!("no running Fresh editor for session '{}'", session)
        }
    }
}

/// How long a command-channel client waits for the editor to answer before
/// giving up.
///
/// The default suits a command that answers within a frame — a query, a split,
/// a dispatch. A command that *does* something slow before it can answer (a
/// workspace create runs `git worktree add` and waits for the agent process to
/// come up) passes its own, longer bound. Either way an explicit
/// `FRESH_CMD_TIMEOUT_MS` wins, so a caller can always widen the wait without
/// the CLI having to guess.
fn cmd_reply_timeout_or(default: std::time::Duration) -> std::time::Duration {
    std::env::var("FRESH_CMD_TIMEOUT_MS")
        .ok()
        .and_then(|v| v.trim().parse::<u64>().ok())
        .filter(|ms| *ms > 0)
        .map(std::time::Duration::from_millis)
        .unwrap_or(default)
}

/// The default wait: enough for any command that answers off the editor thread.
fn cmd_reply_timeout() -> std::time::Duration {
    cmd_reply_timeout_or(std::time::Duration::from_secs(10))
}

/// The wait for a command that builds something first. A workspace create adds
/// a git worktree and starts an agent, which on a large repository is seconds,
/// not milliseconds — timing that out and reporting failure would be wrong
/// about a create that is merely still running.
fn cmd_build_timeout() -> std::time::Duration {
    cmd_reply_timeout_or(std::time::Duration::from_secs(180))
}

/// Turn a bounded-read failure into an actionable message. A timeout here means
/// the editor accepted the connection but never answered — the signature of a
/// build whose event loop doesn't drain the control socket.
fn cmd_read_error(e: std::io::Error) -> anyhow::Error {
    if e.kind() == std::io::ErrorKind::TimedOut {
        anyhow::anyhow!(
            "the Fresh editor accepted the connection but did not answer within {:?}. \
             It may be busy, or running a build without command-channel support; \
             raise the wait with FRESH_CMD_TIMEOUT_MS if it is merely slow.",
            cmd_reply_timeout()
        )
    } else {
        anyhow::Error::from(e)
    }
}

/// A live command-channel connection: the socket plus the reader that carries
/// bytes buffered between replies. One reader for the whole exchange — a fresh
/// one per read would drop anything that arrived in the same chunk as the
/// previous message.
struct CmdConnection {
    conn: fresh::session_daemon::ipc::ClientConnection,
    reader: fresh::session_daemon::ipc::ControlReader,
}

impl CmdConnection {
    fn send(&self, msg: &fresh::session_daemon::protocol::ClientControl) -> AnyhowResult<()> {
        self.conn.write_control(&serde_json::to_string(msg)?)?;
        Ok(())
    }

    /// Read one reply, waiting at most `timeout`.
    fn recv_within(
        &mut self,
        timeout: std::time::Duration,
    ) -> AnyhowResult<Option<fresh::session_daemon::protocol::ServerControl>> {
        let line = self
            .reader
            .read_line_timeout(timeout)
            .map_err(cmd_read_error)?;
        match line {
            Some(line) => Ok(Some(serde_json::from_str(&line)?)),
            None => Ok(None),
        }
    }
}

/// Connect to the resolved socket and complete the client handshake. Reads are
/// deadline-bounded, so the client can never hang on an editor that accepts the
/// connection and then never answers.
fn connect_cmd(socket_paths: &SocketPaths) -> AnyhowResult<CmdConnection> {
    // A sandbox that leaves the editor's pid visible (Landlock without a PID
    // namespace) passes the liveness probe and is refused here instead, so the
    // denial has to be translated at both sites or it surfaces as a bare EPERM.
    let conn =
        fresh::session_daemon::ipc::ClientConnection::connect(socket_paths).map_err(|e| {
            if e.kind() == std::io::ErrorKind::PermissionDenied {
                socket_denied_error(
                    &std::env::var("FRESH_SESSION").unwrap_or_else(|_| "?".to_string()),
                    socket_paths,
                )
            } else {
                anyhow::Error::from(e)
            }
        })?;
    let mut reader = conn.control_reader();
    let accepted = client_handshake_reading(&conn, || {
        reader
            .read_line_timeout(cmd_reply_timeout())
            .map_err(cmd_read_error)
    })?;
    if !accepted {
        // client_handshake already printed the mismatch reason.
        anyhow::bail!("handshake with the Fresh editor failed");
    }
    Ok(CmdConnection { conn, reader })
}

/// Read control replies until a `ScriptResult` arrives (or an error/EOF/timeout).
/// Returns `(ok, error, output)`.
fn read_script_result(
    conn: &mut CmdConnection,
    timeout: std::time::Duration,
) -> AnyhowResult<(bool, Option<String>, Option<String>)> {
    use fresh::session_daemon::protocol::ServerControl;
    loop {
        match conn.recv_within(timeout)? {
            Some(ServerControl::ScriptResult { ok, error, output }) => {
                return Ok((ok, error, output))
            }
            Some(ServerControl::Error { message }) => anyhow::bail!("server error: {}", message),
            Some(_) => continue,
            None => anyhow::bail!("server closed the connection before answering"),
        }
    }
}

/// Dispatch a `--cmd cmd ...` / `--cmd split ...` / `--cmd workspace ...` /
/// `--cmd agent ...` invocation against a running editor. `tokens` is the full
/// `--cmd` vector (leading verb included).
fn run_cmd_command(tokens: &[&str]) -> AnyhowResult<()> {
    let (session, rest) = extract_session_flag(tokens);
    let session = session.as_deref();

    match rest.first().copied() {
        Some("script") => {
            match &rest[1..] {
                ["run", from @ ..] => script_run(session, from),
                ["check", from @ ..] => script_check(from),
                ["api", query, flags @ ..] => script_api(query, flags),
                ["api"] => {
                    eprintln!("usage: fresh --cmd script api <query> [--json]");
                    std::process::exit(2);
                }
                ["types"] => script_types(),
                _ => {
                    eprintln!("usage: fresh --cmd script api <query>     search the API by name or description");
                    eprintln!("       fresh --cmd script check [FILE|-]  parse + check editor.* names, without running");
                    eprintln!("       fresh --cmd script run [FILE|-]    evaluate against this workspace (default: stdin)");
                    eprintln!("       fresh --cmd script types           paths of the API declaration files");
                    std::process::exit(2);
                }
            }
        }
        // `init reload` only — every other `init` form is the *package*
        // initializer, which `Args::from` handles and which never touches a
        // running editor. Two different `init`s is unfortunate, but `reload`
        // belongs with the thing it reloads.
        Some("init") if rest.get(1).copied() == Some("reload") => init_reload_command(session),
        Some("command") => match &rest[1..] {
            ["run", name] => command_run_command(session, name),
            ["list", query] => command_list_command(session, Some(query)),
            ["list"] => command_list_command(session, None),
            _ => {
                eprintln!(
                    "usage: fresh --cmd command run \"<name>\"   run a registered command by its palette name"
                );
                eprintln!(
                    "       fresh --cmd command list [QUERY]    list registered commands (built-in + plugin)"
                );
                std::process::exit(2);
            }
        },
        Some("workspace") => {
            match &rest[1..] {
                ["list", flags @ ..] => orchestrator_list_command(session, flags, false),
                _ => {
                    eprintln!("usage: fresh --cmd workspace list [--json]   every workspace the dock tracks");
                    std::process::exit(2);
                }
            }
        }
        Some("agent") => match &rest[1..] {
            ["list", flags @ ..] => orchestrator_list_command(session, flags, true),
            ["get", id, flags @ ..] => orchestrator_get_command(session, id, flags),
            ["explain", id, flags @ ..] => orchestrator_explain_command(session, id, flags),
            ["wait", id, flags @ ..] => orchestrator_wait_command(session, id, flags),
            ["start", cmd, flags @ ..] => orchestrator_start_command(session, cmd, flags),
            _ => {
                eprintln!("usage: fresh --cmd agent list [--json]                          live workspaces and their agent state");
                eprintln!("       fresh --cmd agent get <ID> [--json]                      one workspace (ID: workspaceId, window number, or dock name)");
                eprintln!("       fresh --cmd agent explain <ID> [--json]                  why it shows that state: rule, evidence, timing");
                eprintln!("       fresh --cmd agent wait <ID> [--until STATE[,STATE]] [--timeout SECS] [--json]");
                eprintln!("                                                                block until the agent is quiet (or in STATE); exit 3 on timeout");
                eprintln!("       fresh --cmd agent start <CMD> [--prompt TEXT] [--auto] [--no-teach] [--no-wait] [--timeout SECS] [--json]");
                eprintln!("                                                                launch CMD in this workspace and confirm it came up; exit 1 if not");
                std::process::exit(2);
            }
        },
        _ => {
            eprintln!("Unknown command: {}", rest.join(" "));
            eprintln!("usage: fresh --cmd script <api|check|run|types> ...");
            eprintln!("       fresh --cmd command <run|list> ...");
            eprintln!("       fresh --cmd workspace list");
            eprintln!("       fresh --cmd agent <list|get|explain|wait|start> ...");
            eprintln!("       fresh --cmd init reload");
            std::process::exit(2);
        }
    }
}

// ===========================================================================
// `fresh --cmd workspace ...` / `fresh --cmd agent ...` — the orchestrator
// over the control socket.
//
// Each verb is a script evaluated against the running editor through the
// same channel as `script run`, so it carries the same authorization (the
// workspace's capability token) and the same targeting (`$FRESH_SESSION`
// or `--session`). The scripts only call the orchestrator plugin's published
// API (`editor.getPluginApi("orchestrator")`), so what the CLI prints is
// exactly what a script could see — stable `workspaceId`s included.
// ===========================================================================

/// `--name VALUE` or `--name=VALUE`; `None` when the flag is absent. A flag
/// written with nothing usable after it exits 2 rather than falling back to
/// the default — for a CLI an agent drives, a silently dropped value is the
/// worst failure it could have.
///
/// **"Nothing usable" includes the next flag.** `--prompt --timeout 30` used
/// to set the prompt to the literal `--timeout` and then read `30` as a stray
/// argument, which is precisely the silent drop the paragraph above promises
/// not to do: the agent asked for a prompt and a timeout and got neither,
/// with a zero exit. A value that begins with `-` is therefore a usage error,
/// and `--name=-x` is how you pass one on purpose.
fn flag_value<'a>(flags: &[&'a str], name: &str) -> Option<&'a str> {
    match flag_value_checked(flags, name) {
        Ok(v) => v,
        Err(msg) => {
            eprintln!("{msg}");
            std::process::exit(2);
        }
    }
}

/// [`flag_value`] without the exit, so the rule above can be tested.
fn flag_value_checked<'a>(flags: &[&'a str], name: &str) -> Result<Option<&'a str>, String> {
    if let Some(i) = flags.iter().position(|f| *f == name) {
        return match flags.get(i + 1).copied().filter(|v| !v.starts_with('-')) {
            Some(v) => Ok(Some(v)),
            None => Err(format!(
                "{name} wants a value (use {name}=VALUE for one starting with `-`)"
            )),
        };
    }
    let prefix = format!("{name}=");
    Ok(flags.iter().find_map(|f| f.strip_prefix(prefix.as_str())))
}

/// How a verb's script says "and the outcome was exceptional" through a
/// channel that only carries the script's return value.
///
/// **Record Separator, not a word.** These were `\nTIMED_OUT` and
/// `\nSTART_FAILED`, matched with `ends_with` and removed with
/// `trim_end_matches` — so output whose own last line was one of those tokens
/// set the exit code, and `trim_end_matches` stripped every repetition rather
/// than the one the script appended. `\x1e` cannot occur in a workspace name,
/// an agent's error text or a JSON document, and [`strip_sentinel`] removes
/// exactly one.
const SENTINEL_TIMED_OUT: &str = "\u{1e}TIMED_OUT";
const SENTINEL_START_FAILED: &str = "\u{1e}START_FAILED";

/// `(what to print, whether the sentinel was there)`.
fn strip_sentinel<'a>(text: &'a str, sentinel: &str) -> (&'a str, bool) {
    match text.strip_suffix(sentinel) {
        Some(rest) => (rest.trim_end(), true),
        None => (text.trim_end(), false),
    }
}

fn has_flag(flags: &[&str], name: &str) -> bool {
    flags.contains(&name)
}

/// `--timeout SECS`, or `default` when absent. A value that is not a number
/// is a usage error (exit 2), like any other malformed flag.
fn parse_timeout_flag(flags: &[&str], default: u64) -> u64 {
    match flag_value(flags, "--timeout") {
        Some(v) => match v.parse::<u64>() {
            Ok(n) if n > 0 => n,
            _ => {
                eprintln!(
                    "--timeout wants a whole number of seconds, at least 1, got '{}'",
                    v
                );
                std::process::exit(2);
            }
        },
        None => default,
    }
}

fn orchestrator_api_prelude() -> &'static str {
    r#"
    const api = editor.getPluginApi("orchestrator");
    if (!api) throw new Error("the orchestrator plugin is not loaded in this editor");
    await editor.loadWorkspaces();
    "#
}

fn orchestrator_list_command(
    session: Option<&str>,
    flags: &[&str],
    agents_only: bool,
) -> AnyhowResult<()> {
    let json = has_flag(flags, "--json");
    let script = format!(
        r#"{prelude}
        const rows = api.listWorkspaces().filter(function (w) {{ return {agents_only} ? w.kind === "live" : true; }});
        if ({json}) return JSON.stringify(rows, null, 2);
        if (rows.length === 0) return "no workspaces";
        const id = function (w) {{ return w.workspaceId; }};
        const cols = [["ID", id], ["STATE", function (w) {{ return w.agentState; }}], ["NAME", function (w) {{ return (w.active ? "* " : "  ") + w.name; }}], ["BRANCH", function (w) {{ return w.branch || ""; }}], ["ROOT", function (w) {{ return w.root; }}]];
        const wide = function (v) {{ return editor.stringWidth(String(v)); }};
        const widths = cols.map(function (c) {{ return rows.reduce(function (m, w) {{ return Math.max(m, wide(c[1](w))); }}, wide(c[0])); }});
        const pad = function (v, n) {{ const s = String(v); return s + " ".repeat(Math.max(0, n - wide(s))); }};
        const line = function (cells) {{ return cells.map(function (v, i) {{ return i === cols.length - 1 ? String(v) : pad(v, widths[i]); }}).join("  "); }};
        return [line(cols.map(function (c) {{ return c[0]; }}))].concat(rows.map(function (w) {{ return line(cols.map(function (c) {{ return c[1](w); }})); }})).join("\n");
        "#,
        prelude = orchestrator_api_prelude(),
    );
    submit_orchestrator_script(session, script)
}

fn orchestrator_get_command(session: Option<&str>, id: &str, flags: &[&str]) -> AnyhowResult<()> {
    let json = has_flag(flags, "--json");
    let target = serde_json::to_string(id)?;
    let script = format!(
        r#"{prelude}
        const w = api.getWorkspace({target});
        if (!w) throw new Error("no such workspace: " + {target});
        if ({json}) return JSON.stringify(w, null, 2);
        const out = [];
        const put = function (k, v) {{ if (v !== undefined && v !== null && v !== "") out.push(k.padEnd(12) + String(v)); }};
        put("id", w.workspaceId); put("name", w.name); put("kind", w.kind);
        put("active", w.active); put("state", w.agentState); put("branch", w.branch); put("root", w.root);
        put("project", w.projectPath); put("folder", w.folderId); put("title", w.title); put("backend", w.backend);
        if (w.git) put("git", "dirty " + (w.git.dirty || 0) + "  ahead " + (w.git.ahead || 0) + "  behind " + (w.git.behind || 0));
        put("why", w.explain.reasons.join("; "));
        return out.join("\n");
        "#,
        prelude = orchestrator_api_prelude(),
    );
    submit_orchestrator_script(session, script)
}

fn orchestrator_explain_command(
    session: Option<&str>,
    id: &str,
    flags: &[&str],
) -> AnyhowResult<()> {
    let json = has_flag(flags, "--json");
    let target = serde_json::to_string(id)?;
    let script = format!(
        r#"{prelude}
        const w = api.getWorkspace({target});
        if (!w) throw new Error("no such workspace: " + {target});
        const ex = w.explain;
        if ({json}) return JSON.stringify(ex, null, 2);
        const out = [w.name + ": " + ex.state];
        ex.reasons.forEach(function (r) {{ out.push("  - " + r); }});
        if (ex.question !== null) out.push("  question: " + JSON.stringify(ex.question));
        if (ex.rule !== null) out.push("  rule:     /" + ex.rule + "/i");
        out.push("  rules:    v" + ex.rules.version + " (" + ex.rules.source + ")");
        if (ex.recentLines.length) out.push("  recent:   " + JSON.stringify(ex.recentLines));
        return out.join("\n");
        "#,
        prelude = orchestrator_api_prelude(),
    );
    submit_orchestrator_script(session, script)
}

fn orchestrator_wait_command(session: Option<&str>, id: &str, flags: &[&str]) -> AnyhowResult<()> {
    let json = has_flag(flags, "--json");
    let target = serde_json::to_string(id)?;
    let until_flag = flag_value(flags, "--until");
    let until: Vec<String> = until_flag
        .map(|v| {
            v.split(',')
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty())
                .collect()
        })
        .unwrap_or_default();
    if until_flag.is_some() && until.is_empty() {
        eprintln!("--until wants at least one state");
        std::process::exit(2);
    }
    for st in &until {
        if !matches!(
            st.as_str(),
            "working" | "blocked" | "done" | "idle" | "unknown"
        ) {
            eprintln!(
                "unknown state '{}': expected working, blocked, done, idle or unknown",
                st
            );
            std::process::exit(2);
        }
    }
    let timeout_secs = parse_timeout_flag(flags, 300);
    let until_js = if until.is_empty() {
        "undefined".to_string()
    } else {
        serde_json::to_string(&until)?
    };
    let script = format!(
        r#"{prelude}
        const r = await api.waitForState({target}, {{ until: {until_js}, timeoutMs: {timeout_ms} }});
        const body = ({json}) ? JSON.stringify(r, null, 2)
            : r.workspaceId + " " + r.state + (r.timedOut ? " (timed out after " : " (after ") + (r.elapsedMs / 1000).toFixed(1) + "s)";
        return body + (r.timedOut ? {sentinel} : "");
        "#,
        sentinel = serde_json::to_string(SENTINEL_TIMED_OUT)?,
        prelude = orchestrator_api_prelude(),
        timeout_ms = timeout_secs.saturating_mul(1000),
    );
    // The editor holds the reply until the wait settles, so read for as long
    // as the wait may take (plus slack), not the usual build timeout.
    let read_timeout = std::time::Duration::from_secs(timeout_secs.saturating_add(15));
    let text = submit_script_capture(session, script, true, read_timeout, true)?;
    let (shown, timed_out) = strip_sentinel(&text, SENTINEL_TIMED_OUT);
    if !shown.is_empty() {
        println!("{}", shown);
    }
    if timed_out {
        std::process::exit(3);
    }
    Ok(())
}

fn orchestrator_start_command(
    session: Option<&str>,
    cmd: &str,
    flags: &[&str],
) -> AnyhowResult<()> {
    let json = has_flag(flags, "--json");
    let timeout_secs = parse_timeout_flag(flags, 15);
    let script = format!(
        r#"{prelude}
        const r = await api.runAgent({{
            agent: {cmd},
            prompt: {prompt},
            auto: {auto},
            teach: {teach},
            wait: {wait},
            readyTimeoutMs: {timeout_ms},
        }});
        const body = ({json}) ? JSON.stringify(r, null, 2)
            : r.workspaceId + " " + r.agent + " " + (r.ready ? "ready" : r.error ? "FAILED: " + r.error : "started (not waited for)") + " state=" + r.state;
        return body + (r.ready || !r.error ? "" : {sentinel});
        "#,
        sentinel = serde_json::to_string(SENTINEL_START_FAILED)?,
        prelude = orchestrator_api_prelude(),
        cmd = serde_json::to_string(cmd)?,
        prompt = serde_json::to_string(flag_value(flags, "--prompt").unwrap_or(""))?,
        auto = has_flag(flags, "--auto"),
        teach = !has_flag(flags, "--no-teach"),
        wait = !has_flag(flags, "--no-wait"),
        timeout_ms = timeout_secs.saturating_mul(1000),
    );
    let read_timeout = std::time::Duration::from_secs(timeout_secs.saturating_add(30));
    let text = submit_script_capture(session, script, true, read_timeout, true)?;
    let (shown, failed) = strip_sentinel(&text, SENTINEL_START_FAILED);
    if !shown.is_empty() {
        println!("{}", shown);
    }
    if failed {
        std::process::exit(1);
    }
    Ok(())
}

// ===========================================================================
// `fresh --cmd help` — feature guides with generated reference sections
// ===========================================================================

/// The tour-manifest JSON schema, embedded from the same file the
/// code-tour plugin ships and validates against
/// (`plugins/schemas/tour.schema.json`), so the reference `help tour`
/// prints cannot drift from what the editor actually loads.
const TOUR_SCHEMA_JSON: &str = include_str!("../plugins/schemas/tour.schema.json");

/// The generated plugin-API declarations (`write_fresh_dts` output) as
/// this build embeds them — the authoritative answer to "what can a
/// script call *in this binary*", available before the editor has ever
/// run and written its config-dir copy.
const EMBEDDED_FRESH_DTS: &str = include_str!("../plugins/lib/fresh.d.ts");

/// `fresh --cmd help [TOPIC]` — long-form feature guides on stdout.
///
/// English-only, like the other `--cmd` verb output. The reference
/// sections are *generated* from artifacts compiled into this binary —
/// the tour schema, the API declarations — not hand-maintained prose, so
/// they describe the running version rather than whenever someone last
/// edited a help string.
fn help_command(topic: &[&str]) -> AnyhowResult<()> {
    match topic {
        [] | ["topics"] => {
            println!("usage: fresh --cmd help <topic>   (short form: fresh --skill [<topic>])");
            println!();
            println!("topics:");
            println!(
                "  tour     guided code tours — authoring, both manifest formats \
                 (fresh + VS Code CodeTour), generated schema reference"
            );
            println!(
                "  script   drive a running editor with TypeScript — verbs, examples, \
                 the API surface of this build"
            );
            println!(
                "  plugin   write init.ts / a plugin — the runtime contract, the \
                 dev loop, a worked auto-refreshing panel"
            );
            Ok(())
        }
        ["tour", flags @ ..] => help_tour(flags),
        ["script", ..] => help_script(),
        ["plugin", ..] | ["plugins", ..] | ["init", ..] => help_plugin(),
        [other, ..] => {
            eprintln!("unknown help topic: {other} (available: tour, script, plugin)");
            std::process::exit(2);
        }
    }
}

/// `fresh --cmd help tour [--schema]` — how to author and open code tours.
fn help_tour(flags: &[&str]) -> AnyhowResult<()> {
    // `--schema` prints the raw JSON schema alone, for piping into a
    // validator or handing to an agent.
    if flags.contains(&"--schema") {
        println!("{}", TOUR_SCHEMA_JSON.trim_end());
        return Ok(());
    }
    print!("{}", tour_help_text()?);
    Ok(())
}

/// The `help tour` body. A separate builder so tests can assert the
/// generated reference tracks the embedded schema.
fn tour_help_text() -> AnyhowResult<String> {
    let mut out = String::from(
        "\
Guided code tours

Fresh plays guided walkthroughs of a codebase from a JSON manifest,
shown in the Utility Dock with a step rail and highlighted code.
Two formats load, auto-detected by content:

  .fresh-tour.json    fresh's native manifest (reference below)
  CodeTour .tour      VS Code CodeTour files are converted on load:
                      line/selection/pattern anchors become line ranges,
                      content-only steps keep their prose, and a
                      commit-hash `ref` is checked for drift.

Where tour files conventionally live (all dotfiles):
  .fresh-tour.json, .tour, main.tour, .vscode/main.tour
  .tours/, .vscode/tours/, .github/tours/   (either format, nested dirs ok)

Opening a tour:
  - Command palette: \"Tour: Load Definition...\" or \"Tour: Open Workspace
    Tour...\" — both open a file browser anchored at the workspace root
    with hidden files shown, so the manifests above are in reach.
  - From a script or agent (see also: fresh --cmd help script):
      echo 'return editor.getPluginApi(\"code-tour\")
        .openTour(\".fresh-tour.json\")' | fresh --cmd script run

Minimal manifest:
  {
    \"title\": \"Request pipeline\",
    \"description\": \"How a request reaches the handler\",
    \"schema_version\": \"1.0\",
    \"steps\": [
      { \"step_id\": 1, \"title\": \"Entry point\", \"file_path\": \"src/main.rs\",
        \"lines\": [1, 40], \"explanation\": \"## Where it starts\\n...\" }
    ]
  }

Format reference (generated from the schema this build ships):

",
    );

    let schema: serde_json::Value =
        serde_json::from_str(TOUR_SCHEMA_JSON).context("embedded tour schema is not valid JSON")?;
    push_schema_fields(&mut out, "Manifest", &schema);
    if let Some(defs) = schema["definitions"].as_object() {
        for (name, def) in defs {
            push_schema_fields(&mut out, name, def);
        }
    }
    out.push_str("Full JSON schema (machine-readable): fresh --cmd help tour --schema\n");
    Ok(out)
}

/// One schema object's fields — name, type, required/optional, prose —
/// read from the schema itself rather than restated by hand.
fn push_schema_fields(out: &mut String, title: &str, obj: &serde_json::Value) {
    use std::fmt::Write as _;
    let Some(props) = obj["properties"].as_object() else {
        return;
    };
    let required: Vec<&str> = obj["required"]
        .as_array()
        .map(|a| a.iter().filter_map(|v| v.as_str()).collect())
        .unwrap_or_default();
    let _ = writeln!(out, "{title}:");
    for (name, spec) in props {
        let ty = if let Some(vals) = spec["enum"].as_array() {
            vals.iter()
                .filter_map(|v| v.as_str())
                .collect::<Vec<_>>()
                .join("|")
        } else if spec["$ref"].is_string() {
            spec["$ref"]
                .as_str()
                .unwrap_or_default()
                .rsplit('/')
                .next()
                .unwrap_or_default()
                .to_string()
        } else {
            spec["type"].as_str().unwrap_or("any").to_string()
        };
        let req = if required.contains(&name.as_str()) {
            "required"
        } else {
            "optional"
        };
        let desc = spec["description"].as_str().unwrap_or("");
        let _ = writeln!(out, "  {name:<16} {ty:<22} {req:<9} {desc}");
    }
    out.push('\n');
}

/// `fresh --cmd help script` — the TypeScript scripting feature.
fn help_script() -> AnyhowResult<()> {
    print!("{}", script_help_text());
    Ok(())
}

/// The `help script` body. A separate builder so tests can assert the
/// API-surface section is generated from the embedded declarations.
fn script_help_text() -> String {
    let mut out = String::from(
        "\
Scripting the editor (TypeScript)

Drive a running Fresh with the same API plugins use. A script runs as
the body of an async function with an `editor` global; whatever it
returns is printed as JSON. Source comes from a file or stdin.

  fresh --cmd script run [FILE|-]           evaluate against this workspace
  fresh --cmd script check [FILE|-]         parse + check editor.* names, no run
  fresh --cmd script api <query> [--json]   search the API by name/description
  fresh --cmd script types                  paths of the API declaration files

Driving the editor without a script file:

  fresh --cmd init reload                   re-read + run ~/.config/fresh/init.ts
  fresh --cmd command run \"<name>\"          run a command by its palette name
  fresh --cmd command list [QUERY]          list registered commands

Those three are the author → reload → test loop for customizing the editor:
edit init.ts, `init reload`, then `command run` the command you registered.
No keystroke from the user is needed at any point.

Target a specific daemon with --session NAME (default: the daemon of the
current working directory). Inside a Fresh terminal the right session is
already in `$FRESH_SESSION`, so no flag is needed — reach for --session only
when running from outside, where `fresh --cmd daemon list` names the
candidates.

Examples:
  echo 'return editor.listBuffers().map(b => b.path)' | fresh --cmd script run
  fresh --cmd script api splitWindow
  fresh --cmd command list dashboard     # did my registerCommand land?
  fresh --cmd script run make-tour.ts    # author + open a code tour
                                         # (see: fresh --cmd help tour)

See also: fresh --cmd help plugin   — the runtime contract, and a worked
                                      auto-refreshing panel

",
    );

    // Generated: what this binary's API actually contains, counted from the
    // embedded declarations rather than asserted in prose.
    use std::fmt::Write as _;
    let entries = parse_dts_entries(EMBEDDED_FRESH_DTS, "fresh.d.ts");
    let callable = entries.iter().filter(|e| e.signature.contains('(')).count();
    out.push_str("API surface of this build (generated from the shipped declarations):\n");
    let _ = writeln!(
        out,
        "  fresh.d.ts: {} documented members, {} callable",
        entries.len(),
        callable
    );
    out.push('\n');
    out.push_str(
        "Search it with `fresh --cmd script api <query>`; `fresh --cmd script types`\n\
         prints where the full declaration files live on disk.\n",
    );
    out
}

/// `fresh --cmd help plugin` — how to write init.ts / a plugin.
fn help_plugin() -> AnyhowResult<()> {
    print!("{}", plugin_help_text());
    Ok(())
}

/// The `help plugin` body.
///
/// Aimed squarely at someone — usually an agent, working in one of Fresh's own
/// embedded terminals — who has been asked to customize the editor and wants
/// to get it right on the first attempt. The two things that stop that are
/// (a) not knowing the runtime's shape, and (b) not knowing the one shape a
/// live panel has to have. Both are stated here rather than left to be
/// rediscovered by trial.
fn plugin_help_text() -> String {
    String::from(
        r#"Writing init.ts and plugins (TypeScript)

Your customization lives in ~/.config/fresh/init.ts. It is loaded as a
plugin at startup and can register commands, hook events, draw panels, and
run processes. `fresh --cmd init reload` re-runs it; nothing needs restarting.

THE DEV LOOP (no keystrokes from the user required)

  1. edit  ~/.config/fresh/init.ts
  2. fresh --cmd init check           syntax, without running it
  3. fresh --cmd init reload          re-read + run it; errors exit non-zero
  4. fresh --cmd command run "My Command"     exercise what you registered
     fresh --cmd command list My                 ...or check it registered

  Reloading drops the previous copy's commands, handlers, event subscriptions,
  settings and timers before the new source runs, so iterating never stacks
  duplicates.

THE RUNTIME, IN FULL

  - ES2020 in QuickJS. `new Date()`, `Math.random()`, `JSON`, `padEnd` etc.
    all work. No DOM, no Node, no `require`/`import` of npm packages.
  - Top-level `await` is available; init.ts is evaluated as an async body.
  - An **unhandled promise rejection is fatal to the plugin runtime**, not a
    logged warning. Any detached async work — a fire-and-forget IIFE, a
    background loop, a handler you don't await — must catch its own errors.
    This is the single most common way a plugin takes the editor's plugin
    thread down with it.
  - `setVirtualBufferContent(id, entries)` takes an array of *span objects*,
    not strings: `[{ text: "a\n" }, { text: "b\n" }]`. Spans are concatenated
    verbatim, so nothing inserts newlines for you.
  - Handlers are named, not closures, because the host invokes them by name
    across the boundary. Declare them with the `registerHandler` global:
        registerHandler("my_handler", async function () { ... });
        editor.registerCommand("My Command", "desc", "my_handler", null);
  - **Each plugin gets its own realm, and so does each `script run`.**
    `registerHandler` puts the function on *that realm's* `globalThis`, so
    init.ts can call its own handlers directly — but a script submitted with
    `script run` cannot see them, and will report them `undefined`. A script
    reaches a plugin through `editor.runCommand("...")` or through an API the
    plugin published with `editor.exportPluginApi(...)` / read back with
    `getPluginApi("...")`. Nothing else crosses between realms.
  - Most `editor.*` calls that ask the host a question are async and return a
    promise — `getBufferText`, `createVirtualBuffer`, `runOnTarget`,
    `listCommands`. Await them.
  - Layout mutations are queued, not immediate. After creating/closing splits
    or buffers, `await editor.flush()` before reading state back, or you will
    read the layout as it was.
  - `editor.runOnTarget(cmd, args, cwd)` runs the program directly, on the
    active window's machine (its SSH host or container, if remote) — no
    shell. No pipes, globs, quoting or $VARS; pass args pre-split. It inherits
    the editor's PATH, so `git` and `gh` resolve by bare name. Do not wrap it
    in `/bin/sh -lc` — that sources the user's profile and can hang.
  - `editor.setInterval(ms, "handler_name")` is the low-effort way to do
    anything periodic: the host drives it, a throw in one tick doesn't stop
    the next, and it is cancelled for you on reload. A detached
    `while (alive) { await editor.delay(ms); ... }` loop also works and is
    better when iterations depend on each other — but then *you* own the
    three things the timer handles: one unguarded throw kills the loop
    silently, nothing cancels it on reload (gate it on an identity, not a
    boolean, or a reopen leaves two loops racing), and the first iteration
    is one period late unless you also run the work once up front.
  - `editor.delay(ms)` is also how you put a timeout on anything:
        const timedOut = Symbol("timeout");
        const outcome = await Promise.race([
            work().then(() => "ok"),
            editor.delay(8000).then(() => timedOut),
        ]);
  - `padToChars` / `truncateToChars` on a text entry are applied when the line
    is *drawn*. `getBufferText()` returns the text unpadded, so column
    alignment can't be verified by reading back. Embed real spaces with
    `padEnd` if you need alignment that survives read-back.
  - `listWorkspaces()` also lists worktrees that exist on disk but have
    never been opened — there is no window yet, and `setActiveWindow` does
    nothing for their `workspaceId`. Use
    `getPluginApi("orchestrator").focusWorkspace(workspaceId)`, which opens
    one first.

WORKED EXAMPLE — a live, auto-refreshing, clickable panel

  Distilled from plugins/dashboard.ts, which is the same thing at full size.
  Every line below is load-bearing; the notes after say which failure each
  one prevents.

    const editor = getEditor();
    let panelId = null;           // null = closed
    let opening = false;          // re-entrancy guard for the async open
    let token = 0;                // invalidates results from a previous open
    let inFlight = false;
    let timer = null;             // the one refresh timer, never two
    let rows = {};                // buffer row -> workspaceId
    let last = null;              // last good data, for stale-while-revalidate

    registerHandler("panel_render", async function () {
      if (panelId === null || inFlight) return;
      inFlight = true;
      const mine = token;
      try {
        const timedOut = Symbol("timeout");
        const orch = getPluginApi("orchestrator");
        const got = await Promise.race([
          orch.listWorkspaces(),
          editor.delay(8000).then(() => timedOut),
        ]);
        if (got !== timedOut) last = got;
      } catch (e) {
        // Keep `last`: a flaky refresh should degrade to old data, not blank
        // the panel. Swallowing here is what keeps the panel alive.
      } finally {
        inFlight = false;
      }
      if (mine !== token || panelId === null || last === null) return;
      rows = {};
      // Entries are *spans*, not lines: nothing inserts newlines for you,
      // and each must be an object — an array of bare strings is rejected.
      editor.setVirtualBufferContent(panelId, last.map(function (w, i) {
        rows[i] = w.workspaceId;
        // Real spaces: padToChars is render-only, invisible to getBufferText.
        return { text: w.name.padEnd(24) + " " + (w.branch || "") + "\n" };
      }));
    });

    registerHandler("open_panel", async function () {
      // Adopt a panel left over from a previous load of this file before
      // creating one: reload drops commands and timers, but a virtual buffer
      // outlives it, so `edit → reload → run` otherwise stacks a new panel
      // every iteration — the loop you are in while developing.
      if (panelId === null) {
        const existing = editor.listBuffers()
          .find(b => b.is_virtual && b.name === "Workspaces");
        if (existing) panelId = existing.id;
      }
      if (panelId !== null) { editor.showBuffer(panelId); }
      if (panelId === null) {
        if (opening) return;
        opening = true;
        try {
          const res = await editor.createVirtualBuffer({
            name: "Workspaces",      // findable later via listBuffers()
            readOnly: true, editingDisabled: true, showCursors: false,
          });
          panelId = res.bufferId;
          token++;
        } finally {
          opening = false;
        }
      }
      await globalThis.panel_render();          // instant first paint
      // Exactly one timer: re-running the command (or closing and reopening
      // the panel) must not double the refresh rate.
      if (timer === null) timer = editor.setInterval(5000, "panel_render");
    });
    editor.registerCommand("Workspaces", "live workspace panel",
                           "open_panel", null);

    registerHandler("panel_closed", function (ev) {
      if (ev.bufferId !== panelId) return;
      panelId = null;
      token++;
      // Stop refreshing a panel that is gone, and drop the id so a reopen
      // arms a fresh timer rather than skipping the `timer === null` check.
      if (timer !== null) { editor.clearInterval(timer); timer = null; }
    });
    editor.on("buffer_closed", "panel_closed");

    registerHandler("panel_click", function (ev) {
      if (ev.bufferId !== panelId) return;
      const target = rows[ev.buffer_row];
      // focusWorkspace, not setActiveWindow: a worktree that has never been
      // opened has no window to switch to yet.
      if (target !== undefined) getPluginApi("orchestrator").focusWorkspace(target);
    });
    editor.on("mouse_click", "panel_click");

  What each guard is for:
    - `opening`      createVirtualBuffer is async, so two opens in flight at
                     once would create two panels. dashboard.ts hit this for
                     real (its `ready` hook racing its own command).
    - `token`        a refresh that resolves after the panel was closed and
                     reopened would otherwise paint into the new panel with
                     the old panel's data.
    - `inFlight`     setInterval does not queue ticks; if a refresh outlasts
                     its period the next fires anyway.
    - `timer`        arming unconditionally would double the refresh rate on
                     every reopen, and again on every reload.
    - try/catch      a throw inside a refresh must not take the panel down.
                     (In a `delay` loop it would silently end the loop; here
                     it only costs one tick — but you still want `last` kept.)
    - Promise.race   a hung subprocess would otherwise wedge the panel
                     forever at whatever it last drew.
    - awaited first  without it the panel shows nothing until the first tick,
      render         which is the classic "stuck on loading…" panel.

  Scaling note: one ticker driving many independent items is better written
  as a fast tick plus a per-item TTL — re-run an item only once its own data
  is stale — so ambient cost tracks the sum of the items' rates instead of
  tick-rate × item-count. dashboard.ts does this at TICK_MS = 1000.

VERIFYING YOUR OWN WORK

  `setStatus` has no read side, so asserting on a status message from outside
  looks impossible. It is not: every status message is appended to
  `<state-dir>/logs/status-<pid>.log`, where <state-dir> is the one
  `fresh --cmd config paths` prints. That file is the readback channel for
  "did my command actually run and report what I expect".

  For anything else, `fresh --cmd script run` reads live state directly —
  `listBuffers()`, `getBufferText(id)`, `listSplits()`. Remember
  `await editor.flush()` before reading back after a layout change, and that
  a script runs in its own realm (above), so it sees the editor's state but
  not your plugin's variables.

DISCOVERY

  fresh --cmd script api <query>    search the API by name or description
  fresh --cmd script types          where fresh.d.ts / plugins.d.ts live
  fresh --cmd help script           driving a running editor from a shell
"#,
    )
}

/// `fresh --cmd script types` — print where the API declarations live.
///
/// The discovery verb. An agent that has just learned it can script the editor
/// needs to know what it may call; these two files are the answer, and they are
/// on disk rather than over the wire because that is where a coding agent is
/// already good at reading.
fn script_types() -> AnyhowResult<()> {
    let dir = fresh::config_io::DirectoryContext::from_system()?
        .config_dir
        .join("types");
    println!("{}", dir.join("fresh.d.ts").display());
    println!("{}", dir.join("plugins.d.ts").display());
    Ok(())
}

/// `fresh --cmd script run [FILE|-]` — evaluate a script in the editor.
///
/// The source comes from a file or stdin rather than argv: a script is
/// multi-line and full of quotes, and threading that through a shell's argument
/// vector mangles it. `fresh --cmd script run < s.ts`, a heredoc, or an explicit
/// path all work.
///
/// Whatever the script returns is printed as JSON; a throw becomes a non-zero
/// exit with the message on stderr.
fn script_run(session: Option<&str>, from: &[&str]) -> AnyhowResult<()> {
    let source = read_script_source(from)?;
    if source.trim().is_empty() {
        anyhow::bail!("empty script: pass a file, or pipe the source on stdin");
    }
    submit_script(session, source, false)
}

/// Send `source` to a live editor's script channel and report the outcome:
/// whatever the script returned on stdout, a throw on stderr with exit 1.
///
/// Every verb below is a thin wrapper over this. The script channel is
/// already the authorized, window-scoped, capability-checked way into a
/// running editor, so a new verb needs a new *script*, not a new socket
/// message — and the verb inherits the token check for free.
///
/// `unwrap_string` decodes a JSON string result before printing it. `script
/// run` leaves its output verbatim (a script's return value is data, and the
/// caller asked for JSON); the convenience verbs return prose meant to be
/// read, where the surrounding quotes and `\n` escapes would be noise.
fn submit_script(session: Option<&str>, source: String, unwrap_string: bool) -> AnyhowResult<()> {
    let text = submit_script_capture(session, source, unwrap_string, cmd_build_timeout(), false)?;
    if !text.is_empty() {
        println!("{}", text);
    }
    Ok(())
}

/// `submit_script` for the orchestrator verbs: same channel, plain error
/// messages.
fn submit_orchestrator_script(session: Option<&str>, source: String) -> AnyhowResult<()> {
    let text = submit_script_capture(session, source, true, cmd_build_timeout(), true)?;
    if !text.is_empty() {
        println!("{}", text);
    }
    Ok(())
}

/// Run `source` against the editor and return what it returned as text
/// (a returned string is unwrapped when `unwrap_string`; anything else is
/// its JSON). A script that throws prints its error and exits 1 here, the
/// way every `--cmd` verb reports failure.
fn submit_script_capture(
    session: Option<&str>,
    source: String,
    unwrap_string: bool,
    read_timeout: std::time::Duration,
    terse_errors: bool,
) -> AnyhowResult<String> {
    use fresh::session_daemon::protocol::ClientControl;

    let socket = resolve_cmd_socket(session)?;
    let mut conn = connect_cmd(&socket)?;
    conn.send(&ClientControl::RunScript { source })?;

    let (ok, error, output) = read_script_result(&mut conn, read_timeout)?;
    let text = match output {
        Some(out) if unwrap_string => serde_json::from_str::<String>(&out).unwrap_or(out),
        Some(out) => out,
        None => String::new(),
    };
    if !ok {
        if !text.is_empty() {
            println!("{}", text);
        }
        let error = error.unwrap_or_else(|| "script failed".to_string());
        // The orchestrator verbs throw plain messages ("no such workspace");
        // the QuickJS stack behind them is noise to a shell user, so print
        // the message alone. A `script run` author keeps the whole thing.
        let shown = if terse_errors {
            error
                .split("    at ")
                .next()
                .unwrap_or(&error)
                .trim_end()
                .trim_end_matches(':')
                .to_string()
        } else {
            error
        };
        eprintln!("{}", shown);
        std::process::exit(1);
    }
    Ok(text)
}

/// `fresh --cmd init reload` — re-read and run `~/.config/fresh/init.ts` in
/// the running editor.
///
/// The loop this closes: an agent editing init.ts on the user's behalf could
/// previously check its syntax (`init check`) but not *run* it, because
/// reload was palette-only — so every iteration needed a human keystroke.
/// `reloadPlugin("init.ts")` is not the substitute it looks like: init.ts is
/// loaded from source under a sentinel path, not from disk by name.
///
/// Exits non-zero with the parse/eval error when the new source does not
/// load, in which case the previous init.ts is still the live one.
fn init_reload_command(session: Option<&str>) -> AnyhowResult<()> {
    submit_script(session, init_reload_script().to_string(), true)
}

/// The script `init reload` submits. Split out so a test can check it still
/// parses and still names only real API members — these sources never go
/// through `script check`, so nothing else would catch a typo in one until a
/// user hit the verb.
fn init_reload_script() -> &'static str {
    r#"
    const loaded = await editor.reloadInit();
    return loaded
        ? "init.ts: reloaded"
        : "init.ts: nothing to load (no init.ts, or started with --no-init / --safe)";
    "#
}

/// `fresh --cmd command run "<name>"` — invoke a registered command by the
/// name the palette shows, built-in or plugin-registered.
///
/// This is how an agent tests a command it just registered *through the path
/// the user will take*, rather than by calling the plugin's exported function
/// and hoping registration also worked.
fn command_run_command(session: Option<&str>, name: &str) -> AnyhowResult<()> {
    submit_script(session, command_run_script(name)?, true)
}

/// The script `command run` submits, with `name` JSON-encoded so a command
/// containing a quote or a backslash cannot break out of the literal.
fn command_run_script(name: &str) -> AnyhowResult<String> {
    let encoded = serde_json::to_string(name)?;
    Ok(format!(
        r#"
        const name = {encoded};
        await editor.runCommand(name);
        return "ran: " + name;
        "#
    ))
}

/// `fresh --cmd command list [QUERY]` — every registered command, optionally
/// filtered by a case-insensitive substring of the name or description.
///
/// Answers "did my registerCommand land, and under what name" in one call —
/// which is the question behind most "my command isn't in the palette" hunts.
/// Filtering happens in the editor so a large registry doesn't cross the
/// socket just to be discarded here.
fn command_list_command(session: Option<&str>, query: Option<&str>) -> AnyhowResult<()> {
    submit_script(session, command_list_script(query)?, true)
}

/// The script `command list` submits.
fn command_list_script(query: Option<&str>) -> AnyhowResult<String> {
    let encoded = serde_json::to_string(query.unwrap_or(""))?;
    Ok(format!(
        r#"
            const q = {encoded}.toLowerCase();
            const rows = (await editor.listCommands()).filter(function (c) {{
                return !q
                    || c.name.toLowerCase().indexOf(q) >= 0
                    || c.description.toLowerCase().indexOf(q) >= 0;
            }});
            if (rows.length === 0) {{
                return q ? "no command matches " + JSON.stringify(q) : "no commands registered";
            }}
            const width = rows.reduce(function (w, c) {{
                return Math.max(w, c.name.length);
            }}, 0);
            return rows.map(function (c) {{
                const origin = c.source === "plugin" ? "plugin:" + c.plugin : "builtin";
                return c.name.padEnd(width) + "  " + origin.padEnd(16) + "  " + c.description;
            }}).join("\n");
            "#
    ))
}

/// One `editor` member (or exported type) found in a `.d.ts`, with the doc
/// comment that precedes it.
struct ApiEntry {
    /// Declared name, e.g. `splitWindow`.
    name: String,
    /// The declaration line, trimmed.
    signature: String,
    /// The `/** … */` block above it, comment markers stripped.
    doc: Vec<String>,
    /// Which file it came from, for the header line.
    source: String,
}

/// Pull every documented declaration out of a `.d.ts`.
///
/// A deliberately small scanner rather than a TypeScript parse: the input is
/// generated by `write_fresh_dts`, so its shape is known, and the cost of
/// being approximate here is a slightly-off signature line — not a wrong
/// answer about whether something exists.
fn parse_dts_entries(text: &str, source: &str) -> Vec<ApiEntry> {
    let mut entries = Vec::new();
    let mut doc: Vec<String> = Vec::new();
    let mut in_doc = false;

    for line in text.lines() {
        let t = line.trim();
        if t.starts_with("/**") {
            doc.clear();
            in_doc = true;
            // `/** one-liner */`
            if let Some(rest) = t.strip_prefix("/**").and_then(|r| r.strip_suffix("*/")) {
                doc.push(rest.trim().to_string());
                in_doc = false;
            } else if let Some(rest) = t.strip_prefix("/**").map(str::trim) {
                // `/** First words` — the block's text starts on its opening line.
                if !rest.is_empty() {
                    doc.push(rest.to_string());
                }
            }
            continue;
        }
        if in_doc {
            // A block may close on its last line of text (`*  last words. */`,
            // the shape the plugin declarations are emitted in) as well as on
            // a line of its own; missing that swallowed every declaration
            // after it (#3804).
            let (text, closes) = match t.strip_suffix("*/") {
                Some(text) => (text, true),
                None => (t, false),
            };
            let text = text.trim_start_matches('*').trim();
            if !text.is_empty() || !closes {
                doc.push(text.to_string());
            }
            in_doc = !closes;
            continue;
        }
        if t.is_empty() || t.starts_with("//") || t == "}" || t == "};" {
            continue;
        }

        // A declaration we can name: `foo(...)`, `foo: T;`, or `type Foo = {`.
        let name = if let Some(rest) = t.strip_prefix("type ") {
            rest.split([' ', '=', '<']).next().unwrap_or("").to_string()
        } else {
            let head: String = t
                .chars()
                .take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '$')
                .collect();
            let after = t[head.len()..].trim_start();
            if head.is_empty()
                || !(after.starts_with('(') || after.starts_with(':') || after.starts_with('<'))
            {
                doc.clear();
                continue;
            }
            head
        };

        if !name.is_empty() {
            entries.push(ApiEntry {
                name,
                signature: t.trim_end_matches(';').to_string(),
                doc: std::mem::take(&mut doc),
                source: source.to_string(),
            });
        } else {
            doc.clear();
        }
    }
    entries
}

/// Where the API declarations live, and their contents.
fn read_api_declarations() -> AnyhowResult<Vec<(String, String)>> {
    let dir = fresh::config_io::DirectoryContext::from_system()?
        .config_dir
        .join("types");
    let mut out = Vec::new();
    for file in ["fresh.d.ts", "plugins.d.ts"] {
        let path = dir.join(file);
        if let Ok(text) = std::fs::read_to_string(&path) {
            out.push((file.to_string(), text));
        }
    }
    if out.is_empty() {
        anyhow::bail!(
            "no API declarations found in {} — start the editor once to write them",
            dir.display()
        );
    }
    Ok(out)
}

/// `fresh --cmd script api <query>` — find API members by name or description.
///
/// The alternative is grepping a 4000-line declaration file, where a search for
/// "split" returns every unrelated sense of the word. Matching the name first
/// and the prose second puts the verb you meant at the top, and printing each
/// hit with its doc comment means one call usually answers the question
/// outright.
fn script_api(query: &str, flags: &[&str]) -> AnyhowResult<()> {
    let json = flags.contains(&"--json");
    let needle = query.to_lowercase();
    let files = read_api_declarations()?;

    let mut by_name = Vec::new();
    let mut by_doc = Vec::new();
    // Names that only match sparsely (fzf-style), held back as a fallback.
    //
    // Substring matching alone answers "no API member matches" to a caller
    // who guessed a plausible-but-wrong name — `setCursor` for
    // `setBufferCursor`, `setBufferText` for `setVirtualBufferContent`. That
    // is the worst possible reply, because it reads as "the editor cannot do
    // this" when the member is right there under a name one word longer.
    // A subsequence match finds those, and is only consulted when nothing
    // matched properly, so it can never push a real hit down the list.
    let mut fuzzy_names: Vec<(i32, ApiEntry)> = Vec::new();
    for (source, text) in &files {
        for entry in parse_dts_entries(text, source) {
            if entry.name.to_lowercase().contains(&needle) {
                by_name.push(entry);
            } else if entry
                .doc
                .iter()
                .any(|line| line.to_lowercase().contains(&needle))
            {
                by_doc.push(entry);
            } else {
                let m = fresh::input::fuzzy::fuzzy_match(query, &entry.name);
                if m.matched {
                    fuzzy_names.push((m.score, entry));
                }
            }
        }
    }
    // Rank so the thing you can *call* comes first. A search for "split"
    // should answer with `splitWindow(...)`, not with the `splitId` field of
    // six different record types — which is exactly how grepping the
    // declaration file fails.
    by_name.sort_by_key(|e| {
        let callable = e.signature.contains('(');
        let prefix = e.name.to_lowercase().starts_with(&needle);
        (!callable as usize) * 1000 + (!prefix as usize) * 100 + e.name.len()
    });
    // The same field name appears on many record types; one is informative,
    // six is noise.
    by_name.dedup_by(|a, b| a.name == b.name && a.signature == b.signature);
    let mut hits: Vec<ApiEntry> = by_name.into_iter().chain(by_doc).collect();

    // Only when nothing matched outright: offer the near-misses, best first
    // and capped, so a wrong guess gets an answer instead of a dead end.
    let mut fuzzy_fallback = false;
    if hits.is_empty() && !fuzzy_names.is_empty() {
        fuzzy_fallback = true;
        fuzzy_names.sort_by_key(|(score, e)| (std::cmp::Reverse(*score), e.name.len()));
        fuzzy_names.dedup_by(|a, b| a.1.name == b.1.name && a.1.signature == b.1.signature);
        hits = fuzzy_names.into_iter().take(8).map(|(_, e)| e).collect();
    }

    if hits.is_empty() {
        eprintln!(
            "no API member matches '{}'. Try a shorter or more general word \
             (e.g. 'split', 'terminal', 'buffer').",
            query
        );
        std::process::exit(1);
    }

    // Say so, on stderr, so `--json` output stays machine-readable and a
    // caller can tell "this is exactly what you asked for" from "this is the
    // closest thing that exists".
    if fuzzy_fallback {
        eprintln!("no exact match for '{query}' — showing the closest names:\n");
    }

    if json {
        let payload: Vec<serde_json::Value> = hits
            .iter()
            .map(|e| {
                serde_json::json!({
                    "name": e.name,
                    "signature": e.signature,
                    "doc": e.doc.join("\n"),
                    "source": e.source,
                })
            })
            .collect();
        println!("{}", serde_json::to_string_pretty(&payload)?);
        return Ok(());
    }

    for entry in hits.iter().take(20) {
        println!("{}  [{}]", entry.signature, entry.source);
        for line in &entry.doc {
            if line.is_empty() {
                println!();
            } else {
                println!("    {}", line);
            }
        }
        println!();
    }
    if hits.len() > 20 {
        println!(
            "… and {} more; narrow the query to see them.",
            hits.len() - 20
        );
    }
    Ok(())
}

/// `fresh --cmd script check [FILE|-]` — validate a script without running it.
///
/// Two failure modes are worth catching before a script touches a live
/// workspace a human is looking at: it doesn't parse, and it calls an `editor`
/// member that doesn't exist. The second is the one that actually bites — a
/// misremembered method name is indistinguishable from a missing feature until
/// you run it.
fn script_check(from: &[&str]) -> AnyhowResult<()> {
    let source = read_script_source(from)?;

    // Syntax: the same transpile the editor would do, minus the execution.
    //
    // Checked *wrapped*, because that is what actually runs: the host makes
    // the script the body of an async function, which is why top-level
    // `await` and `return` are legal in one. Parsing the bare file would
    // reject every script that returns a value — i.e. the well-formed ones.
    #[cfg(feature = "plugins")]
    {
        let wrapped = format!("(async () => {{\n{}\n}})();", source);
        if let Err(e) =
            fresh_plugin_runtime::fresh_parser_js::transpile_typescript(&wrapped, "script.ts")
        {
            eprintln!("{}", e);
            std::process::exit(1);
        }
    }

    // Unknown `editor.foo(` references, checked against the declarations.
    let files = read_api_declarations()?;
    let known: std::collections::HashSet<String> = files
        .iter()
        .flat_map(|(source, text)| parse_dts_entries(text, source))
        .map(|e| e.name)
        .collect();

    let mut unknown: Vec<String> = Vec::new();
    let mut rest = source.as_str();
    while let Some(idx) = rest.find("editor.") {
        rest = &rest[idx + "editor.".len()..];
        let name: String = rest
            .chars()
            .take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '$')
            .collect();
        if !name.is_empty() && !known.contains(&name) && !unknown.contains(&name) {
            unknown.push(name);
        }
    }

    if !unknown.is_empty() {
        for name in &unknown {
            eprintln!("editor.{} is not part of the API.", name);
            // Cheap nearest-neighbour: shared prefix, then shared substring.
            let mut near: Vec<&String> = known
                .iter()
                .filter(|k| {
                    let (a, b) = (k.to_lowercase(), name.to_lowercase());
                    a.starts_with(&b[..b.len().min(4)]) || b.starts_with(&a[..a.len().min(4)])
                })
                .collect();
            near.sort();
            if !near.is_empty() {
                let list: Vec<&str> = near.iter().take(5).map(|s| s.as_str()).collect();
                eprintln!("  closest: {}", list.join(", "));
            }
            eprintln!("  search:  fresh --cmd script api {}", name);
        }
        std::process::exit(1);
    }

    println!("ok");
    Ok(())
}

/// Read a script from a file argument, or stdin when absent or `-`.
fn read_script_source(from: &[&str]) -> AnyhowResult<String> {
    use std::io::Read;
    match from.first().copied() {
        None | Some("-") => {
            let mut buf = String::new();
            std::io::stdin().read_to_string(&mut buf)?;
            Ok(buf)
        }
        Some(path) => std::fs::read_to_string(path)
            .map_err(|e| anyhow::anyhow!("could not read script '{}': {}", path, e)),
    }
}

/// Attach to an existing daemon, starting one if needed
///
/// Inside a Fresh terminal — whatever Auto Attach says — `fresh -a` acts on
/// the editor around it: with files it forwards them, without it does
/// nothing (see `already_in_enclosing`), and `fresh -a NAME` is refused
/// rather than nested.
///
/// Elsewhere, with Auto Attach on, `fresh -a` with no name is a bare `fresh`:
/// the one shared daemon, in this directory's workspace (with any files
/// opened there). `fresh -a NAME`, and `-a` with Auto Attach off, keep their
/// own daemons.
fn run_attach_command(args: &Args) -> AnyhowResult<()> {
    if let Some(session) = enclosing_session() {
        // An unreachable enclosing editor (a stale `FRESH_SESSION`) falls
        // through to the launch below, as if outside Fresh.
        if let Some(name) = &args.session_name {
            let refused = NestedLaunch::refused(
                "`fresh -a NAME` would attach a second editor inside this terminal",
            );
            // Attaching to the enclosing daemon itself is the feedback loop
            // `already_in_enclosing`'s bare hint steers around.
            let refused = if *name == session || name == fresh::session_daemon::ORCHESTRATOR_DAEMON
            {
                refused.with_simple_hint()
            } else {
                refused
            };
            if let Some(result) = already_in_enclosing(&session, refused) {
                return result;
            }
        } else if args.files.is_empty() {
            if let Some(result) = already_in_enclosing(&session, NestedLaunch::Bare) {
                return result;
            }
        } else {
            match forward_to_session(&session, &args.files) {
                Ok(true) => return Ok(()),
                Ok(false) => {}
                Err(e) => tracing::warn!("Nested forward failed ({}); attaching instead", e),
            }
        }
    }
    if args.session_name.is_none() && !attaches_elsewhere(&args.files) {
        if let Some(config) = auto_attach_config() {
            return run_orchestrator_launch(
                &config,
                &args.files,
                args.locale.as_deref(),
                args.config.as_deref(),
            );
        }
    }
    run_attach(
        args.session_name.as_deref(),
        &args.files,
        args.locale.as_deref(),
        args.config.as_deref(),
        false,
        false,
    )
}

/// Whether a `fresh -a` (no name) keeps the daemon it reached before Auto
/// Attach, rather than taking the shared one:
///
///   * a remote spec (`user@host:path`, `ssh://…`) starts a daemon whose
///     authority is that host — turning the shared daemon, which every later
///     bare `fresh` joins, into a remote one would be wrong for all of them;
///   * a per-directory daemon already running for this directory (started by
///     `fresh -a` before Auto Attach, or with it off) keeps being the one
///     `fresh -a` here reaches, with its terminals and agents, rather than
///     being stranded.
fn attaches_elsewhere(files: &[String]) -> bool {
    if extract_ssh_url_from_files(files).ok().flatten().is_some() {
        return true;
    }
    std::env::current_dir()
        .ok()
        .and_then(|cwd| fresh::session_daemon::ipc::SocketPaths::for_working_dir(&cwd).ok())
        .is_some_and(|paths| paths.is_server_alive())
}

/// A bare `fresh` — no files, no flags, nothing — with `auto_attach` left
/// on.
///
/// The whole launch is "attach to the shared daemon, starting it if it isn't
/// up, in this directory's workspace". When the daemon already runs, this
/// terminal becomes another view onto the editor that is already there, and
/// switches it to the workspace for the directory `fresh` was typed in
/// (see `run_attach`); nothing else is reconfigured.
///
/// The daemon it starts is told `--orchestrator-mode` because it is a
/// separate process: the shape of *this* command line is the only evidence
/// that auto-attach was chosen, and it does not survive the spawn on
/// its own (see [`fresh::session_daemon::DaemonSpawn`]).
///
/// With `open_last_workspace` on, a running daemon is left on the workspace
/// it shows (the one used last), and one started here opens the workspace
/// used last itself (see `bare_launch_dir`).
///
/// `files`, `locale` and `config_path` are a `fresh -a`'s (see
/// `run_attach_command`); a bare `fresh` has none.
fn run_orchestrator_launch(
    config: &config::Config,
    files: &[String],
    locale: Option<&str>,
    config_path: Option<&Path>,
) -> AnyhowResult<()> {
    run_attach(
        Some(fresh::session_daemon::ORCHESTRATOR_DAEMON),
        files,
        locale,
        config_path,
        true,
        !config.open_last_workspace,
    )
}

/// Whether a bare `fresh` should auto-attach to the shared daemon.
///
/// Three conditions, and all of them are about *this* invocation rather than
/// about the editor:
///
///   * the command line is empty (`argv.len() == 1`) — a file or a flag,
///     any flag, means "just this, here", and is left alone;
///   * stdin is a terminal — `fresh` under `$GIT_EDITOR`, in a pipe, or as
///     a subprocess is not someone sitting down to work; and
///   * we are not already *inside* a Fresh editor's embedded terminal.
///
/// That last one is not a nicety. Auto-attach attaches to the shared
/// daemon, and a terminal buffer inside that very daemon is exactly where
/// this can be typed: the daemon then renders one shared screen into a
/// client that lives inside its own output, which is not a second editor
/// but a feedback loop — the pane fills with shredded frames. Falling
/// through here reaches `try_forward_nested`, which answers "Already in
/// Fresh" instead of starting anything. `FRESH_SESSION` is the signal because
/// it is what every local embedded terminal advertises (see
/// `server::local_control`); a stale or unreachable value costs nothing,
/// since the fallback is the ordinary launch either way.
///
/// Only then is the config consulted, which is why this loads it rather than
/// taking the one `initialize_app` builds: on this path we hand off to the
/// daemon and never build an editor here at all, and on every other path
/// this function has already answered `false` without reading anything. A
/// config that cannot be read is not an error — it means the ordinary
/// launch, which will report the problem properly.
///
/// Returns the config it read when the answer is yes.
fn wants_orchestrator_launch() -> Option<config::Config> {
    if !is_bare_terminal_launch() {
        return None;
    }
    if enclosing_session().is_some() {
        return None;
    }
    auto_attach_config()
}

/// The config for this directory, when it has Auto Attach on. A config that
/// cannot be read is not an error here — it means the ordinary launch, which
/// will report the problem properly.
fn auto_attach_config() -> Option<config::Config> {
    let dir_context = fresh::config_io::DirectoryContext::from_system().ok()?;
    let working_dir = std::env::current_dir().unwrap_or_default();
    let config = config::Config::load_with_layers(&dir_context, &working_dir);
    config.auto_attach.then_some(config)
}

/// A bare `fresh`: nothing on the command line, and someone at a terminal.
fn is_bare_terminal_launch() -> bool {
    std::env::args_os().count() == 1 && std::io::IsTerminal::is_terminal(&std::io::stdin())
}

/// The directory a bare `fresh` opens: `cwd`, or with `open_last_workspace`
/// on, the workspace used last, wherever it is
/// (the last used of those `workspace_server`'s registry keeps). Still `cwd`
/// when there is no such workspace.
fn bare_launch_dir(
    dir_context: &fresh::config_io::DirectoryContext,
    workspace_server: &fresh::workspace_server::host::orchestrator::Orchestrator,
    cwd: PathBuf,
) -> PathBuf {
    if !config::Config::load_with_layers(dir_context, &cwd).open_last_workspace {
        return cwd;
    }
    workspace_server.last_used_root().unwrap_or(cwd)
}

/// Check the two files of `--diff LEFT RIGHT` and return them absolute.
///
/// Both must be files that exist, and two different ones: a diff of a
/// missing file, of a directory, or of a file with itself has nothing to
/// show, and saying so here beats an editor that opens on nothing. The
/// editor doesn't open the files itself — the side-by-side view is a
/// plugin's, which opens them into its panels — so a launch whose plugin
/// won't run is refused too, rather than opening an empty editor. A refusal
/// is a usage error, reported on stderr with exit status 2 like clap's own,
/// not an error with a backtrace.
fn check_diff_args(args: &Args, left: PathBuf, right: PathBuf) -> (PathBuf, PathBuf) {
    let refuse = |msg: String| -> ! {
        eprintln!("fresh: {msg}");
        std::process::exit(2);
    };
    let plugin_off = || {
        let config = match &args.config {
            Some(path) => config::Config::load_from_file(path).ok()?,
            None => {
                let dir_context = fresh::config_io::DirectoryContext::from_system().ok()?;
                let working_dir = std::env::current_dir().unwrap_or_default();
                config::Config::load_with_layers(&dir_context, &working_dir)
            }
        };
        config
            .plugins
            .get(DIFF_PLUGIN)
            .map(|plugin| !plugin.enabled)
    };
    if args.no_plugins || plugin_off() == Some(true) {
        refuse(format!(
            "--diff shows the files with the bundled {DIFF_PLUGIN} plugin, which \
             {}",
            if args.no_plugins {
                "--no-plugins and --safe turn off"
            } else {
                "your config turns off (plugins.compare_files.enabled)"
            }
        ));
    }
    #[cfg(feature = "gui")]
    if args.gui {
        refuse(
            "--diff runs in the terminal; run it with `fresh --diff`, or add --no-gui".to_string(),
        );
    }
    let resolve = |path: PathBuf| -> PathBuf {
        if !path.exists() {
            refuse(format!("--diff: {} does not exist", path.display()));
        }
        if path.is_dir() {
            refuse(format!(
                "--diff compares two files; {} is a directory",
                path.display()
            ));
        }
        fresh::model::filesystem::canonical_path(&path).unwrap_or(path)
    };
    let (left, right) = (resolve(left), resolve(right));
    if left == right {
        refuse(format!(
            "--diff compares two files; both name {}",
            left.display()
        ));
    }
    (left, right)
}

/// The bundled plugin that shows a `--diff` launch (`compare_files.ts`).
const DIFF_PLUGIN: &str = "compare_files";

/// Whether this launch opens the files on its command line rather than a
/// session (see `Editor::file_launch`): `--simple` asked for it, or at least
/// one file (not a directory) was named, `editor.skip_session_restore_when_files_passed`
/// is on (the default), and `--restore` did not ask for the session anyway.
/// Decided by the invocation and that setting alone — never by which files
/// they are.
fn is_file_launch(args: &Args, cfg: &config::Config, files: &[FileLocation]) -> bool {
    if args.simple || args.diff.is_some() {
        return true;
    }
    files.iter().any(|loc| !loc.path.is_dir())
        && cfg.editor.skip_session_restore_when_files_passed
        && !args.force_restore
}

/// `locale` and `config` are the client's own `--locale` and `--config`,
/// forwarded to a daemon we *start* here so those flags survive the hop
/// into the process that actually renders the UI and reads the config.
/// Attaching to an already-running daemon leaves both alone: it is someone
/// else's session, already serving other terminals, the same way an
/// existing daemon keeps its authority.
///
/// `orchestrator_mode` is a bare `fresh` (see `run_orchestrator_launch`):
/// the daemon is started in that mode. `open_cwd` switches an already
/// running daemon to the current directory's workspace.
fn run_attach(
    session_name: Option<&str>,
    files: &[String],
    locale: Option<&str>,
    config: Option<&Path>,
    orchestrator_mode: bool,
    open_cwd: bool,
) -> AnyhowResult<()> {
    use crossterm::terminal::enable_raw_mode;
    use fresh::session_daemon::protocol::{
        ClientControl, ServerControl, TermSize, PROTOCOL_VERSION,
    };
    use fresh::session_daemon::spawn_server_detached;

    #[cfg(windows)]
    require_windows_console();

    // Initialize tracing to a file for debugging
    use tracing_subscriber::{fmt, EnvFilter};
    let log_path = fresh::services::log_dirs::log_dir()
        .join(format!("fresh-client-{}.log", std::process::id()));
    let log_file = std::fs::File::create(&log_path).ok();
    if let Some(file) = log_file {
        let filter = EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("debug"));
        // Best-effort: tracing subscriber may already be set
        #[allow(clippy::let_underscore_must_use)]
        let _ = fmt()
            .with_env_filter(filter)
            .with_writer(std::sync::Mutex::new(file))
            .with_ansi(false)
            .try_init();
    }

    let working_dir = std::env::current_dir()?;

    // If the user passed any remote specs, the URL becomes the
    // daemon's startup authority — and any subsequent `OpenFiles`
    // carries only the path components (see filtering below).  We
    // only consume the URL when *starting* a server; attaching to
    // an existing session ignores it.
    let ssh_url = extract_ssh_url_from_files(files)?;

    // Determine socket paths based on session name or working directory
    let socket_paths = resolve_session(session_name)?;

    // Clean up stale sockets if the daemon is dead
    if socket_paths.cleanup_if_stale() {
        eprintln!("Cleaned up stale daemon.");
    }

    // Check if a daemon is running, if not start one
    let spawned = if !socket_paths.is_server_alive() {
        eprintln!("Starting daemon...");

        // Spawn server in background
        let pid = spawn_server_detached(&fresh::session_daemon::DaemonSpawn {
            session_name,
            ssh_url: ssh_url.as_deref(),
            locale,
            config,
            orchestrator_mode,
        })?;
        log_spawned_daemon(pid);
        Some(pid)
    } else {
        None
    };

    // Get terminal size
    let (cols, rows) = crossterm::terminal::size()?;

    if let Some(pid) = spawned {
        wait_for_spawned_daemon(&socket_paths, pid)?;
    }
    let mut server_was_started = spawned.is_some();

    let term_size = TermSize::new(cols, rows);

    // Now connect - server is ready - and perform the handshake
    let (conn, response) = match open_session(&socket_paths, term_size) {
        Ok(opened) => opened,
        // A daemon that was killed is taken for a live one while its pid
        // lasts — the seconds a `SIGTERM` takes to finish, or until a
        // `SIGKILL`ed one is reaped — and refuses the connection. Wait for
        // it to be gone, then start one in its place.
        Err(e) if !server_was_started && daemon_went_away(&e) => {
            tracing::info!("Daemon did not answer ({e}); waiting for it to exit");
            let opened = wait_out_dying_daemon(&socket_paths, term_size, || {
                spawn_server_detached(&fresh::session_daemon::DaemonSpawn {
                    session_name,
                    ssh_url: ssh_url.as_deref(),
                    locale,
                    config,
                    orchestrator_mode,
                })
            })?;
            server_was_started = opened.2;
            (opened.0, opened.1)
        }
        Err(e) => return Err(e.into()),
    };

    if server_was_started {
        eprintln!("Server started.");
    }

    let server_msg: ServerControl = serde_json::from_str(&response)?;

    match server_msg {
        ServerControl::Hello(server_hello) => {
            if server_hello.protocol_version != PROTOCOL_VERSION {
                eprintln!(
                    "Version mismatch: daemon is v{}",
                    server_hello.server_version
                );
                eprintln!("Please restart the daemon with the same version as the client.");
                return Ok(());
            }
            tracing::info!(
                "Connected to session '{}' (server {})",
                server_hello.session_id,
                server_hello.server_version
            );
        }
        ServerControl::VersionMismatch(mismatch) => {
            eprintln!("Version mismatch: daemon is v{}", mismatch.server_version);
            eprintln!("Please restart the daemon with the same version as the client.");
            return Ok(());
        }
        ServerControl::Error { message } => {
            return Err(anyhow::anyhow!("Server error: {}", message));
        }
        _ => {
            return Err(anyhow::anyhow!("Unexpected server response"));
        }
    }

    // A bare `fresh` opens the directory it was typed in, also when the
    // daemon is already up and showing another one: switch it to this
    // directory's workspace (created if there is none). A daemon started
    // just now booted in this directory already, and is left alone so its
    // startup does not read the whole workspace registry. Before any files:
    // they open in whatever workspace is active when they arrive.
    if open_cwd && !server_was_started {
        let msg = serde_json::to_string(&ClientControl::OpenWindow {
            path: working_dir.to_string_lossy().into_owned(),
        })?;
        conn.write_control(&msg)?;
    }

    // Send file open requests if any files were specified on the
    // command line.  When `ssh_url` was extracted above the file
    // list carried remote specs; strip them to bare paths so the
    // daemon opens them through its (SSH) authority.
    if !files.is_empty() {
        let local_files: Vec<String> = if ssh_url.is_some() {
            remote_paths(files)
        } else {
            files.to_vec()
        };
        let file_requests = build_file_requests(&local_files, &working_dir);
        if !file_requests.is_empty() {
            let msg = serde_json::to_string(&ClientControl::OpenFiles {
                files: file_requests,
                wait: false,
            })?;
            conn.write_control(&msg)?;
        }
    }

    // Continue to relay loop

    // Save original console mode before anything modifies it
    #[cfg(windows)]
    let original_console_mode = fresh_winterm::save_console_mode();

    // Enable raw mode - the server sends terminal setup sequences (alternate screen, etc.)
    // but we need raw mode so key presses are forwarded immediately
    enable_raw_mode()?;
    // The client draws the server's frames on this tty, and copies to the
    // host clipboard here too: keep fd 2 writes off the screen (#3662).
    // `emergency_cleanup` below puts stderr back.
    fresh::services::stderr_redirect::redirect_to_log();

    let resume_command = {
        use fresh::services::program_resume::{launch, own_program};
        let flags = launch::Flags {
            config,
            ..launch::Flags::default()
        };
        // An SSH daemon would have to be reconnected to.
        (ssh_url.is_none() && launch::enabled(config, &working_dir))
            .then(own_program)
            .flatten()
            .and_then(|program| {
                launch::attach(
                    program,
                    flags,
                    session_name,
                    orchestrator_mode,
                    &working_dir,
                )
            })
    };
    if let Some(cmd) = resume_command {
        fresh::services::program_resume::report_resume(cmd);
    }

    // Run the client relay loop (handshake already done)
    let result = client::run_client_relay(conn);

    // The server drove mouse reporting through us, so a click we quit on leaves
    // its release in our stdin. Take it before the modes below go away, or it
    // surfaces at the shell prompt (#3474).
    #[cfg(all(unix, feature = "runtime"))]
    fresh::services::tty_input::drain_pending_mouse_report();

    // Best-effort: restore terminal state before printing any messages.
    // The server sends terminal setup sequences (alternate screen, mouse capture, etc.)
    // through us, so we must undo all of them, not just raw mode.
    fresh::services::terminal_modes::emergency_cleanup();

    // Restore original console mode AFTER all cleanup to ensure Quick Edit
    // mode is properly restored on Windows.
    #[cfg(windows)]
    let _ = fresh_winterm::restore_console_mode(original_console_mode);

    // Clear only when the user ended it. `Detached` is stdin EOF, i.e. the
    // terminal going away, which is when the report must survive.
    if matches!(
        result,
        Ok(client::ClientExitReason::ServerQuit | client::ClientExitReason::VersionMismatch { .. })
    ) {
        fresh::services::program_resume::clear_resume();
    }

    // Handle result
    match result {
        Ok(client::ClientExitReason::ServerQuit) => {
            tracing::debug!("Client exit: ServerQuit");
        }
        Ok(client::ClientExitReason::ServerGone) => {
            tracing::debug!("Client exit: ServerGone");
        }
        Err(e) => {
            tracing::debug!("Client error: {}", e);
            return Err(e.into());
        }
        Ok(client::ClientExitReason::Detached) => {
            tracing::debug!("Client exit: Detached");
            eprintln!("Detached from daemon. The daemon keeps running.");
            eprintln!("Reattach with: fresh -a  or  fresh --cmd daemon attach");
        }
        Ok(client::ClientExitReason::VersionMismatch { server_version }) => {
            tracing::debug!("Client exit: VersionMismatch");
            eprintln!("Version mismatch: daemon is v{}", server_version);
            eprintln!("Please restart the daemon with the same version as the client.");
        }
        Ok(client::ClientExitReason::Error(e)) => {
            tracing::debug!("Client exit: Error({})", e);
            eprintln!("Connection error: {}", e);
            return Err(e.into());
        }
    }

    Ok(())
}

/// The OSC 7577 resume command for a direct launch: `None` for stdin, SSH
/// (would prompt) and `--no-restore`.
fn direct_resume_command(
    args: &Args,
    file_launch: bool,
    workspace_enabled: bool,
    working_dir: Option<&Path>,
    file_locations: &[FileLocation],
    reading_stdin: bool,
) -> Option<fresh::services::program_resume::ResumeCommand> {
    use fresh::services::program_resume::{launch, own_program};
    let remote = extract_ssh_url_from_files(&args.files)
        .ok()
        .flatten()
        .is_some();
    if reading_stdin || remote {
        return None;
    }
    let files: Vec<PathBuf> = file_locations.iter().map(|l| l.path.clone()).collect();
    let kind = match &args.diff {
        Some((left, right)) => launch::Direct::Diff(left, right),
        None if file_launch => launch::Direct::Files {
            simple: args.simple,
            files: &files,
        },
        None if workspace_enabled => launch::Direct::Workspace,
        None => return None,
    };
    let cwd = match working_dir {
        Some(dir) => dir.to_path_buf(),
        None => std::env::current_dir().ok()?,
    };
    let flags = launch::Flags {
        config: args.config.as_deref(),
        no_plugins: args.no_plugins,
        no_init: args.no_init,
        safe: args.safe,
    };
    launch::direct(own_program()?, flags, kind, &cwd)
}

/// Print deprecation warnings for old CLI flags
fn print_deprecation_warnings(cli: &Cli) {
    // Only print warnings if no --cmd is used (i.e., using deprecated flags directly)
    if !cli.cmd.is_empty() {
        return;
    }

    // These flags existed in master and are now reorganized into --cmd commands
    if cli.dump_config {
        eprintln!("warning: --dump-config is deprecated, use `fresh --cmd config show` instead");
    }
    if cli.show_paths {
        eprintln!("warning: --show-paths is deprecated, use `fresh --cmd config paths` instead");
    }
    if cli.init.is_some() {
        eprintln!("warning: --init is deprecated, use `fresh --cmd init` instead");
    }
}

fn is_interactive_launch(args: &Args) -> bool {
    std::io::IsTerminal::is_terminal(&std::io::stdin())
        && !args.stdin
        && !args.attach
        && !args.server
        && !args.list_sessions
        && args.kill.is_none()
        && args.open_files_in_session.is_none()
        && args.init.is_none()
        && !args.list_grammars
        && !args.dump_config
        && !args.show_paths
        && !args.update
        && args.check_plugin.is_none()
}

fn show_paths_command() -> AnyhowResult<()> {
    let dir_context = fresh::config_io::DirectoryContext::from_system()?;
    fresh::services::log_dirs::print_all_paths(&dir_context);

    // Also report resolved install provenance (how `fresh update` behaves).
    let prov = fresh::services::release_checker::detect_provenance();
    let plan = fresh::services::release_checker::plan_for(&prov);
    println!();
    println!(
        "install channel:    {} ({})",
        prov.channel.label(),
        prov.channel
    );
    println!("provenance:         {:?}", prov.confidence);
    if let Some(detail) = &prov.detail {
        println!("provenance source:  {detail}");
    }
    println!(
        "update mechanism:   {}",
        plan.command
            .as_ref()
            .map(|c| c.join(" "))
            .unwrap_or(plan.human)
    );
    Ok(())
}

/// Handle `fresh update [--check] [--yes] [--allow-downgrade] [--force]
///                       [--download-only] [--print-command]
///                       [--skip-attestation]
///                       [--releases-url U] [--download-base U]`.
fn update_command(args: &Args) -> AnyhowResult<()> {
    #[cfg(feature = "self-update")]
    {
        // The env vars are read inside `Endpoints::from_env`, so the
        // background check and the update child the popup spawns agree on
        // where releases come from. The CLI flags override on top, and go
        // through the same policy: an endpoint that leaves the pinned host
        // list is refused outright in a release build, and marks the run
        // untrusted (no privileged install) in one that permits it.
        let mut endpoints = match fresh_update::endpoint::Endpoints::from_env() {
            Ok(ep) => ep,
            Err(e) => {
                eprintln!("Error: {e}");
                std::process::exit(1);
            }
        };
        if let Some(url) = args.update_releases_url.clone() {
            if let Err(e) = endpoints.set_releases_url(url) {
                eprintln!("Error: {e}");
                std::process::exit(1);
            }
        }
        if let Some(base) = args.update_download_base.clone() {
            if let Err(e) = endpoints.set_download_base(base) {
                eprintln!("Error: {e}");
                std::process::exit(1);
            }
        }
        let opts = fresh_update::engine::UpdateOptions {
            check_only: args.update_check,
            yes: args.update_yes,
            allow_downgrade: args.update_allow_downgrade,
            allow_prerelease: args.update_pre,
            skip_attestation: args.update_skip_attestation,
            // Three rungs, most automatic first. `--print-command` wins if
            // both are given: it is the one that promises to touch nothing,
            // and a promise like that should not be overridden by accident.
            execution: if args.update_print_command {
                fresh_update::engine::Execution::PrintOnly
            } else if args.update_download_only {
                fresh_update::engine::Execution::DownloadOnly
            } else {
                fresh_update::engine::Execution::Install
            },
            force: args.update_force,
            endpoints,
        };
        // Map the outcome to a process exit code without an anyhow backtrace
        // (the editor's update terminal keys the indicator off this exit
        // status, and a backtrace there is pure noise):
        //   - Done            -> exit 0
        //   - ActionRequired  -> exit EXIT_ACTION_REQUIRED, a code distinct
        //                        from both success and failure; run() already
        //                        printed what the user has to do, so add
        //                        nothing here
        //   - Err             -> clean one-line "Error: <msg>", exit 1
        use fresh_update::engine::UpdateStatus;
        match fresh_update::engine::run(fresh::services::release_checker::CURRENT_VERSION, &opts) {
            Ok(UpdateStatus::Done) => Ok(()),
            Ok(UpdateStatus::ActionRequired) => {
                std::process::exit(fresh_update::EXIT_ACTION_REQUIRED)
            }
            Err(e) => {
                eprintln!("Error: {e}");
                std::process::exit(1);
            }
        }
    }
    #[cfg(not(feature = "self-update"))]
    {
        let _ = args;
        anyhow::bail!(
            "this build was compiled without self-update support; \
             download the latest release from https://github.com/sinelaw/fresh/releases"
        );
    }
}

fn dump_config_command(args: &Args) -> AnyhowResult<()> {
    let dir_context = fresh::config_io::DirectoryContext::from_system()?;
    let working_dir = std::env::current_dir().unwrap_or_default();
    let config = if let Some(config_path) = &args.config {
        config::Config::load_from_file(config_path)
            .with_context(|| format!("Failed to load config from {}", config_path.display()))?
    } else {
        config::Config::load_with_layers(&dir_context, &working_dir)
    };
    println!(
        "{}",
        serde_json::to_string_pretty(&config).context("Failed to serialize config")?
    );
    Ok(())
}

/// Route non-interactive subcommands. Returns `Some(result)` if a subcommand
/// was handled so the caller can propagate it; returns `None` for an
/// interactive editor launch.
fn run_if_subcommand(args: &Args) -> Option<AnyhowResult<()>> {
    if args.update {
        return Some(update_command(args));
    }
    if args.show_paths {
        return Some(show_paths_command());
    }
    if args.dump_config {
        return Some(dump_config_command(args));
    }
    if args.list_grammars {
        return Some(list_grammars_command());
    }
    #[cfg(feature = "plugins")]
    if let Some(plugin_path) = &args.check_plugin {
        return Some(check_plugin_bundle(plugin_path));
    }
    if let Some(ref pkg_type) = args.init {
        if pkg_type.as_deref() == Some("check") {
            return Some(init_check_command());
        }
        return Some(init_package_command(pkg_type.clone()));
    }
    if args.list_sessions {
        return Some(list_sessions_command());
    }
    if let Some(ref session) = args.kill {
        return Some(kill_session_command(session.as_deref(), args));
    }
    if args.server {
        return Some(run_server_command(args, None));
    }
    if let Some((session_name, files, wait)) = &args.open_files_in_session {
        return Some(run_open_files_command(
            session_name.as_deref(),
            files,
            *wait,
            args.locale.as_deref(),
            args.config.as_deref(),
        ));
    }
    if args.attach {
        return Some(run_attach_command(args));
    }
    // `--web` runs the session daemon in the foreground, serving its
    // workspace server to browsers, so the browser and any `fresh -a`
    // terminal share one session. It is NOT a separate process: the daemon binds the usual
    // session sockets for this working directory (or `--session NAME`) first,
    // so a session that is already live is joined rather than shadowed.
    #[cfg(feature = "web")]
    if let Some(addr) = &args.web {
        return Some(run_web_command(args, addr));
    }
    #[cfg(not(feature = "web"))]
    if args.web.is_some() {
        web_unavailable();
    }
    #[cfg(feature = "gui")]
    if args.gui {
        #[cfg(windows)]
        detach_from_console();
        return Some(fresh::gui::run_gui(
            &args.files,
            args.no_plugins,
            args.no_init,
            args.config.as_ref(),
            args.locale.as_deref(),
            args.no_session,
            args.log_file.as_ref(),
        ));
    }
    None
}

/// glibc gives every thread that allocates its own malloc arena (64 MiB of
/// address space each, partly resident and never shared): ~10 MB resident
/// with plugins on. Four arenas keep that saving; two also do, but make the
/// threads that load plugins at startup contend for them (startup CPU 0.9 s
/// -> 1.5 s). `MALLOC_ARENA_MAX` or a `GLIBC_TUNABLES` arena_max, when
/// set, still wins.
fn limit_malloc_arenas() {
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    if std::env::var_os("MALLOC_ARENA_MAX").is_none()
        && !std::env::var("GLIBC_TUNABLES").is_ok_and(|t| t.contains("arena_max"))
    {
        // SAFETY: called first thing in `main`, before any other thread.
        unsafe {
            libc::mallopt(libc::M_ARENA_MAX, 4);
        }
    }
}

fn main() -> AnyhowResult<()> {
    limit_malloc_arenas();
    match real_main() {
        Ok(()) => Ok(()),
        Err(e) => {
            // SSH connection errors are expected user-facing failures, not bugs.
            // Print a clean error message without the stack backtrace.
            if e.downcast_ref::<remote::SshError>().is_some()
                || e.chain()
                    .any(|cause| cause.downcast_ref::<remote::SshError>().is_some())
            {
                eprintln!("Error: {:#}", e);
                std::process::exit(1);
            }
            Err(e)
        }
    }
}

/// Scan raw CLI arguments for `--locale <X>` / `--locale=X` so we can
/// initialize i18n *before* clap parses (and potentially exits on
/// `--help` / `--version`).  Returns the user-supplied locale string,
/// if any.
fn pre_clap_locale_override() -> Option<String> {
    let mut iter = std::env::args().skip(1);
    while let Some(arg) = iter.next() {
        if arg == "--locale" {
            return iter.next();
        }
        if let Some(rest) = arg.strip_prefix("--locale=") {
            return Some(rest.to_string());
        }
    }
    None
}

/// Render the localized `after_help` block from translation keys.
///
/// Section headers and prose are translated via `i18n::t`; literal
/// CLI invocations (e.g. `fresh -a mysession`) are kept verbatim
/// because they are commands the user would actually type.
fn build_localized_after_help() -> String {
    use fresh::i18n::t;
    let mut out = String::new();

    out.push_str(&format!("{}\n", t("cli.section.commands")));
    out.push_str(&format!(
        "  config show               {}\n",
        t("cli.cmd.config_show")
    ));
    out.push_str(&format!(
        "  config paths              {}\n",
        t("cli.cmd.config_paths")
    ));
    out.push_str(&format!(
        "  grammar list              {}\n",
        t("cli.cmd.grammar_list")
    ));
    out.push_str(&format!(
        "  init                      {}\n",
        t("cli.cmd.init")
    ));
    out.push_str(&format!(
        "  init check                {}\n",
        t("cli.cmd.init_check")
    ));
    out.push_str(&format!(
        "  init reload               {}\n",
        t("cli.cmd.init_reload")
    ));
    out.push_str(&format!(
        "  command run \"<name>\"      {}\n",
        t("cli.cmd.command_run")
    ));
    out.push_str(&format!(
        "  command list [QUERY]      {}\n",
        t("cli.cmd.command_list")
    ));
    out.push_str(&format!(
        "  script <verb>             {}\n",
        t("cli.cmd.script")
    ));
    out.push_str(&format!(
        "  workspace list            {}\n",
        t("cli.cmd.workspace")
    ));
    out.push_str(&format!(
        "  agent <verb>              {}\n",
        t("cli.cmd.agent")
    ));
    out.push_str(&format!(
        "  help [TOPIC]              {}\n",
        t("cli.cmd.help")
    ));
    out.push('\n');

    out.push_str(&format!("{}\n", t("cli.section.session")));
    out.push_str(&format!(
        "  daemon list              {}\n",
        t("cli.cmd.session_list")
    ));
    out.push_str(&format!(
        "  daemon attach [NAME]     {}\n",
        t("cli.cmd.session_attach")
    ));
    out.push_str(&format!(
        "  daemon new NAME          {}\n",
        t("cli.cmd.session_new")
    ));
    out.push_str(&format!(
        "  daemon kill [NAME]       {}\n",
        t("cli.cmd.session_kill")
    ));
    out.push_str(&format!(
        "  daemon open-file NAME FILES [--wait]   {}\n",
        t("cli.cmd.session_open_file")
    ));
    out.push('\n');

    out.push_str(&format!("{}\n", t("cli.section.file_syntax")));
    out.push_str(&format!(
        "  file.txt:10                  {}\n",
        t("cli.file_syntax.line")
    ));
    out.push_str(&format!(
        "  +10 file.txt                 {}\n",
        t("cli.file_syntax.plus_line")
    ));
    out.push_str(&format!(
        "  file.txt:10:5                {}\n",
        t("cli.file_syntax.line_col")
    ));
    out.push_str(&format!(
        "  file.txt:10-20               {}\n",
        t("cli.file_syntax.range")
    ));
    out.push_str(&format!(
        "  file.txt:10:5-20:1           {}\n",
        t("cli.file_syntax.range_col")
    ));
    out.push_str(&format!(
        "  file.txt:10@\"msg\"            {}\n",
        t("cli.file_syntax.line_msg")
    ));
    out.push_str(&format!(
        "  file.txt:10-20@\"msg\"         {}\n",
        t("cli.file_syntax.range_msg")
    ));
    out.push_str(&format!("  {}\n", t("cli.file_syntax.tip")));
    out.push('\n');

    out.push_str(&format!("{}\n", t("cli.section.examples")));
    out.push_str(&format!(
        "  fresh file.txt                               {}\n",
        t("cli.example.open")
    ));
    out.push_str(&format!(
        "  fresh 'file.txt:10-20@\"Check this code\"'     {}\n",
        t("cli.example.range_msg")
    ));
    out.push_str(&format!(
        "  fresh -a                                     {}\n",
        t("cli.example.attach")
    ));
    out.push_str(&format!(
        "  fresh -a mysession                           {}\n",
        t("cli.example.attach_name")
    ));
    out.push_str(&format!(
        "  fresh --cmd daemon new proj                  {}\n",
        t("cli.example.new_session")
    ));
    out.push_str(&format!(
        "  fresh --cmd daemon open-file . main.rs      {}\n",
        t("cli.example.open_in_dir")
    ));
    out.push_str(&format!(
        "  fresh --cmd daemon open-file proj a.rs      {}\n",
        t("cli.example.open_in_named")
    ));
    out.push('\n');

    out.push_str(&format!("{}\n", t("cli.section.remote")));
    out.push_str(&format!(
        "  fresh ssh://[user@]host[:port]/path[:line[:col]]   {}\n",
        t("cli.example.remote_url")
    ));
    out.push_str(&format!(
        "  fresh user@host:path[:line[:col]]                  {}\n",
        t("cli.example.remote_scp")
    ));
    out.push_str(&format!("  {}\n", t("cli.remote.note")));
    out.push('\n');

    out.push_str(&format!("{}\n", t("cli.section.guided")));
    out.push_str(&format!("  {}\n\n", t("cli.guided.wait_intro")));
    out.push_str(&format!("  {}\n\n", t("cli.guided.session_dot")));
    out.push_str(&format!("  {}\n", t("cli.guided.annotation")));
    out.push_str("    fresh --cmd daemon open-file . 'src/main.rs:10-25@\"msg\"' --wait\n\n");
    out.push_str(&format!("  {}\n", t("cli.guided.markdown")));
    out.push_str(
        "    fresh --cmd daemon open-file . \\\n      $'src/main.rs:10-25@\"**Title**\\nBody text here\"' --wait\n\n",
    );
    out.push_str(&format!("  {}\n", t("cli.guided.walkthrough")));
    out.push_str("    fresh --cmd daemon open-file . 'a.rs:1-10@\"Step 1\"' --wait\n");
    out.push_str("    fresh --cmd daemon open-file . 'b.rs:5-20@\"Step 2\"' --wait\n");
    out.push_str("    fresh --cmd daemon open-file . 'c.rs:30@\"Step 3\"'   --wait\n\n");
    out.push_str(&format!("  {}\n", t("cli.guided.git_editor")));
    // A file launch in this terminal, not a daemon: it blocks until quit
    // (what git needs) and opens just the message — no workspace, dock or
    // other tabs.
    out.push_str("    git config --global core.editor fresh\n\n");

    out.push_str(&format!(
        "{}: https://getfresh.dev/docs",
        t("cli.documentation")
    ));
    out
}

/// Build the runtime clap `Command` with every help string resolved
/// through the i18n backend.  The English `before_help` banner with
/// the `--locale` tip is always shown — even when a user has set a
/// locale they cannot read — so they can find their way back to
/// English help.
fn build_localized_cli_command() -> clap::Command {
    use fresh::i18n::t;

    let cmd = Cli::command()
        .about(t("cli.about"))
        .long_about(t("cli.about"))
        .before_help(BEFORE_HELP_EN)
        .after_help(build_localized_after_help())
        .mut_arg("cmd", |a| a.help(t("cli.arg.cmd")))
        .mut_arg("skill", |a| a.help(t("cli.arg.skill")))
        .mut_arg("files", |a| a.help(t("cli.arg.files")))
        .mut_arg("attach", |a| a.help(t("cli.arg.attach")))
        .mut_arg("stdin", |a| a.help(t("cli.arg.stdin")))
        .mut_arg("no_plugins", |a| a.help(t("cli.arg.no_plugins")))
        .mut_arg("no_init", |a| a.help(t("cli.arg.no_init")))
        .mut_arg("safe", |a| a.help(t("cli.arg.safe")))
        .mut_arg("config", |a| a.help(t("cli.arg.config")))
        .mut_arg("log_file", |a| a.help(t("cli.arg.log_file")))
        .mut_arg("event_log", |a| a.help(t("cli.arg.event_log")))
        .mut_arg("no_restore", |a| a.help(t("cli.arg.no_restore")))
        .mut_arg("restore", |a| a.help(t("cli.arg.restore")))
        .mut_arg("wait", |a| a.help(t("cli.arg.wait")))
        .mut_arg("simple", |a| a.help(t("cli.arg.simple")))
        .mut_arg("diff", |a| a.help(t("cli.arg.diff")))
        .mut_arg("no_upgrade_check", |a| {
            a.help(t("cli.arg.no_upgrade_check"))
        })
        .mut_arg("locale", |a| a.help(t("cli.arg.locale")));

    #[cfg(feature = "gui")]
    let cmd = cmd.mut_arg("gui", |a| a.help(t("cli.arg.gui")));
    cmd.mut_arg("no_gui", |a| a.help(t("cli.arg.no_gui")))
}

/// The command line clap parses. On macOS, Launch Services can still append a
/// `-psn_0_NNNN` process serial number when it starts the app bundle (for
/// instance on the first launch after a download), which clap would reject as
/// an unknown flag before the window ever opened.
fn cli_args() -> Vec<std::ffi::OsString> {
    std::env::args_os()
        .filter(|a| !(cfg!(target_os = "macos") && is_process_serial_number_arg(a)))
        .collect()
}

fn is_process_serial_number_arg(arg: &std::ffi::OsStr) -> bool {
    arg.to_str().is_some_and(|s| s.starts_with("-psn_"))
}

/// Whether this launch opens a window without being asked to with `--gui`:
/// it is the GUI's own program, `fresh-gui`, which runs as a windowed app
/// however it is started, from a shortcut, a file manager or a shell.
/// `--no-gui` asks it for the terminal editor instead.
///
/// On Linux, the BSDs and macOS that program is recognised by name, from
/// argv[0], so a `fresh-gui` symlink to `fresh` counts too (its packages, its
/// AppImage, Fresh.app). On Windows every build with the GUI is that program:
/// it is a "windows" subsystem executable, `fresh-gui.exe`.
///
/// Not inside a Fresh session (`FRESH_SESSION`, set in Fresh's own terminals):
/// there `fresh-gui FILE` hands the file to that editor, as `fresh FILE` does,
/// instead of opening a second window. That matters beyond typing it: the
/// editor advertises its own path to those terminals as `FRESH_BIN`, so when
/// the GUI is the one running, agents and scripts there invoke `fresh-gui`.
#[cfg(feature = "gui")]
fn gui_by_default() -> bool {
    if enclosing_session().is_some() {
        return false;
    }
    if cfg!(windows) {
        return true;
    }
    std::env::args_os()
        .next()
        .is_some_and(|argv0| fresh_update::receipt::is_gui_binary(Path::new(&argv0)))
}

/// Windows: the window is about to open, maybe from a shell whose console
/// this process attached to for `--help` and errors. Let go of it, so closing
/// that terminal does not close the editor with it. The shell is not waiting:
/// cmd and PowerShell return to the prompt as soon as they start a windowed
/// program.
#[cfg(all(windows, feature = "gui"))]
fn detach_from_console() {
    // SAFETY: no arguments; failing (no console attached) is harmless.
    unsafe { FreeConsole() };
}

/// Windows: the GUI build is about to run the terminal editor (`--no-gui`).
/// A shell does not wait for this windowed program, so in the shell's console
/// the two would fight over the keyboard: run it in a console of its own,
/// a new window. (`fresh`, the terminal edition, runs in the shell's.)
///
/// The standard handles this process inherited still name the console it
/// left, so they are pointed at the new one; stdin only when it is not the
/// file `--stdin` reads.
#[cfg(all(windows, feature = "gui"))]
fn own_console(keep_stdin: bool) {
    use windows_sys::Win32::Foundation::{
        GENERIC_READ, GENERIC_WRITE, HANDLE, INVALID_HANDLE_VALUE,
    };
    use windows_sys::Win32::Storage::FileSystem::{
        CreateFileW, FILE_ATTRIBUTE_NORMAL, FILE_SHARE_READ, FILE_SHARE_WRITE, OPEN_EXISTING,
    };
    use windows_sys::Win32::System::Console::{
        SetStdHandle, STD_ERROR_HANDLE, STD_INPUT_HANDLE, STD_OUTPUT_HANDLE,
    };

    fn open(name: &str) -> Option<HANDLE> {
        let wide: Vec<u16> = name.encode_utf16().chain(std::iter::once(0)).collect();
        // SAFETY: a NUL-terminated name and no security attributes or template.
        let handle = unsafe {
            CreateFileW(
                wide.as_ptr(),
                GENERIC_READ | GENERIC_WRITE,
                FILE_SHARE_READ | FILE_SHARE_WRITE,
                std::ptr::null(),
                OPEN_EXISTING,
                FILE_ATTRIBUTE_NORMAL,
                std::ptr::null_mut(),
            )
        };
        (handle != INVALID_HANDLE_VALUE).then_some(handle)
    }

    // SAFETY: no arguments.
    unsafe {
        FreeConsole();
        if AllocConsole() == 0 {
            return;
        }
    }
    // SAFETY: handles just opened on the new console, which the process keeps
    // for its lifetime.
    unsafe {
        if !keep_stdin {
            if let Some(input) = open("CONIN$") {
                SetStdHandle(STD_INPUT_HANDLE, input);
            }
        }
        if let Some(output) = open("CONOUT$") {
            SetStdHandle(STD_OUTPUT_HANDLE, output);
            SetStdHandle(STD_ERROR_HANDLE, output);
        }
    }
}

fn real_main() -> AnyhowResult<()> {
    // Windows: the GUI build is a "windows" subsystem program, which starts
    // with no console. Attach to the shell's, if there is one, before clap can
    // print `--help` or an error into nothing.
    #[cfg(all(windows, feature = "gui"))]
    // SAFETY: no pointers; it fails harmlessly when there is no parent console.
    unsafe {
        AttachConsole(ATTACH_PARENT_PROCESS);
    }

    // OSC 7577: take the token out of the environment before any thread or
    // child exists.
    fresh::services::program_resume::init_from_env();

    // Enable backtraces for error reporting if not already set.
    // Errors that crash the editor are bugs — backtraces help diagnose them.
    if std::env::var_os("RUST_BACKTRACE").is_none() {
        std::env::set_var("RUST_BACKTRACE", "1");
    }

    // Initialize i18n before clap parses, so `--help` (which exits inside
    // clap before we read the config) is rendered with a localized
    // supplement when the user has set `--locale` or `LANG`.  This is a
    // best-effort detection: it uses only the raw `--locale` arg and the
    // environment.  Once we've loaded the config we re-init with the
    // resolved locale (CLI > config > env).
    fresh::i18n::init_with_config(pre_clap_locale_override().as_deref());

    let cli =
        match Cli::from_arg_matches(&build_localized_cli_command().get_matches_from(cli_args())) {
            Ok(cli) => cli,
            Err(e) => e.exit(),
        };

    // Print deprecation warnings for old flags
    print_deprecation_warnings(&cli);

    // Whether this launch opens a window: asked for with `--gui`, or the
    // GUI's own program (`fresh-gui`) unless `--no-gui` asks for the terminal.
    #[cfg(feature = "gui")]
    let opens_window = !cli.no_gui && (cli.gui || gui_by_default());
    #[cfg(not(feature = "gui"))]
    let opens_window = false;

    // A bare `fresh` on a terminal, with `auto_attach` on: hand the
    // whole launch to the shared daemon and relay it. Checked here, after
    // clap, so `--help` and `--version` still answer for themselves — both
    // put something on the command line, so neither reaches this.
    //
    // Not when this launch opens a window: a bare `fresh-gui` typed in a
    // shell is a request for the GUI, and relaying it into the terminal
    // would run the terminal editor instead.
    if !opens_window {
        if let Some(config) = wants_orchestrator_launch() {
            return run_orchestrator_launch(&config, &[], None, None);
        }
    }

    // `--skill` is the shortcut an agent is told to run first: one short,
    // stable flag that resolves to whichever guide is currently the best
    // introduction, so the injected contract never has to name a topic.
    // Static output — no daemon, no editor, and it works inside a sandbox.
    if let Some(topic) = cli.skill.as_deref() {
        let topic = if topic.is_empty() { "script" } else { topic };
        help_command(&[topic])?;
        return Ok(());
    }

    // The agent script verbs run against a live editor and never spawn a
    // daemon, so handle them here — before the `Args` conversion, whose slice
    // match would otherwise reject them as unknown commands. The `_ =>`
    // fallthrough leaves every other `--cmd` invocation to the existing
    // `Args::from` routing.
    if !cli.cmd.is_empty() {
        let cmd_args: Vec<&str> = cli.cmd.iter().map(|s| s.as_str()).collect();
        match cmd_args.as_slice() {
            ["script", ..] | ["command", ..] | ["workspace", ..] | ["agent", ..] => {
                run_cmd_command(&cmd_args)?;
                return Ok(());
            }
            // `init reload` drives a *running* editor; every other `init`
            // form is the package initializer below. Matched here so the
            // `Args::from` slice pattern (`["init", pkg_type, ..]`) doesn't
            // claim it first and try to scaffold a package called "reload".
            ["init", "reload", ..] => {
                run_cmd_command(&cmd_args)?;
                return Ok(());
            }
            // Feature guides are static output — no daemon, no editor.
            ["help", topic @ ..] => {
                help_command(topic)?;
                return Ok(());
            }
            _ => {}
        }
    }

    // A `--wait` editor belongs to the program waiting on it (git), so it
    // isn't reported for resuming.
    let launched_with_wait = cli.wait;

    // Convert to legacy Args format for compatibility
    let mut args: Args = cli.into();
    // From here on `gui` means "this launch opens a window", however that was
    // decided, so `--diff` and the launch below see one answer.
    #[cfg(feature = "gui")]
    {
        args.gui = opens_window;
    }

    // Fold vim-style `+N` line arguments into the file list before any
    // consumer (TUI, GUI, web, attach, nested forward) sees it, so
    // `fresh +50 file.txt` == `fresh file.txt:50` everywhere (#1926).
    args.files = apply_plus_line_args(std::mem::take(&mut args.files))?;
    if let Some((left, right)) = args.diff.take() {
        args.diff = Some(check_diff_args(&args, left, right));
    }
    let args = args;

    // Expose `FRESH_INTERACTIVE=1` on the editor's process env when Fresh
    // is launched as a human-interactive editor (stdin is a TTY, not a
    // CLI sub-command, not --stdin / --attach / --server). init.ts (and
    // plugins in general) read this via getEnv to branch on "real"
    // launches — e.g., skip heavy workflow-setup under $GIT_EDITOR. See
    // design §5 / §6.2.
    if is_interactive_launch(&args) {
        std::env::set_var("FRESH_INTERACTIVE", "1");
    }

    if let Some(result) = run_if_subcommand(&args) {
        return result;
    }

    // If launched from inside Fresh's own embedded terminal (FRESH_SESSION
    // is set), forward file/dir opens to that parent editor instead of
    // starting a second editor in the terminal. Returns Some(..) when the
    // request was forwarded (we're done); None to fall through and launch
    // inline (no reachable parent, or nothing to forward).
    if let Some(result) = try_forward_nested(&args) {
        return result;
    }

    #[cfg(all(windows, feature = "gui"))]
    own_console(args.stdin);

    #[cfg(windows)]
    require_windows_console();

    // Save the original console mode BEFORE anything modifies it (raw mode,
    // enable_vt_input, etc.). Restored at the very end after all cleanup.
    #[cfg(windows)]
    let original_console_mode = fresh_winterm::save_console_mode();

    let SetupState {
        config,
        mut tracing_handles,
        mut terminal,
        terminal_size,
        file_locations,
        show_file_explorer,
        dir_context,
        workspace_server,
        current_working_dir: initial_working_dir,
        mut stdin_stream,
        key_translator,
        #[cfg(target_os = "linux")]
        gpm_client,
        #[cfg(not(target_os = "linux"))]
        gpm_client,
        mut terminal_modes,
        authority: startup_authority,
        _remote_session: remote_session,
    } = initialize_app(&args).context("Failed to initialize application")?;

    let current_working_dir = initial_working_dir;
    let (terminal_width, terminal_height) = terminal_size;

    // Track whether this is the first run (for session restore, file open, etc.)

    // Authority that will drive the next `Editor` constructed in the
    // loop: the startup one (local or SSH).
    // The startup session's keepalive travels with its connection.
    let mut current_authority = std::sync::Arc::new(fresh::services::authority::Connection {
        authority: startup_authority,
        keepalive: std::sync::Mutex::new(remote_session),
    });

    // The tracing log paths the status bar's and the warning indicator's
    // clicks open, handed to the editor once it is built.
    let status_log_path: Option<PathBuf> = tracing_handles.as_ref().map(|h| h.status.path.clone());

    // The warning log's single-consumer receiver moves out of
    // `tracing_handles` and into the editor.
    let warning_log_slot: Option<(std::sync::mpsc::Receiver<()>, PathBuf)> = tracing_handles
        .take()
        .map(|h| (h.warning.receiver, h.warning.path));

    // Bind this process's local control socket so a `fresh` launched from
    // inside an embedded terminal forwards opens back here (see
    // `try_forward_nested` / `server::local_control`). Best-effort: if it
    // fails, the editor runs normally and nested launches just open inline.
    if let Err(e) = fresh::session_daemon::local_control::start() {
        tracing::warn!("Local control socket unavailable: {}", e);
    }

    // One editor, built once; nothing rebuilds it.
    // Returns (loop_result, last_update_result) tuple
    let (result, last_update_result) = {
        // `fresh FILE`: open those files, not the session — no workspace read
        // or written, no other buffers' hot-exit content. Prompt history is
        // not session state and is kept as in any launch.
        let file_launch = is_file_launch(&args, &config, &file_locations);
        if file_launch {
            tracing::info!("File launch: opening the named files, not the session");
        }
        let workspace_enabled = !args.no_session && !file_launch;

        // Detect terminal color capability
        let color_capability = fresh::view::color_support::ColorCapability::detect();
        let linux_console = std::env::var("TERM").is_ok_and(|t| t == "linux");

        // The editor is constructed with the *real* authority it runs
        // under — local or a connected remote — so that every later step
        // (plugin loading, session restore, the first event-loop tick) sees
        // the correct backend from construction. No post-construction swap.
        tracing::info!("Creating editor instance...");
        // `Authority` is single-owner (non-`Clone`): move the current one into
        // the editor, leaving a per-project local placeholder for the next
        // restart. Each window's own backend spec drives restore/reconnect,
        // so the placeholder only governs the active window's initial backend.
        let boot_authority = {
            let placeholder_root = current_working_dir
                .clone()
                .or_else(|| std::env::current_dir().ok())
                .unwrap_or_default();
            // The placeholder is local by construction, so its own filesystem
            // is what resolves a linked worktree to the repo that owns its
            // trust decision.
            let placeholder = std::sync::Arc::new(fresh::services::authority::Connection::plain(
                fresh::services::authority::Authority::local_scoped(
                    fresh::services::authority::SessionScope::for_workspace(
                        current_authority.authority.filesystem.as_ref(),
                        &dir_context,
                        &placeholder_root,
                    ),
                ),
            ));
            std::mem::replace(&mut current_authority, placeholder)
        };
        let mut editor = Editor::with_working_dir_opts(
            config.clone(),
            terminal_width,
            terminal_height,
            current_working_dir.clone(),
            workspace_server.clone(),
            dir_context.clone(),
            !args.no_plugins,
            color_capability,
            boot_authority,
            true, // defer_plugin_load: TUI startup; plugin loads run on the
            // plugin thread and arrive via AsyncBridge each tick.
            //
            // Never the auto-attach daemon: a bare `fresh` with the setting on
            // hands off to the daemon long before this loop, so an editor
            // built here is by construction an ordinary in-terminal launch.
            false,
            file_launch,
        )
        .context("Failed to create editor instance")?;
        tracing::info!("Editor instance created");

        // How terminal programs' images reach this terminal, and its cell
        // size in pixels (kept current every frame, see the event loop).
        editor.configure_terminal_graphics(|name| std::env::var(name).ok());
        update_graphics_cell_size(&editor);

        // The quit-time save below already honors `workspace_enabled`; this
        // extends it to the mid-session checkpoints (window switches,
        // session-identity finalization) that wrote regardless (#2735).
        //
        // Only `--no-restore` turns persistence off: a file launch keeps its
        // prompt history, and `Editor::file_launch` alone keeps it from
        // writing the workspace.
        editor.set_workspace_persistence(!args.no_session);

        // Orchestrator cross-restart persistence is now loaded by
        // `Editor::with_options` before construction — it reads
        // `windows.json` + `state/*.json` from under the platform
        // data dir and builds the initial windows map /
        // `plugin_global_state` directly into the constructor's
        // inputs. This used to happen here
        // as a post-construction swap, which left the active window
        // in an inert-shell state until something re-seeded it (see
        // the panic at `effective_active_pair` when workspace
        // restore tried to open files immediately afterwards).

        // User init.ts: auto-load from ~/.config/fresh/init.ts through the
        // same pipeline as "Load Plugin from Buffer". Respects `--no-init`
        // and `--safe`, and is short-circuited by the crash fuse after
        // repeated failures. Async to avoid blocking the boot sequence;
        // the request goes through the same FIFO channel as the startup
        // plugin loads, so init.ts evaluates after every batch plugin.
        editor.load_init_script_async(!args.no_init);

        // All plugins (registry + init.ts) have loaded — fire the
        // plugins_loaded lifecycle hook so init.ts `on("plugins_loaded",
        // fn)` callbacks can configure plugins via getPluginApi.
        editor.fire_plugins_loaded_hook();

        #[cfg(target_os = "linux")]
        if gpm_client.is_some() {
            editor.set_gpm_active(true);
        }

        // Seed the shared mouse-capture flag from the real terminal state so
        // the View -> Mouse Support checkbox matches the capture that
        // `TerminalModes::enable` turned on above (#2504). Re-applied on every
        // editor instance (authority-swap restarts rebuild the editor).
        editor.set_mouse_capture(terminal_modes.mouse_capture_enabled());
        editor.set_linux_console(linux_console);

        if let Some(p) = status_log_path {
            editor.set_status_log_path(p);
        }
        if let Some((rx, p)) = warning_log_slot {
            editor.set_warning_log(rx, p);
        }

        if let Some((left, right)) = &args.diff {
            editor.set_diff_launch(left.clone(), right.clone());
        }

        // Before first-run setup consumes the stdin stream.
        let resume_command = if config.editor.resume_in_terminal
            && is_interactive_launch(&args)
            && !launched_with_wait
        {
            direct_resume_command(
                &args,
                file_launch,
                workspace_enabled,
                current_working_dir.as_deref(),
                &file_locations,
                stdin_stream.is_some(),
            )
        } else {
            None
        };
        if let Some(cmd) = resume_command {
            fresh::services::program_resume::report_resume(cmd);
        }

        tracing::info!("Running first-run setup...");
        handle_first_run_setup(
            &mut editor,
            &args,
            &file_locations,
            show_file_explorer,
            &mut stdin_stream,
            workspace_enabled,
        )
        .context("Failed first run setup")?;
        tracing::info!("First-run setup complete");

        if let Err(e) = editor.start_recovery_session() {
            tracing::warn!("Failed to start recovery session: {}", e);
        }

        // Drain any CLI file arguments that were queued by
        // `initialize_app` BEFORE firing the ready hook, so plugins
        // listening on `ready` see those buffers as already open. Left
        // to the event loop, ready would fire first and plugins that
        // branch on "is there a real file open?" (e.g. the dashboard)
        // would race the file in and open on top of it.
        editor.process_pending_file_opens();

        // Workspace restored, initial buffers opened, recovery session up —
        // fire the `ready` lifecycle hook (design M2, §3.3 phase 3) before
        // handing off to the event loop.
        editor.fire_ready_hook();

        // Adopt the project's recorded trust decision. Nothing is asked here:
        // an undecided folder is asked about when something first needs
        // trust. The session-server path does this from `initialize_editor`.
        editor.anchor_workspace_trust();

        let iteration = run_editor_iteration(
            &mut editor,
            workspace_enabled,
            &mut terminal,
            &key_translator,
            #[cfg(target_os = "linux")]
            &gpm_client,
            &mut terminal_modes,
        )
        .context("Editor iteration failed")?;

        let update_result = iteration.update_result;
        let loop_result = iteration.loop_result;

        drop(editor);
        // The editor has saved its workspaces: the program's server writes
        // the registry and stops what its workspaces started.
        workspace_server.shutdown();

        (loop_result, update_result)
    };

    // Swallow the release of a click we quit on, before mouse reporting and
    // raw mode go away and it ends up at the shell prompt (#3474).
    #[cfg(all(unix, feature = "runtime"))]
    if terminal_modes.mouse_capture_enabled() {
        fresh::services::tty_input::drain_pending_mouse_report();
    }

    // Restore terminal state
    terminal_modes.undo();

    // A clean exit is a user quit; an error exit (lost terminal) keeps the
    // report.
    if result.is_ok() {
        fresh::services::program_resume::clear_resume();
    }

    // Restore the original console mode AFTER all other cleanup (crossterm's
    // disable_raw_mode, DisableMouseCapture, etc.) to ensure Quick Edit mode
    // is properly restored. Without this, text selection with mouse doesn't
    // work in Windows Terminal after exiting fresh.
    #[cfg(windows)]
    let _ = fresh_winterm::restore_console_mode(original_console_mode);

    // Check for updates after terminal is restored (using cached result)
    if let Some(update_result) = last_update_result {
        if update_result.update_available {
            eprintln!();
            eprintln!(
                "A new version of fresh is available: {} -> {}",
                release_checker::CURRENT_VERSION,
                update_result.latest_version
            );
            let plan = update_result.update_plan();
            if let Some(cmd) = &plan.command {
                eprintln!("Update with: {}", cmd.join(" "));
            } else if matches!(
                plan.kind,
                fresh::services::release_checker::UpdateKind::SelfContained
                    | fresh::services::release_checker::UpdateKind::DownloadPackage
            ) {
                eprintln!("Update with: fresh --update");
            } else {
                eprintln!(
                    "Download from: https://github.com/sinelaw/fresh/releases/tag/v{}",
                    update_result.latest_version
                );
            }
            eprintln!();
        }
    }

    result.context("Editor loop returned an error")
}

/// Handle a pending suspend request from the editor.
///
/// Tears down the TUI, raises SIGTSTP so the user drops back to the shell,
/// and on resume (`fg`) re-enables the modes we just undid and asks for a
/// full redraw. Windows doesn't have Unix job control, so the action is a
/// no-op there beyond a status message.
fn handle_suspend_request(
    editor: &mut Editor,
    terminal_modes: &mut TerminalModes,
) -> AnyhowResult<()> {
    #[cfg(unix)]
    {
        let keyboard_config = KeyboardConfig::from_editor_config(&editor.config().editor);
        terminal_modes::suspend_and_resume(terminal_modes, Some(&keyboard_config))
            .context("Failed to suspend process")?;
        // Something else may have reported while we were suspended.
        fresh::services::program_resume::refresh_resume();
        editor.request_full_redraw();
        editor.set_status_message(fresh_i18n::t!("status.resumed_after_suspend").to_string());
    }
    #[cfg(not(unix))]
    {
        let _ = terminal_modes;
        editor.set_status_message(fresh_i18n::t!("status.suspend_unsupported").to_string());
    }
    Ok(())
}

/// Main event loop
#[cfg(target_os = "linux")]
fn run_event_loop(
    editor: &mut Editor,
    terminal: &mut Terminal<ratatui::backend::CrosstermBackend<io::Stdout>>,
    workspace_enabled: bool,
    key_translator: &KeyTranslator,
    gpm_client: &Option<GpmClient>,
    terminal_modes: &mut TerminalModes,
) -> AnyhowResult<()> {
    // Host input is read raw and parsed by fresh's own state machine (see
    // `services::tty_input`), not crossterm — this is what prevents mouse
    // reports from leaking into focused terminals (#2745).
    let mut reader = fresh::services::tty_input::TtyReader::new();
    // With no frame owed, a terminal's output ends the wait for input, so it
    // is drawn at once (`TtyReader::poll_or_wake`).
    reader.wake_on(editor.async_bridge().and_then(|b| b.wake_fd()));
    run_event_loop_common(
        editor,
        terminal,
        workspace_enabled,
        key_translator,
        terminal_modes,
        |timeout, wake| poll_with_gpm(&mut reader, gpm_client.as_ref(), timeout, wake),
    )
}

/// Main event loop (Windows version with VT input for bracketed paste support)
#[cfg(windows)]
fn run_event_loop(
    editor: &mut Editor,
    terminal: &mut Terminal<ratatui::backend::CrosstermBackend<io::Stdout>>,
    workspace_enabled: bool,
    key_translator: &KeyTranslator,
    terminal_modes: &mut TerminalModes,
) -> AnyhowResult<()> {
    use fresh::session_daemon::input_parser::ClientInputParser;
    use fresh_winterm::{VtInputEvent, VtInputReader};

    let old_console_mode = fresh_winterm::enable_vt_input()?;
    // Use the configured mouse mode: when mouse_hover_enabled is true, use
    // mode 1003 (all motion) for full hover support; otherwise use mode 1002
    // (cell motion) which avoids the high event volume that can cause input
    // corruption on Windows.
    let mouse_mode = if editor.config().editor.mouse_hover_enabled {
        fresh_winterm::MouseMode::AllMotion
    } else {
        fresh_winterm::MouseMode::CellMotion
    };
    fresh_winterm::enable_mouse_tracking(mouse_mode)?;
    // Keys as KEY_EVENT records, so ConPTY's VT encoding cannot drop their
    // modifiers (Ctrl+Tab arriving as Tab).
    fresh_winterm::enable_win32_input_mode()?;

    // Spawn a dedicated reader thread to drain the console buffer as fast
    // as possible. This prevents the Windows console from dropping bytes
    // from VT mouse sequences under high event rates (1003 all-motion).
    let reader = VtInputReader::spawn();
    let waker = reader.waker();
    let wake_handle = waker.clone();
    let _waker_guard =
        fresh::services::async_bridge::register_main_loop_waker(move || wake_handle.wake());

    // A lone `ESC` stays buffered until the input goes idle for a grace
    // window; then it is the Escape key. `parse(b"")` does not resolve it.
    let mut input_parser = ClientInputParser::new();
    let mut event_buffer: std::collections::VecDeque<InputEvent> =
        std::collections::VecDeque::new();
    // Remember a `Wake` observed during a `wake == false` poll (e.g. the
    // zero-time pre-render probe) so the next `wake == true` poll returns
    // immediately and `waker.ack()` stays suppressed until then (preventing
    // repeated wake flooding during the drain).
    let mut wake_owed = false;

    let result = run_event_loop_common(
        editor,
        terminal,
        workspace_enabled,
        key_translator,
        terminal_modes,
        |timeout, wake| -> AnyhowResult<Option<InputEvent>> {
            // Return buffered events first
            if let Some(event) = event_buffer.pop_front() {
                return Ok(Some(event));
            }

            // Wake in time to resolve a buffered `ESC`, or immediately if a
            // wake was already observed while `wake == false`.
            let wait = if wake && wake_owed {
                Duration::ZERO
            } else {
                match input_parser.escape_deadline() {
                    Some(deadline) => {
                        timeout.min(deadline.saturating_duration_since(std::time::Instant::now()))
                    }
                    None => timeout,
                }
            };
            let wait_deadline = std::time::Instant::now() + wait;

            // Drain all available events from the reader thread
            let mut got_any = false;
            loop {
                let event = if !got_any {
                    let rem = wait_deadline.saturating_duration_since(std::time::Instant::now());
                    reader.poll(rem)
                } else {
                    // Subsequent: non-blocking drain of anything queued
                    reader.try_recv()
                };

                match event {
                    Some(VtInputEvent::VtBytes(bytes)) => {
                        let parsed = input_parser.parse(&bytes);
                        for ev in parsed {
                            event_buffer.push_back(ev);
                        }
                        got_any = true;
                    }
                    Some(VtInputEvent::Resize) => {
                        if let Ok((cols, rows)) = crossterm::terminal::size() {
                            event_buffer.push_back(InputEvent::Resize(cols, rows));
                        }
                        got_any = true;
                    }
                    Some(VtInputEvent::FocusGained) => {
                        event_buffer.push_back(InputEvent::FocusGained);
                        got_any = true;
                    }
                    Some(VtInputEvent::FocusLost) => {
                        event_buffer.push_back(InputEvent::FocusLost);
                        got_any = true;
                    }
                    Some(VtInputEvent::Wake) => {
                        wake_owed = true;
                        // Stop blocking when `wake` is true (or on a zero-time
                        // probe), while still draining any real input queued
                        // behind the wake. Leave `waker` unacked until a
                        // `wake == true` poll consumes it so bursts cannot
                        // prolong the drain.
                        if wake || wait.is_zero() {
                            got_any = true;
                        }
                    }
                    None => break,
                }
            }

            if wake && wake_owed {
                wake_owed = false;
                waker.ack();
            }

            // A buffered `ESC` with nothing after it for the grace window is
            // the Escape key.
            event_buffer.extend(input_parser.flush_idle(std::time::Instant::now()));

            Ok(event_buffer.pop_front())
        },
    );

    // Restore win32-input-mode, mouse tracking and console mode on exit
    let _ = fresh_winterm::disable_win32_input_mode();
    let _ = fresh_winterm::disable_mouse_tracking();
    let _ = fresh_winterm::restore_console_mode(old_console_mode);

    result
}

/// Main event loop (non-Linux, non-Windows version — e.g., macOS)
#[cfg(not(any(target_os = "linux", windows)))]
fn run_event_loop(
    editor: &mut Editor,
    terminal: &mut Terminal<ratatui::backend::CrosstermBackend<io::Stdout>>,
    workspace_enabled: bool,
    key_translator: &KeyTranslator,
    terminal_modes: &mut TerminalModes,
) -> AnyhowResult<()> {
    // Host input is read raw and parsed by fresh's own state machine (see
    // `services::tty_input`), not crossterm — this is what prevents mouse
    // reports from leaking into focused terminals (#2745).
    let mut reader = fresh::services::tty_input::TtyReader::new();
    // With no frame owed, a terminal's output ends the wait for input, so it
    // is drawn at once (`TtyReader::poll_or_wake`).
    reader.wake_on(editor.async_bridge().and_then(|b| b.wake_fd()));
    run_event_loop_common(
        editor,
        terminal,
        workspace_enabled,
        key_translator,
        terminal_modes,
        |timeout, wake| {
            if wake {
                reader.poll_or_wake(timeout)
            } else {
                reader.poll(timeout)
            }
        },
    )
}

/// Read one terminal event, guarding against a panic inside crossterm's input
/// parser.
///
/// A malformed or zero-coordinate SGR mouse sequence can trip an
/// `attempt to subtract with overflow` inside crossterm's parse path. That
/// panic would otherwise unwind straight through the event loop and abort the
/// whole editor over a single bad byte sequence. We catch it and report "no
/// event" so the loop carries on.
///
/// crossterm only clears its internal byte buffer when a parse returns `Err`,
/// not when it *panics*, so the offending bytes can remain and panic again on
/// the next read. To avoid spinning forever on a wedged parser we count
/// consecutive recovered panics and, past a small threshold, surface an error
/// so the caller shuts the loop down cleanly instead of busy-looping. Any
/// successful read resets the counter.
fn safe_event_read() -> std::io::Result<Option<InputEvent>> {
    use std::panic::{catch_unwind, AssertUnwindSafe};
    use std::sync::atomic::{AtomicU32, Ordering};

    const MAX_CONSECUTIVE_PARSE_PANICS: u32 = 8;
    static CONSECUTIVE_PANICS: AtomicU32 = AtomicU32::new(0);

    match catch_unwind(AssertUnwindSafe(event_read)) {
        Ok(res) => {
            CONSECUTIVE_PANICS.store(0, Ordering::Relaxed);
            res.map(|event| Some(InputEvent::from(event)))
        }
        Err(_) => {
            let n = CONSECUTIVE_PANICS.fetch_add(1, Ordering::Relaxed) + 1;
            tracing::warn!(
                "crossterm event parser panicked on malformed input \
                 (consecutive: {n}); dropping the event"
            );
            if n >= MAX_CONSECUTIVE_PARSE_PANICS {
                CONSECUTIVE_PANICS.store(0, Ordering::Relaxed);
                Err(std::io::Error::other(
                    "crossterm input parser repeatedly panicked; aborting read loop",
                ))
            } else {
                Ok(None)
            }
        }
    }
}

/// Keep the outer terminal's cell size in pixels current, for laying out
/// terminal programs' images. Opens the tty for an `ioctl`, so not every
/// frame; terminals that don't report pixels leave it unknown.
fn update_graphics_cell_size(editor: &Editor) {
    if let Ok(size) = crossterm::terminal::window_size() {
        editor.graphics_host().set_cell_size_from_window(
            size.columns,
            size.rows,
            size.width,
            size.height,
        );
    }
}

const ACTIVE_POLL_INTERVAL: Duration = Duration::from_millis(50);
const IDLE_POLL_INTERVAL: Duration = Duration::from_millis(500);
const IDLE_BACKOFF_AFTER: Duration = Duration::from_secs(2);

/// Adaptive main-loop idle poll timeout: keep 50 ms while actively editing so
/// LSP, hover, and plugin ticks stay snappy, then back off to 500 ms (2 Hz)
/// once the user has been idle for 2 s. Both Unix (`wake_fd()`) and Windows
/// (`VtInputEvent::Wake`) wake immediately on `wake_main_loop()`.
fn idle_poll_timeout(elapsed_since_input: Duration) -> Duration {
    if elapsed_since_input >= IDLE_BACKOFF_AFTER {
        IDLE_POLL_INTERVAL
    } else {
        ACTIVE_POLL_INTERVAL
    }
}

fn run_event_loop_common<F>(
    editor: &mut Editor,
    terminal: &mut Terminal<ratatui::backend::CrosstermBackend<io::Stdout>>,
    workspace_enabled: bool,
    _key_translator: &KeyTranslator,
    terminal_modes: &mut TerminalModes,
    mut poll_event: F,
) -> AnyhowResult<()>
where
    // The flag: whether a terminal's output may end the wait (see
    // `TtyReader::poll_or_wake`).
    F: FnMut(Duration, bool) -> AnyhowResult<Option<InputEvent>>,
{
    use std::time::Instant;

    const FRAME_DURATION: Duration = Duration::from_millis(16); // 60fps
    const LAUNCH_HOLD_POLL: Duration = Duration::from_millis(1);
    let mut last_render = Instant::now();
    // When the last frame *began*. A periodic deadline at or before it has
    // been served: that frame's render already ran past it.
    let mut last_render_started = last_render;
    let mut needs_render = true;
    let mut pending_event: Option<InputEvent> = None;
    // When the frame now owed fell due, while input that had already arrived
    // is handled ahead of it (see below).
    let mut frame_due_since: Option<Instant> = None;
    // Time of the last real input event, used to start the wave-animation
    // screensaver after the configured idle period. Read from the editor's
    // injected time source so tests can drive idle time deterministically.
    let mut last_input_time = editor.time_source().now();
    // When the outer terminal's cell size was last read, and at what size.
    let mut cell_size_read: Option<(Instant, ratatui::layout::Size)> = None;

    loop {
        // Apply any nested-forward requests (file/dir opens from a `fresh`
        // run inside an embedded terminal) before housekeeping, so the
        // queued opens are drained by `editor_tick` on this same iteration.
        if fresh::session_daemon::local_control::pump(editor) {
            needs_render = true;
        }

        // Run shared per-tick housekeeping (async messages, timers, auto-save, etc.)
        {
            let _span = tracing::info_span!("editor_tick").entered();
            let mut cleared = false;
            if fresh::app::editor_tick(editor, || {
                terminal.clear()?;
                cleared = true;
                Ok(())
            })? {
                needs_render = true;
            }
            if cleared {
                // The clear took the images on screen with it.
                editor.reset_terminal_images();
            }
        }

        if editor.should_quit() {
            // The shared quit-time persistence (auto-save, recovery,
            // workspaces, prompt histories, plugin state, dock chrome).
            // Each failure is logged inside; none blocks quit.
            if let Err(e) = editor.persist_on_exit(workspace_enabled) {
                tracing::debug!("Quit-time persistence incomplete: {e}");
            }
            // Take the terminals' images off the screen with us.
            let images = editor.terminal_images_teardown();
            if !images.is_empty() {
                use std::io::Write;
                let mut out = stdout();
                #[allow(clippy::let_underscore_must_use)]
                let _ = out.write_all(&images).and_then(|()| out.flush());
            }
            break;
        }

        if editor.take_suspend_request() {
            handle_suspend_request(editor, terminal_modes)?;
            needs_render = true;
            last_render = Instant::now() - FRAME_DURATION;
            continue;
        }

        if editor.owes_frame(last_render_started) {
            needs_render = true;
        }

        let frame_due = needs_render
            && last_render.elapsed() >= FRAME_DURATION
            && !editor.should_suppress_render()
            && !editor.holds_launch_frames();
        // Input that has already arrived goes into the frame about to be
        // drawn: it is handled first (below), and the frame drawn on the next
        // pass. Frames are paced from their start, so one that takes longer
        // than the budget is followed straight by the next, and without this
        // only one event would be handled between them, however slow the
        // frames. Counted from when the frame fell due, input that keeps
        // coming holds it back by one frame at most.
        let holding_for_input = if frame_due {
            let since = *frame_due_since.get_or_insert_with(Instant::now);
            let may_hold = since.elapsed() < FRAME_DURATION;
            if may_hold && pending_event.is_none() {
                pending_event = poll_event(Duration::ZERO, false)?;
            }
            may_hold && pending_event.is_some()
        } else {
            frame_due_since = None;
            false
        };
        if frame_due && !holding_for_input {
            frame_due_since = None;
            let r0 = Instant::now();
            last_render_started = r0;
            let was_paste_pending = editor.is_paste_pending();
            {
                let _span = tracing::info_span!("terminal_draw").entered();
                use crossterm::ExecutableCommand;
                // The cell size changes with the font, which resizes the
                // window in cells: read it again then, or once a second.
                let size = terminal.size()?;
                if cell_size_read
                    .is_none_or(|(at, read)| read != size || at.elapsed() >= Duration::from_secs(1))
                {
                    update_graphics_cell_size(editor);
                    cell_size_read = Some((Instant::now(), size));
                }
                stdout().execute(crossterm::terminal::BeginSynchronizedUpdate)?;
                terminal.draw(|frame| editor.render(frame))?;
                // Terminal programs' images go over the cells just drawn.
                let images = editor.take_graphics_output();
                if !images.is_empty() {
                    use std::io::Write;
                    let mut out = stdout();
                    out.write_all(&images)?;
                    out.flush()?;
                }
                if let Some(caret) = editor.hidden_caret() {
                    terminal.set_cursor_position(caret)?;
                }
                stdout().execute(crossterm::terminal::EndSynchronizedUpdate)?;
            }
            // Every frame renders, so only the frame that lands a paste is
            // worth an `info` line; the rest are `trace` (#3899).
            if was_paste_pending {
                tracing::info!(target: "paste_timing", "render: {}ms (paste_pending=true)", r0.elapsed().as_millis());
            } else {
                tracing::trace!(target: "paste_timing", "render: {}ms (paste_pending=false)", r0.elapsed().as_millis());
            }
            // The budget runs from the frame's start: frames come every
            // FRAME_DURATION, not every FRAME_DURATION plus the time one takes
            // to draw (16 + 4 ms capped a terminal program's updates at ~45 a
            // second where it made 55).
            last_render = r0;
            needs_render = false;
        }

        let event = if let Some(e) = pending_event.take() {
            Some(e)
        } else {
            let mut timeout = if needs_render {
                FRAME_DURATION.saturating_sub(last_render.elapsed())
            } else {
                idle_poll_timeout(editor.time_source().elapsed_since(last_input_time))
            };
            // Wake for the next time-driven frame
            // (`next_periodic_redraw_deadline`), but never before the frame
            // budget lets it be drawn. A deadline already due waits out the
            // budget, not 0: bounding the wait by the time to the next frame
            // whenever *any* deadline was pending meant that, with no frame
            // owed and the last one more than a frame ago, the loop polled
            // with a zero timeout until the deadline arrived — a full core for
            // the 150 ms of every occurrence-highlight debounce, i.e. after
            // every cursor move onto a word. Mirrors the daemon loop.
            if let Some(deadline) = editor.owed_redraw_deadline(last_render_started) {
                let until_next_frame = FRAME_DURATION.saturating_sub(last_render.elapsed());
                let until_deadline = deadline.saturating_duration_since(Instant::now());
                timeout = timeout.min(until_deadline.max(until_next_frame));
            }
            // Work the editor finishes on its own ticks rather than in a frame
            // — draining an async paste, a macro replay parked on a plugin
            // step, keys held behind a plugin handler — wants the loop back
            // promptly, not at the next frame.
            // Nothing wakes the wait when its answer arrives, so a short one.
            #[cfg(feature = "plugins")]
            let holds_keys = editor.holds_keys_for_plugin();
            #[cfg(not(feature = "plugins"))]
            let holds_keys = false;
            if editor.is_paste_pending() || editor.macro_replay_parked() || holds_keys {
                timeout = timeout.min(LAUNCH_HOLD_POLL);
            }
            // A `--diff` launch draws nothing until its plugin has the view up,
            // and the plugin gets there through a chain of calls the editor
            // answers on its ticks. Nothing wakes this wait when one arrives,
            // so at the idle 50 ms each link waited up to that long; and with
            // a frame owed but held, the frame budget above is spent, which
            // would spin. A short wait answers each call promptly instead.
            if editor.holds_launch_frames() {
                timeout = LAUNCH_HOLD_POLL;
            }
            // With no frame owed, a terminal's output ends the wait, so it
            // is drawn now rather than at the next key or the timeout. With
            // one owed, the wait is the frame budget's anyway.
            poll_event(timeout, !needs_render)?
        };

        let Some(event) = event else {
            // No input this cycle. If the editor has been idle long enough,
            // start the wave-animation screensaver (it renders on the next
            // iteration via the animation-active check above).
            let idle = editor.time_source().elapsed_since(last_input_time);
            if editor.maybe_start_screensaver(idle) {
                needs_render = true;
            }
            continue;
        };

        // A real input event arrived — reset the screensaver idle clock.
        last_input_time = editor.time_source().now();

        let (event, next) = coalesce_mouse_moves(event)?;
        pending_event = next;

        // The interactive wave animation runs until the user does anything:
        // the first key press or mouse activity dismisses it and is consumed
        // (it only stops the show, it doesn't also act on the editor).
        if editor.maybe_dismiss_wave_animation(&event) {
            needs_render = true;
            continue;
        }

        // Event debug dialog receives ALL RAW events (before any translation or processing)
        // This is essential for diagnosing terminal keybinding issues
        if editor.active_window().is_event_debug_active() {
            if let InputEvent::Key(key_event) = &event {
                if fresh::input::is_keystroke(key_event.kind) {
                    editor
                        .active_window_mut()
                        .handle_event_debug_input(key_event);
                    needs_render = true;
                }
            }
            // Consume all events while event debug is active
            continue;
        }

        // All raw-event dispatch now lives on `Editor` so the
        // paste-pending input queue can intercept keys/mouse/paste
        // events in exactly one place. The match below only handles
        // tracing spans + key-translation that depend on
        // event-loop-local state.
        let _span = match &event {
            InputEvent::Key(key_event) if fresh::input::is_keystroke(key_event.kind) => Some(
                tracing::trace_span!(
                    "handle_key",
                    code = ?key_event.code,
                    modifiers = ?key_event.modifiers,
                )
                .entered(),
            ),
            _ => None,
        };
        if editor.handle_input_event(event)? {
            needs_render = true;
        }
    }

    Ok(())
}

/// Poll for events from both GPM and crossterm (Linux with libgpm available)
#[cfg(target_os = "linux")]
fn poll_with_gpm(
    reader: &mut fresh::services::tty_input::TtyReader,
    gpm_client: Option<&GpmClient>,
    timeout: Duration,
    wake: bool,
) -> AnyhowResult<Option<InputEvent>> {
    use nix::poll::{poll, PollFd, PollFlags, PollTimeout};
    use std::os::unix::io::{AsRawFd, BorrowedFd};

    // Serve any already-decoded event (or a pending resize) first.
    if let Some(ev) = reader.next_buffered() {
        return Ok(Some(ev));
    }
    if let Some(ev) = reader.take_resize() {
        return Ok(Some(ev));
    }

    // Without GPM, the reader owns stdin polling + parsing entirely.
    let Some(gpm) = gpm_client else {
        return if wake {
            reader.poll_or_wake(timeout)
        } else {
            reader.poll(timeout)
        };
    };

    // With GPM, poll stdin and the GPM fd together so a mouse event on either
    // wakes us. stdin bytes are still parsed by the reader (fresh's parser).
    let stdin_fd = std::io::stdin().as_raw_fd();
    let gpm_fd = gpm.fd();

    // SAFETY: We're borrowing the fds for the duration of the poll call
    let stdin_borrowed = unsafe { BorrowedFd::borrow_raw(stdin_fd) };
    let gpm_borrowed = unsafe { BorrowedFd::borrow_raw(gpm_fd) };

    let mut poll_fds = vec![
        PollFd::new(stdin_borrowed, PollFlags::POLLIN),
        PollFd::new(gpm_borrowed, PollFlags::POLLIN),
    ];
    // The editor's wake pipe ends the wait too, when asked for (see
    // `TtyReader::poll_or_wake`).
    let wake_fd = reader.wake_fd().filter(|_| wake);
    if let Some(fd) = wake_fd {
        // SAFETY: the bridge owning the pipe outlives this call.
        poll_fds.push(PollFd::new(
            unsafe { BorrowedFd::borrow_raw(fd) },
            PollFlags::POLLIN,
        ));
    }

    // Convert timeout to milliseconds, clamping to u16::MAX (about 65 seconds)
    let timeout_ms = timeout.as_millis().min(u16::MAX as u128) as u16;
    let poll_timeout = PollTimeout::from(timeout_ms);
    // EINTR (e.g. a SIGWINCH) surfaces as an error; treat it as "nothing ready"
    // and fall through to the resize check below.
    let ready = poll(&mut poll_fds, poll_timeout).unwrap_or(0);

    if ready == 0 {
        // stdin (and GPM) idle for the whole wait: resolve a buffered lone
        // `ESC` as the Escape key, mirroring the no-GPM `reader.poll` path so a
        // pending Escape still registers here (no-op when nothing is pending).
        // A zero wait only asked what had arrived, so it resolves one only
        // once it is overdue.
        if !timeout.is_zero() || reader.escape_overdue() {
            reader.flush_pending_escape();
        }
        return Ok(reader.next_buffered().or_else(|| reader.take_resize()));
    }

    let stdin_revents = poll_fds[0].revents();
    let gpm_revents = poll_fds[1].revents();
    if let Some(fd) = wake_fd {
        if poll_fds[2]
            .revents()
            .is_some_and(|r| r.contains(PollFlags::POLLIN))
        {
            fresh::services::async_bridge::drain_wake_fd(fd);
        }
    }

    // Check GPM first (mouse events are typically less frequent)
    //
    // **Every report GPM has ready, queued through the reader — not the first
    // one, returned past it.** Returning it directly was the one pointer path
    // that escaped motion coalescing: the console mouse never touches stdin,
    // so `push_coalesced` never saw it, and `coalesce_mouse_moves` declines on
    // unix because the reader owns fd 0. A divider drag on a VT therefore
    // still arrived one event per cell crossed, each costing a full relayout
    // and repaint — the very backlog this crate coalesces away everywhere
    // else. `queue_external` puts them under the same rule.
    //
    // Drained in a loop because one `read_event` per wakeup would leave the
    // rest queued in GPM and hand the flood back a poll at a time. It blocks
    // when nothing is pending, so the fd is re-polled with a zero timeout
    // before each further read.
    if gpm_revents.is_some_and(|r| r.contains(PollFlags::POLLIN)) {
        loop {
            match gpm.read_event() {
                Ok(Some(gpm_event)) => {
                    if let Some(mouse_event) = gpm_to_crossterm(&gpm_event) {
                        reader.queue_external(InputEvent::Mouse(mouse_event));
                    } else {
                        tracing::debug!("GPM event could not be converted to crossterm event");
                    }
                }
                Ok(None) => break,
                Err(e) => {
                    tracing::warn!("GPM poll: read_event error: {}", e);
                    break;
                }
            }
            let mut ready_again = [PollFd::new(gpm_borrowed, PollFlags::POLLIN)];
            if poll(&mut ready_again, PollTimeout::from(0u16)).unwrap_or(0) == 0 {
                break;
            }
        }
    }

    // Then stdin, parsed by fresh's state machine. Appended after the GPM
    // reports above, so the queue keeps the precedence this function has
    // always had; the single drain below serves whichever came first.
    if stdin_revents.is_some_and(|r| r.contains(PollFlags::POLLIN)) {
        reader.drain_stdin();
    }

    Ok(reader.next_buffered().or_else(|| reader.take_resize()))
}

/// Skip stale mouse motion events, return the latest one.
/// If we read a non-motion event while draining, return it as pending.
///
/// "Motion" is both reports a terminal sends as the pointer travels: `Moved`
/// with no button down, and `Drag(button)` with one held. Only a run of the
/// *same* report collapses — see [`TtyReader::push_coalesced`], which this
/// mirrors for the platforms where crossterm still owns stdin.
fn coalesce_mouse_moves(event: InputEvent) -> AnyhowResult<(InputEvent, Option<InputEvent>)> {
    use crossterm::event::MouseEventKind;

    fn motion(ev: &InputEvent) -> Option<(MouseEventKind, crossterm::event::KeyModifiers)> {
        match ev {
            InputEvent::Mouse(m)
                if matches!(m.kind, MouseEventKind::Moved | MouseEventKind::Drag(_)) =>
            {
                Some((m.kind, m.modifiers))
            }
            _ => None,
        }
    }

    // Only coalesce motion.
    let Some(run) = motion(&event) else {
        return Ok((event, None));
    };

    // On Unix, the TtyReader owns stdin and already coalesces motion floods as
    // it queues them — including the Linux console's, which `poll_with_gpm`
    // hands it via `queue_external` rather than returning past it. Draining
    // crossterm here would race the reader on fd 0 (and re-introduce
    // crossterm's fragile mouse parsing). Nothing to do.
    #[cfg(unix)]
    if fresh::services::tty_input::raw_input_active() {
        return Ok((event, None));
    }

    let mut latest = event;
    while event_poll(Duration::ZERO)? {
        let Some(next) = safe_event_read()? else {
            continue;
        };
        if motion(&next) == Some(run) {
            latest = next; // Newer report of the same motion, skip the old one
        } else {
            return Ok((latest, Some(next))); // Hit a click/key, save it
        }
    }
    Ok((latest, None))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn idle_poll_timeout_backs_off_after_idle_threshold() {
        assert_eq!(idle_poll_timeout(Duration::ZERO), ACTIVE_POLL_INTERVAL);
        assert_eq!(
            idle_poll_timeout(IDLE_BACKOFF_AFTER - Duration::from_millis(1)),
            ACTIVE_POLL_INTERVAL
        );
        assert_eq!(idle_poll_timeout(IDLE_BACKOFF_AFTER), IDLE_POLL_INTERVAL);
        assert_eq!(
            idle_poll_timeout(IDLE_BACKOFF_AFTER + Duration::from_secs(60)),
            IDLE_POLL_INTERVAL
        );
    }

    /// A remote launch works in the folder the path names there, or the
    /// one holding the file it names, also a file not made yet; a relative
    /// path is the host's home's. Never the file itself, and never a path
    /// left relative, which would be read against the local folder.
    #[test]
    fn a_remote_launch_works_in_the_folder_of_its_path() {
        let fs: &dyn fresh::model::filesystem::FileSystem =
            &fresh::model::filesystem::StdFileSystem;
        let tmp = tempfile::tempdir().unwrap();
        // As the filesystem spells it (on Windows, without `\\?\`).
        let dir = fs
            .canonicalize(tmp.path().as_host())
            .unwrap()
            .as_path()
            .to_path_buf();
        std::fs::create_dir(dir.join("sub")).unwrap();
        std::fs::write(dir.join("a.txt"), "").unwrap();
        let at = |p: &std::path::Path| remote_working_dir(fs, p.to_str().unwrap());
        assert_eq!(at(&dir.join("sub")), dir.join("sub"));
        assert_eq!(at(&dir.join("a.txt")), dir);
        assert_eq!(at(&dir.join("new.txt")), dir, "a file not made yet");
        if let Ok(home) = fs.home_dir() {
            let home = home.as_path().to_path_buf();
            let real_home = fs
                .canonicalize(home.as_host())
                .map(|p| p.as_path().to_path_buf())
                .unwrap_or(home.clone());
            let got = remote_working_dir(fs, "fresh-surely-not-here-7f3a.txt");
            assert!(got == home || got == real_home, "{got:?}");
            assert!(got.is_absolute());
        }
    }

    #[test]
    fn process_serial_number_arg_is_recognised() {
        assert!(is_process_serial_number_arg("-psn_0_1234567".as_ref()));
        assert!(!is_process_serial_number_arg("-p".as_ref()));
        assert!(!is_process_serial_number_arg("--psn".as_ref()));
        assert!(!is_process_serial_number_arg("file-psn_.txt".as_ref()));
    }

    /// **A flag with nothing usable after it is a usage error, not a
    /// default.** The CLI is driven by agents, and `--prompt --timeout 30`
    /// used to set the prompt to the literal `--timeout` and read `30` as a
    /// stray argument: the caller asked for two things, got neither, and saw
    /// a zero exit. `--name=-x` is how a value that really starts with `-` is
    /// passed.
    #[test]
    fn a_flag_swallowing_the_next_flag_is_a_usage_error() {
        assert_eq!(
            flag_value_checked(&["--prompt", "hello"], "--prompt"),
            Ok(Some("hello"))
        );
        assert_eq!(
            flag_value_checked(&["--prompt=hello"], "--prompt"),
            Ok(Some("hello"))
        );
        assert_eq!(flag_value_checked(&["--auto"], "--prompt"), Ok(None));

        assert!(flag_value_checked(&["--prompt"], "--prompt").is_err());
        assert!(flag_value_checked(&["--prompt", "--timeout", "30"], "--prompt").is_err());
        assert!(flag_value_checked(&["--prompt", "-x"], "--prompt").is_err());

        // …and the escape hatch still works, so a prompt may begin with a dash.
        assert_eq!(
            flag_value_checked(&["--prompt=--not-a-flag"], "--prompt"),
            Ok(Some("--not-a-flag"))
        );
    }

    /// `--timeout` takes a number; anything else is a usage error, and an
    /// absent flag takes the verb's default.
    #[test]
    fn timeout_parses_or_is_a_usage_error() {
        assert_eq!(parse_timeout_flag(&["--timeout", "30"], 9), 30);
        assert_eq!(parse_timeout_flag(&["--timeout=30"], 9), 30);
        assert_eq!(parse_timeout_flag(&[], 9), 9);
    }

    /// **The sentinel a verb's script appends must not be confusable with the
    /// output it is appended to.** The tokens were bare words matched with
    /// `ends_with` and removed with `trim_end_matches`, so a workspace name or
    /// an agent error ending in one set the exit code, and a body that ended
    /// in several had them all stripped. The Record Separator cannot occur in
    /// any of those.
    #[test]
    fn a_sentinel_is_stripped_once_and_only_when_the_script_sent_it() {
        let timed_out = format!("ws-1 idle{SENTINEL_TIMED_OUT}");
        assert_eq!(
            strip_sentinel(&timed_out, SENTINEL_TIMED_OUT),
            ("ws-1 idle", true)
        );

        // Output that merely *says* the word is output, not a signal.
        let (shown, hit) = strip_sentinel("ws-1 FAILED: TIMED_OUT", SENTINEL_TIMED_OUT);
        assert_eq!((shown, hit), ("ws-1 FAILED: TIMED_OUT", false));

        // Exactly one, so a body ending in the token keeps it.
        let doubled = format!("ws-1 {SENTINEL_TIMED_OUT}{SENTINEL_TIMED_OUT}");
        let once = format!("ws-1 {SENTINEL_TIMED_OUT}");
        assert_eq!(
            strip_sentinel(&doubled, SENTINEL_TIMED_OUT),
            (once.trim_end(), true)
        );

        let (shown, hit) = strip_sentinel("{\n  \"ready\": false\n}", SENTINEL_START_FAILED);
        assert_eq!((shown, hit), ("{\n  \"ready\": false\n}", false));
    }

    /// Parse `argv` the way `real_main` does: the localized command, then
    /// `Cli`, then the internal `Args`.
    fn parse_args(argv: &[&str]) -> Result<Args, clap::Error> {
        let matches = build_localized_cli_command().try_get_matches_from(argv)?;
        Ok(Cli::from_arg_matches(&matches)?.into())
    }

    /// `--diff LEFT RIGHT` takes exactly two paths, as plain paths: a name
    /// with a colon is a file, not a `file:line` spec, and the launch is a
    /// file launch whatever the session settings say.
    #[test]
    fn diff_takes_two_plain_paths_and_is_a_file_launch() {
        let args = parse_args(&["fresh", "--diff", "a:3", "b.txt"]).expect("parses");
        assert_eq!(
            args.diff,
            Some((PathBuf::from("a:3"), PathBuf::from("b.txt")))
        );
        assert!(args.files.is_empty(), "the pair is not a list of FILES");

        let mut config = config::Config::default();
        config.editor.skip_session_restore_when_files_passed = false;
        assert!(is_file_launch(&args, &config, &[]));

        assert!(parse_args(&["fresh", "--diff", "only-one"]).is_err());
        assert!(
            parse_args(&["fresh", "--diff", "a", "b", "c"]).is_err(),
            "a third path is a FILES argument, which --diff refuses"
        );
        assert!(parse_args(&["fresh", "--diff", "a", "b", "--stdin"]).is_err());
    }

    /// The scripts the convenience verbs submit must parse, and must call
    /// only API members this build actually has.
    ///
    /// These sources never pass through `fresh --cmd script check` — they are
    /// built in Rust and sent straight down the socket — so without this a
    /// typo in one would surface as a runtime failure the first time a user
    /// ran the verb, reported as "script failed" with a QuickJS message about
    /// a line number in generated source they cannot see.
    #[test]
    fn generated_verb_scripts_parse_and_use_real_api_members() {
        let sources = [
            ("init reload", init_reload_script().to_string()),
            (
                "command run",
                // A name with a quote and a backslash: the JSON encoding is
                // the only thing stopping this from ending the JS literal
                // early and producing a syntax error at the user's expense.
                command_run_script(r#"Weird " \ Name"#).expect("command run script builds"),
            ),
            (
                "command list",
                command_list_script(Some("query")).expect("command list script builds"),
            ),
            (
                "command list (no query)",
                command_list_script(None).expect("command list script builds"),
            ),
        ];

        // Wrapped exactly as the host wraps a submitted script, so top-level
        // `await` and `return` are legal — the same reasoning as `script check`.
        #[cfg(feature = "plugins")]
        for (verb, source) in &sources {
            let wrapped = format!("(async () => {{\n{source}\n}})();");
            fresh_plugin_runtime::fresh_parser_js::transpile_typescript(&wrapped, "verb.ts")
                .unwrap_or_else(|e| panic!("`{verb}` submits a script that does not parse: {e}"));
        }

        // Every `editor.foo(` must exist in the declarations this build ships.
        let known: std::collections::HashSet<String> =
            parse_dts_entries(EMBEDDED_FRESH_DTS, "fresh.d.ts")
                .into_iter()
                .map(|e| e.name)
                .collect();
        for (verb, source) in &sources {
            let mut rest = source.as_str();
            while let Some(idx) = rest.find("editor.") {
                rest = &rest[idx + "editor.".len()..];
                let name: String = rest
                    .chars()
                    .take_while(|c| c.is_alphanumeric() || *c == '_' || *c == '$')
                    .collect();
                if name.is_empty() {
                    continue;
                }
                assert!(
                    known.contains(&name),
                    "`{verb}` calls editor.{name}(), which this build's fresh.d.ts does not declare"
                );
            }
        }
    }

    /// `help tour`'s field reference must be generated from the embedded
    /// schema: every property name and description that appears in
    /// `tour.schema.json` (manifest, step, and overlay levels) must appear
    /// in the output without being restated by hand. If someone edits the
    /// schema, the help text follows automatically — this test pins that
    /// wiring, not any particular field list.
    #[test]
    fn test_help_tour_reference_tracks_embedded_schema() {
        let text = tour_help_text().expect("help tour text builds");
        let schema: serde_json::Value = serde_json::from_str(TOUR_SCHEMA_JSON).unwrap();

        let mut objects = vec![&schema];
        if let Some(defs) = schema["definitions"].as_object() {
            objects.extend(defs.values());
        }
        let mut seen_any = false;
        for obj in objects {
            let Some(props) = obj["properties"].as_object() else {
                continue;
            };
            for (name, spec) in props {
                seen_any = true;
                assert!(
                    text.contains(name.as_str()),
                    "schema property '{name}' missing from help tour output"
                );
                if let Some(desc) = spec["description"].as_str() {
                    assert!(
                        text.contains(desc),
                        "description of '{name}' missing from help tour output"
                    );
                }
            }
        }
        assert!(seen_any, "embedded tour schema had no properties to render");
        // The machine-readable escape hatch is advertised.
        assert!(text.contains("--schema"));
    }

    /// `help tour --schema` output is the embedded schema verbatim — the
    /// same file the code-tour plugin ships.
    #[test]
    fn test_help_tour_schema_is_valid_json() {
        let schema: serde_json::Value = serde_json::from_str(TOUR_SCHEMA_JSON).unwrap();
        assert_eq!(schema["title"], "Fresh Code Tour Manifest");
        assert!(schema["definitions"]["TourStep"].is_object());
    }

    /// #3804: `fresh --help` lists every `--cmd` verb family the dispatcher
    /// accepts, `workspace` and `agent` included.
    #[test]
    fn test_help_lists_workspace_and_agent_verbs() {
        let help = build_localized_after_help();
        for verb in ["  workspace list ", "  agent <verb> ", "  script <verb> "] {
            assert!(help.contains(verb), "{verb:?} missing from --help:\n{help}");
        }
    }

    /// #3804: plugin declarations close a doc block on its last line of text
    /// (`*  … */`); the scanner must not stay inside the comment and swallow
    /// the members that follow, which hid `newWorkspace` from `script api`.
    #[test]
    fn test_parse_dts_entries_doc_closed_on_text_line() {
        let dts = "export type OrchestratorApi = {
                   	/** Launch an agent.
                   	*  More words. */
                   	runAgent(options?: RunAgentOptions): Promise<void>;
                   	/** Create a workspace
                   	*
                   	*  and launch. */
                   	newWorkspace(options?: NewWorkspaceOptions): Promise<WorkspaceIds>;
                   };
";
        let entries = parse_dts_entries(dts, "plugins.d.ts");
        let names: Vec<&str> = entries.iter().map(|e| e.name.as_str()).collect();
        assert_eq!(names, ["runAgent", "newWorkspace"]);
        assert_eq!(entries[0].doc, ["Launch an agent.", "More words."]);
        assert_eq!(entries[1].doc, ["Create a workspace", "", "and launch."]);
    }

    /// `help script`'s API-surface section is counted from the embedded
    /// declarations, so it changes when the API does instead of rotting.
    #[test]
    fn test_help_script_api_surface_is_generated() {
        let entries = parse_dts_entries(EMBEDDED_FRESH_DTS, "fresh.d.ts");
        assert!(
            entries.len() > 100,
            "embedded fresh.d.ts parsed to implausibly few entries: {}",
            entries.len()
        );
        let text = script_help_text();
        assert!(text.contains(&format!("{} documented members", entries.len())));
        // Every script verb the CLI dispatches is documented.
        for verb in ["script run", "script check", "script api", "script types"] {
            assert!(
                text.contains(verb),
                "verb '{verb}' missing from help script"
            );
        }
    }

    #[test]
    fn test_extract_session_flag_removes_pair_anywhere() {
        let (session, rest) = extract_session_flag(&["script", "run", "--session", "proj", "s.ts"]);
        assert_eq!(session.as_deref(), Some("proj"));
        assert_eq!(rest, vec!["script", "run", "s.ts"]);
    }

    #[test]
    fn test_extract_session_flag_absent() {
        let (session, rest) = extract_session_flag(&["script", "types"]);
        assert_eq!(session, None);
        assert_eq!(rest, vec!["script", "types"]);
    }

    #[test]
    fn test_extract_session_flag_dangling_value_ignored() {
        let (session, rest) = extract_session_flag(&["script", "types", "--session"]);
        assert_eq!(session, None);
        assert_eq!(rest, vec!["script", "types"]);
    }

    #[test]
    fn test_parse_file_location_simple_path() {
        let loc = parse_file_location("foo.txt");
        assert_eq!(loc.path, PathBuf::from("foo.txt"));
        assert_eq!(loc.line, None);
        assert_eq!(loc.column, None);
    }

    #[test]
    fn test_parse_multiple_files() {
        let inputs = ["file1.txt", "sub/file2.rs:10", "file3.cpp:20:5"];
        let locs: Vec<FileLocation> = inputs.iter().map(|i| parse_file_location(i)).collect();

        assert_eq!(locs.len(), 3);
        assert_eq!(locs[0].path, PathBuf::from("file1.txt"));
        assert_eq!(locs[0].line, None);
        assert_eq!(locs[0].column, None);
        assert_eq!(locs[1].path, PathBuf::from("sub/file2.rs"));
        assert_eq!(locs[1].line, Some(10));
        assert_eq!(locs[1].column, None);
        assert_eq!(locs[2].path, PathBuf::from("file3.cpp"));
        assert_eq!(locs[2].line, Some(20));
        assert_eq!(locs[2].column, Some(5));
    }

    #[test]
    fn test_parse_file_location_with_line() {
        let loc = parse_file_location("foo.txt:42");
        assert_eq!(loc.path, PathBuf::from("foo.txt"));
        assert_eq!(loc.line, Some(42));
        assert_eq!(loc.column, None);
    }

    #[test]
    fn test_parse_file_location_with_line_and_col() {
        let loc = parse_file_location("foo.txt:42:10");
        assert_eq!(loc.path, PathBuf::from("foo.txt"));
        assert_eq!(loc.line, Some(42));
        assert_eq!(loc.column, Some(10));
    }

    #[test]
    fn test_parse_file_location_absolute_path() {
        let loc = parse_file_location("/home/user/foo.txt:100:5");
        assert_eq!(loc.path, PathBuf::from("/home/user/foo.txt"));
        assert_eq!(loc.line, Some(100));
        assert_eq!(loc.column, Some(5));
    }

    #[test]
    fn test_parse_file_location_no_numbers_after_colon() {
        // If the suffix isn't a number, treat the whole thing as a path
        let loc = parse_file_location("foo:bar");
        assert_eq!(loc.path, PathBuf::from("foo:bar"));
        assert_eq!(loc.line, None);
        assert_eq!(loc.column, None);
    }

    #[test]
    fn test_parse_file_location_mixed_suffix() {
        // If only one part is a number, depends on position
        // "foo:10:bar" -> "bar" isn't a number, so no line:col parsing
        let loc = parse_file_location("foo:10:bar");
        assert_eq!(loc.path, PathBuf::from("foo:10:bar"));
        assert_eq!(loc.line, None);
        assert_eq!(loc.column, None);
    }

    #[test]
    fn test_parse_file_location_line_only_not_col() {
        // "foo:bar:10" -> "10" is col, "bar" isn't line, so no parsing
        let loc = parse_file_location("foo:bar:10");
        assert_eq!(loc.path, PathBuf::from("foo:bar:10"));
        assert_eq!(loc.line, None);
        assert_eq!(loc.column, None);
    }

    // Tests for parse_location (local vs remote detection)

    #[test]
    fn test_parse_location_local_simple() {
        let loc = parse_location("file.txt").unwrap();
        match loc {
            ParsedLocation::Local(fl) => {
                assert_eq!(fl.path, PathBuf::from("file.txt"));
                assert_eq!(fl.line, None);
            }
            ParsedLocation::Remote(_) => panic!("Expected local, got remote"),
        }
    }

    #[test]
    fn test_parse_location_local_with_line() {
        let loc = parse_location("/path/to/file.rs:42").unwrap();
        match loc {
            ParsedLocation::Local(fl) => {
                assert_eq!(fl.path, PathBuf::from("/path/to/file.rs"));
                assert_eq!(fl.line, Some(42));
            }
            ParsedLocation::Remote(_) => panic!("Expected local, got remote"),
        }
    }

    #[test]
    fn test_parse_location_remote_simple() {
        let loc = parse_location("user@host:/path/to/file.rs").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "user");
                assert_eq!(rl.host, "host");
                assert_eq!(rl.path, "/path/to/file.rs");
                assert_eq!(rl.line, None);
                assert_eq!(rl.column, None);
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_remote_with_line() {
        let loc = parse_location("alice@server.com:/home/alice/project/main.rs:42").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "alice");
                assert_eq!(rl.host, "server.com");
                assert_eq!(rl.path, "/home/alice/project/main.rs");
                assert_eq!(rl.line, Some(42));
                assert_eq!(rl.column, None);
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_remote_with_line_and_col() {
        let loc = parse_location("bob@example.org:src/lib.rs:100:25").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "bob");
                assert_eq!(rl.host, "example.org");
                assert_eq!(rl.path, "src/lib.rs");
                assert_eq!(rl.line, Some(100));
                assert_eq!(rl.column, Some(25));
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_remote_relative_path() {
        let loc = parse_location("user@host:relative/path/file.txt").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "user");
                assert_eq!(rl.host, "host");
                assert_eq!(rl.path, "relative/path/file.txt");
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_email_like_not_remote() {
        // An email-like string without a path should be treated as local
        let loc = parse_location("user@host").unwrap();
        match loc {
            ParsedLocation::Local(fl) => {
                assert_eq!(fl.path, PathBuf::from("user@host"));
            }
            ParsedLocation::Remote(_) => panic!("Expected local, got remote"),
        }
    }

    #[test]
    fn test_parse_location_at_in_path_local() {
        // A local path that happens to contain @ should still be local
        let loc = parse_location("/path/with@sign/file.txt").unwrap();
        match loc {
            ParsedLocation::Local(fl) => {
                assert_eq!(fl.path, PathBuf::from("/path/with@sign/file.txt"));
            }
            ParsedLocation::Remote(_) => panic!("Expected local, got remote"),
        }
    }

    // Tests for the URL-style `ssh://` remote form.  The `$USER`
    // fallback-dependent cases inject the default user through
    // `parse_location_with_default_user` so they don't depend on (or
    // race over) the test runner's environment.

    #[test]
    fn test_parse_location_ssh_url_user_and_path() {
        let loc = parse_location("ssh://alice@host.example/home/alice/main.rs").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "alice");
                assert_eq!(rl.host, "host.example");
                assert_eq!(rl.port, None);
                assert_eq!(rl.path, "/home/alice/main.rs");
                assert_eq!(rl.line, None);
                assert_eq!(rl.column, None);
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_ssh_url_with_port() {
        let loc = parse_location("ssh://bob@server:2222/etc/hosts").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "bob");
                assert_eq!(rl.host, "server");
                assert_eq!(rl.port, Some(2222));
                assert_eq!(rl.path, "/etc/hosts");
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_ssh_url_with_port_and_line_col() {
        let loc = parse_location("ssh://bob@server:2222/src/lib.rs:42:7").unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "bob");
                assert_eq!(rl.host, "server");
                assert_eq!(rl.port, Some(2222));
                assert_eq!(rl.path, "/src/lib.rs");
                assert_eq!(rl.line, Some(42));
                assert_eq!(rl.column, Some(7));
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_ssh_url_default_user_fallback() {
        // No `user@` in the URL → the injected default (normally
        // `$USER` / `$USERNAME`) fills in.
        let loc =
            parse_location_with_default_user("ssh://host.example/tmp/file.txt", Some("envuser"))
                .unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "envuser");
                assert_eq!(rl.host, "host.example");
                assert_eq!(rl.port, None);
                assert_eq!(rl.path, "/tmp/file.txt");
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_ssh_url_no_user_no_env_is_error() {
        // #2221: a userless `ssh://` URL with no `$USER`/`$USERNAME`
        // fallback must fail loudly — never silently degrade to a
        // local file named `ssh://...` (typing into that buffer and
        // saving would write to a bogus local path).
        let err = parse_location_with_default_user("ssh://localhost/etc/hosts", None)
            .expect_err("userless ssh:// URL without $USER must be an error, not a local path");
        let msg = format!("{}", err);
        assert!(
            msg.contains("ssh://"),
            "error should name the scheme: {msg}"
        );
        assert!(
            msg.contains("$USER"),
            "error should explain the cause: {msg}"
        );
    }

    #[test]
    fn test_parse_location_ssh_url_missing_path_is_error() {
        // `ssh://host` with no `/path` is malformed — hard error, not
        // a local-path fallback.
        let err = parse_location_with_default_user("ssh://host.example", Some("alice"))
            .expect_err("ssh:// URL without a path must be an error");
        assert!(format!("{}", err).contains("path"));
    }

    #[test]
    fn test_parse_location_ssh_url_bad_port_is_error() {
        // Non-numeric port → hard error, not a local-path fallback.
        let err =
            parse_location_with_default_user("ssh://alice@host:not-a-port/file", Some("alice"))
                .expect_err("ssh:// URL with a bad port must be an error");
        assert!(format!("{}", err).contains("port"));
    }

    #[test]
    fn test_parse_location_ssh_url_empty_user_is_error() {
        // `@` with an empty user is malformed — hard error.
        assert!(parse_location_with_default_user("ssh://@host/path", Some("alice")).is_err());
    }

    #[test]
    fn test_parse_location_ssh_url_userless_with_default_and_port() {
        // Userless URL + default user still parses ports and line/col.
        let loc =
            parse_location_with_default_user("ssh://host:2200/var/log/syslog:12:3", Some("bob"))
                .unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "bob");
                assert_eq!(rl.host, "host");
                assert_eq!(rl.port, Some(2200));
                assert_eq!(rl.path, "/var/log/syslog");
                assert_eq!(rl.line, Some(12));
                assert_eq!(rl.column, Some(3));
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_scp_style_unaffected_by_missing_user_env() {
        // scp-style carries its user explicitly; the `$USER` fallback
        // plays no part.
        let loc = parse_location_with_default_user("root@localhost:/etc/hosts", None).unwrap();
        match loc {
            ParsedLocation::Remote(rl) => {
                assert_eq!(rl.user, "root");
                assert_eq!(rl.host, "localhost");
                assert_eq!(rl.path, "/etc/hosts");
            }
            ParsedLocation::Local(_) => panic!("Expected remote, got local"),
        }
    }

    #[test]
    fn test_parse_location_weird_local_names_still_local() {
        // Only the exact `ssh://` scheme is claimed; other odd names
        // stay local files, even with no `$USER` fallback available.
        for input in [
            "ssh:file.txt",
            "ssh:/host/path",
            "sshfile",
            "./ssh://host/path",
        ] {
            match parse_location_with_default_user(input, None).unwrap() {
                ParsedLocation::Local(fl) => {
                    assert_eq!(fl.path, PathBuf::from(input), "input: {input}");
                }
                ParsedLocation::Remote(_) => panic!("Expected local for {input:?}"),
            }
        }
    }

    // Tests for vim-style `+N` CLI line arguments (#1926).  Without
    // the fold, `+50` used to open as a literal empty buffer named
    // `+50` (and, trailing, steal focus from the real file).

    fn plus_args(args: &[&str]) -> AnyhowResult<Vec<String>> {
        apply_plus_line_args(args.iter().map(|s| s.to_string()).collect())
    }

    #[test]
    fn test_plus_line_arg_before_file() {
        assert_eq!(
            plus_args(&["+50", "file.txt"]).unwrap(),
            vec!["file.txt:50"]
        );
    }

    #[test]
    fn test_plus_line_arg_after_file() {
        // Trailing position used to be the worst case: the stray `+50`
        // buffer stole focus from file.txt.
        assert_eq!(
            plus_args(&["file.txt", "+50"]).unwrap(),
            vec!["file.txt:50"]
        );
    }

    #[test]
    fn test_plus_line_arg_applies_to_first_file() {
        // Vim-like: the line goes to the first file argument.
        assert_eq!(
            plus_args(&["a.txt", "+7", "b.txt"]).unwrap(),
            vec!["a.txt:7", "b.txt"]
        );
    }

    #[test]
    fn test_plus_line_arg_zero_and_huge() {
        // `+0` is passed through; the jump clamps to line 1 downstream,
        // same as `file:0`.
        assert_eq!(plus_args(&["+0", "f"]).unwrap(), vec!["f:0"]);
        // A line number beyond usize::MAX saturates instead of turning
        // back into a filename; the jump clamps to the buffer end.
        assert_eq!(
            plus_args(&["+99999999999999999999999999", "f"]).unwrap(),
            vec![format!("f:{}", usize::MAX)]
        );
    }

    #[test]
    fn test_plus_line_arg_explicit_location_wins() {
        // An explicit file:line on the target beats the `+N`.
        assert_eq!(
            plus_args(&["+50", "file.txt:10"]).unwrap(),
            vec!["file.txt:10"]
        );
    }

    #[test]
    fn test_plus_line_arg_remote_specs() {
        // Remote specs take the same `:line` suffix.
        assert_eq!(
            plus_args(&["+9", "user@host:/etc/hosts"]).unwrap(),
            vec!["user@host:/etc/hosts:9"]
        );
        assert_eq!(
            plus_args(&["+9", "ssh://alice@host/etc/hosts"]).unwrap(),
            vec!["ssh://alice@host/etc/hosts:9"]
        );
    }

    #[test]
    fn test_plus_line_arg_skips_stdin_marker() {
        assert_eq!(
            plus_args(&["-", "+3", "file.txt"]).unwrap(),
            vec!["-", "file.txt:3"]
        );
    }

    #[test]
    fn test_plus_line_arg_non_matching_args_untouched() {
        // Bare `+`, `./+50`, and `+abc` are ordinary filenames, not
        // line arguments.
        for name in ["+", "./+50", "+abc", "+5x"] {
            assert_eq!(plus_args(&[name, "f"]).unwrap(), vec![name, "f"]);
        }
        // And with no `+N` at all the list is passed through as-is.
        assert_eq!(plus_args(&["a", "b"]).unwrap(), vec!["a", "b"]);
    }

    #[test]
    fn test_plus_line_arg_without_file_is_error() {
        assert!(plus_args(&["+50"]).is_err());
        assert!(plus_args(&["-", "+50"]).is_err());
    }

    #[test]
    fn test_plus_line_arg_multiple_is_error() {
        assert!(plus_args(&["+1", "+2", "file.txt"]).is_err());
    }

    // Tests for the client→daemon plumbing: a remote spec on the
    // command line becomes a `--ssh-url` forwarded to
    // `spawn_server_detached`, and the server side parses it back
    // into the same shape the standalone path uses.

    #[test]
    fn test_remote_location_to_ssh_url_with_port() {
        let remote = RemoteLocation {
            user: "alice".into(),
            host: "host.example".into(),
            port: Some(2222),
            path: "/etc/hosts".into(),
            line: Some(10),
            column: None,
        };
        // Line/column are per-file, not authority — they must not
        // appear in the URL we hand to the daemon.
        assert_eq!(
            remote_location_to_ssh_url(&remote),
            "ssh://alice@host.example:2222/etc/hosts"
        );
    }

    #[test]
    fn test_remote_location_to_ssh_url_no_port() {
        let remote = RemoteLocation {
            user: "bob".into(),
            host: "server".into(),
            port: None,
            path: "/home/bob".into(),
            line: None,
            column: None,
        };
        assert_eq!(
            remote_location_to_ssh_url(&remote),
            "ssh://bob@server/home/bob"
        );
    }

    #[test]
    fn test_extract_ssh_url_none_for_local_only() {
        let files = vec!["foo.txt".to_string(), "bar:42".to_string()];
        assert_eq!(extract_ssh_url_from_files(&files).unwrap(), None);
    }

    #[test]
    fn test_extract_ssh_url_from_ssh_urls() {
        let files = vec![
            "ssh://alice@host/a".to_string(),
            "ssh://alice@host/b:10".to_string(),
        ];
        assert_eq!(
            extract_ssh_url_from_files(&files).unwrap(),
            Some("ssh://alice@host/a".to_string())
        );
    }

    #[test]
    fn test_extract_ssh_url_from_scp_style() {
        let files = vec!["alice@host:/etc/hosts".to_string()];
        assert_eq!(
            extract_ssh_url_from_files(&files).unwrap(),
            Some("ssh://alice@host/etc/hosts".to_string())
        );
    }

    #[test]
    fn test_extract_ssh_url_rejects_mismatched_hosts() {
        let files = vec![
            "ssh://alice@host1/a".to_string(),
            "ssh://alice@host2/b".to_string(),
        ];
        assert!(extract_ssh_url_from_files(&files).is_err());
    }

    #[test]
    fn test_extract_ssh_url_rejects_mixed_local_and_remote() {
        let files = vec!["ssh://alice@host/a".to_string(), "local.txt".to_string()];
        assert!(extract_ssh_url_from_files(&files).is_err());
    }

    #[test]
    fn test_parse_ssh_url_arg_accepts_valid_url() {
        let rl = parse_ssh_url_arg("ssh://alice@host:2222/path").unwrap();
        assert_eq!(rl.user, "alice");
        assert_eq!(rl.host, "host");
        assert_eq!(rl.port, Some(2222));
        assert_eq!(rl.path, "/path");
    }

    #[test]
    fn test_parse_ssh_url_arg_rejects_scp_style() {
        // The `--ssh-url` flag is URL-form only; scp-style is an
        // error (we'd never send it over this flag).
        assert!(parse_ssh_url_arg("alice@host:/path").is_err());
    }

    #[test]
    fn test_parse_ssh_url_arg_rejects_malformed() {
        assert!(parse_ssh_url_arg("ssh://host").is_err()); // no path
        assert!(parse_ssh_url_arg("ssh://alice@host:bad/path").is_err()); // bad port
    }

    // Tests for range selection and message parsing

    #[test]
    fn test_parse_file_location_line_range() {
        let loc = parse_file_location("file.txt:13-16");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(13));
        assert_eq!(loc.column, None);
        assert_eq!(loc.end_line, Some(16));
        assert_eq!(loc.end_column, None);
        assert_eq!(loc.message, None);
    }

    #[test]
    fn test_parse_file_location_full_range() {
        let loc = parse_file_location("file.txt:13:17-21:1");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(13));
        assert_eq!(loc.column, Some(17));
        assert_eq!(loc.end_line, Some(21));
        assert_eq!(loc.end_column, Some(1));
        assert_eq!(loc.message, None);
    }

    #[test]
    fn test_parse_file_location_line_range_with_message() {
        let loc = parse_file_location("file.txt:13-16@\"hello world\"");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(13));
        assert_eq!(loc.end_line, Some(16));
        assert_eq!(loc.message, Some("hello world".to_string()));
    }

    #[test]
    fn test_parse_file_location_point_with_message() {
        let loc = parse_file_location("file.txt:13:5@\"msg\"");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(13));
        assert_eq!(loc.column, Some(5));
        assert_eq!(loc.end_line, None);
        assert_eq!(loc.end_column, None);
        assert_eq!(loc.message, Some("msg".to_string()));
    }

    #[test]
    fn test_parse_file_location_full_range_with_message() {
        let loc = parse_file_location("file.txt:13:17-21:1@\"explanation\"");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(13));
        assert_eq!(loc.column, Some(17));
        assert_eq!(loc.end_line, Some(21));
        assert_eq!(loc.end_column, Some(1));
        assert_eq!(loc.message, Some("explanation".to_string()));
    }

    #[test]
    fn test_parse_file_location_message_with_escaped_quotes() {
        let loc = parse_file_location(r#"file.txt:5@"say \"hello\"""#);
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(5));
        assert_eq!(loc.message, Some("say \"hello\"".to_string()));
    }

    #[test]
    fn test_parse_file_location_empty_message() {
        let loc = parse_file_location("file.txt:5@\"\"");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(5));
        assert_eq!(loc.message, Some("".to_string()));
    }

    #[test]
    fn test_parse_file_location_line_only_with_message() {
        let loc = parse_file_location("file.txt:10@\"check this\"");
        assert_eq!(loc.path, PathBuf::from("file.txt"));
        assert_eq!(loc.line, Some(10));
        assert_eq!(loc.column, None);
        assert_eq!(loc.end_line, None);
        assert_eq!(loc.message, Some("check this".to_string()));
    }

    #[test]
    fn test_parse_file_location_absolute_path_with_range() {
        let loc = parse_file_location("/home/user/file.txt:5-10");
        assert_eq!(loc.path, PathBuf::from("/home/user/file.txt"));
        assert_eq!(loc.line, Some(5));
        assert_eq!(loc.end_line, Some(10));
    }

    #[test]
    fn test_parse_file_location_no_range_fields_for_simple() {
        let loc = parse_file_location("foo.txt:42:10");
        assert_eq!(loc.end_line, None);
        assert_eq!(loc.end_column, None);
        assert_eq!(loc.message, None);
    }

    #[test]
    fn test_extract_message_suffix() {
        let (rest, msg) = extract_message_suffix("file.txt:10@\"hello\"");
        assert_eq!(rest, "file.txt:10");
        assert_eq!(msg, Some("hello".to_string()));
    }

    #[test]
    fn test_extract_message_suffix_no_message() {
        let (rest, msg) = extract_message_suffix("file.txt:10");
        assert_eq!(rest, "file.txt:10");
        assert_eq!(msg, None);
    }
}

// Property tests use Unix-style path generation strategy, skip on Windows
// where path parsing differs (drive letters like C: conflict with :line:col parsing)
#[cfg(all(test, not(windows)))]
mod proptests {
    use super::*;
    use proptest::prelude::*;

    /// Generate a valid Unix-style file path (no colons in path components)
    fn unix_path_strategy() -> impl Strategy<Value = String> {
        prop::collection::vec("[a-zA-Z0-9._-]+", 1..5).prop_map(|components| components.join("/"))
    }

    proptest! {
        /// Property: If we construct "path:line:col", we should get back the path, line, and col
        #[test]
        fn roundtrip_line_col(
            path in unix_path_strategy(),
            line in 1usize..10000,
            col in 1usize..1000
        ) {
            let input = format!("{}:{}:{}", path, line, col);
            let loc = parse_file_location(&input);

            prop_assert_eq!(loc.path, PathBuf::from(&path));
            prop_assert_eq!(loc.line, Some(line));
            prop_assert_eq!(loc.column, Some(col));
        }

        /// Property: If we construct "path:line", we should get back the path and line
        #[test]
        fn roundtrip_line_only(
            path in unix_path_strategy(),
            line in 1usize..10000
        ) {
            let input = format!("{}:{}", path, line);
            let loc = parse_file_location(&input);

            prop_assert_eq!(loc.path, PathBuf::from(&path));
            prop_assert_eq!(loc.line, Some(line));
            prop_assert_eq!(loc.column, None);
        }

        /// Property: A path without any colon-number suffix returns the full path
        #[test]
        fn path_without_numbers_unchanged(
            path in unix_path_strategy()
        ) {
            let loc = parse_file_location(&path);

            prop_assert_eq!(loc.path, PathBuf::from(&path));
            prop_assert_eq!(loc.line, None);
            prop_assert_eq!(loc.column, None);
        }

        /// Property: line and column should always be non-zero when present
        /// (we parse as usize so 0 is valid, but the function doesn't filter)
        #[test]
        fn parsed_values_match_input(
            path in unix_path_strategy(),
            line in 0usize..10000,
            col in 0usize..1000
        ) {
            let input = format!("{}:{}:{}", path, line, col);
            let loc = parse_file_location(&input);

            prop_assert_eq!(loc.line, Some(line));
            prop_assert_eq!(loc.column, Some(col));
        }
    }
}
