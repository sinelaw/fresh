//! GUI backend integration for Fresh.
//!
//! This module provides a thin adapter between the [`fresh_gui`] crate
//! (windowed ratatui via winit + wgpu) and the editor core.  All windowing,
//! GPU, and input-translation logic lives in `fresh-gui`; this module only
//! implements the [`fresh_gui::GuiApplication`] trait for [`Editor`].

use std::path::PathBuf;
use std::sync::Arc;

use anyhow::{Context, Result as AnyhowResult};
use crossterm::event::{
    KeyEvent as CtKeyEvent, KeyEventKind, KeyEventState, MouseEvent as CtMouseEvent,
};
use fresh_input_parser::Event;

use crate::app::Editor;
use crate::config;
use crate::config_io::DirectoryContext;
use crate::model::filesystem::{FileSystem, StdFileSystem};

// Re-export helpers from fresh-gui so existing code (e.g. e2e tests) can
// continue to access them via `fresh::gui::*`.
pub use fresh_gui::{
    cell_dimensions_to_grid, pixel_to_cell, translate_key_event, translate_modifiers,
    translate_mouse_button, translate_named_key, GuiApplication, GuiConfig,
};

// ---------------------------------------------------------------------------
// Public entry point
// ---------------------------------------------------------------------------

/// Launch the editor in GUI mode. Called from `main()` when `--gui` is passed.
pub fn run_gui(
    files: &[String],
    no_plugins: bool,
    no_init: bool,
    config_path: Option<&PathBuf>,
    locale: Option<&str>,
    no_session: bool,
    log_file: Option<&PathBuf>,
) -> AnyhowResult<()> {
    if let Some(loc) = locale {
        crate::i18n::set_locale(loc);
    }

    // The GUI backend (`ratatui-wgpu`) runs the bidi algorithm over each
    // screen row itself, so the editor writes cells in logical order here:
    // reordering them as well would reverse right-to-left text twice. Rows
    // are one paragraph to the backend (gutter and panes included) until
    // fresh-gui draws cells as written.
    fresh_core::bidi::set_backend_reorders();
    fresh_ui::render::bidi::set_enabled(false);

    // Set up tracing subscriber (same as terminal path)
    let log_path = log_file
        .cloned()
        .unwrap_or_else(crate::services::log_dirs::main_log_path);
    let _tracing_handles = crate::services::tracing_setup::init_global(&log_path);
    tracing::info!("GUI mode starting");

    let working_dir = std::env::current_dir().unwrap_or_default();

    // With `--config`, saves must go back to that file (#3851).
    #[allow(unused_mut)]
    let (mut loaded_config, dir_context) = config::Config::load_for_startup(
        DirectoryContext::from_system()?,
        config_path.map(PathBuf::as_path),
        &working_dir,
    )
    .with_context(|| match config_path {
        Some(path) => format!("Failed to load config from {}", path.display()),
        None => "Failed to load config".to_string(),
    })?;

    // On macOS GUI, auto-select the macos-gui keybinding map (the macos map
    // plus GUI-only bindings) unless the user has explicitly set a different keymap.
    #[cfg(target_os = "macos")]
    {
        let default_macos_map = config::KeybindingMapName("macos".to_string());
        let default_map = config::KeybindingMapName("default".to_string());
        if loaded_config.active_keybinding_map == default_macos_map
            || loaded_config.active_keybinding_map == default_map
        {
            loaded_config.active_keybinding_map =
                config::KeybindingMapName("macos-gui".to_string());
        }
    }

    let file_locations: Vec<(PathBuf, Option<usize>, Option<usize>)> =
        files.iter().map(|f| parse_file_location(f)).collect();

    let show_file_explorer = file_locations.is_empty();
    let explorer = if show_file_explorer {
        crate::app::workspace::ExplorerOnEntry::Enter
    } else {
        crate::app::workspace::ExplorerOnEntry::Keep
    };
    let no_session_flag = no_session;

    // Configure wgpu reset colors and ANSI color table based on theme.
    // Load the theme to check its editor_bg luminance rather than relying
    // on the theme name — this works for custom themes too.
    let is_light =
        crate::view::theme::Theme::load_builtin(&loaded_config.theme).is_some_and(|t| t.is_light());
    let gui_config = {
        let mut cfg = GuiConfig::default();
        if is_light {
            cfg.reset_bg = ratatui::style::Color::White;
            cfg.reset_fg = ratatui::style::Color::Black;
            cfg.color_table = Some(fresh_gui::light_color_table());
        } else {
            cfg.reset_bg = ratatui::style::Color::Black;
            cfg.reset_fg = ratatui::style::Color::White;
            cfg.color_table = Some(fresh_gui::dark_color_table());
        }
        cfg
    };

    // Bind this process's in-process control socket so a `fresh` run inside an
    // embedded terminal forwards opens *and* drives the command channel
    // (`ListCommands` / `RunCommand`) back to this editor — same as the TUI
    // path (main.rs). GUI mode used to bind it
    // only lazily, when an agent terminal minted a `FRESH_CMD_TOKEN`; a plain
    // terminal therefore never advertised `FRESH_SESSION` at all. Best-effort:
    // on failure the editor still runs and nested launches open inline.
    if let Err(e) = crate::session_daemon::local_control::start() {
        tracing::warn!("Local control socket unavailable: {}", e);
    }

    // Move all captured state into the closure that creates the editor app.
    fresh_gui::run(gui_config, move |cols, rows| {
        // For GUI, we always have true color.
        let color_capability = crate::view::color_support::ColorCapability::TrueColor;
        let filesystem: Arc<dyn FileSystem + Send + Sync> = Arc::new(StdFileSystem);
        // The program's workspace server: the editor is its client, and the
        // window shuts it down when it closes.
        let workspace_server =
            crate::workspace_server::editor_client::start_server(&dir_context.data_dir);

        let mut editor = Editor::with_working_dir(
            loaded_config,
            cols,
            rows,
            Some(working_dir),
            workspace_server.clone(),
            dir_context,
            !no_plugins,
            color_capability,
            filesystem,
        )
        .context("Failed to create editor instance")?;

        // Auto-load ~/.config/fresh/init.ts via the plugin pipeline.
        editor.load_init_script(!no_init);
        editor.fire_plugins_loaded_hook();

        // The GUI's renderer does not render a hardware cursor.
        editor.set_software_cursor_only(true);

        let workspace_enabled = !no_session_flag && file_locations.is_empty();
        // Writes hang off `--no-session` alone, as in the TUI path: a GUI run
        // that merely opened files is still an ordinary session whose
        // checkpoints must work. `workspace_enabled` only gates restore (#2735).
        editor.set_workspace_persistence(!no_session_flag);

        if !file_locations.is_empty() {
            for (path, line, col) in &file_locations {
                editor.queue_file_open(path.clone(), *line, *col, None, None, None, None);
            }
        }

        if workspace_enabled {
            // Shared restore flow (same as the TUI launch and the dock's
            // `materialize_window`): a restored workspace keeps its
            // persisted explorer visibility, and only a brand-new
            // directory defaults to the tree — so a closed explorer is
            // not re-opened on every relaunch.
            match editor.restore_active_window_on_launch(explorer) {
                Ok(true) => tracing::info!("Workspace restored"),
                Ok(false) => tracing::debug!("No previous workspace"),
                Err(e) => tracing::warn!("Failed to restore workspace: {}", e),
            }
        } else if show_file_explorer {
            // No session restore (e.g. --no-session) but a bare directory:
            // still default to showing the tree.
            editor.apply_active_window_explorer_default(explorer, false);
        }

        if let Err(e) = editor.start_recovery_session() {
            tracing::warn!("Failed to start recovery session: {}", e);
        }

        // As the TUI launch does (main.rs): open the files from the command
        // line, then tell plugins the editor is ready, so a `ready` handler
        // (the dashboard, a `--diff` launch, a restored code tour) sees
        // those buffers open.
        editor.process_pending_file_opens();
        editor.fire_ready_hook();

        let last_theme = editor.theme().name.clone();
        Ok(EditorApp {
            editor,
            workspace_server,
            workspace_enabled,
            last_theme,
            last_render_started: std::time::Instant::now(),
        })
    })
}

// ---------------------------------------------------------------------------
// GuiApplication implementation for Editor
// ---------------------------------------------------------------------------

struct EditorApp {
    editor: Editor,
    /// The program's workspace server, shut down once the editor has saved.
    workspace_server: Arc<crate::workspace_server::host::orchestrator::Orchestrator>,
    workspace_enabled: bool,
    /// Last theme name seen — used to detect theme switches and push
    /// an updated ANSI color table to the wgpu backend.
    last_theme: String,
    /// When the last frame began: a redraw deadline at or before it has
    /// had its frame (see `tick`).
    last_render_started: std::time::Instant,
}

impl GuiApplication for EditorApp {
    fn on_key(&mut self, key_event: CtKeyEvent) -> AnyhowResult<()> {
        tracing::trace!(
            "GUI key event: code={:?}, modifiers={:?}",
            key_event.code,
            key_event.modifiers
        );

        // The interactive wave animation runs until the reader does something:
        // the first key press dismisses it and is CONSUMED (it only stops the
        // show, it doesn't also act on the editor). Parity with the TUI loops
        // in `main.rs` and the daemon server, and with the web bridge — this
        // window used to be the one frontend where the wave could not be
        // stopped at all, so it ran to its 600-second safety cap.
        if self
            .editor
            .maybe_dismiss_wave_animation(&Event::key(key_event))
        {
            return Ok(());
        }

        // Event debug dialog intercepts ALL key events before normal processing.
        if self.editor.active_window().is_event_debug_active() {
            let raw_event = crossterm::event::KeyEvent {
                code: key_event.code,
                modifiers: key_event.modifiers,
                kind: KeyEventKind::Press,
                state: KeyEventState::NONE,
            };
            self.editor
                .active_window_mut()
                .handle_event_debug_input(&raw_event);
            return Ok(());
        }

        self.editor
            .handle_key(key_event.code, key_event.modifiers)?;
        Ok(())
    }

    fn on_mouse(&mut self, mouse: CtMouseEvent) -> AnyhowResult<bool> {
        // Same rule as the key path above: any mouse activity — a move, a
        // click, a wheel notch — ends the wave and is consumed. The window
        // reports pointer motion the moment the pointer is over it, so this
        // is the dismissal a reader coming back to the screensaver reaches
        // for first.
        if self
            .editor
            .maybe_dismiss_wave_animation(&Event::Mouse(mouse))
        {
            return Ok(true);
        }
        self.editor.handle_mouse(mouse)
    }

    fn render(&mut self, frame: &mut ratatui::Frame) {
        self.last_render_started = std::time::Instant::now();
        self.editor.render(frame);
    }

    fn tick(&mut self) -> AnyhowResult<bool> {
        // Drain nested-forward requests (file/dir opens from a `fresh` run in an
        // embedded terminal, and the `fresh --cmd` command channel) before the
        // tick, exactly like the TUI loop (main.rs), so queued work is
        // applied on this same pass. Without
        // this, a request reaches the editor thread's queue and is never drained:
        // the handler thread parks on its reply forever and `fresh --cmd cmd
        // list` hangs in the agent's terminal. Cheap no-op until `start()` has
        // bound the socket; never blocks.
        let control_changed = crate::session_daemon::local_control::pump(&mut self.editor);
        let ticked = crate::app::editor_tick(&mut self.editor, || Ok(()))?;
        Ok(control_changed || ticked || self.editor.owes_frame(self.last_render_started))
    }

    fn should_quit(&self) -> bool {
        self.editor.should_quit()
    }

    fn resize(&mut self, cols: u16, rows: u16) {
        self.editor.resize(cols, rows);
    }

    fn on_close(&mut self) {
        // The same quit-time persistence as the terminal and daemon exits.
        // Each failure is logged inside; none blocks closing.
        if let Err(e) = self.editor.persist_on_exit(self.workspace_enabled) {
            tracing::debug!("Close-time persistence incomplete: {e}");
        }
        self.workspace_server.shutdown();
    }

    fn menu_definitions(&self) -> Vec<fresh_core::menu::Menu> {
        self.editor.expanded_menu_definitions()
    }

    fn menu_context(&self) -> fresh_core::menu::MenuContext {
        self.editor.menu_context()
    }

    fn on_menu_action(
        &mut self,
        action: &str,
        args: &std::collections::HashMap<String, serde_json::Value>,
    ) {
        use crate::input::keybindings::Action;
        if let Some(editor_action) = Action::from_str(action, args) {
            if let Err(e) = self.editor.handle_action(editor_action) {
                tracing::error!("Menu action '{}' error: {}", action, e);
            }
        } else {
            tracing::warn!("Unknown menu action: {}", action);
        }
    }

    fn set_title_bar_insets(&mut self, insets: Option<fresh_gui::TitleBarInsets>) {
        self.editor.set_title_bar_want(insets.map(|i| {
            crate::view::shell::title_bar::TitleBarInsets {
                left: i.left,
                right: i.right,
            }
        }));
    }

    fn title_bar_kept(&self) -> Option<fresh_gui::TitleBarKept> {
        self.editor
            .title_bar_kept()
            .map(|k| fresh_gui::TitleBarKept {
                insets: fresh_gui::TitleBarInsets {
                    left: k.insets.left,
                    right: k.insets.right,
                },
                no_drag: k.no_drag.clone(),
            })
    }

    fn prefers_dark_chrome(&self) -> Option<bool> {
        Some(!self.editor.theme().is_light())
    }

    fn set_cell_pixel_size(&mut self, width: u16, height: u16) {
        self.editor.configure_frontend_graphics(width, height);
    }

    /// The images the last frame shows (terminal programs' and buffer
    /// pictures), in the order to draw them: each a piece of an image, where
    /// it goes in grid cells and what of the image it shows. The image is
    /// the whole decoded image (decoded once and kept), for the image pass
    /// to upload once and crop as it likes.
    fn frame_images(&mut self) -> Vec<fresh_gui::GuiImage> {
        let host = &self.editor.graphics_host;
        if host.backend() != crate::services::terminal::GraphicsBackend::Frontend {
            return Vec::new();
        }
        let cell = host.layout_cell_size();
        self.editor
            .terminal_images
            .frontend_pieces()
            .iter()
            .filter_map(|(draw, backgrounds)| {
                let quad = draw.screen_quad(cell)?;
                let pixels = draw.image.decoded()?;
                let (kx, ky) = draw.scale(cell);
                Some(fresh_gui::GuiImage {
                    key: draw.image.key(),
                    width: pixels.width,
                    height: pixels.height,
                    pixels,
                    region: draw.src,
                    dest: quad.dest.map(|v| v as f32),
                    src: quad.src.map(|v| v as f32),
                    minified: kx < 1.0 || ky < 1.0,
                    under_text: backgrounds
                        .as_ref()
                        .map(|backgrounds| fresh_gui::UnderText {
                            col: draw.at.0.max(0) as u16,
                            row: draw.at.1.max(0) as u16,
                            cols: draw.part[2],
                            backgrounds: backgrounds.clone(),
                        }),
                })
            })
            .collect()
    }

    fn background_color(&self) -> Option<ratatui::style::Color> {
        Some(self.editor.theme().editor_bg)
    }

    fn take_color_update(&mut self) -> Option<fresh_gui::ColorTable> {
        let current = &self.editor.theme().name;
        if *current == self.last_theme {
            return None;
        }
        self.last_theme = current.clone();
        if self.editor.theme().is_light() {
            Some(fresh_gui::light_color_table())
        } else {
            Some(fresh_gui::dark_color_table())
        }
    }
}

// ---------------------------------------------------------------------------
// File-location parsing (editor-specific utility)
// ---------------------------------------------------------------------------

/// Parse a CLI file argument in `file:line:col` format.
pub fn parse_file_location(f: &str) -> (PathBuf, Option<usize>, Option<usize>) {
    let parts: Vec<&str> = f.rsplitn(3, ':').collect();
    match parts.as_slice() {
        [col, line, path] => {
            let l = line.parse().ok();
            let c = col.parse().ok();
            if l.is_some() {
                (PathBuf::from(path), l, c)
            } else {
                (PathBuf::from(f), None, None)
            }
        }
        [line, path] => {
            let l = line.parse().ok();
            if l.is_some() {
                (PathBuf::from(path), l, None)
            } else {
                (PathBuf::from(f), None, None)
            }
        }
        _ => (PathBuf::from(f), None, None),
    }
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_parse_file_location_plain() {
        let (path, line, col) = parse_file_location("src/main.rs");
        assert_eq!(path, PathBuf::from("src/main.rs"));
        assert_eq!(line, None);
        assert_eq!(col, None);
    }

    #[test]
    fn test_parse_file_location_line_col() {
        let (path, line, col) = parse_file_location("src/main.rs:42:10");
        assert_eq!(path, PathBuf::from("src/main.rs"));
        assert_eq!(line, Some(42));
        assert_eq!(col, Some(10));
    }

    #[test]
    fn test_parse_file_location_line_only() {
        let (path, line, col) = parse_file_location("src/main.rs:42");
        assert_eq!(path, PathBuf::from("src/main.rs"));
        assert_eq!(line, Some(42));
        assert_eq!(col, None);
    }

    #[test]
    fn test_parse_file_location_non_numeric() {
        let (path, line, col) = parse_file_location("foo:bar");
        assert_eq!(path, PathBuf::from("foo:bar"));
        assert_eq!(line, None);
        assert_eq!(col, None);
    }
}
