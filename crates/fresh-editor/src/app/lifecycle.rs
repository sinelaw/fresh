//! Editor-lifecycle methods: quit, restart, daemon/detach control,
//! focus/resize hooks, theme/settings queries, escape-sequence + clipboard
//! piping, and the should_quit confirmation flow that walks modified buffers.

use super::panel_host::PanelHost as _;
use super::*;
use crate::view::confirm::{Choice, Confirm, Tone};
use fresh_core::WindowId;
use fresh_i18n::tn;

impl Editor {
    /// Check if the editor should quit
    pub fn should_quit(&self) -> bool {
        self.should_quit
    }

    /// Check if the client should detach (keep the daemon running)
    pub fn should_detach(&self) -> bool {
        self.should_detach
    }

    /// Clear the detach flag (after processing)
    pub fn clear_detach(&mut self) {
        self.should_detach = false;
    }

    /// Set session mode (use hardware cursor only, no REVERSED style for software cursor)
    pub fn set_session_mode(&mut self, session_mode: bool) {
        self.session_mode = session_mode;
        self.clipboard.set_session_mode(session_mode);
        // Also set custom context for command palette filtering
        if session_mode {
            self.active_window_mut()
                .active_custom_contexts
                .insert(crate::types::context_keys::SESSION_MODE.to_string());
        } else {
            self.active_window_mut()
                .active_custom_contexts
                .remove(crate::types::context_keys::SESSION_MODE);
        }
    }

    /// Mark that the backend does not render a hardware cursor.
    /// When set, the renderer always draws a software cursor indicator.
    pub fn set_software_cursor_only(&mut self, enabled: bool) {
        self.software_cursor_only = enabled;
    }

    /// Say whether the editor draws into the terminal it runs in (see
    /// `outer_terminal`).
    pub fn set_outer_terminal(&mut self, on: bool) {
        self.outer_terminal = on;
    }

    /// Who puts right-to-left text in display order from now on
    /// (`editor.bidi_reordering`): Fresh's own reordering follows, and so
    /// does the terminal the editor runs in. Session clients' terminals are
    /// switched by the server with their next frame.
    pub fn set_bidi_reordering(&mut self, reordering: crate::config::BidiReordering) {
        use crate::services::terminal_modes;
        terminal_modes::set_bidi_reordering(reordering);
        if !self.session_mode && self.outer_terminal {
            terminal_modes::sync_bidi();
        }
        self.request_full_redraw();
    }

    /// The terminal the editor runs in said its name (XTVERSION, asked when
    /// the editor took the screen), which also comes over SSH: its own
    /// bidi handling is switched for it if that is a different terminal
    /// than its environment said.
    pub fn terminal_version(&mut self, version: &str) {
        use crate::services::terminal_modes::{self, BidiTerminal};
        let terminal = BidiTerminal::from_version(version);
        tracing::info!("Terminal: {} (bidi: {:?})", version, terminal);
        if self.session_mode || !self.outer_terminal || terminal == BidiTerminal::host() {
            return;
        }
        BidiTerminal::set_host(terminal);
        terminal_modes::sync_bidi();
        self.request_full_redraw();
    }

    /// Set the daemon name that scopes this editor's persistence.
    ///
    /// `Some` means a *named* daemon (`fresh --cmd daemon new NAME`), which owns
    /// its own workspace collection and recovery directory: two named daemons
    /// over one project must not share a layout. It must stay `None` for an
    /// unnamed working-directory daemon (`fresh -a`), which is the same editor
    /// state a direct-mode `fresh` in that directory sees and therefore shares
    /// its per-directory workspaces and recovery. Passing a directory *label*
    /// here is what made `fresh -a` come up with empty workspaces.
    ///
    /// For the status-bar label — which every daemon has, named or not — see
    /// [`Self::set_session_display_name`].
    ///
    /// Recovery data is not scoped by it: unsaved work is filed by workspace,
    /// whatever launched the editor (see `services::recovery::store`).
    pub fn set_session_name(&mut self, name: Option<String>) {
        self.session_name = name;
    }

    /// Get the daemon name that scopes persistence (`None` for a
    /// working-directory daemon and for direct mode).
    pub fn session_name(&self) -> Option<&str> {
        self.session_name.as_deref()
    }

    /// Set the label shown in the status bar for a daemon-backed editor.
    ///
    /// Purely cosmetic, and set for *every* daemon: a named one shows its name,
    /// an unnamed working-directory one shows the directory. Deliberately
    /// separate from [`Self::set_session_name`], which decides where workspaces
    /// and recovery data live.
    pub fn set_session_display_name(&mut self, name: Option<String>) {
        self.session_display_name = name;
    }

    /// The status-bar label for a daemon-backed editor, falling back to the
    /// persistence-scoping name when no distinct label was set.
    pub fn session_display_name(&self) -> Option<&str> {
        self.session_display_name
            .as_deref()
            .or(self.session_name.as_deref())
    }

    /// Queue escape sequences to be sent to the client (session mode only)
    pub fn queue_escape_sequences(&mut self, sequences: &[u8]) {
        self.pending_escape_sequences.extend_from_slice(sequences);
    }

    /// Take pending escape sequences, clearing the queue
    pub fn take_pending_escape_sequences(&mut self) -> Vec<u8> {
        std::mem::take(&mut self.pending_escape_sequences)
    }

    pub fn take_pending_window_title(&mut self) -> Option<String> {
        self.pending_window_title.take()
    }

    pub fn current_window_title(&self) -> Option<&str> {
        self.last_window_title.as_deref()
    }

    /// Take pending clipboard data queued in session mode, clearing the request
    pub fn take_pending_clipboard(
        &mut self,
    ) -> Option<crate::services::clipboard::PendingClipboard> {
        self.clipboard.take_pending_clipboard()
    }

    /// Request a full hardware terminal clear and redraw on the next frame.
    /// Used after external commands have messed up the terminal state.
    pub fn request_full_redraw(&mut self) {
        self.full_redraw_requested = true;
    }

    /// Check if a full redraw was requested, and clear the flag.
    pub fn take_full_redraw_request(&mut self) -> bool {
        let requested = self.full_redraw_requested;
        self.full_redraw_requested = false;
        requested
    }

    /// Request the event loop to suspend the editor process (SIGTSTP on Unix).
    /// The loop tears down terminal modes, raises the signal, then re-enables
    /// modes once the shell sends SIGCONT (e.g. via `fg`).
    pub fn request_suspend(&mut self) {
        self.suspend_requested = true;
    }

    /// Check if a suspend was requested, and clear the flag.
    pub fn take_suspend_request(&mut self) -> bool {
        let requested = self.suspend_requested;
        self.suspend_requested = false;
        requested
    }

    /// Ask for columns at the ends of the frame's first row, for the
    /// window's integrated title bar (see `view::shell::title_bar`).
    /// Takes effect on the next frame described.
    pub fn set_title_bar_want(
        &mut self,
        want: Option<crate::view::shell::title_bar::TitleBarInsets>,
    ) {
        self.title_bar_want = want;
    }

    /// What the last frame kept free of [`Self::set_title_bar_want`]'s ask,
    /// and the spans of the first row whose blank cells still take clicks.
    pub fn title_bar_kept(&self) -> Option<&crate::view::shell::title_bar::Kept> {
        self.title_bar_kept.as_ref()
    }

    /// Get the active theme (read lock).
    pub fn theme(&self) -> std::sync::RwLockReadGuard<'_, crate::view::theme::Theme> {
        self.theme.read().unwrap()
    }

    /// Check if the settings dialog is open and visible
    pub fn is_settings_open(&self) -> bool {
        self.settings_state.as_ref().is_some_and(|s| s.visible)
    }

    /// The number of terminals showing this editor went from `before` to
    /// `count`. A `fresh` run in another terminal joins the editor already
    /// open rather than starting one of its own, so both show it and what is
    /// typed in either goes to it: when one joins, a notice says so, with
    /// Detach in it (it doesn't take the keyboard). When one leaves, the
    /// status bar says how many are left.
    pub fn note_terminals(&mut self, before: usize, count: usize) {
        if count > before && count >= 2 {
            self.show_notice(
                "terminals",
                tn!("notice.terminals.title", count).to_string(),
                t!("notice.terminals.message", detach = t!("menu.file.detach")).to_string(),
                &[
                    ("detach", t!("menu.file.detach").to_string()),
                    ("", t!("warning.dismiss").to_string()),
                ],
            );
        } else if count < before && count >= 1 {
            self.set_status_message(tn!("status.terminals_left", count).to_string());
        }
    }

    /// Request the editor to quit
    pub fn quit(&mut self) {
        // **In a daemon session, "quit" is ambiguous.** The user who presses
        // Ctrl+Q in an attached client usually wants their terminal back, not
        // the daemon — and every terminal and agent it hosts — gone. Ask which:
        // Detach (the default, and the safe one), Quit, or Cancel. Choosing
        // Quit continues into the ordinary quit path, unsaved-changes prompt
        // included; the `confirm_quit` opt-in is skipped since this dialog
        // already asked.
        if self.session_mode {
            let body = t!(
                "prompt.quit_daemon",
                detach = t!("dialog.btn.detach"),
                quit = t!("dialog.btn.quit_daemon")
            )
            .to_string();
            let confirm = Confirm::new(
                t!("dialog.title.quit_daemon").into_owned(),
                body.clone(),
                vec![
                    Choice::new(t!("dialog.btn.detach").into_owned(), "detach", Tone::Safe),
                    Choice::new(
                        t!("dialog.btn.quit_daemon").into_owned(),
                        "quit",
                        Tone::Destructive,
                    ),
                    crate::app::confirm_dialog::cancel(),
                ],
            )
            .selecting(0);
            self.start_confirm_prompt(body, PromptType::ConfirmQuitDaemon, confirm);
            return;
        }
        self.quit_with_prompts(self.config.editor.confirm_quit);
    }

    /// The quit path past the daemon's Detach/Quit question: prompt for
    /// unsaved buffers, else (when `confirm_clean` asks for it) confirm the
    /// clean quit, else quit.
    ///
    /// With auto-save on, file-backed buffers are saved on the way out
    /// instead of asked about — but not before the user has decided to quit:
    /// a stray `Ctrl+Q` cancelled at the confirmation (issue #2030) must not
    /// have written anything. So when the only unsaved work is what the
    /// auto-save covers, the clean-quit confirmation comes first and the
    /// save after it ([`Self::quit_after_auto_save`]); when there is other
    /// unsaved work, the prompt asks about all of it, auto-save or not.
    pub(crate) fn quit_with_prompts(&mut self, confirm_clean: bool) {
        let auto_save = self.config.editor.auto_save_enabled;
        let asked: Vec<ExitSaveEntry> = self
            .exit_save_plan()
            .into_iter()
            .filter(|entry| entry.asked)
            .collect();
        // What the save on exit will write needs no question when auto-save
        // does it; everything else asked about does.
        let needs_prompt = asked
            .iter()
            .any(|entry| !(auto_save && matches!(entry.save, ExitSave::Write(_))));
        if needs_prompt {
            self.prompt_unsaved_changes(&[]);
        } else if confirm_clean {
            // No dirty buffers (or only ones auto-save will write), but the
            // user has opted into a safety-net confirmation for a stray
            // Ctrl+Q (issue #2030).
            let msg = t!("prompt.quit_confirm").to_string();
            let confirm = Confirm::new(
                t!("dialog.title.quit").into_owned(),
                msg.clone(),
                vec![
                    Choice::new(
                        t!("dialog.btn.quit").into_owned(),
                        t!("prompt.key.quit").into_owned(),
                        Tone::Safe,
                    ),
                    crate::app::confirm_dialog::cancel(),
                ],
            )
            // `(y)es, (N)o` — the capital was the default, and this prompt
            // exists precisely to catch a *stray* `Ctrl+Q` (issue #2030), so
            // an armed Quit one stray Enter later would defeat it.
            .selecting(1);
            self.start_confirm_prompt(msg, PromptType::ConfirmQuit, confirm);
        } else {
            self.quit_after_auto_save();
        }
    }

    /// Quit, once the user has nothing left to be asked about but what the
    /// auto-save on exit covers — first doing that save, when it is on.
    ///
    /// Whatever it can't write (a file that needs sudo, one changed on
    /// disk) is still modified afterwards, and is asked about instead of the
    /// exit dropping it.
    ///
    /// The save is the exit's own ([`Self::auto_save_on_exit`], which
    /// [`Self::persist_on_exit`] runs for every exit), run here ahead of it:
    /// once the quit is committed nothing can call it off any more.
    pub(crate) fn quit_after_auto_save(&mut self) {
        let failed = match self.auto_save_on_exit() {
            Ok(outcome) => outcome.failed,
            Err(e) => {
                tracing::warn!("Auto-save on quit failed: {e}");
                Vec::new()
            }
        };
        match self.count_modified_buffers_needing_prompt() {
            0 => self.should_quit = true,
            _ => self.prompt_unsaved_changes(&failed),
        }
    }

    /// Ask what to do about the unsaved buffers before quitting: save them,
    /// discard them, keep them for hot exit, or cancel.
    ///
    /// `failed` are the files a save on the way out just tried and failed
    /// to write, which the dialog reports as such rather than as merely
    /// unsaved.
    fn prompt_unsaved_changes(&mut self, failed: &[std::path::PathBuf]) {
        let asked: Vec<ExitSaveEntry> = self
            .exit_save_plan()
            .into_iter()
            .filter(|entry| entry.asked)
            .collect();
        let modified_count = asked.len();
        let detail = self.unsaved_buffer_list(&asked, failed);
        // When some of the unsaved work is in a workspace the user is not
        // looking at, a bare count is the wrong thing to show: it says
        // there is something to lose without saying where, and the whole
        // failure this prompt exists to prevent is work going unnoticed in
        // a background workspace (issue #3189). Name the workspaces then.
        let where_clause = self.unsaved_workspace_summary();
        // **The outcomes are buttons now, not letters in the sentence.**
        // That is what collapsed eight message strings into four: the
        // hot-exit variants differed only in offering a third way out,
        // which is one more `Choice` rather than another whole phrasing
        // of the question.
        let body = match &where_clause {
            Some(w) => tn!("prompt.quit_modified_where", modified_count, where = w).to_string(),
            None => tn!("prompt.quit_modified", modified_count).to_string(),
        };
        let mut choices = vec![
            Choice::new(
                t!("dialog.btn.save_and_quit").into_owned(),
                t!("prompt.key.save").into_owned(),
                Tone::Safe,
            ),
            Choice::new(
                t!("dialog.btn.discard_and_quit").into_owned(),
                t!("prompt.key.discard").into_owned(),
                Tone::Destructive,
            ),
        ];
        if self.config.editor.hot_exit {
            // Not destructive: hot exit is exactly the promise that this
            // one gets the work back.
            choices.push(Choice::new(
                t!("dialog.btn.quit_recoverable").into_owned(),
                t!("prompt.key.quit").into_owned(),
                Tone::Safe,
            ));
        }
        choices.push(crate::app::confirm_dialog::cancel());
        let confirm = Confirm::new(
            t!("dialog.title.unsaved_changes").into_owned(),
            body.clone(),
            choices,
        )
        .detail(detail);
        self.start_confirm_prompt(body, PromptType::ConfirmQuitWithModified, confirm);
    }

    /// The quit prompt's list of what holds the quit, one buffer per line
    /// with why it needs attention: unsaved, changed on disk (the save on
    /// exit leaves it alone, issue #3346), or not saved because writing it
    /// just failed (e.g. it needs sudo). Named as its tab is.
    ///
    /// At most [`QUIT_PROMPT_LISTED`] lines, then how many more there are:
    /// the count in the question above stays exact either way.
    fn unsaved_buffer_list(
        &self,
        asked: &[ExitSaveEntry],
        failed: &[std::path::PathBuf],
    ) -> String {
        let mut lines: Vec<String> = asked
            .iter()
            .take(QUIT_PROMPT_LISTED)
            .map(|entry| {
                let name = self
                    .windows
                    .get(&entry.window)
                    .and_then(|w| w.buffer_metadata.get(&entry.buffer))
                    .map(|meta| meta.display_name.clone())
                    .unwrap_or_else(|| t!("buffer.no_name").to_string());
                let reason = match &entry.save {
                    ExitSave::ChangedOnDisk(_) => t!("prompt.quit_reason.changed_on_disk"),
                    ExitSave::Write(path) if failed.contains(path) => {
                        t!("prompt.quit_reason.not_saved")
                    }
                    ExitSave::Write(_) | ExitSave::NoFile => t!("prompt.quit_reason.unsaved"),
                };
                t!("prompt.quit_buffer_line", name = name, reason = reason).to_string()
            })
            .collect();
        if asked.len() > QUIT_PROMPT_LISTED {
            lines.push(tn!("prompt.quit_more", asked.len() - QUIT_PROMPT_LISTED).to_string());
        }
        lines.join("\n")
    }

    /// Count modified buffers that would require a save prompt on quit.
    ///
    /// When `hot_exit` is enabled, unnamed buffers are excluded (they are
    /// automatically recovered across restarts), but file-backed modified
    /// buffers still trigger a prompt with a "recoverable" option.
    /// With `auto_save_enabled`, [`Self::quit_after_auto_save`] asks this
    /// after saving file-backed buffers, so the ones still modified then are
    /// those it couldn't save.
    fn count_modified_buffers_needing_prompt(&self) -> usize {
        self.modified_buffers_needing_prompt().len()
    }

    /// Which workspaces hold the unsaved work, for the quit prompt — or
    /// `None` to keep the prompt plain.
    ///
    /// Plain when it is all in the workspace on screen: the modified markers
    /// are already in the tab bar. Once any of it is elsewhere the count alone
    /// misleads, which is the whole of issue #3189.
    fn unsaved_workspace_summary(&self) -> Option<String> {
        let dirty = self.modified_buffers_needing_prompt();
        if dirty.is_empty() {
            return None;
        }
        let mut per_window: Vec<(WindowId, usize)> = Vec::new();
        for (window_id, _) in &dirty {
            match per_window.last_mut() {
                Some((id, n)) if id == window_id => *n += 1,
                _ => per_window.push((window_id.clone(), 1)),
            }
        }
        // All of it in the workspace on screen: the plain prompt is enough.
        if per_window.len() == 1 && per_window[0].0 == self.active_window {
            return None;
        }
        let parts: Vec<String> = per_window
            .iter()
            .map(|(window_id, count)| {
                let label = self
                    .windows
                    .get(window_id)
                    .map(|w| w.label.clone())
                    .unwrap_or_else(|| window_id.to_string());
                if *count > 1 {
                    format!("{label}: {count}")
                } else {
                    label
                }
            })
            .collect();
        Some(parts.join(", "))
    }

    /// Every `(window, buffer)` that must be resolved before the editor may
    /// exit, across all workspaces: the entries of
    /// [`Self::exit_save_plan`] the quit prompt asks about.
    ///
    /// Cross-window because `Ctrl+Q` quits the editor, not the workspace on
    /// screen (issue #3189).
    pub(crate) fn modified_buffers_needing_prompt(&self) -> Vec<(WindowId, BufferId)> {
        self.exit_save_plan()
            .into_iter()
            .filter(|entry| entry.asked)
            .map(|entry| (entry.window, entry.buffer))
            .collect()
    }

    /// What exiting means for every modified buffer, across all workspaces
    /// (see [`Window::exit_save_plan`](crate::app::window::Window::exit_save_plan)).
    ///
    /// The one place that decides it: the quit prompt reads it, to know what
    /// to ask about, and the save on exit ([`Self::save_all_on_exit`])
    /// carries it out.
    pub(crate) fn exit_save_plan(&self) -> Vec<ExitSaveEntry> {
        let hot_exit = self.config.editor.hot_exit;
        self.window_ids_sorted()
            .into_iter()
            .filter_map(|window_id| {
                let window = self.windows.get(&window_id)?;
                Some(window.exit_save_plan(window_id, hot_exit))
            })
            .flatten()
            .collect()
    }

    /// Handle terminal focus gained event
    pub fn focus_gained(&mut self) {
        // The editor is the client in use: the terminals the workspace
        // server runs for it are drawn in its colors.
        for window in self.windows.values() {
            if let Some(host) = &window.authority().terminal_wrapper.pty {
                host.0.in_use();
            }
        }
        self.mark_plugin_snapshot_dirty();
        self.plugin_manager.read().unwrap().run_hook(
            "focus_gained",
            crate::services::plugins::hooks::HookArgs::FocusGained {},
        );
    }

    /// Dispatch a raw terminal event into the editor.
    ///
    /// Async clipboard pastes are anchored in the buffer (a floating
    /// "▍" placeholder), not gated on an input queue, so input is
    /// dispatched immediately even while a paste is in flight. The
    /// pasted text lands at its anchor when it arrives without
    /// disturbing the live cursor.
    ///
    /// Returns whether the editor wants the next frame redrawn.
    pub fn handle_input_event(&mut self, event: fresh_input_parser::Event) -> anyhow::Result<bool> {
        use crate::input::is_keystroke;
        use fresh_input_parser::{Event as Ev, KeyPress};

        match event {
            Ev::Key(press) if is_keystroke(press.kind) => {
                let key_code = format!("{:?}", press.code);
                let modifiers = format!("{:?}", press.modifiers);
                self.active_window_mut()
                    .log_keystroke(&key_code, &modifiers);
                // The calibration translator rewrites the physical chord only;
                // the layout character rides along untouched, since it says
                // what the key types rather than which chord arrived.
                let translated = self.key_translator().translate(press.event);
                self.handle_key_press(KeyPress::with_layout_char(translated, press.layout_char))?;
                // If `paste()` just took the async placeholder path,
                // skip the otherwise-automatic render for this
                // keystroke. The placeholder is sitting in the
                // buffer; the next render that fires for any other
                // reason (typing, mouse, the paste resolving, the
                // deadline expiring) will pick it up. Saves one full
                // `terminal.draw` cycle per Ctrl+V — on a slow
                // renderer that's the dominant component of the
                // user-visible paste latency.
                if self.take_paste_slow_path_armed() {
                    Ok(false)
                } else {
                    Ok(true)
                }
            }
            Ev::Mouse(mouse_event) => self.handle_mouse(mouse_event),
            Ev::Resize(w, h) => {
                self.resize(w, h);
                Ok(true)
            }
            Ev::Paste(text) => {
                // Terminal-initiated bracketed paste — no async read
                // needed, the terminal already harvested the clipboard.
                // When a floating modal / dock owns the keyboard the
                // paste belongs to its focused text field, not the
                // buffer underneath; route there first (and let a modal
                // with no text field focused swallow it) before falling
                // back to the buffer/prompt paste path.
                if !self.paste_bracketed_into_focused_panel(&text) {
                    self.paste_text(text);
                }
                Ok(true)
            }
            Ev::FocusGained => {
                self.focus_gained();
                Ok(true)
            }
            Ev::Color(report) => {
                self.host_color(report);
                Ok(true)
            }
            // The terminal answered the graphics query (asked in the setup).
            Ev::KittyGraphics(_) | Ev::DeviceAttributes(_) => {
                self.terminal_graphics_reply(&event);
                Ok(true)
            }
            // Its name, for its bidi handling.
            Ev::TerminalVersion(version) => {
                self.terminal_version(&version);
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    /// The terminal the editor runs in said one of its colors (answering
    /// the question asked when the editor took the screen): a theme's
    /// "Default" terminal colors, and the ANSI colors it leaves unset, are
    /// it, in the panes' colors from the next frame.
    pub fn host_color(&mut self, report: fresh_input_parser::ColorReport) {
        use fresh_input_parser::ColorReport;
        match report {
            ColorReport::Foreground(rgb) => self.host_colors.foreground = Some(rgb),
            ColorReport::Background(rgb) => self.host_colors.background = Some(rgb),
            // Only the 16 ANSI colors are asked for, or kept.
            ColorReport::Palette(n, rgb) => {
                if let Some(color) = self.host_colors.ansi.get_mut(usize::from(n)) {
                    *color = Some(rgb);
                }
            }
        }
    }

    /// Adopt new terminal (screen) dimensions, then re-derive the whole
    /// layout. This is the OS-terminal-resize entry point; it only
    /// records the new screen size and defers everything else to the
    /// single layout funnel, [`Editor::relayout`].
    pub fn resize(&mut self, width: u16, height: u16) {
        // Editor's canonical screen dimensions (used to seed new windows).
        self.terminal_width = width;
        self.terminal_height = height;
        self.relayout();
    }

    /// The single layout funnel. Every event that can change the on-screen
    /// geometry — an OS terminal resize, toggling/dragging the dock,
    /// toggling or dragging the file explorer, creating/closing/resizing a
    /// split — mutates only the relevant source-of-truth state and then
    /// calls this. `relayout` reads that state, derives the authoritative
    /// geometry once, and pushes it *down* (one-directional) to every
    /// consumer: split viewports, terminal PTYs (for all windows), the
    /// dock / floating-panel rerender, and the plugin `resize` hook.
    ///
    /// It is intentionally cheap to call redundantly: terminal PTY resizes
    /// are idempotent (the PTY layer drops no-op size changes) and the
    /// plugin hook is signature-deduped, so callers never need to decide
    /// "did this actually change the layout?" — they just call `relayout`.
    pub fn relayout(&mut self) {
        self.mark_plugin_snapshot_dirty();
        self.push_layout_geometry();
        self.notify_layout_changed();
    }

    /// The geometry half of [`Editor::relayout`]: derive the authoritative
    /// dimensions and push them down to every window's viewports and
    /// terminal PTYs, *without* notifying plugins.
    ///
    /// Callers that are themselves running inside a plugin command must use
    /// this rather than `relayout`. The notify half fires the `resize` hook
    /// re-entrantly into the plugin thread, and a plugin part-way through its
    /// own command — still awaiting the callback that hands it the buffer id
    /// it just asked the host to create — will service that hook against its
    /// pre-await state. `search_replace.ts` does exactly this: its `resize`
    /// handler re-renders the panel through `panel.resultsBufferId`, which is
    /// still its initial `0` until `createVirtualBufferInSplit` resolves, so
    /// the panel mounts into `BufferId(0)` ("Buffer not found") and its body
    /// never paints. Everything the terminals need lives in this half.
    pub(crate) fn push_layout_geometry(&mut self) {
        // Derive the dock width from its placement (the source of truth),
        // exactly as the renderer's `compute_dock_split` does, so the
        // geometry we push down matches what gets painted.
        let dock_cols = self.dock_cols();
        let (width, height) = (self.terminal_width, self.terminal_height);

        // Push the derived geometry down to every window. The dock is
        // editor-global, so every window — not just the active one —
        // sizes its terminals for the post-dock chrome, ready for a
        // dive without a stale first frame.
        //
        // In two steps, because where a window's panes are is a function of
        // the screen size and the dock width it is about to adopt: every
        // window adopts them first, then its grid is laid out at that size,
        // and only then does it seed its viewports and size its PTYs from the
        // result. The active window's grid is the frame's, laid out once with
        // `layout_only`; every other window's grid the retained tree does not
        // hold, so it is laid out offscreen from the same description.
        for window in self.windows.values_mut() {
            window.adopt_screen(width, height, dock_cols);
        }
        self.refresh_pane_rects();
        let active = self.active_window.clone();
        for (id, window) in self.windows.iter_mut() {
            if *id != active {
                window.layout_panes_offscreen();
            }
            window.apply_layout();
        }
    }

    /// Effective width (cols) the left dock currently claims, or `0` when
    /// no dock is shown / the terminal is too narrow for one. Delegates to
    /// the renderer's `compute_dock_split` so this and the paint path can
    /// never disagree about how wide the dock is.
    pub(crate) fn dock_cols(&self) -> u16 {
        let size = ratatui::layout::Rect::new(0, 0, self.terminal_width, self.terminal_height);
        self.compute_dock_split(size)
            .0
            .map(|dock| dock.width)
            .unwrap_or(0)
    }

    /// Fire the plugin `resize` hook and rerender mounted panels, but only
    /// when the content geometry plugins observe has actually changed since
    /// the last notification. The dedupe is load-bearing: a plugin that
    /// answers `resize` with a layout change of its own loops back through
    /// `relayout`, and without the signature guard that would re-fire every
    /// frame.
    fn notify_layout_changed(&mut self) {
        let dock_cols = self.dock_cols();
        // File-explorer width of the active window, measured against the
        // post-dock chrome (matches the renderer and `resize_visible_terminals`).
        let fe_cols = {
            let win = self.active_window();
            if win.file_explorer_visible {
                win.file_explorer_width
                    .to_cols(self.terminal_width.saturating_sub(dock_cols))
            } else {
                0
            }
        };
        let signature = (
            self.terminal_width,
            self.terminal_height,
            dock_cols,
            fe_cols,
        );
        if self.last_layout_signature == Some(signature) {
            return;
        }
        self.last_layout_signature = Some(signature);

        // Refresh the plugin-facing snapshot BEFORE firing the resize
        // hook. Without this, the orchestrator's resize handler reads
        // `editor.getViewport()` from a snapshot whose dimensions still
        // reflect the pre-resize size — the one-way ratchet in
        // `buildOpenSpec` then sees `old > old` and skips the update,
        // leaving the picker stuck small. Updating the snapshot here lets
        // plugins observe the new dimensions when they react to the hook.
        #[cfg(feature = "plugins")]
        self.update_plugin_state_snapshot();

        // Notify plugins of the layout change so they can adjust their own
        // layouts. The hook still reports the screen dimensions; plugins
        // that care about their available area read `getViewport()` (which
        // reflects the dock / file-explorer carve-out) from the snapshot
        // refreshed just above.
        self.plugin_manager.read().unwrap().run_hook(
            "resize",
            fresh_core::hooks::HookArgs::Resize {
                width: self.terminal_width,
                height: self.terminal_height,
            },
        );

        // If a floating widget panel is currently mounted (the
        // Orchestrator picker / dock, New-Session form, plugin overlays),
        // its cached `entries` were laid out against the old geometry —
        // re-render against the new one so column widths, side borders and
        // embed rects all reflect the new chrome (Bug 13). The hook above
        // lets plugins update their spec; this rerender picks up either the
        // updated spec or the existing spec at the new width.
        for panel_key in [
            self.dock.as_ref().map(|f| f.panel_key.clone()),
            self.floating_widget_panel
                .as_ref()
                .map(|f| f.panel_key.clone()),
        ]
        .into_iter()
        .flatten()
        {
            self.rerender_widget_panel(&panel_key);
        }

        // Buffer-mounted (split) panels too: their auto-sized lists/trees
        // window against the split viewport height the renderer captured,
        // so a resize must re-run the layout even when the plugin never
        // re-emits its spec. The dock / floating panels handled above are
        // also in the registry, so they render twice on a resize — a
        // benign cost on an event this rare, kept for the explicit
        // ordering the Bug-13 fix established.
        for panel_key in self.widget_registry.panel_keys() {
            self.rerender_widget_panel(&panel_key);
        }
    }
}

impl crate::app::window::Window {
    /// What exiting means for each of this window's modified buffers:
    /// whether the save on exit writes it, and whether the quit prompt asks
    /// about it. See [`Editor::exit_save_plan`].
    ///
    /// In the order the buffers were opened, so the quit prompt lists them
    /// the same way every time.
    pub(crate) fn exit_save_plan(&self, window_id: WindowId, hot_exit: bool) -> Vec<ExitSaveEntry> {
        let mut plan: Vec<ExitSaveEntry> = self
            .buffers
            .iter()
            .filter(|(_, state)| state.buffer.is_modified())
            .map(|(buffer_id, state)| {
                let save = match state
                    .buffer
                    .file_path()
                    .filter(|path| !path.as_os_str().is_empty())
                {
                    Some(path) if self.changed_on_disk(path).is_some() => {
                        ExitSave::ChangedOnDisk(path.to_path_buf())
                    }
                    Some(path) => ExitSave::Write(path.to_path_buf()),
                    None => ExitSave::NoFile,
                };
                // An unnamed buffer is auto-recovered by hot exit, so that
                // keeps it without asking.
                let recovered_unasked = hot_exit
                    && self
                        .buffer_metadata
                        .get(buffer_id)
                        .and_then(|meta| meta.file_path())
                        .is_some_and(|path| path.as_os_str().is_empty());
                ExitSaveEntry {
                    window: window_id.clone(),
                    buffer: *buffer_id,
                    save,
                    asked: !(self.quit_skips_buffer(*buffer_id) || recovered_unasked),
                }
            })
            .collect();
        plan.sort_by_key(|entry| entry.buffer.0);
        plan
    }

    /// Whether quitting leaves `buffer_id` out of the unsaved-changes
    /// question: composite, hidden and plugin-virtual buffers, which the
    /// prompt can't name and the user can't act on (see
    /// [`Editor::modified_buffers_needing_prompt`]).
    ///
    /// [`Editor::save_all_on_exit`] still saves a hidden one it can, as it
    /// always has, but one it can't doesn't hold the quit either — the two
    /// must agree on which buffers the user is answering for.
    pub(crate) fn quit_skips_buffer(&self, buffer_id: BufferId) -> bool {
        self.buffers
            .get(&buffer_id)
            .is_some_and(|state| state.is_composite_buffer)
            || self
                .buffer_metadata
                .get(&buffer_id)
                .is_some_and(|meta| meta.hidden_from_tabs || meta.is_virtual())
    }

    /// Adopt the screen dimensions and the editor-global dock width handed
    /// down by [`Editor::relayout`] — the first half of what `apply_layout`
    /// did, split off because the layout that places this window's panes
    /// runs between the two: it is laid out at the size adopted here, and
    /// [`Self::apply_layout`] reads the result.
    pub fn adopt_screen(&mut self, width: u16, height: u16, dock_cols: u16) {
        self.terminal_width = width;
        self.terminal_height = height;
        self.dock_cols = dock_cols;
    }

    /// Adopt the geometry handed down by [`Editor::relayout`]: reseed every
    /// split viewport against the pane rect that split will actually be
    /// painted into, and resize the visible terminal PTYs. Per-split
    /// viewport dimensions are refined again at paint time by
    /// `sync_viewport_to_content` (which subtracts each pane's own chrome —
    /// gutter, tab bar, scrollbars); terminals have no such paint-time sync,
    /// which is why their PTY size must be pushed here.
    ///
    /// Reads the pane rects the funnel just laid out for this window
    /// ([`Self::visible_panes`]), after [`Self::adopt_screen`].
    pub fn apply_layout(&mut self) {
        let height = self.terminal_height;

        // Per-split pane rects, off the layout the funnel just ran at the
        // adopted size — so the file explorer's columns (and a sibling
        // split's) are already carved out of them.
        let visible = self.visible_panes();

        // Seed each visible split's viewport from its own pane rect. Seeding
        // every split with the whole post-dock editor width instead — which is
        // what this did — ignored the file explorer entirely, so toggling it
        // changed no viewport here at all. Nothing downstream noticed the
        // narrower panes until the *next* paint corrected them, and by then
        // `notify_layout_changed` had already refreshed the plugin-facing
        // snapshot and fired its hooks off the stale, too-wide geometry: a
        // plugin panel that re-lays itself out in reaction (the code tour's
        // dock panel) saw no width change, kept its old layout, and spilled
        // out of the region it had been given until something else forced a
        // re-layout. Toggling the *dock* never had that problem, because
        // `dock_cols` was the one piece of chrome this did subtract.
        //
        // Splits that aren't on screen keep the coarse full-content-width
        // seed; they have no rect of their own until they are laid out.
        let content_width = self.editor_content_area().width;
        let visible_rects: std::collections::HashMap<_, _> = visible
            .iter()
            .map(|(split_id, _, area)| (*split_id, *area))
            .collect();
        if let Some(view_states) = self.buffers.split_view_states_mut() {
            for (split_id, view_state) in view_states.iter_mut() {
                match visible_rects.get(split_id) {
                    Some(area) => view_state
                        .buffer_tab_state_mut()
                        .viewport
                        .resize(area.width, area.height),
                    None => view_state
                        .buffer_tab_state_mut()
                        .viewport
                        .resize(content_width, height),
                }
            }
        }

        self.resize_visible_terminals();

        // The editor narrowed/widened (dock toggle or drag, file explorer,
        // window resize, split change). Re-pin each visible split's active
        // tab into view at its NEW width — otherwise a tab that was flush
        // against the right edge scrolls off when the pane shrinks and the
        // tab-scroll offset is never revisited. Use each split's real area
        // width (dock/explorer/split-aware), not the whole-window width, so
        // a half-width vertical split scrolls correctly too.
        for (split_id, _buffer_id, _area) in visible {
            self.reveal_active_tab(split_id);
        }
    }
}

/// How many buffers the quit prompt names before summarising the rest as a
/// count: enough for the common case, few enough that the dialog stays well
/// inside a small terminal.
const QUIT_PROMPT_LISTED: usize = 6;

/// What the save on exit does with one modified buffer.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum ExitSave {
    /// It is backed by a named file, which the save writes.
    Write(std::path::PathBuf),
    /// Its file changed on disk since the window loaded or saved it, so the
    /// save leaves it alone: overwriting it needs an explicit Save (issue
    /// #3346).
    ChangedOnDisk(std::path::PathBuf),
    /// There is no file to write it to (an unnamed buffer): only the quit
    /// prompt's Save As, Discard or hot exit resolves it.
    NoFile,
}

/// One modified buffer of [`Editor::exit_save_plan`].
#[derive(Debug, Clone)]
pub(crate) struct ExitSaveEntry {
    pub window: WindowId,
    pub buffer: BufferId,
    pub save: ExitSave,
    /// Whether the quit prompt asks about it while it is unsaved: not for a
    /// buffer hidden from the tabs ([`Window::quit_skips_buffer`]
    /// (crate::app::window::Window::quit_skips_buffer)), which the prompt
    /// can't name and the user can't act on, nor for an unnamed one hot exit
    /// recovers. A hidden buffer is still saved where it can be, but one that
    /// can't be doesn't hold the quit.
    pub asked: bool,
}
