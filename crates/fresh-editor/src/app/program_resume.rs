//! OSC 7577 in workspaces: what a restored terminal runs instead of its shell,
//! and saving terminals' resume records as they change. The protocol itself
//! is `services::program_resume`.

use super::Editor;
use crate::app::window::Window;
use crate::services::program_resume::ResumeRecord;
use crate::services::terminal::TerminalId;
use crate::workspace::SerializedTerminalWorkspace;
use std::path::PathBuf;
use std::time::Duration;

const POLL_INTERVAL: Duration = Duration::from_secs(1);

/// A restored terminal's reported program, cleared to run.
pub(crate) struct ProgramResumePlan<'t> {
    pub record: &'t ResumeRecord,
    pub cwd: PathBuf,
}

impl ProgramResumePlan<'_> {
    pub fn argv(&self) -> &Vec<String> {
        &self.record.command.argv
    }
}

impl Window {
    /// The program `terminal` reported, when it should run on restore.
    ///
    /// Not for a terminal with an agent-resume spec: `resume_agents` off must
    /// not be bypassed by the agent's own report. Root needs an explicit
    /// opt-in and a vanished reported `cwd` cancels the resume (both spec
    /// rules). The report came from a local PTY, so it means nothing in a
    /// container or remote backend.
    pub(crate) fn program_resume_plan<'t>(
        &self,
        terminal: &'t SerializedTerminalWorkspace,
    ) -> Option<ProgramResumePlan<'t>> {
        let record = terminal.program_resume.as_ref()?;
        let command = &record.command;
        let config = &self.resources.config.terminal;
        if terminal.agent_resume.is_some() || !config.resume_programs || command.argv.is_empty() {
            return None;
        }
        #[cfg(unix)]
        // SAFETY: `geteuid` has no preconditions and cannot fail.
        if unsafe { libc::geteuid() } == 0 && !config.resume_programs_as_root {
            tracing::info!(
                "Not resuming a terminal's program: running as root \
                 (terminal.resume_programs_as_root is off)"
            );
            return None;
        }
        if command.cwd.as_ref().is_some_and(|dir| !dir.is_dir()) {
            tracing::info!(
                "Not resuming {:?}: its directory {:?} is gone",
                command.argv,
                command.cwd
            );
            return None;
        }
        if self.authority().terminal_command(&command.argv).manages_cwd {
            return None;
        }
        // Never the terminal's saved directory: it can come from OSC 7,
        // which the spec keeps out of a resume without an opt-in.
        let cwd = command
            .cwd
            .clone()
            .or_else(|| record.owner_cwd.clone().filter(|dir| dir.is_dir()))
            .unwrap_or_else(|| self.root.clone());
        Some(ProgramResumePlan { record, cwd })
    }

    /// After the plan's program started as `terminal_id`: the spec hands it
    /// the record, and a plain shell's pane gets its shell back when the
    /// program exits (see `handle_terminal_exited`).
    pub(crate) fn program_resumed(
        &mut self,
        terminal_id: TerminalId,
        plan: &ProgramResumePlan<'_>,
        plain_shell: bool,
    ) {
        if let Some(handle) = self.terminal_manager.get(terminal_id) {
            handle.adopt_program_resume(plan.record.clone());
        }
        if plain_shell {
            tracing::info!("Terminal {terminal_id:?} resumed {:?}", plan.argv());
            self.program_resumed_terminals.insert(terminal_id);
        }
    }
}

impl Editor {
    /// Saves windows whose terminals' OSC 7577 records changed, as the spec
    /// asks: a killed editor never saves at quit. The poll interval also
    /// limits writes from a program that reports on every keystroke.
    pub(crate) fn check_program_resume_records(&mut self) {
        let now = self.time_source().now();
        let mut changed = Vec::new();
        for (id, window) in self.windows.iter_mut() {
            if window
                .program_resume_polled_at
                .is_some_and(|at| now.saturating_duration_since(at) < POLL_INTERVAL)
            {
                continue;
            }
            window.program_resume_polled_at = Some(now);
            let mut any = false;
            for terminal_id in window.terminal_manager.terminal_ids() {
                if let Some(handle) = window.terminal_manager.get(terminal_id) {
                    // No short-circuit: polling clears each terminal's flag.
                    any |= handle.poll_program_resume(now);
                }
            }
            if any {
                changed.push(id.clone());
            }
        }
        for id in changed {
            self.checkpoint_window_workspace(id);
        }
    }
}
