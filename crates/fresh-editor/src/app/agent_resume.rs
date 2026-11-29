//! Coding-agent resume (the Orchestrator's `resume` / `resumeRequires` /
//! `relaunch`): what an agent terminal runs when it starts again — on
//! workspace restore, on a restart, and on a remote reconnect — decided in
//! one place so the three can't drift.

use crate::app::window::Window;
use crate::services::terminal::TerminalId;
use crate::workspace::AgentResume;
use std::path::Path;

/// Which of an agent terminal's argvs to start it with.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AgentStart {
    /// Rejoin the conversation (`claude --resume <id>`).
    Resume,
    /// Run the launch command again. Its pinned id was never used: the
    /// agent quit before a conversation began.
    Launch,
    /// Start afresh: resuming is off, or another terminal here would rejoin
    /// the same "latest" conversation.
    Relaunch,
}

impl AgentStart {
    pub fn choose(resume_agents: bool, nothing_to_resume: bool, shared: bool) -> Self {
        if nothing_to_resume {
            Self::Launch
        } else if !resume_agents || shared {
            Self::Relaunch
        } else {
            Self::Resume
        }
    }

    /// The argv for this choice; the shell (`None`) only for a terminal
    /// with neither a record nor a launch command.
    pub fn argv<'a>(
        self,
        agent: Option<&'a AgentResume>,
        launch: Option<&'a Vec<String>>,
    ) -> Option<&'a Vec<String>> {
        let launch = launch.filter(|argv| !argv.is_empty());
        let Some(agent) = agent.filter(|a| !a.argv.is_empty()) else {
            return launch;
        };
        match self {
            Self::Resume => Some(&agent.argv),
            Self::Launch => launch.or(Some(&agent.argv)),
            // Workspaces from before `relaunch` existed re-run the launch.
            Self::Relaunch => agent.relaunch.as_ref().or(launch),
        }
    }
}

impl Window {
    /// How the agent terminal `me` (record `agent`, launch `launch`, in
    /// `cwd`) starts again, and with what argv.
    pub(crate) fn agent_start<'a>(
        &self,
        me: TerminalId,
        agent: Option<&'a AgentResume>,
        launch: Option<&'a Vec<String>>,
        cwd: Option<&Path>,
    ) -> (AgentStart, Option<&'a Vec<String>>) {
        let nothing_to_resume = agent
            .and_then(|a| a.requires.as_deref())
            .is_some_and(|p| self.resume_target_missing(p));
        let shared = agent.is_some_and(|a| self.agent_resume_shared(me, &a.argv, cwd));
        let start = AgentStart::choose(
            self.resources.config.terminal.resume_agents,
            nothing_to_resume,
            shared,
        );
        (start, start.argv(agent, launch))
    }

    /// Whether another live terminal here would resume with the same argv in
    /// the same folder. Only an id-less resume ("the latest session in this
    /// folder": `codex resume --last`, `opencode --continue`) can match, and
    /// two of those would rejoin one conversation.
    fn agent_resume_shared(&self, me: TerminalId, argv: &[String], cwd: Option<&Path>) -> bool {
        self.terminal_agent_resume.iter().any(|(&other, record)| {
            other != me
                && record.argv == argv
                && self
                    .terminal_manager
                    .get(other)
                    .is_some_and(|h| h.cwd().as_deref() == cwd)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::AgentStart;
    use crate::workspace::AgentResume;

    fn argv(a: &[&str]) -> Vec<String> {
        a.iter().map(|s| s.to_string()).collect()
    }

    fn record(relaunch: Option<&[&str]>) -> AgentResume {
        AgentResume {
            argv: argv(&["claude", "--resume", "x"]),
            requires: None,
            relaunch: relaunch.map(argv),
        }
    }

    #[test]
    fn resumes_unless_off_shared_or_never_started() {
        assert_eq!(AgentStart::choose(true, false, false), AgentStart::Resume);
        assert_eq!(
            AgentStart::choose(false, false, false),
            AgentStart::Relaunch
        );
        assert_eq!(AgentStart::choose(true, false, true), AgentStart::Relaunch);
        // A conversation that never began: its pinned id is still unused.
        assert_eq!(AgentStart::choose(false, true, false), AgentStart::Launch);
    }

    #[test]
    fn relaunch_never_reuses_the_pinned_launch() {
        let launch = argv(&["claude", "--session-id", "x", "do it"]);
        let fresh = record(Some(&["claude"]));
        assert_eq!(
            AgentStart::Relaunch.argv(Some(&fresh), Some(&launch)),
            Some(&argv(&["claude"]))
        );
        assert_eq!(
            AgentStart::Resume.argv(Some(&fresh), Some(&launch)),
            Some(&fresh.argv)
        );
        assert_eq!(
            AgentStart::Launch.argv(Some(&fresh), Some(&launch)),
            Some(&launch)
        );
        // An older record without `relaunch` falls back to the launch.
        let old = record(None);
        assert_eq!(
            AgentStart::Relaunch.argv(Some(&old), Some(&launch)),
            Some(&launch)
        );
        // No record: the launch command, or the shell.
        assert_eq!(AgentStart::Resume.argv(None, Some(&launch)), Some(&launch));
        assert_eq!(AgentStart::Resume.argv(None, None), None);
    }
}
