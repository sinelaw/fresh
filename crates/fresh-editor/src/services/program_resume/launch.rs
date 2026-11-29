//! The command Fresh reports for resuming itself (OSC 7577, program side),
//! from plain facts about how it was launched.

use super::ResumeCommand;
use std::path::{Path, PathBuf};

/// The flags that must survive a resume.
#[derive(Debug, Default, Clone, Copy)]
pub struct Flags<'a> {
    pub config: Option<&'a Path>,
    pub locale: Option<&'a str>,
    pub no_plugins: bool,
    pub no_init: bool,
    pub safe: bool,
}

impl Flags<'_> {
    /// `--config` made absolute: the resume may run elsewhere.
    fn to_args(self) -> Option<Vec<String>> {
        let mut args = Vec::new();
        if let Some(config) = self.config {
            args.push("--config".to_string());
            args.push(std::path::absolute(config).ok()?.to_str()?.to_string());
        }
        if let Some(locale) = self.locale {
            args.push("--locale".to_string());
            args.push(locale.to_string());
        }
        if self.safe {
            args.push("--safe".to_string());
        } else {
            if self.no_plugins {
                args.push("--no-plugins".to_string());
            }
            if self.no_init {
                args.push("--no-init".to_string());
            }
        }
        Some(args)
    }
}

/// An in-terminal (direct) launch that can be resumed.
#[derive(Debug, Clone, Copy)]
pub enum Direct<'a> {
    /// The workspace in `cwd`.
    Workspace,
    Files {
        simple: bool,
        files: &'a [PathBuf],
    },
    Diff(&'a Path, &'a Path),
}

/// `--restore` for a workspace, so it comes back even with
/// `restore_previous_session` off.
pub fn direct(
    program: String,
    flags: Flags<'_>,
    launch: Direct<'_>,
    cwd: &Path,
) -> Option<ResumeCommand> {
    let mut argv = vec![program];
    argv.extend(flags.to_args()?);
    match launch {
        Direct::Workspace => argv.push("--restore".to_string()),
        Direct::Files { simple, files } => {
            if simple {
                argv.push("--simple".to_string());
            }
            for file in files {
                argv.push(std::path::absolute(file).ok()?.to_str()?.to_string());
            }
        }
        Direct::Diff(left, right) => {
            argv.push("--diff".to_string());
            argv.push(left.to_str()?.to_string());
            argv.push(right.to_str()?.to_string());
        }
    }
    Some(ResumeCommand {
        argv,
        cwd: Some(std::path::absolute(cwd).ok()?),
    })
}

/// A daemon client: rejoins the daemon if it outlived the terminal, else
/// starts one. `shared` is the auto-attach daemon, which a bare `fresh`
/// reaches; with flags it is reached as `fresh -a`.
pub fn attach(
    program: String,
    flags: Flags<'_>,
    session: Option<&str>,
    shared: bool,
    cwd: &Path,
) -> Option<ResumeCommand> {
    let mut argv = vec![program];
    let flags = flags.to_args()?;
    if !(shared && flags.is_empty()) {
        argv.extend(flags);
        argv.push("-a".to_string());
        if let Some(name) = session.filter(|_| !shared) {
            argv.push(name.to_string());
        }
    }
    Some(ResumeCommand {
        argv,
        cwd: Some(cwd.to_path_buf()),
    })
}

/// `editor.resume_in_terminal` for a daemon client, which builds no editor
/// of its own. An unreadable config means the default (on).
pub fn enabled(config_path: Option<&Path>, working_dir: &Path) -> bool {
    use crate::config::Config;
    let config = match config_path {
        Some(path) => Config::load_from_file(path).ok(),
        None => crate::config_io::DirectoryContext::from_system()
            .ok()
            .map(|dir_context| Config::load_with_layers(&dir_context, working_dir)),
    };
    config.is_none_or(|c| c.editor.resume_in_terminal)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn argv(cmd: Option<ResumeCommand>) -> Vec<String> {
        cmd.expect("a command").argv
    }

    fn strs(v: &[&str]) -> Vec<String> {
        v.iter().map(|s| s.to_string()).collect()
    }

    /// A path as the launch command writes it: absolute on this host.
    fn abs(p: &str) -> String {
        std::path::absolute(p)
            .unwrap()
            .to_str()
            .unwrap()
            .to_string()
    }

    #[test]
    fn a_workspace_restores_with_its_flags() {
        let flags = Flags {
            config: Some(Path::new("/etc/fresh.json")),
            locale: Some("de"),
            no_init: true,
            ..Flags::default()
        };
        let cmd = direct("fresh".into(), flags, Direct::Workspace, Path::new("/p")).unwrap();
        assert_eq!(
            cmd.argv,
            strs(&[
                "fresh",
                "--config",
                &abs("/etc/fresh.json"),
                "--locale",
                "de",
                "--no-init",
                "--restore"
            ])
        );
        assert_eq!(cmd.cwd, Some(PathBuf::from(abs("/p"))));
    }

    #[test]
    fn safe_implies_the_plugin_and_init_switches() {
        let flags = Flags {
            safe: true,
            no_plugins: true,
            no_init: true,
            ..Flags::default()
        };
        assert_eq!(
            argv(direct(
                "fresh".into(),
                flags,
                Direct::Workspace,
                Path::new("/p")
            )),
            strs(&["fresh", "--safe", "--restore"])
        );
    }

    #[test]
    fn files_and_diffs_come_back_the_same() {
        let files = [PathBuf::from("/p/a.rs"), PathBuf::from("/p/b.rs")];
        let launch = Direct::Files {
            simple: true,
            files: &files,
        };
        assert_eq!(
            argv(direct(
                "fresh".into(),
                Flags::default(),
                launch,
                Path::new("/p")
            )),
            strs(&["fresh", "--simple", &abs("/p/a.rs"), &abs("/p/b.rs")])
        );
        let diff = Direct::Diff(Path::new("/l"), Path::new("/r"));
        assert_eq!(
            argv(direct(
                "fresh".into(),
                Flags::default(),
                diff,
                Path::new("/p")
            )),
            strs(&["fresh", "--diff", "/l", "/r"])
        );
    }

    #[test]
    fn daemon_clients_reattach() {
        let cwd = Path::new("/p");
        let attach_argv =
            |flags, session, shared| argv(attach("fresh".into(), flags, session, shared, cwd));
        assert_eq!(attach_argv(Flags::default(), None, true), strs(&["fresh"]));
        let locale = Flags {
            locale: Some("ja"),
            ..Flags::default()
        };
        assert_eq!(
            attach_argv(locale, None, true),
            strs(&["fresh", "--locale", "ja", "-a"])
        );
        assert_eq!(
            attach_argv(Flags::default(), None, false),
            strs(&["fresh", "-a"])
        );
        assert_eq!(
            attach_argv(Flags::default(), Some("work"), false),
            strs(&["fresh", "-a", "work"])
        );
    }
}
