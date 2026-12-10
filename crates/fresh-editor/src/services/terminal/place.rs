//! Where a terminal's shell runs, and what its tab is named for it.
//!
//! A terminal's PTY runs one program on this machine. For the local shell
//! that program *is* the shell, so what this machine reads of it (the
//! process in the PTY's foreground, its folder, the console's own title on
//! Windows) describes the shell. A container's or an SSH host's shell is
//! reached through a client on this machine instead (`docker exec`, `ssh`):
//! the PTY's program is that client, and all this machine reads of it is
//! the client. [`ShellPlace`] says which of the two a terminal is, so that
//! what describes the client is never shown as if it described the shell.

use serde::{Deserialize, Serialize};

/// Where a terminal's shell runs, relative to the program its PTY runs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ShellPlace {
    /// On this machine: the PTY's program is the shell (or the program the
    /// terminal was opened to run).
    Here,
    /// Elsewhere, reached through a client program on this machine.
    Relayed(Relay),
}

/// A shell elsewhere and the client on this machine that reaches it.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Relay {
    /// Where the shell runs, as the user knows it (the authority's
    /// [`place_name`](crate::services::authority::Authority::place_name),
    /// e.g. a dev container's name or its short id).
    pub place: String,
    /// The client program the PTY runs, as it was named (e.g. `docker`).
    pub client: String,
}

impl Relay {
    /// The shell at `place`, reached by running `client`. A place with no
    /// name is named for its client.
    pub fn new(place: &str, client: &str) -> Self {
        let place = place.trim();
        Relay {
            place: if place.is_empty() {
                program_name(client).to_string()
            } else {
                place.to_string()
            },
            client: client.to_string(),
        }
    }

    /// Whether `title` is the client's console title: on Windows a console
    /// is titled with the path of the program it started until a program
    /// sets another, so a relayed shell that sets none would show the
    /// client's path (`C:\…\docker.exe`) as its title.
    fn is_client_title(&self, title: &str) -> bool {
        program_name(title.trim()).eq_ignore_ascii_case(program_name(&self.client))
    }
}

/// The name of the program `path` names: its last component (either
/// separator, as a Windows path may be read anywhere), less `.exe`.
fn program_name(path: &str) -> &str {
    let file = path.rsplit(['/', '\\']).next().unwrap_or(path);
    match file.len().checked_sub(4) {
        Some(stem) if file.is_char_boundary(stem) && file[stem..].eq_ignore_ascii_case(".exe") => {
            &file[..stem]
        }
        _ => file,
    }
}

impl ShellPlace {
    /// The place of the shell a terminal runs through `client` (its
    /// wrapper's command): elsewhere when the wrapper reaches another host
    /// (`relays`, a wrapper that manages its own folder: `docker exec -w`,
    /// `ssh`), named `place` (the authority's label).
    pub fn of(relays: bool, client: &str, place: &str) -> Self {
        if relays {
            ShellPlace::Relayed(Relay::new(place, client))
        } else {
            ShellPlace::Here
        }
    }

    /// Whether the shell runs on this machine.
    pub fn is_here(&self) -> bool {
        matches!(self, ShellPlace::Here)
    }

    /// The relay, for a shell elsewhere.
    pub fn relay(&self) -> Option<&Relay> {
        match self {
            ShellPlace::Here => None,
            ShellPlace::Relayed(r) => Some(r),
        }
    }

    /// The terminal's tab title (`None` when nothing is known).
    ///
    /// For a shell here: what runs, the program in the PTY's foreground
    /// (`foreground`), then the title its program set (`osc`, sanitized),
    /// e.g. `python3 — root@host: ~/proj`.
    ///
    /// For a shell elsewhere: its place in brackets, then the title its
    /// program set, e.g. `[my-app] vscode@4b7bc0bf6396: /bin/bash`. This
    /// machine knows nothing of what runs there (`foreground` is not read),
    /// and a title that is only the client's console title is dropped.
    pub fn tab_title(&self, foreground: Option<&str>, osc: Option<&str>) -> Option<String> {
        match self {
            ShellPlace::Here => combine_terminal_title(foreground, osc),
            ShellPlace::Relayed(r) => {
                let place = format!("[{}]", r.place);
                Some(match osc.filter(|t| !r.is_client_title(t)) {
                    Some(title) => format!("{place} {title}"),
                    None => place,
                })
            }
        }
    }
}

/// Combine what runs with the program's OSC title into one tab label. What
/// runs leads (short, answers "what's running"); the OSC title follows as
/// context, e.g. `python3 — root@host: ~/proj`.
///
/// Returns `None` only when both are absent, so the caller falls back to the
/// default name. When the OSC title already names what runs (e.g. vim's
/// `file - VIM`), it isn't prepended again to avoid `vim — … VIM`.
fn combine_terminal_title(pty: Option<&str>, osc: Option<&str>) -> Option<String> {
    match (pty, osc) {
        (Some(p), Some(o)) => {
            if o.to_lowercase().contains(&p.to_lowercase()) {
                Some(o.to_string())
            } else {
                Some(format!("{p} \u{2014} {o}"))
            }
        }
        (Some(p), None) => Some(p.to_string()),
        (None, Some(o)) => Some(o.to_string()),
        (None, None) => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn container() -> ShellPlace {
        ShellPlace::of(true, "docker", "Container: 0123456789ab")
    }

    #[test]
    fn a_local_shell_is_named_for_what_runs_and_its_title() {
        let here = ShellPlace::of(false, "/bin/bash", "");
        assert_eq!(
            here.tab_title(Some("python3"), Some("root@host: ~/proj"))
                .as_deref(),
            Some("python3 \u{2014} root@host: ~/proj")
        );
        assert_eq!(here.tab_title(Some("bash"), None).as_deref(), Some("bash"));
        assert_eq!(here.tab_title(None, Some("t")).as_deref(), Some("t"));
        assert_eq!(here.tab_title(None, None), None);
    }

    #[test]
    fn a_title_that_names_what_runs_is_not_prefixed_with_it() {
        assert_eq!(
            ShellPlace::Here
                .tab_title(Some("vim"), Some("main.rs - VIM"))
                .as_deref(),
            Some("main.rs - VIM")
        );
    }

    #[test]
    fn a_relayed_shell_is_named_for_its_place_not_the_client_running_here() {
        // The client in the foreground (`docker` on Linux) is not what runs.
        assert_eq!(
            container().tab_title(Some("docker"), None).as_deref(),
            Some("[Container: 0123456789ab]")
        );
        assert_eq!(
            container()
                .tab_title(Some("docker"), Some("vscode@28581b0e6b44: /bin/bash"))
                .as_deref(),
            Some("[Container: 0123456789ab] vscode@28581b0e6b44: /bin/bash")
        );
    }

    #[test]
    fn the_clients_console_title_is_not_a_relayed_shells_title() {
        for title in [
            r"C:\Program Files\Docker\Docker\resources\bin\docker.exe",
            r"c:\program files\docker\docker\resources\bin\DOCKER.EXE",
            "/usr/bin/docker",
            "docker",
        ] {
            assert_eq!(
                container().tab_title(None, Some(title)).as_deref(),
                Some("[Container: 0123456789ab]"),
                "{title}"
            );
        }
        // A program in the container named otherwise keeps its title.
        assert_eq!(
            container()
                .tab_title(None, Some(r"C:\Windows\system32\bash.exe"))
                .as_deref(),
            Some("[Container: 0123456789ab] C:\\Windows\\system32\\bash.exe")
        );
        // The client named by its path is matched by its name.
        let ssh = ShellPlace::of(true, r"C:\Windows\System32\OpenSSH\ssh.exe", "me@box");
        assert_eq!(
            ssh.tab_title(None, Some(r"C:\WINDOWS\System32\OpenSSH\ssh.exe"))
                .as_deref(),
            Some("[me@box]")
        );
    }

    #[test]
    fn a_place_with_no_name_is_named_for_its_client() {
        assert_eq!(
            ShellPlace::of(true, "/usr/bin/ssh", " ")
                .tab_title(None, None)
                .as_deref(),
            Some("[ssh]")
        );
    }

    #[test]
    fn a_program_is_named_by_its_file_less_exe() {
        assert_eq!(program_name(r"C:\a b\docker.exe"), "docker");
        assert_eq!(program_name("/usr/bin/docker"), "docker");
        assert_eq!(program_name("docker"), "docker");
        assert_eq!(program_name(".exe"), "");
        assert_eq!(program_name("é.exe"), "é");
    }
}
