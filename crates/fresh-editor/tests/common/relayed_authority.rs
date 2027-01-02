//! The stand-in backend these tests use for "this window's terminals run on
//! another machine".
//!
//! A second host is not something a test can stand up, so the shape of the
//! thing is what gets installed instead: `manages_cwd` **is** the editor's
//! "this shell is reached through a client on this machine" signal (see
//! `services::terminal::place::ShellPlace`), set by `ssh -t …`,
//! `docker exec -w …` and `kubectl exec` alike, and the editor's decisions
//! about where a terminal runs are taken from it. The command stays a local
//! `sh`, so the child still runs here and can be read back.
//!
//! It is labelled, which a real SSH authority is not (`Authority::ssh` leaves
//! the label empty): a plugin cannot read this fact off
//! `getAuthorityLabel()`.

use fresh::services::authority::{
    AuthorityPayload, FilesystemSpec, SpawnerSpec, TerminalWrapperSpec,
};

/// A payload whose integrated terminal is relayed, running `sh` with `args`.
/// Pass `["-l"]` when the shell's own output does not matter, or
/// `["-c", <script>]` to have it announce something first.
pub fn relaying_payload(label: &str, args: &[&str]) -> AuthorityPayload {
    AuthorityPayload {
        filesystem: FilesystemSpec::Local,
        spawner: SpawnerSpec::Local,
        terminal_wrapper: TerminalWrapperSpec::Explicit {
            command: "sh".to_string(),
            args: args.iter().map(|a| (*a).to_string()).collect(),
            manages_cwd: true,
        },
        display_label: label.to_string(),
        place_name: None,
        path_translation: None,
    }
}

/// Run the active window's programs by [`relaying_payload`], as attaching it
/// to a container does.
pub fn attach_relaying_authority(editor: &mut fresh::app::Editor, label: &str, args: &[&str]) {
    let window = editor.active_window_id();
    editor
        .run_programs_in(&window, Some(relaying_payload(label, args)))
        .expect("the window's files are on this computer");
}
