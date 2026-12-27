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
//! The label matters, and is required rather than defaulted. An authority with
//! an empty `display_label` and a local filesystem is *named* `local`, and
//! `set_boot_authority` keys a workspace by `(name, filesystem, root)` — so an
//! unlabelled stand-in is adopted onto the window's existing local workspace
//! and its authority handed straight back, leaving the test silently measuring
//! a local window. A real SSH authority is told apart by its remote
//! filesystem, which this one cannot have; the label stands in for that. (It
//! is also why a plugin cannot read this fact off `getAuthorityLabel()`:
//! `Authority::ssh` leaves the label empty.)

use fresh::services::authority::{
    Authority, AuthorityPayload, Connection, FilesystemSpec, SpawnerSpec, TerminalWrapperSpec,
};
use fresh::services::env_provider::EnvProvider;
use fresh::services::workspace_trust::WorkspaceTrust;
use std::sync::Arc;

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

/// [`relaying_payload`], built into an authority.
pub fn relaying_authority(label: &str, args: &[&str]) -> Authority {
    Authority::from_plugin_payload(
        relaying_payload(label, args),
        Arc::new(WorkspaceTrust::permissive()),
        Arc::new(EnvProvider::inactive()),
    )
    .expect("a local-backed payload is valid")
}

/// Install [`relaying_authority`] as the editor's backend, as attaching to a
/// remote workspace does.
pub fn attach_relaying_authority(editor: &mut fresh::app::Editor, label: &str, args: &[&str]) {
    editor.set_boot_authority(Arc::new(Connection::plain(relaying_authority(label, args))));
}
