//! Where the editor's plugins are: the folders it loads them from, in
//! order. The editor loads every plugin there; the workspace server gives
//! the same plugins to a client that runs them itself (`plugins.list`).

use std::path::{Path, PathBuf};

/// The plugin folders, in load order: the bundled plugins (when
/// `embedded`, the build embeds them), the user's own
/// (`<config>/plugins`), each package-manager package
/// (`<config>/plugins/packages/*`, hidden ones left out), then the
/// installed bundles' plugin folders (`bundle_plugin_dirs`, from
/// [`crate::services::packages::scan_installed_packages`]).
pub fn plugin_dirs(
    config_dir: &Path,
    bundle_plugin_dirs: &[PathBuf],
    #[cfg_attr(not(feature = "embed-plugins"), allow(unused_variables))] embedded: bool,
) -> Vec<PathBuf> {
    let mut dirs: Vec<PathBuf> = vec![];

    #[cfg(feature = "embed-plugins")]
    if embedded {
        if let Some(embedded_dir) = crate::services::plugins::embedded::get_embedded_plugins_dir() {
            tracing::info!("Using embedded plugins from: {:?}", embedded_dir);
            dirs.push(embedded_dir.clone());
        }
    }

    let user_plugins_dir = config_dir.join("plugins");
    if user_plugins_dir.exists() && !dirs.contains(&user_plugins_dir) {
        tracing::info!("Found user plugins directory: {:?}", user_plugins_dir);
        dirs.push(user_plugins_dir);
    }

    let packages_dir = config_dir.join("plugins").join("packages");
    if let Ok(entries) = std::fs::read_dir(&packages_dir) {
        for entry in entries.flatten() {
            let path = entry.path();
            let visible = path
                .file_name()
                .and_then(|n| n.to_str())
                .is_some_and(|n| !n.starts_with('.'));
            if path.is_dir() && visible {
                tracing::info!("Found package manager plugin: {:?}", path);
                dirs.push(path);
            }
        }
    }

    for dir in bundle_plugin_dirs {
        tracing::info!("Found bundle plugin directory: {:?}", dir);
        dirs.push(dir.clone());
    }
    dirs
}
