//! Where the editor's plugins are: the places it loads them from, in
//! order. The editor loads every plugin there; the workspace server gives
//! the same plugins to a client that runs them itself (`plugins.list`).

use std::path::Path;

use fresh_core::plugin_source::PluginSource;

/// The plugin sources, in load order: the bundled plugins (when
/// `embedded`, the build embeds them), the user's own (`<config>/plugins`),
/// then the installed packages' plugins (`plugin_packages`, from
/// [`crate::services::packages::scan_installed_packages`]: each plugin
/// package's entry, then each bundle's).
pub fn plugin_sources(
    config_dir: &Path,
    plugin_packages: &[PluginSource],
    #[cfg_attr(not(feature = "embed-plugins"), allow(unused_variables))] embedded: bool,
) -> Vec<PluginSource> {
    let mut sources: Vec<PluginSource> = vec![];

    #[cfg(feature = "embed-plugins")]
    if embedded {
        if let Some(embedded_dir) = crate::services::plugins::embedded::get_embedded_plugins_dir() {
            tracing::info!("Using embedded plugins from: {:?}", embedded_dir);
            sources.push(PluginSource::Folder(embedded_dir.clone()));
        }
    }

    let user_plugins_dir = config_dir.join("plugins");
    if user_plugins_dir.exists() {
        tracing::info!("Found user plugins directory: {:?}", user_plugins_dir);
        sources.push(PluginSource::Folder(user_plugins_dir));
    }

    for source in plugin_packages {
        tracing::info!("Found plugin package: {:?}", source);
        sources.push(source.clone());
    }
    sources
}

/// The folder of the installed package `path` is an entry of, if it is one
/// (by the same scan the editor loads packages from), for loading that one
/// file later: when a disabled plugin is enabled, or a plugin file is loaded
/// by hand.
/// Files are compared resolved, so a package symlinked into
/// `plugins/packages/` is found by either path.
pub fn package_dir_of_entry(config_dir: &Path, path: &Path) -> Option<std::path::PathBuf> {
    let resolve = |p: &Path| std::fs::canonicalize(p).unwrap_or_else(|_| p.to_path_buf());
    let target = resolve(path);
    crate::services::packages::scan_installed_packages(config_dir)
        .plugin_packages
        .into_iter()
        .find_map(|source| match source {
            PluginSource::Package { dir, entries }
                if entries.iter().any(|e| resolve(e) == target) =>
            {
                Some(dir)
            }
            _ => None,
        })
}
