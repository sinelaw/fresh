//! `plugins.list`: the editor's plugins, for a client that runs them
//! itself (the web client). They are the plugins the editor loads, from the
//! same places ([`crate::services::plugins::dirs::plugin_sources`]), enabled
//! and ordered as the editor's configuration has them, each compiled to one
//! script by the editor's own preparation
//! ([`fresh_plugin_runtime::thread::prepare_source`]), with its strings in the
//! editor's locale.

use crate::config::Config;
use crate::config_io::DirectoryContext;
use crate::workspace_server::protocol::msg;

/// Every enabled plugin, in the order the editor loads them, and why any
/// could not be prepared.
#[cfg(feature = "plugins")]
pub fn list(dirs: &DirectoryContext, config: &Config, file_launch: bool) -> msg::Plugins {
    use fresh_plugin_runtime::thread::prepare_source;

    let packages = crate::services::packages::scan_installed_packages(&dirs.config_dir);
    let locale = fresh_i18n::locale();
    let mut plugins = Vec::new();
    let mut errors = Vec::new();
    let plugin_sources = crate::services::plugins::dirs::plugin_sources(
        &dirs.config_dir,
        &packages.plugin_packages,
        true,
    );
    let manifests =
        crate::services::plugins::manifest::read_manifests(&plugin_sources, &config.plugins);
    let remembered = crate::app::chrome::dock::read_dock_chrome_state(
        &fresh_editor_core::model::filesystem::StdFileSystem,
        &dirs.data_dir,
    );
    let dock_open = crate::app::chrome::dock::dock_at_start(
        &manifests,
        &config.plugins,
        remembered.open,
        file_launch,
    )
    .is_some_and(|d| d.open);
    for source in &plugin_sources {
        let prepared = prepare_source(source, &config.plugins);
        errors.extend(prepared.errors);
        plugins.extend(prepared.plugins.into_iter().map(|p| {
            let strings = p
                .i18n
                .as_ref()
                .and_then(|all| fresh_i18n::strings_in_locale(all, &locale))
                .map(|m| m.iter().map(|(k, v)| (k.clone(), v.clone())).collect())
                .unwrap_or_default();
            msg::PluginSource {
                name: p.name,
                js: p.js_code,
                strings,
            }
        }));
    }
    msg::Plugins {
        plugins,
        errors,
        data_dir: dirs.data_dir.to_string_lossy().into_owned(),
        home_dir: home_dir(dirs),
        dock_open,
        locale,
    }
}

/// The home folder as the editor's plugins are told it (`""`: none).
fn home_dir(dirs: &DirectoryContext) -> String {
    dirs.home_dir
        .as_ref()
        .map(|h| h.to_string_lossy().into_owned())
        .unwrap_or_default()
}

/// An editor built without plugins has none to give.
#[cfg(not(feature = "plugins"))]
pub fn list(dirs: &DirectoryContext, _config: &Config, _file_launch: bool) -> msg::Plugins {
    msg::Plugins {
        plugins: Vec::new(),
        errors: Vec::new(),
        data_dir: dirs.data_dir.to_string_lossy().into_owned(),
        home_dir: home_dir(dirs),
        dock_open: false,
        locale: fresh_i18n::locale(),
    }
}
