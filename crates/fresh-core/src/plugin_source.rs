//! Where the editor's plugins come from, as the loader is given them.

use std::path::{Path, PathBuf};

/// One place plugins are loaded from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum PluginSource {
    /// A folder of loose plugins: every `.ts`/`.js` file directly in it is
    /// one (the bundled plugins, the user's `<config>/plugins`).
    Folder(PathBuf),
    /// An installed package: exactly the entry files its `package.json`
    /// names. Any other script in it (a helper a plugin runs, a build
    /// script) is not a plugin.
    Package {
        /// The package's folder, which `getPluginDir()` answers with.
        dir: PathBuf,
        /// The plugin files, in load order.
        entries: Vec<PathBuf>,
    },
}

impl PluginSource {
    /// The package folder, for a package.
    pub fn package_dir(&self) -> Option<&Path> {
        match self {
            PluginSource::Folder(_) => None,
            PluginSource::Package { dir, .. } => Some(dir),
        }
    }

    /// The folder, or the package's folder.
    pub fn dir(&self) -> &Path {
        match self {
            PluginSource::Folder(dir) | PluginSource::Package { dir, .. } => dir,
        }
    }
}
