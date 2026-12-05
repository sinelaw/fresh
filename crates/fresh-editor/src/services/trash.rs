//! Moving a file or folder to the trash: the one removal the file explorer
//! performs, in the terminal editor and in the workspace server alike.
//!
//! The system trash for a local filesystem; a trash folder under the home
//! directory for a remote one. There is no recursive delete: one that
//! walked the tree could be pointed at a symlink and walk out of the tree
//! it was asked to remove. Nothing here walks anything: the entry is moved,
//! whole, in one rename, and the user can undo a removal they did not mean.

use crate::model::filesystem::FileSystem;
use fresh_editor_core::model::host_path::AsHostPath;
use std::path::Path;

/// Move `path` on `fs` to the trash.
pub fn trash(fs: &dyn FileSystem, path: &Path) -> std::io::Result<()> {
    if fs.remote_connection_info().is_some() {
        move_to_remote_trash(fs, path)
    } else {
        trash::delete(path).map_err(std::io::Error::other)
    }
}

/// `path` renamed into `~/.local/share/fresh/trash` on the remote host,
/// under a name made unique by the time.
fn move_to_remote_trash(fs: &dyn FileSystem, path: &Path) -> std::io::Result<()> {
    let home = fs.home_dir()?;
    let trash_dir = fs.at(&home).join_rel(".local/share/fresh/trash");
    if !fs.exists(&trash_dir) {
        fs.create_dir_all(&trash_dir)?;
    }

    let file_name = path
        .file_name()
        .unwrap_or_else(|| std::ffi::OsStr::new("unnamed"));
    let timestamp = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_secs())
        .unwrap_or(0);
    let trash_name = format!("{}.{}", file_name.to_string_lossy(), timestamp);
    let trash_path = fs
        .at(&trash_dir)
        .join_name(std::ffi::OsStr::new(&trash_name));

    match fs.rename(path.as_host(), trash_path.as_host_path()) {
        Ok(()) => Ok(()),
        Err(e) => {
            // A trash directory under the remote home only works for paths
            // on the same filesystem as that home: a rename cannot cross a
            // mount point. That is not a corner case — the explorer's
            // cut/paste removes its source this way only *because* a rename
            // already reported `CrossesDevices`, so a second mount is known
            // to be in play.
            //
            // Fall back to a trash directory beside the entry itself, which
            // is on its filesystem by construction. This is what the
            // freedesktop spec does for the same reason, with its
            // `.Trash-$uid` at the mount root; a sibling is simpler and has
            // the same property.
            let Some(parent) = path.parent() else {
                return Err(e);
            };
            let local_trash = fs
                .at(parent.as_host())
                .join_name(std::ffi::OsStr::new(".fresh-trash"));
            if !fs.exists(local_trash.as_host_path()) {
                fs.create_dir_all(local_trash.as_host_path())?;
            }
            let target = local_trash
                .as_host_path()
                .under(fs.style())
                .join_name(std::ffi::OsStr::new(&trash_name));
            fs.rename(path.as_host(), target.as_host_path())
        }
    }
}
