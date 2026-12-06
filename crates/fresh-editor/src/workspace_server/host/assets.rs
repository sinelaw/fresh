//! The web client's own files: embedded in the binary by `build.rs` (the
//! `web` feature), or read from `FRESH_WEB_CLIENT` (a folder, e.g.
//! `crates/fresh-editor/web-client/app`) while developing the client. These
//! are this program's files, on this machine, not a workspace's, so they are
//! the one read that does not go through an authority. Without the `web`
//! feature there are none.

use std::path::PathBuf;

#[cfg(feature = "web")]
mod built {
    include!(concat!(env!("OUT_DIR"), "/web_client_assets.rs"));
    include!(concat!(env!("OUT_DIR"), "/highlight_wasm.rs"));
}
#[cfg(feature = "web")]
pub use built::{ASSETS, HIGHLIGHT_WASM};

#[cfg(not(feature = "web"))]
pub static ASSETS: &[(&str, &[u8])] = &[];
#[cfg(not(feature = "web"))]
pub static HIGHLIGHT_WASM: &[u8] = &[];

/// The folder to read the client's files from instead, when set.
fn dev_dir() -> Option<std::ffi::OsString> {
    std::env::var_os("FRESH_WEB_CLIENT")
}

pub fn content_type(path: &str) -> &'static str {
    match path.rsplit('.').next() {
        Some("html") => "text/html; charset=utf-8",
        Some("js") => "text/javascript; charset=utf-8",
        Some("css") => "text/css; charset=utf-8",
        Some("json") => "application/json",
        Some("svg") => "image/svg+xml",
        Some("png") => "image/png",
        Some("jpg" | "jpeg") => "image/jpeg",
        Some("gif") => "image/gif",
        Some("webp") => "image/webp",
        Some("woff2") => "font/woff2",
        Some("woff") => "font/woff",
        Some("ttf") => "font/ttf",
        Some("otf") => "font/otf",
        _ => "application/octet-stream",
    }
}

/// One of the web client's own files: embedded in the binary, or read from
/// `FRESH_WEB_CLIENT` while developing the client. These are this program's
/// files, on this machine, not the workspace's, so they are the one read that
/// does not go through the authority.
pub fn asset(path: &str) -> Option<Vec<u8>> {
    if let Some(dir) = dev_dir() {
        let p = PathBuf::from(dir).join(path);
        if !p.components().any(|c| c.as_os_str() == "..") {
            return std::fs::read(p).ok();
        }
    }
    ASSETS
        .iter()
        .find(|(p, _)| *p == path)
        .map(|(_, b)| b.to_vec())
}

/// The names directly inside one of the client's own folders ("skins").
pub fn asset_children(dir: &str) -> Vec<String> {
    if let Some(root) = dev_dir() {
        let mut names: Vec<String> = std::fs::read_dir(PathBuf::from(root).join(dir))
            .map(|r| {
                r.flatten()
                    .map(|e| e.file_name().to_string_lossy().into_owned())
                    .collect()
            })
            .unwrap_or_default();
        names.sort();
        return names;
    }
    let prefix = format!("{dir}/");
    let mut names: Vec<String> = ASSETS
        .iter()
        .filter_map(|(p, _)| {
            p.strip_prefix(&prefix)?
                .split('/')
                .next()
                .map(str::to_string)
        })
        .collect();
    names.sort();
    names.dedup();
    names
}
