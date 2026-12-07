//! Launches the real-editor web bridge for the assembled `web-ui/` page (no mocks).
//!
//!   cargo run -p fresh-editor --example webui_server -- [--config PATH] [ADDR] [FILES...]
//!
//! e.g.  cargo run -p fresh-editor --example webui_server -- 127.0.0.1:8137 src/lib.rs
//! then open http://127.0.0.1:8137 — the browser frontend is driven by a real
//! `Editor`; keystrokes go through `Editor::handle_key`.

use std::path::PathBuf;

fn main() -> anyhow::Result<()> {
    let mut args: Vec<String> = std::env::args().skip(1).collect();
    // `--config PATH`, as `fresh --config` takes it.
    let config_file = match args.iter().position(|a| a == "--config") {
        Some(i) if i + 1 < args.len() => {
            let path = PathBuf::from(args.remove(i + 1));
            args.remove(i);
            Some(path)
        }
        Some(_) => anyhow::bail!("--config needs a path"),
        None => None,
    };
    let mut args = args.into_iter();
    let addr = args.next().unwrap_or_else(|| "127.0.0.1:8137".to_string());
    let files: Vec<PathBuf> = args.map(PathBuf::from).collect();
    fresh::webui::run(&addr, &files, config_file.as_deref())
}
