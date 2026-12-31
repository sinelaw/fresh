use crate::services::async_bridge::LspMessageType;

/// LSP progress information
#[derive(Debug, Clone)]
pub struct LspProgressInfo {
    pub language: String,
    pub title: String,
    pub message: Option<String>,
    pub percentage: Option<u32>,
    /// When `Begin` or the last `Report` was received, used to stop spinning
    /// the status-bar indicator if a server stalls without sending `End`.
    pub last_updated: std::time::Instant,
}

impl LspProgressInfo {
    /// Whether this progress token was updated recently enough to keep
    /// animating the status-bar spinner.
    pub fn is_fresh(&self) -> bool {
        self.last_updated.elapsed() < crate::app::window::Window::LSP_PROGRESS_STALE_AFTER
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lsp_progress_becomes_stale_after_timeout() {
        let recent = LspProgressInfo {
            language: "rust".into(),
            title: "indexing".into(),
            message: None,
            percentage: Some(10),
            last_updated: std::time::Instant::now(),
        };
        assert!(recent.is_fresh());

        if let Some(old_ts) = std::time::Instant::now().checked_sub(
            crate::app::window::Window::LSP_PROGRESS_STALE_AFTER
                + std::time::Duration::from_secs(1),
        ) {
            let stale = LspProgressInfo {
                last_updated: old_ts,
                ..recent
            };
            assert!(!stale.is_fresh());
        }
    }
}

// `LspMenuItem` lives in `fresh_core::api` (re-exported as
// `crate::app::LspMenuItem` for editor-internal use). See its docstring
// there for the full design — it's both the plugin-command payload
// and the internal storage type.
pub use fresh_core::api::LspMenuItem;

/// LSP message entry (for window messages and logs)
#[derive(Debug, Clone)]
#[allow(dead_code)]
pub struct LspMessageEntry {
    pub language: String,
    pub message_type: LspMessageType,
    pub message: String,
    pub timestamp: std::time::Instant,
}
