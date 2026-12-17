//! The plugin APIs `typesetMeasure` and `typesetRender`: the typesetter
//! (`services::typeset`) run for a plugin, off the editor's thread.

use super::Editor;
use fresh_core::api::JsCallbackId;

impl Editor {
    /// Handle `typesetMeasure` and `typesetRender`: the work (shaping a
    /// document's text, writing its PDF) runs on a blocking worker and comes
    /// back as a `PluginCallbackResult`, so the editor doesn't wait on it.
    pub(super) fn handle_typeset(
        &mut self,
        call: TypesetCall,
        request: serde_json::Value,
        callback_id: JsCallbackId,
    ) {
        let work = move || -> Result<String, String> {
            #[cfg(feature = "pdf-export")]
            {
                use crate::services::typeset;
                let bad = |e: serde_json::Error| format!("a malformed request: {e}");
                let json = match call {
                    TypesetCall::Measure => {
                        let req = serde_json::from_value(request).map_err(bad)?;
                        serde_json::to_string(&typeset::measure(&req)?)
                    }
                    TypesetCall::Render => {
                        let req = serde_json::from_value(request).map_err(bad)?;
                        serde_json::to_string(&typeset::render(&req)?)
                    }
                };
                json.map_err(|e| e.to_string())
            }
            #[cfg(not(feature = "pdf-export"))]
            {
                let _ = (call, request);
                Err("this build of Fresh has no typesetter (the pdf-export feature)".to_string())
            }
        };
        match (&self.tokio_runtime, &self.async_bridge) {
            (Some(runtime), Some(bridge)) => {
                let sender = bridge.sender();
                let request_id = callback_id.as_u64();
                runtime.spawn_blocking(move || {
                    #[allow(clippy::let_underscore_must_use)] // the editor is gone
                    let _ = sender.send(
                        crate::services::async_bridge::AsyncMessage::PluginCallbackResult {
                            request_id,
                            result: work(),
                        },
                    );
                });
            }
            _ => {
                let plugins = self.plugin_manager.read().unwrap();
                match work() {
                    Ok(json) => plugins.resolve_callback(callback_id, json),
                    Err(e) => plugins.reject_callback(callback_id, e),
                }
            }
        }
    }
}

/// Which of the typesetter's calls a plugin made.
#[derive(Debug, Clone, Copy)]
pub(crate) enum TypesetCall {
    /// `typesetMeasure`.
    Measure,
    /// `typesetRender`.
    Render,
}
