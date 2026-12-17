//! `typeset.measure` and `typeset.render`: the typesetter
//! (`services::typeset`) run for a web client's plugin, in the server's
//! fonts (its `typesetMeasure` and `typesetRender`).

use crate::workspace_server::host::error::{err, Code};
use anyhow::Result;
#[cfg(feature = "pdf-export")]
use serde_json::json;
use serde_json::Value;

/// Which of the typesetter's calls a client made.
#[derive(Clone, Copy)]
pub enum Op {
    Measure,
    Render,
}

/// The typesetter's answer to `request`, as the editor gives a plugin
/// (`typesetMeasure`, `typesetRender`).
pub fn call(op: Op, request: Value) -> Result<Value> {
    #[cfg(feature = "pdf-export")]
    {
        use crate::services::typeset as t;
        let bad = |e: serde_json::Error| err(Code::BadRequest, format!("typeset: {e}"));
        let failed = |e: String| err(Code::Failed, e);
        Ok(match op {
            Op::Measure => {
                let req = serde_json::from_value(request).map_err(bad)?;
                json!(t::measure(&req).map_err(failed)?)
            }
            Op::Render => {
                let req = serde_json::from_value(request).map_err(bad)?;
                json!(t::render(&req).map_err(failed)?)
            }
        })
    }
    #[cfg(not(feature = "pdf-export"))]
    {
        let _ = (op, request);
        Err(err(
            Code::Failed,
            "this build of Fresh has no typesetter (the pdf-export feature)".to_string(),
        ))
    }
}
