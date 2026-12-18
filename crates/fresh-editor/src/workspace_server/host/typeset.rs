//! `typeset.measure`, `typeset.render` and `typeset.fonts`: the typesetter
//! (`services::typeset`) run for a web client's plugin, in the server's
//! fonts (its `typesetMeasure`, `typesetRender` and `typesetFonts`).

use crate::workspace_server::host::error::{err, Code};
use anyhow::Result;
use serde_json::{json, Value};
use std::path::Path;

/// Which of the typesetter's calls a client made.
#[derive(Clone, Copy)]
pub enum Op {
    Measure,
    Render,
    Fonts,
}

/// The typesetter's answer to `request`, as the editor gives a plugin
/// (`typesetMeasure`, `typesetRender`, `typesetFonts`); Fresh's own fonts
/// are in `config_dir`.
#[cfg(feature = "pdf-export")]
pub fn call(op: Op, request: Value, config_dir: &Path) -> Result<Value> {
    use crate::services::typeset as t;
    let bad = |e: serde_json::Error| err(Code::BadRequest, format!("typeset: {e}"));
    let failed = |e: String| err(Code::Failed, e);
    let font_dir = t::own_font_dir(config_dir);
    Ok(match op {
        Op::Measure => {
            let req = serde_json::from_value(request).map_err(bad)?;
            json!(t::measure(&req, &font_dir).map_err(failed)?)
        }
        Op::Render => {
            let req = serde_json::from_value(request).map_err(bad)?;
            json!(t::render(&req).map_err(failed)?)
        }
        Op::Fonts => json!(t::font_list(&font_dir).map_err(failed)?),
    })
}

/// Without the typesetter: no fonts to list, and it says so; the other
/// calls fail.
#[cfg(not(feature = "pdf-export"))]
pub fn call(op: Op, request: Value, config_dir: &Path) -> Result<Value> {
    let _ = (request, config_dir);
    match op {
        Op::Fonts => Ok(json!(
            fresh_core::typeset::TypesetFontList::without_typesetter()
        )),
        Op::Measure | Op::Render => Err(err(
            Code::Failed,
            fresh_core::typeset::NO_TYPESETTER.to_string(),
        )),
    }
}
