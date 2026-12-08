//! `Tabs` — a row of tabs, one chosen. A click on a tab fires `select`
//! `{ index }` as the hit records it; the choice is the plugin's, so the
//! kind keeps no state and takes no keys.

use fresh_core::api::WidgetSpec;

use super::WidgetImpl;

pub struct Tabs;

impl WidgetImpl for Tabs {
    fn box_meta(&self, spec: &WidgetSpec) -> super::BoxMeta {
        super::BoxMeta {
            key: spec.key().map(str::to_string),
            ..super::BoxMeta::plain("tabs")
        }
    }
}
