//! `Image` — reserves a rectangle for a picture the host paints; a Tab
//! stop when the plugin asks (the keys that scroll it over its window are
//! the host's, which has the window: `app::panel_host`).

use fresh_core::api::WidgetSpec;

use super::WidgetImpl;

pub struct Image;

impl WidgetImpl for Image {
    fn box_meta(&self, spec: &WidgetSpec) -> super::BoxMeta {
        let mut m = super::BoxMeta::plain("image");
        if let WidgetSpec::Image {
            key: Some(k),
            focusable,
            ..
        } = spec
        {
            if !k.is_empty() {
                m.key = Some(k.clone());
                m.focusable = *focusable;
            }
        }
        m
    }
}
