//! `Image` — reserves a rectangle for a picture the host paints.

use fresh_core::api::WidgetSpec;

use super::WidgetImpl;

pub struct Image;

impl WidgetImpl for Image {
    fn box_meta(&self, _spec: &WidgetSpec) -> super::BoxMeta {
        super::BoxMeta::plain("image")
    }
}
