//! Geometry, layout and the display list.

pub mod arabic_shaping;
pub mod bidi;
pub mod geom;
pub mod glyph;
pub mod layout;
pub mod object;
pub mod paint;
pub mod prim;
pub mod spec;

pub use crate::desc::Sizing;
pub use geom::{distribute, Constraints, Point, Rect, Size};
pub use object::{
    FocusReg, Geom, Hit, HostLeaf, LayerGeom, LayoutCx, LayoutInfo, PlainHost, RenderId,
    RenderObject, ScrollInfo,
};
pub use spec::{CursorSpec, Draw, DrawList, Item, LayoutSpec, ThemeKey};
