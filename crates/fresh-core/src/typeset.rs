//! What a plugin hands the editor's typesetter, and what it gets back: the
//! `typesetMeasure`, `typesetRender` and `typesetFonts` plugin APIs.
//!
//! The work is split as a typesetter splits it. The plugin lays the page
//! out: where each line breaks, where each page and column ends, what goes
//! in which margin. The editor does what needs the system's fonts: it
//! shapes the plugin's text into glyphs and tells where lines may break
//! (`typesetMeasure`), and it writes the laid-out pages as a PDF, or draws
//! one of them as a picture (`typesetRender`).
//!
//! Lengths are in points (1/72 inch) on a page, from its top-left corner;
//! a glyph's advance and offsets are in ems of its run's size. Colors are
//! six hex digits.

use crate::TS;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;

/// A glyph: its id in its font, its advance, its x and y offsets (ems, y
/// up), and its cluster: the byte, in its run's `text`, its characters
/// start at.
pub type TypesetGlyph = (u16, f32, f32, f32, u32);

/// A face a paragraph's text is set in: the first of `families` that is
/// installed, at `weight` (400 regular, 700 bold) and slant; characters it
/// has no glyph for in the next family that has, then in any installed
/// font that has. `features` are OpenType features on for it, by tag
/// (`"smcp"` for small capitals).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetStyle {
    pub families: Vec<String>,
    #[serde(default)]
    #[ts(optional)]
    pub weight: Option<u16>,
    #[serde(default)]
    #[ts(optional)]
    pub italic: Option<bool>,
    #[serde(default)]
    #[ts(optional)]
    pub features: Option<Vec<String>>,
}

/// Text in one of the request's styles.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetSpan {
    pub text: String,
    pub style: String,
}

/// A paragraph to measure: its spans, its language (a two-letter code:
/// which words hyphenate, and where), its direction (`"ltr"`, `"rtl"`, or
/// `""` for its first strong letter's), and whether its words are
/// hyphenated at all.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetParagraph {
    pub spans: Vec<TypesetSpan>,
    #[serde(default)]
    #[ts(optional)]
    pub lang: Option<String>,
    #[serde(default)]
    #[ts(optional)]
    pub dir: Option<String>,
    #[serde(default)]
    #[ts(optional)]
    pub hyphenate: Option<bool>,
}

/// `typesetMeasure`'s request: the styles its paragraphs name, the
/// paragraphs, and images whose size in pixels is wanted (`data:` URLs or
/// files on this computer).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetMeasureRequest {
    #[ts(type = "Record<string, TypesetStyle>")]
    pub styles: HashMap<String, TypesetStyle>,
    pub paragraphs: Vec<TypesetParagraph>,
    #[serde(default)]
    #[ts(optional)]
    pub images: Option<Vec<String>>,
    /// Also say which file each font is (the answer's `files`):
    /// for a page that carries the fonts its text was set in.
    #[serde(default)]
    #[ts(optional)]
    pub files: Option<bool>,
}

/// The file a font a run is set in comes from, for a page that embeds it:
/// its path, its family, weight and slant, whether it is a variable font
/// (one file for every weight), whether the file holds other faces too (a
/// collection, which a page can't take), and whether its licence lets it be
/// embedded whole (its `OS/2` embedding bits).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetFontFile {
    pub path: String,
    pub family: String,
    pub weight: u16,
    pub italic: bool,
    pub variable: bool,
    pub collection: bool,
    pub embeddable: bool,
}

/// A shaped piece of a paragraph: one font, one direction level, one span
/// (`span`, its index in the paragraph). `glyphs` are in the order they are
/// drawn, left to right. `hyphen` is the hyphen's glyph in this font and its
/// advance (ems).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetRun {
    pub font: u32,
    pub span: u32,
    pub level: u8,
    pub text: String,
    #[ts(type = "Array<[number, number, number, number, number]>")]
    pub glyphs: Vec<TypesetGlyph>,
    #[ts(type = "[number, number]")]
    pub hyphen: (u16, f32),
}

/// What lies between two places a line may break: its runs, the white space
/// after it (its advance in ems of the last run's font, 0 for none, and its
/// direction level), where it may be hyphenated (a run's index and a byte in
/// that run's text), and whether a line must break after it.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetSegment {
    pub runs: Vec<TypesetRun>,
    pub space: f32,
    pub space_level: u8,
    #[ts(type = "Array<[number, number]>")]
    pub hyphens: Vec<(u32, u32)>,
    pub hard: bool,
}

/// A measured paragraph: whether it reads right to left, and its segments.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetMeasuredParagraph {
    pub rtl: bool,
    pub segments: Vec<TypesetSegment>,
}

/// A font a run is set in, by its index: its name, and its ascent, descent
/// (negative), capital and lower-case heights, in ems; and whether its
/// glyphs are all as wide.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetFont {
    pub name: String,
    pub ascent: f32,
    pub descent: f32,
    pub cap_height: f32,
    pub x_height: f32,
    pub monospace: bool,
}

/// An image's size in pixels.
#[derive(Debug, Clone, Copy, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetImageSize {
    pub width: u32,
    pub height: u32,
}

/// `typesetMeasure`'s answer: the paragraphs measured, every font a run
/// names so far, and each image's size (`null`: it could not be read).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetMeasureResult {
    pub paragraphs: Vec<TypesetMeasuredParagraph>,
    pub fonts: Vec<TypesetFont>,
    pub images: Vec<Option<TypesetImageSize>>,
    /// Each font's file, by the same index as `fonts`, when the request
    /// asked (`files`); null for one not read from a file.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[ts(optional)]
    pub files: Option<Vec<Option<TypesetFontFile>>>,
}

/// Something drawn on a page.
#[derive(Debug, Clone, Serialize, Deserialize, TS)]
#[serde(tag = "t", rename_all = "camelCase")]
#[ts(export)]
pub enum TypesetItem {
    /// Glyphs of one font at `size` points, the first's origin at `x`, `y`
    /// (its baseline): each drawn after the one before it, by its advance.
    /// `text` is the run's text, which a reader copies out of the PDF; `end`
    /// is the byte its glyphs' characters end at (its end when none).
    #[serde(rename_all = "camelCase")]
    Glyphs {
        font: u32,
        size: f32,
        x: f32,
        y: f32,
        color: String,
        text: String,
        #[serde(default)]
        #[ts(optional)]
        end: Option<u32>,
        #[ts(type = "Array<[number, number, number, number, number]>")]
        glyphs: Vec<TypesetGlyph>,
    },
    /// A filled rectangle.
    #[serde(rename_all = "camelCase")]
    Rect {
        x: f32,
        y: f32,
        w: f32,
        h: f32,
        color: String,
    },
    /// The request's image `image`, filling the rectangle.
    #[serde(rename_all = "camelCase")]
    Image {
        x: f32,
        y: f32,
        w: f32,
        h: f32,
        image: u32,
    },
    /// A link over the rectangle: to an address, or with `#name` to the
    /// place an `anchor` of that name marks.
    #[serde(rename_all = "camelCase")]
    Link {
        x: f32,
        y: f32,
        w: f32,
        h: f32,
        href: String,
    },
    /// A place a link may go to, `y` down this page.
    #[serde(rename_all = "camelCase")]
    Anchor { name: String, y: f32 },
}

/// A page: its size, and what is drawn on it, in order.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetPage {
    pub width: f32,
    pub height: f32,
    pub items: Vec<TypesetItem>,
}

/// An entry of the PDF's outline (its bookmarks): a heading's text, its
/// level (1 the top), and where it is (a page, counted from 0, and `y`
/// down it).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetOutlineEntry {
    pub title: String,
    pub level: u8,
    pub page: u32,
    pub y: f32,
}

/// A picture of one page for the preview: page `page` (from 0), `width`
/// pixels wide, written as a PNG to `path` on this computer.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetPreview {
    pub page: u32,
    pub width: u32,
    pub path: String,
}

/// `typesetRender`'s request: the pages; whether to write them as a PDF;
/// a picture of one; the PDF's title, author and language, and outline;
/// and the images `image` items name, by index (`data:` URLs or files on
/// this computer).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetRenderRequest {
    pub pages: Vec<TypesetPage>,
    #[serde(default)]
    #[ts(optional)]
    pub pdf: Option<bool>,
    #[serde(default)]
    #[ts(optional)]
    pub preview: Option<TypesetPreview>,
    #[serde(default)]
    #[ts(optional)]
    pub title: Option<String>,
    #[serde(default)]
    #[ts(optional)]
    pub author: Option<String>,
    #[serde(default)]
    #[ts(optional)]
    pub lang: Option<String>,
    #[serde(default)]
    #[ts(optional)]
    pub outline: Option<Vec<TypesetOutlineEntry>>,
    #[serde(default)]
    #[ts(optional)]
    pub images: Option<Vec<String>>,
}

/// `typesetRender`'s answer: the PDF, base64 (with `pdf`), and the number
/// of pages.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetRenderResult {
    #[ts(optional)]
    pub pdf: Option<String>,
    pub pages: u32,
}

/// A font family the typesetter can set text in.
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetFamily {
    pub name: String,
    /// Its faces are fixed-width.
    pub monospace: bool,
}

/// `typesetFonts`'s answer: the families installed, by name, and the
/// folder of Fresh's own fonts (fonts put there are found as installed
/// ones are, on the next call).
#[derive(Debug, Clone, Default, Serialize, Deserialize, TS)]
#[serde(rename_all = "camelCase")]
#[ts(export, rename_all = "camelCase")]
pub struct TypesetFontList {
    pub families: Vec<TypesetFamily>,
    pub dir: String,
}
