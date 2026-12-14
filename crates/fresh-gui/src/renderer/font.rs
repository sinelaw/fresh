//! Fonts, the cell size they make, and which font draws a cell.
//!
//! Each font is scaled so its line height (ascent + descent + line gap)
//! fills the row; its baseline is its ascent below the row's top. The cell
//! is as wide as the narrowest font's advance at that scale (the advance of
//! its `m`, or of its `.notdef` when it has none), rounded down.

use ratatui_core::style::Modifier;
use rustybuzz::Face;

/// A font the grid can draw with.
#[derive(Clone)]
pub struct Font<'a> {
    face: Face<'a>,
    /// The advance of `m` (or `.notdef`), in font units.
    advance: f32,
}

impl<'a> Font<'a> {
    /// The font in `data` (the first face of a collection), or `None` when it
    /// cannot be read.
    pub fn new(data: &'a [u8]) -> Option<Self> {
        let face = Face::from_slice(data, 0)?;
        let m = face.glyph_index('m').unwrap_or_default();
        let advance = f32::from(face.glyph_hor_advance(m).unwrap_or_default());
        Some(Self { face, advance })
    }

    pub(crate) fn face(&self) -> &Face<'a> {
        &self.face
    }

    /// Pixels per font unit in a row `height_px` tall.
    pub(crate) fn scale(&self, height_px: u32) -> f32 {
        height_px as f32 / f32::from(self.face.height()).max(1.0)
    }

    /// The width of a cell drawn with this font in a row `height_px` tall:
    /// its advance at that scale, rounded down.
    pub(crate) fn cell_width(&self, height_px: u32) -> u32 {
        (self.advance * self.scale(height_px)) as u32
    }

    /// The baseline's distance from the row's top, in pixels.
    pub(crate) fn baseline(&self, height_px: u32) -> f32 {
        f32::from(self.face.ascender()) * self.scale(height_px)
    }

    /// Where underline and strike-through go in a row `height_px` tall: the
    /// font's own positions, its thicknesses made a third (underline) and
    /// four fifths (strike-through) thicker, at least a pixel. An underline
    /// that would hang below the row sits on its bottom.
    pub(crate) fn decorations(&self, height_px: u32) -> Decorations {
        let face = &self.face;
        let scale = self.scale(height_px);
        let ascender = f32::from(face.ascender());
        let underline = face.underline_metrics();
        let top = ((ascender - underline.map_or(0.0, |m| f32::from(m.position))) * scale) as u32;
        let thickness =
            (underline.map_or(100.0, |m| f32::from(m.thickness)) * 1.3 * scale).max(1.0) as u32;
        let underline = if top + thickness < height_px {
            (top, top + thickness)
        } else {
            (height_px.saturating_sub(thickness), height_px)
        };
        let strike = face.strikeout_metrics();
        let position = strike.map_or(0, |m| m.position);
        let top = if position > 0 {
            ascender - f32::from(position)
        } else {
            ascender * 0.7
        };
        let top = ((top * scale) as u32).min(height_px.saturating_sub(1));
        let thickness =
            (strike.map_or(100.0, |m| f32::from(m.thickness)) * 1.8 * scale).max(1.0) as u32;
        Decorations {
            underline,
            strike: (top, (top + thickness).min(height_px)),
        }
    }

    /// Whether the font has a glyph for `ch`.
    fn covers(&self, ch: char) -> bool {
        self.face.glyph_index(ch).is_some()
    }
}

/// The rows of pixels, from the row's top (start inclusive, end exclusive),
/// underline and strike-through are drawn in.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Decorations {
    pub underline: (u32, u32),
    pub strike: (u32, u32),
}

/// Which font draws a cell, and what it fakes.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct FontChoice {
    /// Index into the [`FontSet`].
    pub font: u16,
    /// Bold wanted, from a font that is not bold.
    pub fake_bold: bool,
    /// Italic wanted, from a font that is not italic.
    pub fake_italic: bool,
}

/// The fonts, with the row height they are drawn at.
///
/// The first font is the primary: the first regular font tried, and the one
/// a cluster no font covers is drawn with (as its `.notdef` box). The others
/// are fallbacks, tried in the order given, each in the list for its own
/// style (bold, italic, bold italic or regular, from the font's flags).
pub(crate) struct FontSet<'a> {
    fonts: Vec<Font<'a>>,
    regular: Vec<u16>,
    bold: Vec<u16>,
    italic: Vec<u16>,
    bold_italic: Vec<u16>,
    height_px: u32,
}

impl<'a> FontSet<'a> {
    pub fn new(primary: Font<'a>, fallbacks: Vec<Font<'a>>, height_px: u32) -> Self {
        let mut set = Self {
            fonts: vec![primary],
            regular: vec![0],
            bold: Vec::new(),
            italic: Vec::new(),
            bold_italic: Vec::new(),
            height_px: height_px.max(1),
        };
        for font in fallbacks {
            let index = set.fonts.len() as u16;
            let face = font.face();
            let list = match (face.is_bold(), face.is_italic()) {
                (true, true) => &mut set.bold_italic,
                (true, false) => &mut set.bold,
                (false, true) => &mut set.italic,
                (false, false) => &mut set.regular,
            };
            list.push(index);
            set.fonts.push(font);
        }
        set
    }

    pub fn font(&self, index: u16) -> &Font<'a> {
        &self.fonts[usize::from(index)]
    }

    pub fn primary(&self) -> &Font<'a> {
        &self.fonts[0]
    }

    pub fn height_px(&self) -> u32 {
        self.height_px
    }

    /// The cell's width: the narrowest font's (at least 1 pixel).
    pub fn cell_width(&self) -> u32 {
        self.fonts
            .iter()
            .map(|f| f.cell_width(self.height_px))
            .min()
            .unwrap_or(1)
            .max(1)
    }

    /// The font that draws `symbol` in a cell with `modifier`: the first, in
    /// fallback order, that has a glyph for every character of it; failing
    /// that, the first that has the most; failing any, the primary.
    /// Characters a font need not have (joiners, variation selectors) are
    /// not counted.
    ///
    /// Fallback order: for bold italic, the bold italic fonts, then the
    /// italic ones (bold faked), the bold ones (italic faked) and the regular
    /// ones (both faked); for bold or italic, those fonts, then the regular
    /// ones (the style faked); otherwise the regular ones.
    pub fn choose(&self, symbol: &str, modifier: Modifier) -> FontChoice {
        let bold = modifier.contains(Modifier::BOLD);
        let italic = modifier.contains(Modifier::ITALIC);
        let lists: &[(&[u16], bool, bool)] = match (bold, italic) {
            (true, true) => &[
                (&self.bold_italic, false, false),
                (&self.italic, true, false),
                (&self.bold, false, true),
                (&self.regular, true, true),
            ],
            (true, false) => &[(&self.bold, false, false), (&self.regular, true, false)],
            (false, true) => &[(&self.italic, false, false), (&self.regular, false, true)],
            (false, false) => &[(&self.regular, false, false)],
        };
        let wanted = symbol.chars().filter(|&c| !is_ignorable(c)).count();
        let mut best: Option<(usize, FontChoice)> = None;
        for &(list, fake_bold, fake_italic) in lists {
            for &font in list {
                let covered = symbol
                    .chars()
                    .filter(|&c| !is_ignorable(c) && self.font(font).covers(c))
                    .count();
                let choice = FontChoice {
                    font,
                    fake_bold,
                    fake_italic,
                };
                if covered == wanted {
                    return choice;
                }
                if best.is_none_or(|(n, _)| covered > n) {
                    best = Some((covered, choice));
                }
            }
        }
        match best {
            Some((n, choice)) if n > 0 => choice,
            // Nothing has any of it: the primary's box, styled as the
            // regular fonts would be.
            _ => FontChoice {
                font: 0,
                fake_bold: bold,
                fake_italic: italic,
            },
        }
    }
}

/// Characters a font need not have for a cluster to be its: they draw
/// nothing (ZWJ and ZWNJ, variation selectors, tag characters).
fn is_ignorable(c: char) -> bool {
    matches!(
        c,
        '\u{200C}' | '\u{200D}' | '\u{FE00}'..='\u{FE0F}' | '\u{E0000}'..='\u{E007F}' | '\u{E0100}'..='\u{E01EF}'
    )
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;

    /// The fonts the tests draw with: fresh-gui's own (JetBrains Mono NL
    /// Nerd Font Mono, and FreeMono cut down to what it lacks: Hebrew and
    /// Arabic among it).
    pub(crate) const MAIN: &[u8] = include_bytes!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fonts/JetBrainsMonoNLNerdFontMono-Regular.ttf"
    ));
    pub(crate) const FALLBACK: &[u8] = include_bytes!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fonts/FreeMonoFallback.ttf"
    ));

    pub(crate) fn fonts() -> FontSet<'static> {
        FontSet::new(
            Font::new(MAIN).unwrap(),
            vec![Font::new(FALLBACK).unwrap()],
            24,
        )
    }

    #[test]
    fn cell_is_the_advance_rounded_down() {
        // 600 units of advance in a 1012 + 297 unit line, 24 px tall: 11.0.
        let fonts = fonts();
        assert_eq!(fonts.cell_width(), 11);
        assert_eq!(fonts.height_px(), 24);
        let main = Font::new(MAIN).unwrap();
        assert_eq!(main.cell_width(20), 9); // 9.17
        assert!((main.baseline(24) - 1012.0 * 24.0 / 1309.0).abs() < 1e-4);
    }

    #[test]
    fn decorations_sit_in_the_row() {
        let main = Font::new(MAIN).unwrap();
        let d = main.decorations(24);
        // Under the baseline (18.6 px down), at least a pixel thick, in the row.
        assert!(
            d.underline.0 >= 18 && d.underline.0 < d.underline.1 && d.underline.1 <= 24,
            "{d:?}"
        );
        // Through the middle of the lower case.
        assert!(
            d.strike.0 > 8 && d.strike.0 < 16 && d.strike.0 < d.strike.1,
            "{d:?}"
        );
        // A row too short for the font's underline puts it on the bottom.
        let tiny = main.decorations(4);
        assert_eq!(tiny.underline.1, 4);
    }

    #[test]
    fn narrowest_font_sets_the_cell() {
        // At 23 px the advance is 10.54: 10.
        let fonts = FontSet::new(
            Font::new(MAIN).unwrap(),
            vec![Font::new(FALLBACK).unwrap()],
            23,
        );
        assert_eq!(fonts.cell_width(), 10);
    }

    #[test]
    fn fallback_order() {
        let fonts = fonts();
        let none = Modifier::empty();
        assert_eq!(fonts.choose("a", none).font, 0);
        // The main font has no Hebrew, the fallback has.
        assert_eq!(fonts.choose("ש", none).font, 1);
        assert_eq!(fonts.choose("\u{5E9}\u{5B8}", none).font, 1);
        // Neither has CJK: the primary's box.
        assert_eq!(fonts.choose("中", none).font, 0);
        // A variation selector does not send an otherwise covered cluster
        // elsewhere.
        assert_eq!(fonts.choose("\u{2714}\u{FE0F}", none).font, 1);
    }

    #[test]
    fn styles_without_their_own_font_are_faked() {
        let fonts = fonts();
        let bold = fonts.choose("a", Modifier::BOLD);
        assert_eq!(
            (bold.font, bold.fake_bold, bold.fake_italic),
            (0, true, false)
        );
        let both = fonts.choose("ש", Modifier::BOLD | Modifier::ITALIC);
        assert_eq!(
            (both.font, both.fake_bold, both.fake_italic),
            (1, true, true)
        );
        let missing = fonts.choose("中", Modifier::ITALIC);
        assert_eq!(
            (missing.font, missing.fake_bold, missing.fake_italic),
            (0, false, true)
        );
    }
}
