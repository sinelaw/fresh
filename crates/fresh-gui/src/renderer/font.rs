//! Fonts, the cell size they make, and which font draws a cell.
//!
//! The primary font is scaled so its line height (ascent + descent + line
//! gap) fills the row; its baseline is its ascent below the row's top. Every
//! other font is drawn at the primary's size (the same pixels per em) and on
//! its baseline. The cell is as wide as the primary font's advance at that
//! scale (the advance of its `m`, or of its `.notdef` when it has none),
//! rounded down.

use std::collections::HashMap;

use ratatui_core::style::Modifier;
use rustybuzz::Face;

use super::system::SystemFonts;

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
        Self::from_collection(data, 0)
    }

    /// Face `index` of the font collection in `data` (0 for a lone font).
    pub fn from_collection(data: &'a [u8], index: u32) -> Option<Self> {
        let face = Face::from_slice(data, index)?;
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
    #[cfg(test)]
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

    /// Whether it draws glyphs in color (COLR, CBDT or sbix).
    pub(crate) fn is_color(&self) -> bool {
        let tables = self.face.tables();
        tables.colr.is_some() || tables.cbdt.is_some() || tables.sbix.is_some()
    }

    /// Whether the font has a glyph for `ch`.
    pub fn has_glyph(&self, ch: char) -> bool {
        self.covers(ch)
    }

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
/// After them, if enabled, the system's fonts ([`SystemFonts`]).
pub(crate) struct FontSet<'a> {
    fonts: Vec<Font<'a>>,
    /// How many of `fonts` were given (the rest came from the system).
    given: usize,
    regular: Vec<u16>,
    bold: Vec<u16>,
    italic: Vec<u16>,
    bold_italic: Vec<u16>,
    height_px: u32,
    system: Option<SystemFonts>,
    /// System faces loaded, by their index there (`None`: it could not be).
    loaded: HashMap<usize, Option<u16>>,
}

impl<'a> FontSet<'a> {
    pub fn new(primary: Font<'a>, fallbacks: Vec<Font<'a>>, height_px: u32) -> Self {
        let mut set = Self {
            fonts: vec![primary],
            given: 1,
            regular: vec![0],
            bold: Vec::new(),
            italic: Vec::new(),
            bold_italic: Vec::new(),
            height_px: height_px.max(1),
            system: None,
            loaded: HashMap::new(),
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
        set.given = set.fonts.len();
        set
    }

    /// Fall back on the system's fonts for what the given ones lack.
    /// Their search starts now, on a thread of its own.
    pub fn with_system_fonts(mut self) -> Self {
        let mut system = SystemFonts::default();
        system.start();
        self.system = Some(system);
        self
    }

    /// Whether the system's fonts have just become available after a
    /// character was looked for without them (draw again). True once.
    pub fn system_fonts_arrived(&mut self) -> bool {
        self.system.as_mut().is_some_and(SystemFonts::arrived)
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

    /// Pixels per font unit for font `index`: the primary's line height
    /// fills the row, the others have the primary's pixels per em.
    pub fn scale(&self, index: u16) -> f32 {
        let primary = self.primary();
        let scale = primary.scale(self.height_px);
        if index == 0 {
            return scale;
        }
        let em = |f: &Font<'_>| (f.face().units_per_em() as f32).max(1.0);
        scale * em(primary) / em(self.font(index))
    }

    /// The baseline, in pixels from the row's top: the primary font's.
    pub fn baseline(&self) -> f32 {
        self.primary().baseline(self.height_px)
    }

    /// The cell's width: the primary font's advance, rounded down (at least
    /// 1 pixel). Fallback fonts do not change it: their glyphs are drawn at
    /// their own size, centered in the cell.
    pub fn cell_width(&self) -> u32 {
        ((self.primary().advance * self.scale(0)) as u32).max(1)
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
    pub fn choose(&mut self, symbol: &str, modifier: Modifier) -> FontChoice {
        let bold = modifier.contains(Modifier::BOLD);
        let italic = modifier.contains(Modifier::ITALIC);
        // Emoji shown as emoji (by default, or asked for with U+FE0F): a
        // given color font first, then a system one, before any plain glyph.
        if is_emoji_presentation(symbol) {
            if let Some(font) = (0..self.given as u16).find(|&i| {
                self.font(i).is_color()
                    && symbol
                        .chars()
                        .all(|c| is_ignorable(c) || self.font(i).covers(c))
            }) {
                return FontChoice {
                    font,
                    fake_bold: false,
                    fake_italic: false,
                };
            }
            if let Some(choice) = self.choose_system(symbol, 0, bold, italic, true) {
                return choice;
            }
        }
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
        if let Some(choice) =
            self.choose_system(symbol, best.map_or(0, |(n, _)| n), bold, italic, false)
        {
            return choice;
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

impl FontSet<'_> {
    /// A system font with more of `symbol` than `covered` characters (the
    /// best a given font has), if there is one: the one with its first
    /// character the given fonts lack (`emoji`: its first character, from an
    /// emoji font by preference).
    fn choose_system(
        &mut self,
        symbol: &str,
        covered: usize,
        bold: bool,
        italic: bool,
        emoji: bool,
    ) -> Option<FontChoice> {
        let system = self.system.as_mut()?;
        let given = &self.fonts[..self.given];
        let missing = symbol
            .chars()
            .find(|&c| !is_ignorable(c) && (emoji || !given.iter().any(|f| f.covers(c))))?;
        let face = system.find(missing)?;
        let count = symbol
            .chars()
            .filter(|&c| !is_ignorable(c) && system.covers(face, c))
            .count();
        if count <= covered {
            return None;
        }
        let font = match self.loaded.get(&face) {
            Some(&font) => font?,
            None => {
                let Some(loaded) = system.load(face) else {
                    // Not readable after all: not asked again.
                    self.loaded.insert(face, None);
                    return None;
                };
                let font = self.fonts.len() as u16;
                self.fonts.push(loaded);
                self.loaded.insert(face, Some(font));
                font
            }
        };
        let color = self.font(font).is_color();
        let face = self.font(font).face();
        Some(FontChoice {
            font,
            fake_bold: bold && !color && !face.is_bold(),
            fake_italic: italic && !color && !face.is_italic(),
        })
    }
}

/// Whether `symbol` is shown as emoji by default (a pictograph in the
/// emoji planes, not the enclosed letters there), or asks to be (U+FE0F).
fn is_emoji_presentation(symbol: &str) -> bool {
    symbol.contains('\u{FE0F}')
        || symbol.chars().next().is_some_and(
            |c| matches!(u32::from(c), 0x1F000..=0x1F0FF | 0x1F1E6..=0x1F1FF | 0x1F200..=0x1FAFF),
        )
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
        "/fonts/jetbrains-mono/JetBrainsMonoNLNerdFontMono-Regular.ttf"
    ));
    pub(crate) const FALLBACK: &[u8] = include_bytes!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/fonts/freemono/FreeMonoFallback.ttf"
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
    fn the_primary_font_alone_sets_the_cell() {
        // At 23 px the advance is 10.54: 10.
        let fonts = FontSet::new(
            Font::new(MAIN).unwrap(),
            vec![Font::new(FALLBACK).unwrap()],
            23,
        );
        assert_eq!(fonts.cell_width(), 10);
        // A fallback without `m` whose `.notdef` is narrow changes nothing.
        let hebrew: &[u8] = include_bytes!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/fonts/noto/NotoSansHebrew-Fresh.ttf"
        ));
        let fonts = FontSet::new(
            Font::new(MAIN).unwrap(),
            vec![Font::new(hebrew).unwrap()],
            24,
        );
        assert_eq!(fonts.cell_width(), 11);
    }

    #[test]
    fn fallback_order() {
        let mut fonts = fonts();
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
        let mut fonts = fonts();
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
