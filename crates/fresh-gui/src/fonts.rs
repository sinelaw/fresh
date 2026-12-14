//! The fonts the GUI ships, in the order the renderer tries them.
//!
//! Each lives in its own folder under `fonts/`, with its license and the
//! script that made it from its upstream file (see `fonts/README.md`). Every
//! character of every UI locale's language is in one of them
//! (`fonts/check_coverage.py`); anything else comes from the system's fonts.

use anyhow::{Context, Result};

use crate::renderer::Font;

/// The row height in pixels. `fonts/jetbrains-mono/fit_main.py` fits the
/// main font to it: change both together.
pub(crate) const FONT_SIZE_PX: u32 = 24;

/// JetBrains Mono NL, patched by Nerd Fonts ("Nerd Font Mono"). Without
/// ligatures: the renderer draws each cell's glyphs in that cell, so a
/// ligature (`::`, `//`, `#[`…), whose glyph reaches back over the cell
/// before it, would lose its first character. With the Nerd Font icons file
/// trees, status lines and prompts use, each fitted to one cell. Its line
/// height is set so its advance is a whole number of pixels in a
/// [`FONT_SIZE_PX`] row (`fit_main.py`): the cell is the advance rounded
/// down, and glyphs as wide as the advance would lose their right edge.
const MAIN: &[u8] =
    include_bytes!("../fonts/jetbrains-mono/JetBrainsMonoNLNerdFontMono-Regular.ttf");

/// The fallbacks, tried in this order after the main font. Monospaced fonts
/// first, each designed for a fixed-width cell: the script's letters, marks
/// and (Arabic's) joins drawn to fit it. Then proportional Noto fonts for
/// the rarer characters of those scripts, CJK, and color emoji.
const FALLBACKS: &[(&str, &[u8])] = &[
    // Cousine (`cousine/`): Hebrew letters and points, 0.6 em like the main
    // font, so each fills one cell.
    (
        "Hebrew",
        include_bytes!("../fonts/cousine/CousineHebrew-Fresh.ttf"),
    ),
    // Fresh Arabic Mono (`cascadia/`): the Arabic of Cascadia Mono, designed
    // for terminals: every letter one cell (0.6 em) wide, its joining forms
    // meeting at the cells' edges, and harakat.
    (
        "Arabic",
        include_bytes!("../fonts/cascadia/FreshArabicMono.ttf"),
    ),
    // GNU FreeFont's FreeMono (`freemono/`), cut down to the characters the
    // main font lacks: symbols terminal programs print (U+23F5 ⏵, U+273B ✻,
    // U+23BF ⎿, ★, ✔…), and more Hebrew and Arabic.
    (
        "symbols",
        include_bytes!("../fonts/freemono/FreeMonoFallback.ttf"),
    ),
    // Noto Sans Hebrew and Arabic (`noto/`): what the monospaced fonts lack
    // (cantillation marks, the letters of other languages written in Arabic).
    (
        "Hebrew (Noto)",
        include_bytes!("../fonts/noto/NotoSansHebrew-Fresh.ttf"),
    ),
    (
        "Arabic (Noto)",
        include_bytes!("../fonts/noto/NotoSansArabic-Fresh.ttf"),
    ),
    // Noto Sans Thai (`noto/`): no monospaced Thai font has OpenType mark
    // positioning (Tlwg Mono's marks are full-width overstrike glyphs), so
    // Thai is Noto's, centered in its cells like any narrower glyph.
    (
        "Thai",
        include_bytes!("../fonts/noto/NotoSansThai-Fresh.ttf"),
    ),
    // Noto Sans Mono CJK SC (`noto/`): every unified ideograph, Hangul
    // syllable and jamo, kana; ideographs two cells wide.
    (
        "CJK",
        include_bytes!("../fonts/noto/NotoSansMonoCJKsc-Fresh.otf"),
    ),
    // Twemoji Mozilla (`twemoji/`, COLR), as released. Emoji shown as emoji
    // by default come from it even where a font before it has a plain one.
    (
        "emoji",
        include_bytes!("../fonts/twemoji/TwemojiMozilla.ttf"),
    ),
];

/// The main font and the fallbacks, in order.
pub(crate) fn bundled() -> Result<(Font<'static>, Vec<Font<'static>>)> {
    let main = Font::new(MAIN).context("Failed to load the embedded main font")?;
    let fallbacks = FALLBACKS
        .iter()
        .map(|&(what, data)| {
            Font::new(data).with_context(|| format!("Failed to load the embedded {what} font"))
        })
        .collect::<Result<Vec<_>>>()?;
    Ok((main, fallbacks))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;

    /// Every string the editor and its plugins show, in every locale, is
    /// drawn by a bundled font (`fonts/check_coverage.py` checks the
    /// languages' whole character sets).
    #[test]
    fn bundled_fonts_cover_every_translation() {
        let (main, fallbacks) = bundled().unwrap();
        let fonts: Vec<_> = std::iter::once(&main).chain(&fallbacks).collect();
        let covered = |c: char| fonts.iter().any(|f| f.has_glyph(c));

        let repo = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let mut files = Vec::new();
        for dir in [
            "crates/fresh-editor-core/locales",
            "crates/fresh-editor/plugins",
        ] {
            for entry in std::fs::read_dir(repo.join(dir)).unwrap() {
                let path = entry.unwrap().path();
                let name = path.file_name().unwrap().to_string_lossy().to_string();
                if name.ends_with(".json")
                    && (dir.ends_with("locales") || name.ends_with(".i18n.json"))
                {
                    files.push(path);
                }
            }
        }
        assert!(files.len() > 15, "{files:?}");
        let mut missing = std::collections::BTreeSet::new();
        for path in files {
            let text = std::fs::read_to_string(&path).unwrap();
            let json: serde_json::Value = serde_json::from_str(&text).unwrap();
            let mut stack = vec![&json];
            while let Some(value) = stack.pop() {
                match value {
                    serde_json::Value::String(s) => missing.extend(
                        s.chars()
                            .filter(|&c| !c.is_control() && !c.is_whitespace())
                            .filter(|&c| !matches!(c, '\u{200B}'..='\u{200F}' | '\u{2060}'..='\u{206F}' | '\u{FE00}'..='\u{FE0F}'))
                            .filter(|&c| !covered(c)),
                    ),
                    serde_json::Value::Array(a) => stack.extend(a),
                    serde_json::Value::Object(o) => stack.extend(o.values()),
                    _ => {}
                }
            }
        }
        assert!(missing.is_empty(), "no bundled font has: {missing:?}");
    }

    /// Every character a bundled font maps is found by the parser the
    /// renderer reads it with (ttf-parser once missed part of a large
    /// format 4 cmap: `noto/subset_noto.py` adds a format 12 one).
    #[test]
    fn every_mapped_character_is_found() {
        for &(what, data) in FALLBACKS.iter().chain([("main", MAIN)].iter()) {
            let face = rustybuzz::ttf_parser::Face::parse(data, 0).unwrap();
            let mut lost = Vec::new();
            for subtable in face.tables().cmap.unwrap().subtables {
                if !subtable.is_unicode() {
                    continue;
                }
                subtable.codepoints(|c| {
                    if let Some(ch) = char::from_u32(c) {
                        if face.glyph_index(ch).is_none() {
                            lost.push(c);
                        }
                    }
                });
            }
            assert!(
                lost.is_empty(),
                "{what}: {} lost, e.g. {:x?}",
                lost.len(),
                &lost[..lost.len().min(8)]
            );
        }
    }
}
