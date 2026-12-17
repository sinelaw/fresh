//! The fonts a typeset page is set in: this computer's, found by family
//! name, with a fallback for every character a style's families lack.
//!
//! The faces a page uses are kept, by index, for as long as Fresh runs: a
//! measured run names its font by that index, and the PDF and the preview
//! drawn later read the same face. The system's fonts are listed once, on
//! first use (tens of milliseconds), off the editor's thread.

use rustybuzz::ttf_parser;
use std::collections::HashMap;
use std::sync::{Arc, Mutex, OnceLock};

/// The font every page can fall back to, whatever is installed: the
/// monospace face Fresh ships.
const LAST_RESORT: &[u8] = include_bytes!("../../../fonts/JetBrainsMono-Regular.ttf");

/// Families tried, in order, for a character a style's own lack, before
/// every installed face is searched: broad faces common on Linux, macOS and
/// Windows.
const FALLBACK_FAMILIES: &[&str] = &[
    "Noto Serif",
    "Noto Sans",
    "DejaVu Serif",
    "DejaVu Sans",
    "FreeSerif",
    "FreeSans",
    "Liberation Serif",
    "Times New Roman",
    "Arial",
    "Segoe UI",
    "Helvetica Neue",
];

/// A face in use: its data, which face of a collection it is, and the
/// variation (its weight on a `wght` axis) it is set at.
pub struct Face {
    pub data: Arc<Vec<u8>>,
    pub index: u32,
    pub coords: Vec<(ttf_parser::Tag, f32)>,
    pub info: fresh_core::typeset::TypesetFont,
    pub upem: f32,
}

impl Face {
    /// The face parsed, at its variation.
    pub fn parse(&self) -> Option<ttf_parser::Face<'_>> {
        let mut face = ttf_parser::Face::parse(&self.data, self.index).ok()?;
        for (tag, value) in &self.coords {
            face.set_variation(*tag, *value);
        }
        Some(face)
    }

    /// The face for shaping, at its variation.
    pub fn shaper(&self) -> Option<rustybuzz::Face<'_>> {
        let mut face = rustybuzz::Face::from_slice(&self.data, self.index)?;
        let variations: Vec<_> = self
            .coords
            .iter()
            .map(|(tag, value)| rustybuzz::Variation {
                tag: *tag,
                value: *value,
            })
            .collect();
        face.set_variations(&variations);
        Some(face)
    }
}

/// A style's want: families, weight, italic.
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Want {
    pub families: Vec<String>,
    pub weight: u16,
    pub italic: bool,
}

/// This computer's fonts, and the faces in use.
pub struct Fonts {
    db: fontdb::Database,
    pub faces: Vec<Face>,
    by_key: HashMap<(fontdb::ID, u16), usize>,
    chains: HashMap<Want, Vec<usize>>,
    covers: HashMap<(usize, char), bool>,
    /// Faces found for characters no style had, most recent first: a
    /// script's next character is likely in the same one.
    fallbacks: Vec<usize>,
    fallback_for: HashMap<(char, u16, bool), Option<usize>>,
    last_resort: Option<fontdb::ID>,
}

/// The fonts, shared by every call (listed on first use).
pub fn shared() -> &'static Mutex<Fonts> {
    static FONTS: OnceLock<Mutex<Fonts>> = OnceLock::new();
    FONTS.get_or_init(|| Mutex::new(Fonts::system()))
}

impl Fonts {
    /// This computer's fonts, and the last resort.
    pub fn system() -> Self {
        let mut db = fontdb::Database::new();
        db.load_system_fonts();
        Self::with(db)
    }

    /// Only the last resort and `extra`'s faces (for tests).
    #[cfg(test)]
    pub fn only(extra: &[&[u8]]) -> Self {
        let mut db = fontdb::Database::new();
        for data in extra {
            db.load_font_data(data.to_vec());
        }
        Self::with(db)
    }

    fn with(mut db: fontdb::Database) -> Self {
        let before: Vec<_> = db.faces().map(|f| f.id).collect();
        db.load_font_data(LAST_RESORT.to_vec());
        let last_resort = db.faces().map(|f| f.id).find(|id| !before.contains(id));
        Fonts {
            db,
            faces: Vec::new(),
            by_key: HashMap::new(),
            chains: HashMap::new(),
            covers: HashMap::new(),
            fallbacks: Vec::new(),
            fallback_for: HashMap::new(),
            last_resort,
        }
    }

    /// The face `id` at `weight`, loaded once.
    fn load(&mut self, id: fontdb::ID, weight: u16) -> Option<usize> {
        // A face with a weight axis is set at the weight asked for; any
        // other is what it is, whatever the weight.
        let axis = self
            .db
            .with_face_data(id, |data, index| {
                let face = ttf_parser::Face::parse(data, index).ok()?;
                face.variation_axes()
                    .into_iter()
                    .find(|a| a.tag == ttf_parser::Tag::from_bytes(b"wght"))
                    .map(|a| (a.min_value, a.max_value))
            })
            .flatten();
        let coord = axis.map(|(lo, hi)| f32::from(weight).clamp(lo, hi));
        let key = (id, coord.map_or(0, |c| c as u16));
        if let Some(&i) = self.by_key.get(&key) {
            return Some(i);
        }
        let (data, index) = self
            .db
            .with_face_data(id, |data, index| (data.to_vec(), index))?;
        let monospace = self.db.face(id).is_some_and(|f| f.monospaced);
        let post_script = self
            .db
            .face(id)
            .map(|f| f.post_script_name.clone())
            .unwrap_or_default();
        let coords = coord
            .map(|c| vec![(ttf_parser::Tag::from_bytes(b"wght"), c)])
            .unwrap_or_default();
        let mut face = Face {
            data: Arc::new(data),
            index,
            coords,
            info: Default::default(),
            upem: 1000.0,
        };
        let parsed = face.parse()?;
        // Outlines are needed, to draw and to embed: a face of bitmaps
        // alone (a color emoji font) is no use here.
        let raw = parsed.raw_face();
        let has_outlines = [b"glyf", b"CFF ", b"CFF2"]
            .iter()
            .any(|t| raw.table(ttf_parser::Tag::from_bytes(t)).is_some());
        if !has_outlines {
            return None;
        }
        let upem = f32::from(parsed.units_per_em().max(1));
        let (ascent, descent) = match parsed.tables().os2 {
            Some(os2) if os2.use_typographic_metrics() => (
                f32::from(os2.typographic_ascender()),
                f32::from(os2.typographic_descender()),
            ),
            _ => (f32::from(parsed.ascender()), f32::from(parsed.descender())),
        };
        let name = if post_script.is_empty() {
            format!("Font{}", self.faces.len())
        } else {
            post_script
        };
        let info = fresh_core::typeset::TypesetFont {
            name,
            ascent: ascent / upem,
            descent: descent / upem,
            cap_height: parsed.capital_height().map_or(0.7, |v| f32::from(v) / upem),
            x_height: parsed.x_height().map_or(0.5, |v| f32::from(v) / upem),
            monospace,
        };
        face.info = info;
        face.upem = upem;
        self.faces.push(face);
        let i = self.faces.len() - 1;
        self.by_key.insert(key, i);
        Some(i)
    }

    fn query(&self, family: &str, weight: u16, italic: bool) -> Option<fontdb::ID> {
        let family = match family {
            "serif" => fontdb::Family::Serif,
            "sans-serif" | "system-ui" => fontdb::Family::SansSerif,
            "monospace" => fontdb::Family::Monospace,
            // Apple's own faces by their CSS names, which a browser
            // elsewhere passes over: the names after them in a stack (SF
            // Mono, Menlo) find them.
            "ui-monospace" | "ui-serif" | "ui-sans-serif" | "ui-rounded" => return None,
            name => fontdb::Family::Name(name),
        };
        let id = self.db.query(&fontdb::Query {
            families: &[family],
            weight: fontdb::Weight(weight),
            style: if italic {
                fontdb::Style::Italic
            } else {
                fontdb::Style::Normal
            },
            stretch: fontdb::Stretch::Normal,
        })?;
        // The generic families name the last resort when nothing else
        // matches: only a face of the family asked for counts.
        (Some(id) != self.last_resort || matches!(family, fontdb::Family::Monospace)).then_some(id)
    }

    /// The faces of `want`'s families that are installed, best first; the
    /// last resort when none is.
    pub fn chain(&mut self, want: &Want) -> Vec<usize> {
        if let Some(chain) = self.chains.get(want) {
            return chain.clone();
        }
        let mut chain = Vec::new();
        for family in &want.families {
            let Some(id) = self.query(family, want.weight, want.italic) else {
                continue;
            };
            if let Some(i) = self.load(id, want.weight) {
                if !chain.contains(&i) {
                    chain.push(i);
                }
            }
        }
        if chain.is_empty() {
            if let Some(i) = self.last_resort.and_then(|id| self.load(id, want.weight)) {
                chain.push(i);
            }
        }
        self.chains.insert(want.clone(), chain.clone());
        chain
    }

    /// Whether face `font` has a glyph for `c`.
    pub fn covers(&mut self, font: usize, c: char) -> bool {
        if let Some(&has) = self.covers.get(&(font, c)) {
            return has;
        }
        let has = self.faces[font]
            .parse()
            .is_some_and(|f| f.glyph_index(c).is_some());
        self.covers.insert((font, c), has);
        has
    }

    /// The face `c` is set in, for a style whose chain is `chain`: the
    /// chain's first that has it, else a face found for it elsewhere, else
    /// the chain's first (which draws it as its missing glyph).
    pub fn face_for(&mut self, chain: &[usize], c: char, weight: u16, italic: bool) -> usize {
        if let Some(&f) = chain.iter().find(|&&f| self.covers(f, c)) {
            return f;
        }
        let first = chain.first().copied().unwrap_or(0);
        if c.is_whitespace() || c.is_control() {
            return first;
        }
        if let Some(found) = self.fallback_for.get(&(c, weight, italic)) {
            return found.unwrap_or(first);
        }
        let found = self.find_fallback(c, weight, italic);
        self.fallback_for.insert((c, weight, italic), found);
        found.unwrap_or(first)
    }

    fn find_fallback(&mut self, c: char, weight: u16, italic: bool) -> Option<usize> {
        // A face that had the script's last character.
        for k in 0..self.fallbacks.len() {
            let f = self.fallbacks[k];
            if self.covers(f, c) {
                self.fallbacks.remove(k);
                self.fallbacks.insert(0, f);
                return Some(f);
            }
        }
        // The common broad families.
        for family in FALLBACK_FAMILIES {
            let Some(id) = self.query(family, weight, italic) else {
                continue;
            };
            if let Some(f) = self.load(id, weight) {
                if self.covers(f, c) {
                    self.fallbacks.insert(0, f);
                    return Some(f);
                }
            }
        }
        // Every installed face, upright ones first; then that family at the
        // weight and slant asked for.
        let mut ids: Vec<(bool, fontdb::ID, String)> = self
            .db
            .faces()
            .map(|f| {
                (
                    f.style != fontdb::Style::Normal,
                    f.id,
                    f.families
                        .first()
                        .map(|(n, _)| n.clone())
                        .unwrap_or_default(),
                )
            })
            .collect();
        ids.sort_by_key(|(slanted, _, _)| *slanted);
        let hit = ids.into_iter().find(|(_, id, _)| {
            self.db
                .with_face_data(*id, |data, index| {
                    ttf_parser::Face::parse(data, index).is_ok_and(|f| {
                        f.glyph_index(c).is_some()
                            && [b"glyf", b"CFF ", b"CFF2"].iter().any(|t| {
                                f.raw_face().table(ttf_parser::Tag::from_bytes(t)).is_some()
                            })
                    })
                })
                .unwrap_or(false)
        })?;
        let id = self.query(&hit.2, weight, italic).unwrap_or(hit.1);
        let f = self
            .load(id, weight)
            .filter(|&f| self.covers(f, c))
            .or_else(|| self.load(hit.1, weight))?;
        self.fallbacks.insert(0, f);
        Some(f)
    }

    /// The fonts in use, by index, as the plugin sees them.
    pub fn infos(&self) -> Vec<fresh_core::typeset::TypesetFont> {
        self.faces.iter().map(|f| f.info.clone()).collect()
    }
}

#[cfg(test)]
pub(super) mod tests {
    use super::*;

    /// A Hebrew face (the GUI's), to test fallback with.
    pub const HEBREW: &[u8] =
        include_bytes!("../../../../fresh-gui/fonts/noto/NotoSansHebrew-Fresh.ttf");

    #[test]
    fn a_missing_family_falls_back_to_the_last_resort() {
        let mut fonts = Fonts::only(&[]);
        let want = Want {
            families: vec!["No Such Face".into()],
            weight: 400,
            italic: false,
        };
        let chain = fonts.chain(&want);
        assert_eq!(chain.len(), 1);
        assert!(fonts.faces[chain[0]].info.name.contains("JetBrains"));
        assert!(fonts.faces[chain[0]].info.monospace);
    }

    #[test]
    fn a_character_the_style_lacks_is_found_in_another_face() {
        let mut fonts = Fonts::only(&[HEBREW]);
        let chain = fonts.chain(&Want {
            families: vec!["monospace".into()],
            weight: 400,
            italic: false,
        });
        let latin = fonts.face_for(&chain, 'a', 400, false);
        let hebrew = fonts.face_for(&chain, 'ש', 400, false);
        assert_eq!(latin, chain[0]);
        assert_ne!(hebrew, latin);
        assert!(fonts.covers(hebrew, 'ש'));
        // Found once, then remembered.
        assert_eq!(fonts.face_for(&chain, 'ל', 400, false), hebrew);
    }
}
