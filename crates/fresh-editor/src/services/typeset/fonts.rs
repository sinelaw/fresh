//! The fonts a typeset page is set in: this computer's and those in Fresh's
//! own font folder, found by family name, with a fallback for every
//! character a style's families lack.
//!
//! A family can come as several files of one weight and slant, each with
//! some of its scripts (as fonts downloaded from Fontsource do): a style
//! asking for it gets them all, and each character is set in the first
//! that has it.
//!
//! The faces a page uses are kept, by index, for as long as Fresh runs: a
//! measured run names its font by that index, and the PDF and the preview
//! drawn later read the same face. The system's fonts are listed once, on
//! first use (tens of milliseconds), off the editor's thread.

use rustybuzz::ttf_parser;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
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

/// An installed face, its family's name, and the characters it has
/// (sorted ranges).
type Coverage = (fontdb::ID, String, Vec<(u32, u32)>);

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
    /// The font files read from Fresh's own folder.
    own_files: HashSet<PathBuf>,
    /// The faces of the WOFF files there, by file: read into memory, as
    /// their tables are unpacked, so the face doesn't name its file.
    woff_faces: HashMap<PathBuf, Vec<fontdb::ID>>,
    /// Each font file's data, read once: the faces of a collection, and a
    /// variable face at each weight, share it.
    file_data: HashMap<PathBuf, Arc<Vec<u8>>>,
    /// The installed faces' characters (`coverage`), once read.
    coverage: Option<Vec<Coverage>>,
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
            own_files: HashSet::new(),
            woff_faces: HashMap::new(),
            file_data: HashMap::new(),
            coverage: None,
        }
    }

    /// Reads the font files in `dir` (Fresh's own folder, and the folders
    /// in it) that aren't read yet, and forgets those that are gone. A
    /// family found or gone can change what a style is set in, so what was
    /// worked out before is forgotten; the faces in use keep their indices.
    pub fn use_dir(&mut self, dir: &Path) {
        let mut found = Vec::new();
        font_files(dir, &mut found, 0);
        let found: HashSet<PathBuf> = found.into_iter().collect();
        let gone: Vec<PathBuf> = self.own_files.difference(&found).cloned().collect();
        let mut changed = !gone.is_empty();
        for path in &gone {
            self.own_files.remove(path);
            self.file_data.remove(path);
            let mut ids: Vec<_> = self
                .db
                .faces()
                .filter(|f| source_path(&f.source) == Some(path.as_path()))
                .map(|f| f.id)
                .collect();
            ids.extend(self.woff_faces.remove(path).unwrap_or_default());
            for id in ids {
                self.db.remove_face(id);
            }
        }
        let mut new: Vec<&PathBuf> = found.difference(&self.own_files).collect();
        new.sort();
        for path in new.into_iter().cloned().collect::<Vec<_>>() {
            if is_woff(&path) {
                let sfnt = std::fs::read(&path).ok().and_then(|w| woff_to_sfnt(&w));
                if let Some(sfnt) = sfnt {
                    let ids = self
                        .db
                        .load_font_source(fontdb::Source::Binary(Arc::new(sfnt)));
                    changed |= !ids.is_empty();
                    self.woff_faces.insert(path.clone(), ids.to_vec());
                }
            } else {
                changed |= self.db.load_font_file(&path).is_ok();
            }
            self.own_files.insert(path);
        }
        if changed {
            self.coverage = None;
            self.chains.clear();
            self.fallback_for.clear();
        }
    }

    /// The families there are, by name, sorted; each monospace when all its
    /// faces are.
    pub fn families(&self) -> Vec<fresh_core::typeset::TypesetFamily> {
        let mut by_name: BTreeMap<String, (String, bool)> = BTreeMap::new();
        for face in self.db.faces() {
            let Some((name, _)) = face.families.first() else {
                continue;
            };
            // A system's hidden faces (macOS names them with a dot).
            if name.is_empty() || name.starts_with('.') {
                continue;
            }
            by_name
                .entry(name.to_lowercase())
                .and_modify(|(_, mono)| *mono &= face.monospaced)
                .or_insert_with(|| (name.clone(), face.monospaced));
        }
        by_name
            .into_values()
            .map(|(name, monospace)| fresh_core::typeset::TypesetFamily { name, monospace })
            .collect()
    }

    /// The other files of `id`'s family at its weight, slant and width:
    /// the same face, for other scripts.
    fn siblings(&self, id: fontdb::ID) -> Vec<fontdb::ID> {
        let Some(face) = self.db.face(id) else {
            return Vec::new();
        };
        let name = face.families.first().map(|(n, _)| n.as_str());
        self.db
            .faces()
            .filter(|f| {
                f.id != id
                    && f.weight == face.weight
                    && f.style == face.style
                    && f.stretch == face.stretch
                    && f.families.first().map(|(n, _)| n.as_str()) == name
            })
            .map(|f| f.id)
            .collect()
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
        let path = self
            .db
            .face(id)
            .and_then(|f| source_path(&f.source))
            .map(Path::to_path_buf);
        let (data, index) = match path.as_ref().and_then(|p| self.file_data.get(p)) {
            Some(data) => (data.clone(), self.db.face(id)?.index),
            None => {
                let (data, index) = self
                    .db
                    .with_face_data(id, |data, index| (Arc::new(data.to_vec()), index))?;
                if let Some(p) = path {
                    self.file_data.insert(p, data.clone());
                }
                (data, index)
            }
        };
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
            data,
            index,
            coords,
            info: Default::default(),
            upem: 1000.0,
        };
        let parsed = face.parse()?;
        // Outlines are needed, to draw and to embed: a face of bitmaps
        // alone (a color emoji font) is no use here.
        if !has_outlines(&parsed) || symbol_encoded(&parsed) {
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
            for id in std::iter::once(id).chain(self.siblings(id)) {
                if let Some(i) = self.load(id, want.weight) {
                    if !chain.contains(&i) {
                        chain.push(i);
                    }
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
        let cp = u32::from(c);
        let hit = self
            .coverage()
            .iter()
            .find(|(_, _, ranges)| {
                let k = ranges.partition_point(|&(_, hi)| hi < cp);
                ranges.get(k).is_some_and(|&(lo, _)| lo <= cp)
            })
            .map(|(id, family, _)| (*id, family.clone()))?;
        let (found, family) = hit;
        let id = self.query(&family, weight, italic).unwrap_or(found);
        let f = self
            .load(id, weight)
            .filter(|&f| self.covers(f, c))
            .or_else(|| self.load(found, weight))?;
        self.fallbacks.insert(0, f);
        Some(f)
    }

    /// Every installed face that has outlines, upright ones first, with
    /// the characters it has (sorted ranges): read once, when a character
    /// none of the named faces has is first set, so that each such
    /// character after it is a lookup, not a read of every font.
    fn coverage(&mut self) -> &[Coverage] {
        if self.coverage.is_none() {
            let mut ids: Vec<(bool, fontdb::ID, String)> = self
                .db
                .faces()
                .map(|f| {
                    let family = f.families.first().map(|(n, _)| n.clone());
                    (
                        f.style != fontdb::Style::Normal,
                        f.id,
                        family.unwrap_or_default(),
                    )
                })
                .collect();
            ids.sort_by_key(|(slanted, _, _)| *slanted);
            let mut list = Vec::new();
            for (_, id, family) in ids {
                let ranges = self.db.with_face_data(id, |data, index| {
                    let face = ttf_parser::Face::parse(data, index).ok()?;
                    if !has_outlines(&face) || symbol_encoded(&face) {
                        return None;
                    }
                    let mut cps = Vec::new();
                    for table in face.tables().cmap?.subtables {
                        if table.is_unicode() {
                            table.codepoints(|c| cps.push(c));
                        }
                    }
                    Some(ranges_of(cps))
                });
                if let Some(Some(ranges)) = ranges {
                    if !ranges.is_empty() {
                        list.push((id, family, ranges));
                    }
                }
            }
            self.coverage = Some(list);
        }
        self.coverage.as_deref().unwrap_or_default()
    }

    /// The fonts in use, by index, as the plugin sees them.
    pub fn infos(&self) -> Vec<fresh_core::typeset::TypesetFont> {
        self.faces.iter().map(|f| f.info.clone()).collect()
    }
}

/// `cps` as sorted, merged ranges.
fn ranges_of(mut cps: Vec<u32>) -> Vec<(u32, u32)> {
    cps.sort_unstable();
    let mut out: Vec<(u32, u32)> = Vec::new();
    for c in cps {
        match out.last_mut() {
            Some((_, hi)) if c <= hi.saturating_add(1) => *hi = (*hi).max(c),
            _ => out.push((c, c)),
        }
    }
    out
}

/// Whether `face` has outlines (a `glyf`, `CFF ` or `CFF2` table).
fn has_outlines(face: &ttf_parser::Face) -> bool {
    [b"glyf", b"CFF ", b"CFF2"].iter().any(|t| {
        face.raw_face()
            .table(ttf_parser::Tag::from_bytes(t))
            .is_some()
    })
}

/// Whether `face` has a Windows Symbol character map: the shaper
/// (rustybuzz, as HarfBuzz) prefers it to any Unicode one, so text set in
/// the face comes out in whatever its symbols are at those codes — the
/// Greek of a Symbol font, for Latin letters — though its Unicode map says
/// it has them. Such a face is never set text in.
fn symbol_encoded(face: &ttf_parser::Face) -> bool {
    face.tables().cmap.is_some_and(|cmap| {
        cmap.subtables
            .into_iter()
            .any(|t| t.platform_id == ttf_parser::PlatformId::Windows && t.encoding_id == 0)
    })
}

fn is_woff(path: &Path) -> bool {
    path.extension()
        .and_then(|e| e.to_str())
        .is_some_and(|e| e.eq_ignore_ascii_case("woff"))
}

/// The largest font a WOFF file is unpacked to.
const WOFF_MAX: usize = 64 << 20;

/// A WOFF (1.0) file's font, as the TrueType or OpenType file it packs:
/// each table unpacked (zlib) and laid out after a table directory. None
/// when `woff` isn't one, or would unpack past `WOFF_MAX`. Fontsource has
/// some families (CMU Serif) only as WOFF and WOFF2.
fn woff_to_sfnt(woff: &[u8]) -> Option<Vec<u8>> {
    use std::io::Read;
    let u16_at = |o: usize| Some(u16::from_be_bytes(woff.get(o..o + 2)?.try_into().ok()?));
    let u32_at = |o: usize| Some(u32::from_be_bytes(woff.get(o..o + 4)?.try_into().ok()?));
    if woff.get(0..4)? != b"wOFF" {
        return None;
    }
    // A single font, TrueType or CFF: a collection's header isn't an sfnt
    // directory, and would be read as one of thousands of faces.
    let flavor = u32_at(4)?;
    if ![
        0x0001_0000,
        u32::from_be_bytes(*b"OTTO"),
        u32::from_be_bytes(*b"true"),
    ]
    .contains(&flavor)
    {
        return None;
    }
    let count = usize::from(u16_at(12)?);
    if count == 0 {
        return None;
    }
    // The table directory: tag, offset, packed and unpacked lengths, checksum.
    let mut tables = Vec::with_capacity(count);
    let mut total = 12 + 16 * count;
    for i in 0..count {
        let e = 44 + 20 * i;
        let (tag, offset, packed, length, sum) = (
            u32_at(e)?,
            u32_at(e + 4)? as usize,
            u32_at(e + 8)? as usize,
            u32_at(e + 12)? as usize,
            u32_at(e + 16)?,
        );
        total = total.checked_add(length.checked_add(3)? & !3)?;
        if total > WOFF_MAX || packed > length {
            return None;
        }
        let data = woff.get(offset..offset.checked_add(packed)?)?;
        tables.push((tag, sum, length, data));
    }
    // The sfnt's own directory, its tables in tag order (as WOFF's are).
    tables.sort_by_key(|t| t.0);
    let mut out = Vec::with_capacity(total);
    let pow = 1usize << (usize::BITS - 1 - count.leading_zeros());
    let range = (pow * 16) as u16;
    out.extend_from_slice(&flavor.to_be_bytes());
    out.extend_from_slice(&(count as u16).to_be_bytes());
    out.extend_from_slice(&range.to_be_bytes());
    out.extend_from_slice(&(pow.trailing_zeros() as u16).to_be_bytes());
    out.extend_from_slice(&((count * 16) as u16).wrapping_sub(range).to_be_bytes());
    let mut at = 12 + 16 * count;
    for &(tag, sum, length, _) in &tables {
        out.extend_from_slice(&tag.to_be_bytes());
        out.extend_from_slice(&sum.to_be_bytes());
        out.extend_from_slice(&(at as u32).to_be_bytes());
        out.extend_from_slice(&(length as u32).to_be_bytes());
        at += (length + 3) & !3;
    }
    for (_, _, length, data) in tables {
        let start = out.len();
        if data.len() == length {
            out.extend_from_slice(data);
        } else {
            flate2::read::ZlibDecoder::new(data)
                .take(length as u64)
                .read_to_end(&mut out)
                .ok()?;
            if out.len() - start != length {
                return None;
            }
        }
        out.resize((out.len() + 3) & !3, 0);
    }
    Some(out)
}

/// The file a face was read from, if it was.
fn source_path(source: &fontdb::Source) -> Option<&Path> {
    match source {
        fontdb::Source::File(p) | fontdb::Source::SharedFile(p, _) => Some(p),
        fontdb::Source::Binary(_) => None,
    }
}

/// The font files under `dir`, three folders deep. A hidden entry (a name
/// starting with a dot: a package's copy set aside while it is replaced)
/// is left out.
fn font_files(dir: &Path, out: &mut Vec<PathBuf>, depth: usize) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    let mut paths: Vec<PathBuf> = entries.filter_map(|e| e.ok().map(|e| e.path())).collect();
    paths.sort();
    for path in paths {
        if path
            .file_name()
            .and_then(|n| n.to_str())
            .is_some_and(|n| n.starts_with('.'))
        {
            continue;
        }
        if path.is_dir() {
            if depth < 3 {
                font_files(&path, out, depth + 1);
            }
        } else if path.extension().and_then(|e| e.to_str()).is_some_and(|e| {
            ["ttf", "otf", "ttc", "otc", "woff"].contains(&e.to_ascii_lowercase().as_str())
        }) {
            out.push(path);
        }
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

    /// The family `HEBREW` is.
    fn hebrew_family(fonts: &Fonts) -> String {
        fonts
            .families()
            .into_iter()
            .map(|f| f.name)
            .find(|n| n.contains("Hebrew"))
            .expect("the Hebrew face is listed")
    }

    #[test]
    fn fonts_put_in_the_folder_are_found_on_the_next_call() {
        let dir = tempfile::tempdir().unwrap();
        let mut fonts = Fonts::only(&[]);
        assert!(fonts.families().iter().all(|f| !f.name.contains("Hebrew")));
        assert!(fonts
            .families()
            .iter()
            .any(|f| f.name == "JetBrains Mono" && f.monospace));
        let sub = dir.path().join("noto-sans-hebrew");
        std::fs::create_dir(&sub).unwrap();
        std::fs::write(sub.join("hebrew-400-normal.ttf"), HEBREW).unwrap();
        std::fs::write(sub.join("LICENSE.txt"), "OFL").unwrap();
        // What a style was set in before is worked out again.
        let want = Want {
            families: vec!["Noto Sans Hebrew".into()],
            weight: 400,
            italic: false,
        };
        let before = fonts.chain(&want);
        fonts.use_dir(dir.path());
        let family = hebrew_family(&fonts);
        let after = fonts.chain(&Want {
            families: vec![family],
            ..want
        });
        assert_ne!(before, after);
        assert!(!fonts.faces[after[0]].info.monospace);
        // Read once.
        let faces = fonts.db.len();
        fonts.use_dir(dir.path());
        assert_eq!(fonts.db.len(), faces);
        // A copy set aside (a hidden folder) is not read.
        let aside = dir.path().join(".noto-sans-hebrew.replaced-1");
        std::fs::create_dir(&aside).unwrap();
        std::fs::write(aside.join("hebrew-400-normal.ttf"), HEBREW).unwrap();
        fonts.use_dir(dir.path());
        assert_eq!(fonts.db.len(), faces);
        // Removed, it is gone from the families, and a style asking for it
        // is set in another face; the face already in use still draws.
        std::fs::remove_dir_all(&sub).unwrap();
        fonts.use_dir(dir.path());
        assert_eq!(fonts.db.len(), faces - 1);
        assert!(fonts.families().iter().all(|f| !f.name.contains("Hebrew")));
        assert_eq!(fonts.chain(&want), before);
        assert!(fonts.faces[after[0]].parse().is_some());
    }

    #[test]
    fn faces_of_one_file_share_its_data() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("a.ttf"), HEBREW).unwrap();
        let mut fonts = Fonts::only(&[]);
        fonts.use_dir(dir.path());
        let id = fonts
            .db
            .faces()
            .find(|f| source_path(&f.source).is_some())
            .unwrap()
            .id;
        let a = fonts.load(id, 400).unwrap();
        let b = fonts.load(id, 700).unwrap();
        // Not a variable face: one face for both weights.
        assert_eq!(a, b);
        assert_eq!(fonts.file_data.len(), 1);
        assert!(Arc::ptr_eq(
            &fonts.faces[a].data,
            fonts.file_data.values().next().unwrap()
        ));
    }

    /// `sfnt` as a WOFF file, each table packed with zlib (as Fontsource's).
    fn woff_of(sfnt: &[u8]) -> Vec<u8> {
        use std::io::Write;
        let u16_at = |o: usize| u16::from_be_bytes(sfnt[o..o + 2].try_into().unwrap());
        let u32_at = |o: usize| u32::from_be_bytes(sfnt[o..o + 4].try_into().unwrap());
        let count = usize::from(u16_at(4));
        let mut head = Vec::new();
        let mut body = Vec::new();
        let start = 44 + 20 * count;
        for i in 0..count {
            let r = 12 + 16 * i;
            let (offset, length) = (u32_at(r + 8) as usize, u32_at(r + 12) as usize);
            let mut z = flate2::write::ZlibEncoder::new(Vec::new(), flate2::Compression::best());
            z.write_all(&sfnt[offset..offset + length]).unwrap();
            let packed = z.finish().unwrap();
            let data = if packed.len() < length {
                packed
            } else {
                sfnt[offset..offset + length].to_vec()
            };
            head.extend_from_slice(&sfnt[r..r + 4]);
            head.extend_from_slice(&((start + body.len()) as u32).to_be_bytes());
            head.extend_from_slice(&(data.len() as u32).to_be_bytes());
            head.extend_from_slice(&(length as u32).to_be_bytes());
            head.extend_from_slice(&sfnt[r + 4..r + 8]);
            body.extend_from_slice(&data);
            body.resize((body.len() + 3) & !3, 0);
        }
        let mut out = b"wOFF".to_vec();
        out.extend_from_slice(&sfnt[0..4]);
        out.extend_from_slice(&((start + body.len()) as u32).to_be_bytes());
        out.extend_from_slice(&(count as u16).to_be_bytes());
        out.extend_from_slice(&[0; 2]);
        out.extend_from_slice(&(sfnt.len() as u32).to_be_bytes());
        out.extend_from_slice(&[0; 24]);
        out.extend_from_slice(&head);
        out.extend_from_slice(&body);
        out
    }

    #[test]
    fn a_woff_file_is_read_as_the_font_it_packs() {
        let sfnt = woff_to_sfnt(&woff_of(HEBREW)).expect("unpacked");
        let face = ttf_parser::Face::parse(&sfnt, 0).expect("a font");
        assert!(face.glyph_index('ש').is_some());
        assert_eq!(
            face.number_of_glyphs(),
            ttf_parser::Face::parse(HEBREW, 0)
                .unwrap()
                .number_of_glyphs()
        );
        assert!(woff_to_sfnt(HEBREW).is_none(), "not a WOFF file");
        assert!(woff_to_sfnt(&woff_of(HEBREW)[..200]).is_none(), "cut short");
        let mut collection = woff_of(HEBREW);
        collection[4..8].copy_from_slice(b"ttcf");
        assert!(woff_to_sfnt(&collection).is_none(), "a collection's flavor");

        // In Fresh's folder, found; removed, gone.
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("hebrew-400-normal.woff"), woff_of(HEBREW)).unwrap();
        let mut fonts = Fonts::only(&[]);
        let faces = fonts.db.len();
        fonts.use_dir(dir.path());
        assert_eq!(fonts.db.len(), faces + 1);
        let family = hebrew_family(&fonts);
        let chain = fonts.chain(&Want {
            families: vec![family],
            weight: 400,
            italic: false,
        });
        assert!(fonts.covers(chain[0], 'ש'));
        std::fs::remove_file(dir.path().join("hebrew-400-normal.woff")).unwrap();
        fonts.use_dir(dir.path());
        assert_eq!(fonts.db.len(), faces);
    }

    /// `font` with its Windows Unicode character map relabelled a Symbol
    /// one: what the shaper reads instead of any other.
    fn as_symbol_font(font: &[u8]) -> Vec<u8> {
        let mut out = font.to_vec();
        let u16_at = |d: &[u8], o: usize| u16::from_be_bytes(d[o..o + 2].try_into().unwrap());
        let count = usize::from(u16_at(font, 4));
        let cmap = (0..count)
            .map(|i| 12 + 16 * i)
            .find(|&r| &font[r..r + 4] == b"cmap")
            .map(|r| u32::from_be_bytes(font[r + 8..r + 12].try_into().unwrap()) as usize)
            .unwrap();
        let mut relabelled = false;
        for i in 0..usize::from(u16_at(font, cmap + 2)) {
            let rec = cmap + 4 + 8 * i;
            if u16_at(font, rec) == 3 && u16_at(font, rec + 2) == 1 {
                out[rec + 3] = 0;
                relabelled = true;
            }
        }
        assert!(relabelled);
        out
    }

    #[test]
    fn a_symbol_font_is_never_set_text_in() {
        let symbol = as_symbol_font(HEBREW);
        assert!(symbol_encoded(
            &ttf_parser::Face::parse(&symbol, 0).unwrap()
        ));
        assert!(!symbol_encoded(
            &ttf_parser::Face::parse(HEBREW, 0).unwrap()
        ));
        let mut fonts = Fonts::only(&[&symbol]);
        let family = hebrew_family(&fonts);
        // Asked for by name, it is passed over: the last resort sets it.
        let chain = fonts.chain(&Want {
            families: vec![family],
            weight: 400,
            italic: false,
        });
        assert_eq!(chain.len(), 1);
        assert!(fonts.faces[chain[0]].info.name.contains("JetBrains"));
        // Nor is it the fallback for a character nothing else has.
        let found = fonts.face_for(&chain, 'ש', 400, false);
        assert_eq!(found, chain[0]);
    }

    #[test]
    fn a_family_in_several_files_is_set_from_all_of_them() {
        // Two files of one family, weight and slant (as Fontsource's, one
        // per script): a style gets both.
        let mut fonts = Fonts::only(&[HEBREW, HEBREW]);
        let family = hebrew_family(&fonts);
        let chain = fonts.chain(&Want {
            families: vec![family],
            weight: 400,
            italic: false,
        });
        assert_eq!(chain.len(), 2);
    }
}
