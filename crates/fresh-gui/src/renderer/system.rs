//! Fonts installed on the system, for characters the given fonts lack (CJK,
//! emoji, scripts nothing embedded covers).
//!
//! The system's fonts are found (fontdb: the platform's font folders, and
//! fontconfig's on Linux), and each face's character coverage read, on a
//! thread of their own started with the backend, so drawing never waits for
//! it. Until it is done a character only they have is drawn as the box;
//! [`SystemFonts::arrived`] says when to draw it again. A font is loaded
//! (and kept for the rest of the process) the first time it is chosen.
//!
//! Faces are tried in this order: families known to be good for the
//! purpose (color emoji fonts first for emoji, after everything else for
//! the rest, since emoji fonts also carry digits and `#`), then monospaced
//! faces, then the rest; regular upright faces before others.

use std::collections::HashMap;

use rustybuzz::ttf_parser;

use super::font::Font;

/// Families tried first for emoji, best first.
const EMOJI_FAMILIES: &[&str] = &[
    "Noto Color Emoji",
    "Apple Color Emoji",
    "Segoe UI Emoji",
    "Twemoji",
    "Twemoji Mozilla",
    "JoyPixels",
    "OpenMoji",
    "Noto Emoji",
    "Segoe UI Symbol",
];

/// Families tried first for everything else: monospaced CJK, then the
/// systems' CJK UI fonts (Simplified Chinese first, where they differ).
const TEXT_FAMILIES: &[&str] = &[
    "Noto Sans Mono CJK SC",
    "Sarasa Mono SC",
    "Source Han Mono SC",
    "Noto Sans Mono",
    "DejaVu Sans Mono",
    "Noto Sans CJK SC",
    "Source Han Sans SC",
    "Microsoft YaHei",
    "PingFang SC",
    "Hiragino Sans GB",
    "Noto Sans CJK JP",
    "Yu Gothic",
    "Hiragino Sans",
    "Noto Sans CJK KR",
    "Malgun Gothic",
    "Apple SD Gothic Neo",
    "Noto Sans CJK TC",
    "Microsoft JhengHei",
    "Segoe UI Symbol",
    "Noto Sans Symbols 2",
    "Noto Sans Symbols",
];

/// Whether `ch` is drawn as emoji by preference.
pub(crate) fn is_emoji(ch: char) -> bool {
    matches!(u32::from(ch),
        0x1F000..=0x1FAFF | 0x2600..=0x27BF | 0x2B00..=0x2BFF | 0xFE0F)
}

/// One face: who it is and which characters it has.
struct Face {
    id: fontdb::ID,
    family: String,
    monospaced: bool,
    regular: bool,
    /// Sorted, non-overlapping inclusive ranges of code points.
    coverage: Vec<(u32, u32)>,
}

impl Face {
    fn covers(&self, ch: char) -> bool {
        let c = u32::from(ch);
        let i = self.coverage.partition_point(|&(_, end)| end < c);
        self.coverage.get(i).is_some_and(|&(start, _)| start <= c)
    }
}

/// What the scan found.
struct Scanned {
    db: fontdb::Database,
    faces: Vec<Face>,
    /// In the order they are tried for text and for emoji (indices into
    /// `faces`).
    text_order: Vec<usize>,
    emoji_order: Vec<usize>,
}

#[derive(Default)]
enum Scan {
    #[default]
    NotStarted,
    Running(std::thread::JoinHandle<Scanned>),
    Done(Scanned),
    /// The scan's thread panicked: no system fonts.
    Failed,
}

/// The system's fonts, as a last fallback.
#[derive(Default)]
pub(crate) struct SystemFonts {
    scan: Scan,
    /// The face found for a character (`None`: no face has it).
    by_char: HashMap<char, Option<usize>>,
    /// A character was looked for before the scan was done.
    missed: bool,
}

impl SystemFonts {
    /// Start finding the system's fonts, on a thread of their own.
    pub fn start(&mut self) {
        if matches!(self.scan, Scan::NotStarted) {
            self.scan = std::thread::Builder::new()
                .name("system fonts".into())
                .spawn(scan)
                .map_or(Scan::Failed, Scan::Running);
        }
    }

    /// The scan's result, once it is done.
    fn scanned(&mut self) -> Option<&Scanned> {
        if let Scan::Running(handle) = &self.scan {
            if !handle.is_finished() {
                return None;
            }
            let Scan::Running(handle) = std::mem::take(&mut self.scan) else {
                unreachable!()
            };
            self.scan = handle.join().map_or(Scan::Failed, Scan::Done);
        }
        match &self.scan {
            Scan::Done(scanned) => Some(scanned),
            _ => None,
        }
    }

    /// Whether the scan has just finished after a character was looked for
    /// without it: the rows drawn meanwhile should be drawn again. True
    /// once.
    pub fn arrived(&mut self) -> bool {
        if self.missed && self.scanned().is_some() {
            self.missed = false;
            return true;
        }
        false
    }

    /// The first face (in preference order) with `ch`, by index; `None`
    /// too while the scan is not done.
    pub fn find(&mut self, ch: char) -> Option<usize> {
        if let Some(found) = self.by_char.get(&ch) {
            return *found;
        }
        self.start();
        let Some(scanned) = self.scanned() else {
            self.missed = true;
            return None;
        };
        let order = if is_emoji(ch) {
            &scanned.emoji_order
        } else {
            &scanned.text_order
        };
        let found = order.iter().copied().find(|&i| scanned.faces[i].covers(ch));
        self.by_char.insert(ch, found);
        found
    }

    /// Whether face `index` has `ch`.
    pub fn covers(&self, index: usize, ch: char) -> bool {
        match &self.scan {
            Scan::Done(scanned) => scanned.faces.get(index).is_some_and(|f| f.covers(ch)),
            _ => false,
        }
    }

    /// Face `index`, loaded. Its data is kept for the rest of the process
    /// (fonts are few, and loaded once).
    pub fn load(&self, index: usize) -> Option<Font<'static>> {
        let Scan::Done(scanned) = &self.scan else {
            return None;
        };
        let face = scanned.faces.get(index)?;
        let (data, face_index) = scanned
            .db
            .with_face_data(face.id, |data, i| (data.to_vec(), i))?;
        // Kept only once it reads as a font.
        rustybuzz::ttf_parser::Face::parse(&data, face_index).ok()?;
        let data: &'static [u8] = Box::leak(data.into_boxed_slice());
        tracing::info!("using the system font {} as a fallback", face.family);
        Font::from_collection(data, face_index)
    }
}

/// Find the system's fonts and read what each one covers.
fn scan() -> Scanned {
    let mut db = fontdb::Database::new();
    db.load_system_fonts();
    let mut faces = Vec::new();
    for info in db.faces() {
        let family = info
            .families
            .first()
            .map(|(name, _)| name.clone())
            .unwrap_or_default();
        let regular = info.style == fontdb::Style::Normal && info.weight == fontdb::Weight::NORMAL;
        let coverage = db.with_face_data(info.id, coverage).flatten();
        if let Some(coverage) = coverage {
            faces.push(Face {
                id: info.id,
                family,
                monospaced: info.monospaced,
                regular,
                coverage,
            });
        }
    }
    let rank = |names: &[&str], face: &Face| {
        names
            .iter()
            .position(|n| n.eq_ignore_ascii_case(&face.family))
            .unwrap_or(names.len())
    };
    let mut text_order: Vec<usize> = (0..faces.len()).collect();
    text_order.sort_by_key(|&i| {
        let f = &faces[i];
        let emoji = rank(EMOJI_FAMILIES, f) < EMOJI_FAMILIES.len();
        (emoji, rank(TEXT_FAMILIES, f), !f.monospaced, !f.regular)
    });
    let mut emoji_order: Vec<usize> = (0..faces.len()).collect();
    emoji_order.sort_by_key(|&i| {
        let f = &faces[i];
        (
            rank(EMOJI_FAMILIES, f),
            !f.regular,
            rank(TEXT_FAMILIES, f),
            !f.monospaced,
        )
    });
    tracing::debug!("{} system font faces", faces.len());
    Scanned {
        db,
        faces,
        text_order,
        emoji_order,
    }
}

/// The code points a face maps, as sorted inclusive ranges.
fn coverage(data: &[u8], index: u32) -> Option<Vec<(u32, u32)>> {
    let face = ttf_parser::Face::parse(data, index).ok()?;
    let mut points: Vec<u32> = Vec::new();
    for subtable in face.tables().cmap?.subtables {
        if subtable.is_unicode() {
            subtable.codepoints(|c| points.push(c));
        }
    }
    points.sort_unstable();
    points.dedup();
    let mut ranges: Vec<(u32, u32)> = Vec::new();
    for c in points {
        match ranges.last_mut() {
            Some((_, end)) if *end + 1 == c => *end = c,
            _ => ranges.push((c, c)),
        }
    }
    Some(ranges)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn coverage_ranges_and_lookup() {
        let ranges = coverage(super::super::font::tests::MAIN, 0).unwrap();
        let face = Face {
            id: fontdb::ID::dummy(),
            family: String::new(),
            monospaced: true,
            regular: true,
            coverage: ranges,
        };
        assert!(face.covers('a'));
        assert!(face.covers('~'));
        assert!(!face.covers('中'));
        assert!(!face.covers('\u{5D0}'));
    }

    #[test]
    fn emoji_ranges() {
        assert!(is_emoji('🙂'));
        assert!(is_emoji('❤'));
        assert!(!is_emoji('中'));
        assert!(!is_emoji('a'));
    }

    #[test]
    fn lookups_do_not_wait_for_the_scan_and_it_says_when_it_arrives() {
        let mut fonts = SystemFonts::default();
        fonts.start();
        // Look until the scan is done; those before it get nothing.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(60);
        while fonts.scanned().is_none() {
            assert!(
                std::time::Instant::now() < deadline,
                "the scan never finished"
            );
            let _ = fonts.find('\u{10FFFD}');
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        // Done after a miss: arrived, once; done without one: not.
        let missed = fonts.missed;
        assert_eq!(fonts.arrived(), missed);
        assert!(!fonts.arrived());
        // From now on, answers (and remembers them) without missing.
        let _ = fonts.find('\u{10FFFD}');
        assert!(!fonts.missed);
    }
}
