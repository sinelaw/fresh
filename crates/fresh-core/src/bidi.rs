//! Bidirectional text (UAX #9) for display: the one place Fresh decides how
//! right-to-left and mixed-direction text is laid out on a cell row.
//!
//! Fresh does bidi itself and writes cells in *visual* order; terminals are
//! put in explicit mode (see `terminal_modes`) so they do not reorder again.
//! Everything that paints text onto a cell row — buffer rows, the prompt,
//! `fresh-ui` labels — reorders through here so they agree.
//!
//! The unit of reordering is a *cell unit*: one grapheme cluster as painted
//! (a base letter with its marks). Callers hand in units in logical order and
//! get back the visual permutation plus each unit's resolved embedding level;
//! odd levels are right-to-left and mirror their glyphs (rule L4).
//!
//! Proof-of-concept limits: a row is resolved as its own paragraph with the
//! paragraph's base level given by the caller (so a wrapped paragraph shares
//! one base direction across its rows, but neutral resolution does not look
//! across a wrap break), and Arabic shaping is not done here yet.

use std::sync::atomic::{AtomicBool, AtomicU8, Ordering};

use unicode_bidi::{bidi_class, BidiClass, BidiInfo, Direction, Level, ParagraphBidiInfo};
use unicode_segmentation::UnicodeSegmentation;

/// How a paragraph's base direction is chosen. Each document has its own
/// (`BufferSettings::paragraph_direction` in the editor).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ParagraphMode {
    /// First strong character decides (UAX #9 P2/P3); lines without one
    /// (empty, spaces, digits, punctuation) are left-to-right.
    #[default]
    Auto,
    /// Always left-to-right.
    Ltr,
    /// Always right-to-left.
    Rtl,
}

impl ParagraphMode {
    pub const ALL: [ParagraphMode; 3] =
        [ParagraphMode::Auto, ParagraphMode::Rtl, ParagraphMode::Ltr];

    pub fn name(self) -> &'static str {
        match self {
            ParagraphMode::Auto => "auto",
            ParagraphMode::Ltr => "ltr",
            ParagraphMode::Rtl => "rtl",
        }
    }

    pub fn parse(s: &str) -> Option<Self> {
        match s.trim().to_ascii_lowercase().as_str() {
            "auto" => Some(ParagraphMode::Auto),
            "ltr" => Some(ParagraphMode::Ltr),
            "rtl" => Some(ParagraphMode::Rtl),
            _ => None,
        }
    }

    /// The next mode in the cycle `auto → rtl → ltr → auto`.
    pub fn next(self) -> Self {
        let i = Self::ALL.iter().position(|&m| m == self).unwrap_or(0);
        Self::ALL[(i + 1) % Self::ALL.len()]
    }

    /// Whether each line's own text decides its direction.
    pub fn detects(self) -> bool {
        self == ParagraphMode::Auto
    }

    /// The direction of a line with no strong character (true = RTL).
    pub fn default_rtl(self) -> bool {
        self == ParagraphMode::Rtl
    }

    /// The direction of a paragraph whose first strong character is
    /// `first_strong` (`None`: it has none).
    pub fn resolve(self, first_strong: Option<bool>) -> bool {
        match self {
            ParagraphMode::Ltr => false,
            ParagraphMode::Rtl => true,
            ParagraphMode::Auto => first_strong.unwrap_or(false),
        }
    }
}

// Process-wide switches, so the renderer, the movement actions, the prompt
// and the chrome all read the same value without threading a setting
// through every layer. (Paragraph direction is per document, not here.)
static BIDI_ENABLED: AtomicU8 = AtomicU8::new(1);
static UI_RTL: AtomicU8 = AtomicU8::new(0);

/// Whether Fresh reorders text at all. Off means logical order goes to the
/// screen, as before this module existed (for terminals that insist on
/// doing bidi themselves).
pub fn enabled() -> bool {
    BIDI_ENABLED.load(Ordering::Relaxed) != 0
}

pub fn set_enabled(on: bool) {
    BIDI_ENABLED.store(on as u8, Ordering::Relaxed);
}

/// Whether the user interface is laid out right-to-left (mirrored chrome).
pub fn ui_rtl() -> bool {
    UI_RTL.load(Ordering::Relaxed) != 0
}

pub fn set_ui_rtl(on: bool) {
    UI_RTL.store(on as u8, Ordering::Relaxed);
}

/// Whether a locale code names a right-to-left language.
pub fn locale_is_rtl(locale: &str) -> bool {
    let lang = locale
        .split(['-', '_', '.', '@'])
        .next()
        .unwrap_or("")
        .to_ascii_lowercase();
    matches!(
        lang.as_str(),
        "ar" | "he" | "iw" | "fa" | "ur" | "yi" | "ps" | "sd" | "ug" | "dv" | "ckb"
    )
}

fn class_is_rtl_strong(c: char) -> bool {
    // Arabic-Indic digits (AN) count too: a left-to-right paragraph reorders
    // them (`x ١ ٢` shows as `x ٢ ١`), though they are not strong letters.
    matches!(
        bidi_class(c),
        BidiClass::R
            | BidiClass::AL
            | BidiClass::AN
            | BidiClass::RLE
            | BidiClass::RLO
            | BidiClass::RLI
    )
}

/// Whether `c` can make a left-to-right paragraph display out of logical
/// order (the per-character test behind [`has_rtl`]).
pub fn char_is_rtl(c: char) -> bool {
    !c.is_ascii() && class_is_rtl_strong(c)
}

/// Whether `text` holds anything that can make a left-to-right paragraph
/// display out of logical order. Pure ASCII never does.
pub fn has_rtl(text: &str) -> bool {
    !text.is_ascii()
        && text
            .chars()
            .any(|c| !c.is_ascii() && class_is_rtl_strong(c))
}

/// The first strong direction in `text` (true = RTL), skipping isolates;
/// `None` when the text has no strong character.
pub fn first_strong_rtl(text: &str) -> Option<bool> {
    if text.is_ascii() {
        return if text.bytes().any(|b| b.is_ascii_alphabetic()) {
            Some(false)
        } else {
            None
        };
    }
    match unicode_bidi::get_base_direction(text) {
        Direction::Ltr => Some(false),
        Direction::Rtl => Some(true),
        Direction::Mixed => None,
    }
}

/// The direction of a buffer line as the editor shows it: under `mode`,
/// with bidi controls skipped while they are drawn as markers (a marker is
/// not a strong character). Rendering and the arrow-key swap both use this,
/// so they agree on every line.
pub fn line_is_rtl(text: &str, mode: ParagraphMode) -> bool {
    if !mode.detects() {
        return mode.default_rtl();
    }
    mode.resolve(line_first_strong(text))
}

/// The first strong direction of a buffer line as the editor shows it (bidi
/// controls drawn as markers are not strong characters); `None` when it has
/// none.
pub fn line_first_strong(text: &str) -> Option<bool> {
    if !show_controls() || text.is_ascii() || !text.chars().any(|c| marker_name(c).is_some()) {
        return first_strong_rtl(text);
    }
    let shown: String = text.chars().filter(|&c| marker_name(c).is_none()).collect();
    first_strong_rtl(&shown)
}

/// How many lines above a line with no strong character [`line_is_rtl_in`]
/// looks through for one.
pub const NEUTRAL_LOOKBACK_LINES: usize = 64;

/// The direction of a buffer line in its document: [`line_is_rtl`], except
/// that under `Auto` a line with no strong character of its own (a list's
/// freshly continued `- `, a number, a blank line) reads as the nearest line
/// above that has one, up to [`NEUTRAL_LOOKBACK_LINES`] back. A Hebrew list's
/// next bullet appeared on the left and jumped to the right at its first
/// letter. `above` yields the lines above, nearest first; it is only read
/// for a line with no strong character.
pub fn line_is_rtl_in<S: AsRef<str>>(
    text: &str,
    mode: ParagraphMode,
    above: impl IntoIterator<Item = S>,
) -> bool {
    if !mode.detects() {
        return mode.default_rtl();
    }
    mode.resolve(line_first_strong(text).or_else(|| {
        above
            .into_iter()
            .take(NEUTRAL_LOOKBACK_LINES)
            .find_map(|line| line_first_strong(line.as_ref()))
    }))
}

/// Whether a paragraph whose text is `text` is right-to-left under `mode`.
pub fn paragraph_is_rtl(text: &str, mode: ParagraphMode) -> bool {
    if !mode.detects() {
        return mode.default_rtl();
    }
    mode.resolve(first_strong_rtl(text))
}

/// Whether a nonspacing mark (it rides in the cell of the character before
/// it rather than standing as a unit of its own).
pub fn is_nonspacing_mark(c: char) -> bool {
    bidi_class(c) == BidiClass::NSM
}

/// The glyph to show for `c` at an RTL level (rule L4): `(` ↔ `)` and so on.
pub fn mirror(c: char) -> char {
    if let Some(m) = unicode_bidi_mirroring::get_mirrored(c) {
        return m;
    }
    // Not mirrored by Unicode, but a frame drawn right to left (a markdown
    // table, a quote rail) only reads as a frame with its corners and
    // half-blocks swapped.
    match c {
        '┌' => '┐',
        '┐' => '┌',
        '└' => '┘',
        '┘' => '└',
        '├' => '┤',
        '┤' => '├',
        '╭' => '╮',
        '╮' => '╭',
        '╰' => '╯',
        '╯' => '╰',
        '▌' => '▐',
        '▐' => '▌',
        '▏' => '▕',
        '▕' => '▏',
        _ => c,
    }
}

/// `s` with every mirrorable character mirrored.
pub fn mirror_str(s: &str) -> String {
    s.chars().map(mirror).collect()
}

/// A chrome glyph's shape in a right-to-left UI, for the pointing glyphs
/// Unicode does not mirror: Powerline's section ends (``/``, ``/``,
/// the slants), triangles and arrows, and the Nerd Font chevrons and carets
/// a theme draws folds with. Where the layout has mirrored a cap or a
/// transition to the other side of its segment, the glyph has to point the
/// other way too, or a rounded end bulges into its own segment.
///
/// Characters Unicode mirrors (`(`, `›`, `«`) are left alone: text drawn at
/// a right-to-left level mirrors them already, and mirroring here as well
/// would turn them back.
pub fn mirror_glyph(c: char) -> char {
    const PAIRS: &[(char, char)] = &[
        // Powerline and its extras: solid and thin arrows, half circles,
        // slants, flames, pixelated and trapezoid ends.
        ('\u{e0b0}', '\u{e0b2}'),
        ('\u{e0b1}', '\u{e0b3}'),
        ('\u{e0b4}', '\u{e0b6}'),
        ('\u{e0b5}', '\u{e0b7}'),
        ('\u{e0b8}', '\u{e0ba}'),
        ('\u{e0b9}', '\u{e0bb}'),
        ('\u{e0bc}', '\u{e0be}'),
        ('\u{e0bd}', '\u{e0bf}'),
        ('\u{e0c0}', '\u{e0c2}'),
        ('\u{e0c1}', '\u{e0c3}'),
        ('\u{e0c4}', '\u{e0c5}'),
        ('\u{e0c6}', '\u{e0c7}'),
        ('\u{e0d2}', '\u{e0d4}'),
        // Triangles and arrows.
        ('▸', '◂'),
        ('▶', '◀'),
        ('►', '◄'),
        ('▹', '◃'),
        ('▷', '◁'),
        ('→', '←'),
        ('⇒', '⇐'),
        ('⟶', '⟵'),
        // Nerd Font (Font Awesome, Octicons, Codicons).
        ('\u{f053}', '\u{f054}'),
        ('\u{f060}', '\u{f061}'),
        ('\u{f0d9}', '\u{f0da}'),
        ('\u{f100}', '\u{f101}'),
        ('\u{f104}', '\u{f105}'),
        ('\u{f137}', '\u{f138}'),
        ('\u{f432}', '\u{f434}'),
        ('\u{f438}', '\u{f44a}'),
        ('\u{f460}', '\u{f47d}'),
        ('\u{ea9b}', '\u{ea9c}'),
        ('\u{eab5}', '\u{eab6}'),
        ('\u{eb6f}', '\u{eb70}'),
    ];
    PAIRS
        .iter()
        .find_map(|&(a, b)| match c {
            _ if c == a => Some(b),
            _ if c == b => Some(a),
            _ => None,
        })
        .unwrap_or(c)
}

/// `s` with every pointing chrome glyph turned the other way; see
/// [`mirror_glyph`].
pub fn mirror_glyphs(s: &str) -> String {
    s.chars().map(mirror_glyph).collect()
}

/// Visual layout of one row of cell units.
#[derive(Debug, Clone)]
pub struct VisualOrder {
    /// `order[visual_index] = logical_index`.
    pub order: Vec<usize>,
    /// Resolved level of each unit, by logical index (odd = RTL).
    pub levels: Vec<u8>,
}

impl VisualOrder {
    pub fn is_rtl_at(&self, logical: usize) -> bool {
        self.levels.get(logical).is_some_and(|l| l % 2 == 1)
    }
}

/// Reorder a row of cell units. `units` are the units' texts in logical
/// order; `para_rtl` is the paragraph's base direction. Returns `None` when
/// the row displays in logical order unchanged (the common case), so callers
/// can skip all work.
pub fn reorder_units(units: &[&str], para_rtl: bool) -> Option<VisualOrder> {
    if units.is_empty() {
        return None;
    }
    if !para_rtl && !units.iter().any(|u| has_rtl(u)) {
        return None;
    }
    let mut text = String::new();
    let mut starts = Vec::with_capacity(units.len());
    for u in units {
        starts.push(text.len());
        // A unit with no text (an empty cell) still needs a character to
        // carry a level; a space is neutral and takes its neighbours'.
        if u.is_empty() {
            text.push(' ');
        } else {
            text.push_str(u);
        }
    }
    let base = if para_rtl { Level::rtl() } else { Level::ltr() };
    let info = ParagraphBidiInfo::new(&text, Some(base));
    let byte_levels = info.reordered_levels(0..text.len());
    let unit_levels: Vec<Level> = starts.iter().map(|&s| byte_levels[s]).collect();
    let order = BidiInfo::reorder_visual(&unit_levels);
    Some(VisualOrder {
        order,
        levels: unit_levels.iter().map(|l| l.number()).collect(),
    })
}

/// A grapheme cluster of a single-row string, placed visually.
#[derive(Debug, Clone)]
pub struct VisualCluster {
    /// Byte range of the cluster in the logical string.
    pub range: std::ops::Range<usize>,
    /// Whether it sits at an RTL level (mirror it when drawing).
    pub rtl: bool,
}

/// Lay out a single-row string: its grapheme clusters in visual order.
/// `None` when it displays in logical order unchanged.
pub fn visual_clusters(text: &str, para_rtl: bool) -> Option<Vec<VisualCluster>> {
    if !para_rtl && !has_rtl(text) {
        return None;
    }
    let mut ranges: Vec<std::ops::Range<usize>> = Vec::new();
    for (i, g) in text.grapheme_indices(true) {
        ranges.push(i..i + g.len());
    }
    let units: Vec<&str> = ranges.iter().map(|r| &text[r.clone()]).collect();
    let vo = reorder_units(&units, para_rtl)?;
    Some(
        vo.order
            .iter()
            .map(|&li| VisualCluster {
                range: ranges[li].clone(),
                rtl: vo.is_rtl_at(li),
            })
            .collect(),
    )
}

/// `text` in visual order as a string, mirrored where RTL. For labels that
/// are painted as plain strings (no caret, no per-cluster style).
pub fn visual_string(text: &str, para_rtl: bool) -> Option<String> {
    let clusters = visual_clusters(text, para_rtl)?;
    let mut out = String::with_capacity(text.len());
    for c in clusters {
        let g = &text[c.range];
        if c.rtl {
            out.push_str(&mirror_str(g));
        } else {
            out.push_str(g);
        }
    }
    Some(out)
}

static SHOW_CONTROLS: AtomicBool = AtomicBool::new(true);

/// Whether bidi control characters are drawn as visible markers.
pub fn show_controls() -> bool {
    SHOW_CONTROLS.load(Ordering::Relaxed)
}

pub fn set_show_controls(on: bool) {
    SHOW_CONTROLS.store(on, Ordering::Relaxed);
}

/// The marker a bidi control is drawn as, when markers are on: the
/// embeddings, overrides and isolates (what a "Trojan Source" attack hides
/// in). The marks (LRM, RLM, ALM) are not marked: they only steer the
/// neutrals beside them, and are common in localisation files.
pub fn marker_name(c: char) -> Option<&'static str> {
    if !show_controls() || matches!(c, '\u{200E}' | '\u{200F}' | '\u{061C}') {
        return None;
    }
    control_name(c)
}

/// The short name of a bidi formatting character, for its visible marker.
pub fn control_name(c: char) -> Option<&'static str> {
    Some(match c {
        '\u{202A}' => "LRE",
        '\u{202B}' => "RLE",
        '\u{202C}' => "PDF",
        '\u{202D}' => "LRO",
        '\u{202E}' => "RLO",
        '\u{2066}' => "LRI",
        '\u{2067}' => "RLI",
        '\u{2068}' => "FSI",
        '\u{2069}' => "PDI",
        '\u{200E}' => "LRM",
        '\u{200F}' => "RLM",
        '\u{061C}' => "ALM",
        _ => return None,
    })
}

/// The key a Hebrew (SI-1452) or Arabic (PC) layout letter sits on in a US
/// layout: what a Ctrl/Alt shortcut typed in that layout means.
pub fn us_key_for(c: char) -> Option<char> {
    const HE: &[(char, char)] = &[
        ('ק', 'e'),
        ('ר', 'r'),
        ('א', 't'),
        ('ט', 'y'),
        ('ו', 'u'),
        ('ן', 'i'),
        ('ם', 'o'),
        ('פ', 'p'),
        ('ש', 'a'),
        ('ד', 's'),
        ('ג', 'd'),
        ('כ', 'f'),
        ('ע', 'g'),
        ('י', 'h'),
        ('ח', 'j'),
        ('ל', 'k'),
        ('ך', 'l'),
        ('ף', ';'),
        ('ז', 'z'),
        ('ס', 'x'),
        ('ב', 'c'),
        ('ה', 'v'),
        ('נ', 'b'),
        ('מ', 'n'),
        ('צ', 'm'),
        ('ת', ','),
        ('ץ', '.'),
    ];
    const AR: &[(char, char)] = &[
        ('ض', 'q'),
        ('ص', 'w'),
        ('ث', 'e'),
        ('ق', 'r'),
        ('ف', 't'),
        ('غ', 'y'),
        ('ع', 'u'),
        ('ه', 'i'),
        ('خ', 'o'),
        ('ح', 'p'),
        ('ج', '['),
        ('د', ']'),
        ('ش', 'a'),
        ('س', 's'),
        ('ي', 'd'),
        ('ب', 'f'),
        ('ل', 'g'),
        ('ا', 'h'),
        ('ت', 'j'),
        ('ن', 'k'),
        ('م', 'l'),
        ('ك', ';'),
        ('ط', '\''),
        ('ئ', 'z'),
        ('ء', 'x'),
        ('ؤ', 'c'),
        ('ر', 'v'),
        ('ى', 'n'),
        ('ة', 'm'),
        ('و', ','),
        ('ز', '.'),
        ('ظ', '/'),
    ];
    HE.iter()
        .chain(AR.iter())
        .find(|(k, _)| *k == c)
        .map(|(_, v)| *v)
}

/// The base direction of a piece of interface text (a label, the prompt's
/// input): its first strong character's, or the UI's when it has none
/// (HTML `dir=auto`). Matches `fresh_ui::render::bidi::base_rtl`.
pub fn ui_text_rtl(text: &str) -> bool {
    first_strong_rtl(text).unwrap_or_else(ui_rtl)
}

/// The direction of one line of the UI built from several texts — a
/// prompt's label and its input, a suggestion's name and its description.
/// A line wholly in a left-to-right script (an English command in a Hebrew
/// UI) runs left to right, one wholly in a right-to-left script runs right
/// to left, and a mixed one (a Hebrew command behind its plugin's English
/// name) or one with no letters at all (`>` alone) follows the UI.
pub fn ui_line_rtl<'a>(texts: impl IntoIterator<Item = &'a str>) -> bool {
    let (mut rtl, mut ltr) = (false, false);
    for c in texts.into_iter().flat_map(str::chars) {
        match bidi_class(c) {
            BidiClass::R | BidiClass::AL => rtl = true,
            BidiClass::L => ltr = true,
            _ => {}
        }
    }
    match (rtl, ltr) {
        (true, false) => true,
        (false, true) => false,
        _ => ui_rtl(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A line with no strong letter of its own reads as the nearest line
    /// above that has one, under `Auto` only.
    #[test]
    fn a_neutral_line_takes_the_direction_of_the_line_above() {
        let he = "\u{05e9}\u{05dc}\u{05d5}\u{05dd}";
        let above = ["", "- 3", "- \u{05e9}\u{05dc}\u{05d5}\u{05dd}", "hello"];
        assert!(line_is_rtl_in("- ", ParagraphMode::Auto, above));
        assert!(!line_is_rtl_in("- ", ParagraphMode::Auto, ["hello", he]));
        assert!(!line_is_rtl_in(
            "- ",
            ParagraphMode::Auto,
            Vec::<&str>::new()
        ));
        // Its own letter decides, whatever is above.
        assert!(!line_is_rtl_in("- x", ParagraphMode::Auto, [he]));
        // A fixed direction is the document's.
        assert!(!line_is_rtl_in("- ", ParagraphMode::Ltr, [he]));
        assert!(line_is_rtl_in("- ", ParagraphMode::Rtl, ["hello"]));
        // It looks back only so far.
        let far: Vec<&str> = std::iter::repeat_n("", NEUTRAL_LOOKBACK_LINES)
            .chain([he])
            .collect();
        assert!(!line_is_rtl_in("- ", ParagraphMode::Auto, far));
    }

    #[test]
    fn a_document_direction_decides_its_lines() {
        let he = "\u{5e9}\u{5dc}\u{5d5}\u{5dd}";
        for (mode, empty, digits, english, hebrew) in [
            (ParagraphMode::Auto, false, false, false, true),
            (ParagraphMode::Rtl, true, true, true, true),
            (ParagraphMode::Ltr, false, false, false, false),
        ] {
            assert_eq!(paragraph_is_rtl("", mode), empty, "{mode:?} empty");
            assert_eq!(paragraph_is_rtl("- 123", mode), digits, "{mode:?} digits");
            assert_eq!(paragraph_is_rtl("hello", mode), english, "{mode:?} english");
            assert_eq!(paragraph_is_rtl(he, mode), hebrew, "{mode:?} hebrew");
        }
        for mode in ParagraphMode::ALL {
            assert_eq!(ParagraphMode::parse(mode.name()), Some(mode));
        }
        assert_eq!(ParagraphMode::Ltr.next(), ParagraphMode::Auto);
    }

    #[test]
    fn mixed_line_orders_runs() {
        // "abc אבג 123" in an LTR paragraph: the Hebrew word reverses, and
        // the number after it joins its run (W7 sees no L before it, N1
        // takes the space between), keeping its own digit order.
        let s = "abc \u{5d0}\u{5d1}\u{5d2} 123";
        let v = visual_string(s, false).unwrap();
        assert_eq!(v, "abc 123 \u{5d2}\u{5d1}\u{5d0}");
        // With a Latin word in between, the number stays on its own.
        let v = visual_string("abc \u{5d0}\u{5d1} x 123", false).unwrap();
        assert_eq!(v, "abc \u{5d1}\u{5d0} x 123");
        // RTL paragraph: runs right to left, number keeps its digit order.
        let v = visual_string("\u{5d0}\u{5d1} 123 abc", true).unwrap();
        assert_eq!(v, "abc 123 \u{5d1}\u{5d0}");
    }

    #[test]
    fn brackets_mirror() {
        let v = visual_string("\u{5d0}(\u{5d1})", true).unwrap();
        assert_eq!(v, "(\u{5d1})\u{5d0}");
    }
}
