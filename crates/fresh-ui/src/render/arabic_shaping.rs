//! Arabic contextual shaping for a cell grid: each letter becomes the
//! presentation form (isolated, final, initial, medial) its neighbours call
//! for, so a terminal that draws characters one cell at a time still shows
//! joined script. Generated from UnicodeData decompositions of the
//! Arabic Presentation Forms blocks.

/// `(base, isolated, final, initial, medial)`; 0 where a form does not exist.
/// A letter with an initial form is dual-joining; one without joins only
/// to the letter before it.
const FORMS: &[(u32, u32, u32, u32, u32)] = &[
    (0x0621, 0xFE80, 0x0000, 0x0000, 0x0000),
    (0x0622, 0xFE81, 0xFE82, 0x0000, 0x0000),
    (0x0623, 0xFE83, 0xFE84, 0x0000, 0x0000),
    (0x0624, 0xFE85, 0xFE86, 0x0000, 0x0000),
    (0x0625, 0xFE87, 0xFE88, 0x0000, 0x0000),
    (0x0626, 0xFE89, 0xFE8A, 0xFE8B, 0xFE8C),
    (0x0627, 0xFE8D, 0xFE8E, 0x0000, 0x0000),
    (0x0628, 0xFE8F, 0xFE90, 0xFE91, 0xFE92),
    (0x0629, 0xFE93, 0xFE94, 0x0000, 0x0000),
    (0x062A, 0xFE95, 0xFE96, 0xFE97, 0xFE98),
    (0x062B, 0xFE99, 0xFE9A, 0xFE9B, 0xFE9C),
    (0x062C, 0xFE9D, 0xFE9E, 0xFE9F, 0xFEA0),
    (0x062D, 0xFEA1, 0xFEA2, 0xFEA3, 0xFEA4),
    (0x062E, 0xFEA5, 0xFEA6, 0xFEA7, 0xFEA8),
    (0x062F, 0xFEA9, 0xFEAA, 0x0000, 0x0000),
    (0x0630, 0xFEAB, 0xFEAC, 0x0000, 0x0000),
    (0x0631, 0xFEAD, 0xFEAE, 0x0000, 0x0000),
    (0x0632, 0xFEAF, 0xFEB0, 0x0000, 0x0000),
    (0x0633, 0xFEB1, 0xFEB2, 0xFEB3, 0xFEB4),
    (0x0634, 0xFEB5, 0xFEB6, 0xFEB7, 0xFEB8),
    (0x0635, 0xFEB9, 0xFEBA, 0xFEBB, 0xFEBC),
    (0x0636, 0xFEBD, 0xFEBE, 0xFEBF, 0xFEC0),
    (0x0637, 0xFEC1, 0xFEC2, 0xFEC3, 0xFEC4),
    (0x0638, 0xFEC5, 0xFEC6, 0xFEC7, 0xFEC8),
    (0x0639, 0xFEC9, 0xFECA, 0xFECB, 0xFECC),
    (0x063A, 0xFECD, 0xFECE, 0xFECF, 0xFED0),
    (0x0641, 0xFED1, 0xFED2, 0xFED3, 0xFED4),
    (0x0642, 0xFED5, 0xFED6, 0xFED7, 0xFED8),
    (0x0643, 0xFED9, 0xFEDA, 0xFEDB, 0xFEDC),
    (0x0644, 0xFEDD, 0xFEDE, 0xFEDF, 0xFEE0),
    (0x0645, 0xFEE1, 0xFEE2, 0xFEE3, 0xFEE4),
    (0x0646, 0xFEE5, 0xFEE6, 0xFEE7, 0xFEE8),
    (0x0647, 0xFEE9, 0xFEEA, 0xFEEB, 0xFEEC),
    (0x0648, 0xFEED, 0xFEEE, 0x0000, 0x0000),
    (0x0649, 0xFEEF, 0xFEF0, 0xFBE8, 0xFBE9),
    (0x064A, 0xFEF1, 0xFEF2, 0xFEF3, 0xFEF4),
    (0x0671, 0xFB50, 0xFB51, 0x0000, 0x0000),
    (0x0677, 0xFBDD, 0x0000, 0x0000, 0x0000),
    (0x0679, 0xFB66, 0xFB67, 0xFB68, 0xFB69),
    (0x067A, 0xFB5E, 0xFB5F, 0xFB60, 0xFB61),
    (0x067B, 0xFB52, 0xFB53, 0xFB54, 0xFB55),
    (0x067E, 0xFB56, 0xFB57, 0xFB58, 0xFB59),
    (0x067F, 0xFB62, 0xFB63, 0xFB64, 0xFB65),
    (0x0680, 0xFB5A, 0xFB5B, 0xFB5C, 0xFB5D),
    (0x0683, 0xFB76, 0xFB77, 0xFB78, 0xFB79),
    (0x0684, 0xFB72, 0xFB73, 0xFB74, 0xFB75),
    (0x0686, 0xFB7A, 0xFB7B, 0xFB7C, 0xFB7D),
    (0x0687, 0xFB7E, 0xFB7F, 0xFB80, 0xFB81),
    (0x0688, 0xFB88, 0xFB89, 0x0000, 0x0000),
    (0x068C, 0xFB84, 0xFB85, 0x0000, 0x0000),
    (0x068D, 0xFB82, 0xFB83, 0x0000, 0x0000),
    (0x068E, 0xFB86, 0xFB87, 0x0000, 0x0000),
    (0x0691, 0xFB8C, 0xFB8D, 0x0000, 0x0000),
    (0x0698, 0xFB8A, 0xFB8B, 0x0000, 0x0000),
    (0x06A4, 0xFB6A, 0xFB6B, 0xFB6C, 0xFB6D),
    (0x06A6, 0xFB6E, 0xFB6F, 0xFB70, 0xFB71),
    (0x06A9, 0xFB8E, 0xFB8F, 0xFB90, 0xFB91),
    (0x06AD, 0xFBD3, 0xFBD4, 0xFBD5, 0xFBD6),
    (0x06AF, 0xFB92, 0xFB93, 0xFB94, 0xFB95),
    (0x06B1, 0xFB9A, 0xFB9B, 0xFB9C, 0xFB9D),
    (0x06B3, 0xFB96, 0xFB97, 0xFB98, 0xFB99),
    (0x06BA, 0xFB9E, 0xFB9F, 0x0000, 0x0000),
    (0x06BB, 0xFBA0, 0xFBA1, 0xFBA2, 0xFBA3),
    (0x06BE, 0xFBAA, 0xFBAB, 0xFBAC, 0xFBAD),
    (0x06C0, 0xFBA4, 0xFBA5, 0x0000, 0x0000),
    (0x06C1, 0xFBA6, 0xFBA7, 0xFBA8, 0xFBA9),
    (0x06C5, 0xFBE0, 0xFBE1, 0x0000, 0x0000),
    (0x06C6, 0xFBD9, 0xFBDA, 0x0000, 0x0000),
    (0x06C7, 0xFBD7, 0xFBD8, 0x0000, 0x0000),
    (0x06C8, 0xFBDB, 0xFBDC, 0x0000, 0x0000),
    (0x06C9, 0xFBE2, 0xFBE3, 0x0000, 0x0000),
    (0x06CB, 0xFBDE, 0xFBDF, 0x0000, 0x0000),
    (0x06CC, 0xFBFC, 0xFBFD, 0xFBFE, 0xFBFF),
    (0x06D0, 0xFBE4, 0xFBE5, 0xFBE6, 0xFBE7),
    (0x06D2, 0xFBAE, 0xFBAF, 0x0000, 0x0000),
    (0x06D3, 0xFBB0, 0xFBB1, 0x0000, 0x0000),
];

fn forms(c: char) -> Option<(u32, u32, u32, u32)> {
    let cp = c as u32;
    FORMS
        .binary_search_by_key(&cp, |r| r.0)
        .ok()
        .map(|i| (FORMS[i].1, FORMS[i].2, FORMS[i].3, FORMS[i].4))
}

#[derive(Clone, Copy, PartialEq)]
enum Join {
    /// Joins on both sides.
    Dual,
    /// Joins only to the letter before it.
    Right,
    /// Tatweel and ZWJ: join whatever is on either side.
    Causing,
    /// Combining marks (harakat): skipped when looking for a neighbour.
    Transparent,
    None,
}

fn join_type(c: char) -> Join {
    if c == '\u{0640}' || c == '\u{200D}' {
        return Join::Causing;
    }
    if unicode_bidi::bidi_class(c) == unicode_bidi::BidiClass::NSM {
        return Join::Transparent;
    }
    match forms(c) {
        // Only an isolated form (hamza): joins to nothing.
        Some((_, 0, 0, _)) => Join::None,
        Some((_, _, ini, _)) if ini != 0 => Join::Dual,
        Some(_) => Join::Right,
        None => Join::None,
    }
}

/// The lam-alef ligature for a lam followed by alef `c`: (isolated, final).
fn lam_alef(c: Option<char>) -> Option<(u32, u32)> {
    match c? {
        '\u{0622}' => Some((0xFEF5, 0xFEF6)),
        '\u{0623}' => Some((0xFEF7, 0xFEF8)),
        '\u{0625}' => Some((0xFEF9, 0xFEFA)),
        '\u{0627}' => Some((0xFEFB, 0xFEFC)),
        _ => None,
    }
}

/// Whether `text` has a letter this module shapes.
pub fn needs_shaping(text: &str) -> bool {
    text.chars()
        .any(|c| ('\u{0620}'..='\u{06FF}').contains(&c) && forms(c).is_some())
}

/// Shape a row given as cell units in logical order (a unit is a cluster: a
/// letter and the marks riding on it). Returns each unit's text with its
/// letter replaced by the form its neighbours call for; `None` when nothing
/// in the row is shaped.
pub fn shape_units(units: &[&str]) -> Option<Vec<String>> {
    if !units.iter().any(|u| needs_shaping(u)) {
        return None;
    }
    let base: Vec<Option<char>> = units.iter().map(|u| u.chars().next()).collect();
    let jt: Vec<Join> = base
        .iter()
        .map(|c| c.map_or(Join::None, join_type))
        .collect();
    let mut out = Vec::with_capacity(units.len());
    for (i, u) in units.iter().enumerate() {
        // Lam-alef: the ligature takes the lam's cell (with the lam's
        // marks) and the alef's cell is left blank, so the grid keeps its
        // columns. Alef joins nothing on its left, so the blank reads as the
        // gap that follows any alef.
        if i > 0 && base[i - 1] == Some('\u{0644}') && lam_alef(base[i]).is_some() {
            out.push(" ".to_string());
            continue;
        }
        if let (Some('\u{0644}'), Some(next)) = (base[i], base.get(i + 1).copied().flatten()) {
            if let Some((iso, fin)) = lam_alef(Some(next)) {
                let prev = (0..i)
                    .rev()
                    .map(|k| jt[k])
                    .find(|j| *j != Join::Transparent);
                let joined = matches!(prev, Some(Join::Dual | Join::Causing));
                let lig = char::from_u32(if joined { fin } else { iso }).unwrap_or('\u{0644}');
                let mut s = String::with_capacity(u.len() + 2);
                s.push(lig);
                s.push_str(&u['\u{0644}'.len_utf8()..]);
                // The alef's own marks (hamza, madda as combining marks) ride
                // on the ligature too.
                s.push_str(&units[i + 1][next.len_utf8()..]);
                out.push(s);
                continue;
            }
        }
        let (Some(c), Some((iso, fin, ini, med))) = (base[i], base[i].and_then(forms)) else {
            out.push((*u).to_string());
            continue;
        };
        let prev = (0..i)
            .rev()
            .map(|k| jt[k])
            .find(|j| *j != Join::Transparent);
        let next = (i + 1..units.len())
            .map(|k| jt[k])
            .find(|j| *j != Join::Transparent);
        let before = matches!(prev, Some(Join::Dual | Join::Causing));
        let after =
            jt[i] == Join::Dual && matches!(next, Some(Join::Dual | Join::Right | Join::Causing));
        let form = match (before, after) {
            (true, true) if med != 0 => med,
            (true, _) if fin != 0 => fin,
            (false, true) if ini != 0 => ini,
            _ => iso,
        };
        let shaped = char::from_u32(form).filter(|_| form != 0).unwrap_or(c);
        let mut s = String::with_capacity(u.len());
        s.push(shaped);
        s.push_str(&u[c.len_utf8()..]);
        out.push(s);
    }
    Some(out)
}
