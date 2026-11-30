//! Version-control conflict markers, which a merge leaves in a file of any
//! language (issue #3910).
//!
//! A conflict is a run of lines that no grammar knows:
//!
//! ```text
//! <<<<<<< ours
//! our side
//! ||||||| base          (diff3 / zdiff3 only)
//! the common ancestor
//! =======
//! their side
//! >>>>>>> theirs
//! ```
//!
//! Fed to a grammar, a marker line is read as code: `<<<<<<<` opens a shell
//! here-document, the `'` in `>>>>>>> branch 'topic'` opens a string, and the
//! colours of everything after are wrong. So the highlighters take marker
//! lines away from the grammar and colour them [`Category::ConflictMarker`].
//!
//! The sides are alternatives to one another, not a sequence, so each is
//! parsed from the state the grammar was in before `<<<<<<<`: a side that
//! leaves a construct open does not leak into the next. After `>>>>>>>` the
//! parse goes on from where the last side left it.
//!
//! Each side's rows are washed with a background of its own
//! ([`ConflictSide::wash`]), from theme keys of their own
//! (`editor.conflict_ours_bg`, `_base_bg`, `_theirs_bg`) rather than a
//! diff's: a diff's green and red would say one side is right.
//!
//! git-mediate's split marker (`~~~~~~~`), which cuts the sides of a conflict
//! into matching parts, is a marker too; the part after it goes on from the
//! one before it, so it leaves the parse state as it is.
//!
//! Only `<<<<<<<` opens a conflict. The other markers count as markers only
//! inside one, since `=======` and `~~~~~~~` are also ordinary text outside
//! a conflict (a Markdown heading's underline, a code fence).
//!
//! [`Category::ConflictMarker`]: crate::Category::ConflictMarker

use crate::Category;

/// How many marker characters a marker is: git's default
/// `conflict-marker-size`. Markers of other lengths (the longer ones git
/// writes for a conflict nested in a conflict's side) are left to the
/// grammar.
pub const MARKER_LEN: usize = 7;

/// A conflict marker line.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConflictMarker {
    /// `<<<<<<<`: opens a conflict; our side follows.
    Open,
    /// `|||||||`: the common ancestor's side follows.
    Base,
    /// `=======`: their side follows.
    Theirs,
    /// `~~~~~~~`: git-mediate's split, into the next part of the same side.
    Split,
    /// `>>>>>>>`: closes the conflict.
    Close,
}

/// A side of a conflict: which version of the text its lines are.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ConflictSide {
    /// Between `<<<<<<<` and the next marker: our version.
    Ours,
    /// Between `|||||||` and `=======`: the common ancestor's.
    Base,
    /// Between `=======` and `>>>>>>>`: their version.
    Theirs,
}

impl ConflictSide {
    /// The row-wide background the side's rows are washed with.
    pub fn wash(self) -> Category {
        match self {
            Self::Ours => Category::ConflictOurs,
            Self::Base => Category::ConflictBase,
            Self::Theirs => Category::ConflictTheirs,
        }
    }
}

impl ConflictMarker {
    /// The marker `line` (its content, without the line terminator) is, if
    /// any; `in_conflict`: whether a conflict is open before it.
    ///
    /// A marker is [`MARKER_LEN`] marker characters at the start of the
    /// line, then the line's end or whitespace (and, after it, a label such
    /// as `HEAD` or a branch name), as git recognises them.
    pub fn of(line: &str, in_conflict: bool) -> Option<Self> {
        let bytes = line.as_bytes();
        let first = *bytes.first()?;
        let marker = match first {
            b'<' => Self::Open,
            b'|' => Self::Base,
            b'=' => Self::Theirs,
            b'~' => Self::Split,
            b'>' => Self::Close,
            _ => return None,
        };
        if marker != Self::Open && !in_conflict {
            return None;
        }
        if bytes.len() < MARKER_LEN || bytes[..MARKER_LEN].iter().any(|&b| b != first) {
            return None;
        }
        match bytes.get(MARKER_LEN) {
            None | Some(b' ' | b'\t' | b'\r' | b'\n') => Some(marker),
            Some(_) => None,
        }
    }

    /// The side the lines after the marker are in, when the marker starts
    /// one: our side after `<<<<<<<`, which keeps a copy of the parse state
    /// as the conflict's opening state, and the others after `|||||||` and
    /// `=======`, which go back to it. A split goes on with its side and
    /// `>>>>>>>` ends the conflict.
    pub fn starts(self) -> Option<ConflictSide> {
        match self {
            Self::Open => Some(ConflictSide::Ours),
            Self::Base => Some(ConflictSide::Base),
            Self::Theirs => Some(ConflictSide::Theirs),
            Self::Split | Self::Close => None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::ConflictMarker::{self, *};

    #[test]
    fn markers_are_recognised_with_and_without_labels() {
        for (line, marker) in [
            ("<<<<<<< HEAD", Open),
            ("<<<<<<<", Open),
            ("||||||| merged common ancestors", Base),
            ("|||||||", Base),
            ("=======", Theirs),
            ("~~~~~~~", Split),
            (">>>>>>> branch 'topic'", Close),
            (">>>>>>>\t1234abcd", Close),
            ("=======\r", Theirs),
        ] {
            assert_eq!(ConflictMarker::of(line, true), Some(marker), "{line:?}");
        }
    }

    #[test]
    fn only_an_opening_marker_counts_outside_a_conflict() {
        assert_eq!(ConflictMarker::of("<<<<<<< HEAD", false), Some(Open));
        for line in ["|||||||", "=======", "~~~~~~~", ">>>>>>> x"] {
            assert_eq!(ConflictMarker::of(line, false), None, "{line:?}");
        }
    }

    #[test]
    fn other_lines_are_not_markers() {
        for line in [
            "",
            "<<<<<<",
            "<<<<<<<<",
            "========",
            "<<<<<<<x",
            " <<<<<<< HEAD",
            "=====",
            "a = b",
            "<<<<<<=",
        ] {
            assert_eq!(ConflictMarker::of(line, true), None, "{line:?}");
        }
    }
}
