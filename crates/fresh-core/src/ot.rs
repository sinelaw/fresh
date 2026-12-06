//! Operational transform over a linear byte sequence.
//!
//! Every document has one totally ordered edit log, sequenced by the server.
//! A client edits its own copy optimistically and sends its edits tagged with
//! the log version they were based on; the server transforms them past every
//! entry sequenced since, so the result is the same whatever the interleaving.
//! The clients run these same rules on their side: the terminal editor
//! (`SharedDocs`) and the web client, through its WebAssembly module
//! (`ot_rebase`).
//!
//! Positions are byte offsets. An edit is a sequence of primitives, each
//! relative to the document after the ones before it.
//!
//! Ties are broken by order: of two concurrent inserts at one position, the
//! one sequenced first ends up first.

use serde::{Deserialize, Serialize};

use crate::TS;

/// Inserted text: the bytes as a buffer holds them, which need not be
/// UTF-8 (a file's invalid sequences, put back by an undo). On the wire,
/// its [`parts`]: an array of its UTF-8 runs (strings) and of the bytes that
/// are part of no character (numbers), so every byte travels as it is.
#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct Text(Vec<u8>);

impl Text {
    /// The bytes.
    pub fn as_bytes(&self) -> &[u8] {
        &self.0
    }

    pub fn into_bytes(self) -> Vec<u8> {
        self.0
    }

    /// The text, any invalid sequence replaced by U+FFFD.
    pub fn to_str_lossy(&self) -> std::borrow::Cow<'_, str> {
        String::from_utf8_lossy(&self.0)
    }
}

impl std::ops::Deref for Text {
    type Target = [u8];
    fn deref(&self) -> &[u8] {
        &self.0
    }
}

impl From<String> for Text {
    fn from(s: String) -> Self {
        Text(s.into_bytes())
    }
}

impl From<&str> for Text {
    fn from(s: &str) -> Self {
        Text(s.as_bytes().to_vec())
    }
}

impl From<Vec<u8>> for Text {
    fn from(b: Vec<u8>) -> Self {
        Text(b)
    }
}

impl PartialEq<str> for Text {
    fn eq(&self, other: &str) -> bool {
        self.0 == other.as_bytes()
    }
}

impl PartialEq<&str> for Text {
    fn eq(&self, other: &&str) -> bool {
        self.0 == other.as_bytes()
    }
}

// On the wire: its parts (see `parts`).
#[cfg(feature = "ts")]
impl ts_rs::TS for Text {
    type WithoutGenerics = Self;
    type OptionInnerType = Self;
    fn docs() -> Option<String> {
        Some(ts_rs::format_docs(&[
            "Bytes of a document, in order: its UTF-8 runs (strings) and the bytes",
            "that are part of no character (numbers).",
        ]))
    }
    fn name(_: &ts_rs::Config) -> String {
        "Text".to_owned()
    }
    fn inline(_: &ts_rs::Config) -> String {
        "Array<string | number>".to_owned()
    }
    fn decl(cfg: &ts_rs::Config) -> String {
        format!("type Text = {};", Self::inline(cfg))
    }
    fn decl_concrete(cfg: &ts_rs::Config) -> String {
        Self::decl(cfg)
    }
}

/// A run of bytes as the wire carries it: UTF-8 (a string), or one byte
/// that is part of no character (a number).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(untagged)]
pub enum Part<'a> {
    Str(std::borrow::Cow<'a, str>),
    Byte(u8),
}

impl Part<'_> {
    /// The part, holding its text.
    pub fn into_owned(self) -> Part<'static> {
        match self {
            Part::Str(s) => Part::Str(s.into_owned().into()),
            Part::Byte(b) => Part::Byte(b),
        }
    }
}

/// `bytes` as parts: each run of UTF-8 one string, each byte of an invalid
/// sequence a number of its own (the runs `utf8_chunks` finds, as the
/// terminal editor draws a line: an invalid byte is one `<XX>`). With
/// `bytewise`, each byte past ASCII is a number of its own too, valid or
/// not: a binary file's, which the editor shows a byte at a time.
pub fn parts(bytes: &[u8], bytewise: bool) -> Vec<Part<'_>> {
    let mut out = Vec::new();
    for chunk in bytes.utf8_chunks() {
        let mut valid = chunk.valid();
        while !valid.is_empty() {
            let run = if bytewise {
                valid
                    .bytes()
                    .position(|b| !b.is_ascii())
                    .unwrap_or(valid.len())
            } else {
                valid.len()
            };
            if run > 0 {
                out.push(Part::Str(valid[..run].into()));
            }
            // Past ASCII (bytewise): up to the next ASCII byte, which starts
            // a character.
            let high = valid.as_bytes()[run..].iter().take_while(|b| !b.is_ascii());
            let n = high.clone().count();
            out.extend(high.map(|&b| Part::Byte(b)));
            valid = &valid[run + n..];
        }
        out.extend(chunk.invalid().iter().map(|&b| Part::Byte(b)));
    }
    out
}

/// The bytes `parts` stand for.
pub fn bytes_of(parts: &[Part<'_>]) -> Vec<u8> {
    let mut out = Vec::new();
    for p in parts {
        match p {
            Part::Str(s) => out.extend_from_slice(s.as_bytes()),
            Part::Byte(b) => out.push(*b),
        }
    }
    out
}

impl Serialize for Text {
    fn serialize<S: serde::Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        parts(&self.0, false).serialize(s)
    }
}

impl<'de> Deserialize<'de> for Text {
    fn deserialize<D: serde::Deserializer<'de>>(d: D) -> Result<Self, D::Error> {
        Ok(Text(bytes_of(&Vec::<Part<'static>>::deserialize(d)?)))
    }
}

/// What a transform needs of an insertion's text: its length in bytes.
pub trait Inserted: Clone {
    fn byte_len(&self) -> usize;
}

impl Inserted for Text {
    fn byte_len(&self) -> usize {
        self.0.len()
    }
}

/// One primitive edit, its insertions' text a `T` (the transform reads
/// only its length).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, TS)]
#[serde(tag = "t", rename_all = "lowercase")]
pub enum Primitive<T> {
    /// Insert `text` at `pos`.
    Ins { pos: usize, text: T },
    /// Delete `len` bytes at `pos`.
    Del { pos: usize, len: usize },
}

/// One primitive edit, with the text it inserts.
pub type Prim = Primitive<Text>;

impl<T: Inserted> Primitive<T> {
    fn is_noop(&self) -> bool {
        match self {
            Primitive::Ins { text, .. } => text.byte_len() == 0,
            Primitive::Del { len, .. } => *len == 0,
        }
    }
}

/// Transform `a` so it applies after `b`, both having been made against the
/// same document. `a_first` says whether `a` is ordered before `b` (decides
/// ties between inserts at one position).
///
/// Returns a list because a delete that `b` inserted into the middle of is
/// split in two.
pub fn transform<T: Inserted>(
    a: &Primitive<T>,
    b: &Primitive<T>,
    a_first: bool,
) -> Vec<Primitive<T>> {
    use Primitive::*;
    let out = match (a, b) {
        (Ins { pos: pa, text: ta }, Ins { pos: pb, text: tb }) => {
            if *pa < *pb || (*pa == *pb && a_first) {
                vec![a.clone()]
            } else {
                vec![Ins {
                    pos: pa + tb.byte_len(),
                    text: ta.clone(),
                }]
            }
        }
        (Ins { pos: pa, text: ta }, Del { pos: pb, len: lb }) => {
            let p = if *pa <= *pb {
                *pa
            } else if *pa >= pb + lb {
                pa - lb
            } else {
                // Inserted inside text `b` deleted: the insert survives, at
                // the deletion point.
                *pb
            };
            vec![Ins {
                pos: p,
                text: ta.clone(),
            }]
        }
        (Del { pos: pa, len: la }, Ins { pos: pb, text: tb }) => {
            if *pb <= *pa {
                vec![Del {
                    pos: pa + tb.byte_len(),
                    len: *la,
                }]
            } else if *pb >= pa + la {
                vec![a.clone()]
            } else {
                // `b` inserted inside the range `a` deletes: delete around it.
                let before = pb - pa;
                vec![
                    Del {
                        pos: *pa,
                        len: before,
                    },
                    Del {
                        pos: pa + tb.byte_len(),
                        len: la - before,
                    },
                ]
            }
        }
        (Del { pos: pa, len: la }, Del { pos: pb, len: lb }) => {
            let (a0, a1, b0, b1) = (*pa, pa + la, *pb, pb + lb);
            if a1 <= b0 {
                vec![a.clone()]
            } else if a0 >= b1 {
                vec![Del {
                    pos: a0 - lb,
                    len: *la,
                }]
            } else {
                let overlap = a1.min(b1) - a0.max(b0);
                vec![Del {
                    pos: a0.min(b0),
                    len: la - overlap,
                }]
            }
        }
    };
    out.into_iter().filter(|p| !p.is_noop()).collect()
}

/// Transform the sequence `a` against the sequence `b` (both made against the
/// same document). Returns `(a', b')`: `a'` applies after `b`, `b'` after `a`.
/// `a_first` orders all of `a` before all of `b`.
pub fn transform_seqs<T: Inserted>(
    a: &[Primitive<T>],
    b: &[Primitive<T>],
    a_first: bool,
) -> (Vec<Primitive<T>>, Vec<Primitive<T>>) {
    if a.is_empty() || b.is_empty() {
        return (a.to_vec(), b.to_vec());
    }
    if a.len() == 1 && b.len() == 1 {
        return (
            transform(&a[0], &b[0], a_first),
            transform(&b[0], &a[0], !a_first),
        );
    }
    if a.len() > 1 {
        // a = a1 then the rest: a1 goes past b, then the rest goes past what
        // b became after a1.
        let (a1, b1) = transform_seqs(&a[..1], b, a_first);
        let (rest, b2) = transform_seqs(&a[1..], &b1, a_first);
        return ([a1, rest].concat(), b2);
    }
    let (a1, b1) = transform_seqs(a, &b[..1], a_first);
    let (a2, rest) = transform_seqs(&a1, &b[1..], a_first);
    (a2, [b1, rest].concat())
}

/// Edits the server sequenced (`theirs`) reaching a client that has edits
/// of its own not yet sequenced (`ours`: those sent, then those not sent,
/// each a batch made after the one before): theirs come first, so each of
/// ours moves past them (in place), and theirs move past all of ours, as
/// they apply to the client's text (returned).
pub fn rebase<'a, T: Inserted + 'a>(
    ours: impl IntoIterator<Item = &'a mut Vec<Primitive<T>>>,
    mut theirs: Vec<Primitive<T>>,
) -> Vec<Primitive<T>> {
    for batch in ours {
        let (moved, past) = transform_seqs(batch, &theirs, false);
        *batch = moved;
        theirs = past;
    }
    theirs
}

/// Apply a primitive to a byte string.
#[cfg(test)]
pub fn apply(doc: &mut Vec<u8>, p: &Prim) {
    match p {
        Prim::Ins { pos, text } => {
            let at = (*pos).min(doc.len());
            doc.splice(at..at, text.iter().copied());
        }
        Prim::Del { pos, len } => {
            let s = (*pos).min(doc.len());
            let e = (pos + len).min(doc.len());
            doc.drain(s..e);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn ins(pos: usize, t: &str) -> Prim {
        Prim::Ins {
            pos,
            text: t.into(),
        }
    }
    fn del(pos: usize, len: usize) -> Prim {
        Prim::Del { pos, len }
    }
    fn run(doc: &str, ops: &[Prim]) -> String {
        let mut d = doc.as_bytes().to_vec();
        for o in ops {
            apply(&mut d, o);
        }
        String::from_utf8(d).unwrap()
    }

    /// Convergence: applying a then b' equals applying b then a'.
    fn converge(doc: &str, a: &[Prim], b: &[Prim]) -> String {
        let (a2, b2) = transform_seqs(a, b, false);
        let mut ab = a.to_vec();
        ab.extend(b2);
        let mut ba = b.to_vec();
        ba.extend(a2);
        let x = run(doc, &ab);
        let y = run(doc, &ba);
        assert_eq!(x, y, "a={a:?} b={b:?}");
        x
    }

    #[test]
    fn text_travels_as_its_parts() {
        let t = serde_json::to_value(ins(0, "é")).unwrap();
        assert_eq!(t, serde_json::json!({"t": "ins", "pos": 0, "text": ["é"]}));
        let raw = Prim::Ins {
            pos: 0,
            text: vec![b'a', 0xff, 0xe2, 0x82, b'b', 0xc3, 0xa9].into(),
        };
        let v = serde_json::to_value(&raw).unwrap();
        assert_eq!(
            v,
            serde_json::json!({"t": "ins", "pos": 0, "text": ["a", 255, 226, 130, "bé"]})
        );
        assert_eq!(serde_json::from_value::<Prim>(v).unwrap(), raw);
        assert_eq!(
            serde_json::to_value(Text::default()).unwrap(),
            serde_json::json!([])
        );
    }

    #[test]
    fn bytewise_parts_hold_each_byte_past_ascii_alone() {
        let bytes = [b'P', 0x89, b'N', 0xc3, 0xa9, 0xff, b'G'];
        let p = parts(&bytes, true);
        assert_eq!(
            serde_json::to_value(&p).unwrap(),
            serde_json::json!(["P", 137, "N", 195, 169, 255, "G"])
        );
        assert_eq!(bytes_of(&p), bytes);
        assert_eq!(bytes_of(&parts(&bytes, false)), bytes);
    }

    #[test]
    fn concurrent_inserts_order_by_sequence() {
        // b sequenced first, so its text comes first at a tie.
        assert_eq!(converge("ab", &[ins(1, "X")], &[ins(1, "Y")]), "aYXb");
    }

    #[test]
    fn insert_inside_a_deletion_survives() {
        assert_eq!(converge("abcdef", &[del(1, 4)], &[ins(3, "X")]), "aXf");
    }

    #[test]
    fn overlapping_deletes() {
        assert_eq!(converge("abcdef", &[del(1, 3)], &[del(2, 3)]), "af");
    }

    #[test]
    fn sequences_converge_exhaustively() {
        let doc = "0123456789";
        let mut prims = Vec::new();
        for p in 0..=10 {
            prims.push(ins(p, "X"));
            prims.push(ins(p, "YY"));
        }
        for p in 0..10 {
            for l in 1..=(10 - p).min(4) {
                prims.push(del(p, l));
            }
        }
        // Pairs of single primitives, and a two-step sequence against one.
        for a in &prims {
            for b in &prims {
                converge(doc, std::slice::from_ref(a), std::slice::from_ref(b));
            }
        }
        for a in prims.iter().step_by(3) {
            for a2 in [ins(0, "Q"), del(0, 1), ins(5, "R")] {
                for b in prims.iter().step_by(2) {
                    converge(doc, &[a.clone(), a2.clone()], std::slice::from_ref(b));
                    converge(doc, std::slice::from_ref(b), &[a.clone(), a2.clone()]);
                }
            }
        }
    }
}
