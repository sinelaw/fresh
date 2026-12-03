//! A buffer's text changes as edit primitives.
//!
//! A buffer whose text is shared — a document the workspace server holds
//! for several clients — records every change to it as the primitives the
//! server sequences ([`Prim`]: insert text at a byte offset, delete bytes at
//! one), in the order they happened, each relative to the text the ones
//! before it left. See `TextBuffer::start_journal`.

pub use crate::model::ot::Prim;

/// Primitives that turn `old` into `new`: the line hunks of
/// [`fresh_core::diff::compute_line_diff`], each trimmed to the characters
/// that differ, last hunk first so every position is one in the text the
/// earlier primitives leave.
pub fn diff_prims(old: &str, new: &str) -> Vec<Prim> {
    fn starts(t: &str) -> Vec<usize> {
        let mut v = vec![0];
        for l in t.split_inclusive('\n') {
            v.push(v[v.len() - 1] + l.len());
        }
        v
    }
    let (os, ns) = (starts(old), starts(new));
    let mut out = Vec::new();
    for h in fresh_core::diff::compute_line_diff(old, new).iter().rev() {
        let (o0, o1) = (h.old_start as usize, (h.old_start + h.old_count) as usize);
        let (n0, n1) = (h.new_start as usize, (h.new_start + h.new_count) as usize);
        let a = &old[os[o0]..os[o1]];
        let b = &new[ns[n0]..ns[n1]];
        let pre: usize = a
            .chars()
            .zip(b.chars())
            .take_while(|(x, y)| x == y)
            .map(|(x, _)| x.len_utf8())
            .sum();
        let suf: usize = a[pre..]
            .chars()
            .rev()
            .zip(b[pre..].chars().rev())
            .take_while(|(x, y)| x == y)
            .map(|(x, _)| x.len_utf8())
            .sum();
        let pos = os[o0] + pre;
        let del = a.len() - pre - suf;
        let ins = &b[pre..b.len() - suf];
        if del > 0 {
            out.push(Prim::Del { pos, len: del });
        }
        if !ins.is_empty() {
            out.push(Prim::Ins {
                pos,
                text: ins.into(),
            });
        }
    }
    out
}

/// [`diff_prims`] of exact bytes: the whole text replaced when either is
/// not UTF-8 (a line diff needs text).
pub fn diff_bytes(old: &[u8], new: &[u8]) -> Vec<Prim> {
    match (std::str::from_utf8(old), std::str::from_utf8(new)) {
        (Ok(a), Ok(b)) => diff_prims(a, b),
        _ if old == new => Vec::new(),
        _ => {
            let mut out = Vec::new();
            if !old.is_empty() {
                out.push(Prim::Del {
                    pos: 0,
                    len: old.len(),
                });
            }
            if !new.is_empty() {
                out.push(Prim::Ins {
                    pos: 0,
                    text: new.to_vec().into(),
                });
            }
            out
        }
    }
}

/// `text` with `prims` applied in order.
pub fn apply_prims(text: &str, prims: &[Prim]) -> String {
    let mut t = text.to_string();
    for p in prims {
        match p {
            Prim::Ins { pos, text } => t.insert_str(*pos, &text.to_str_lossy()),
            Prim::Del { pos, len } => {
                t.replace_range(*pos..pos + len, "");
            }
        }
    }
    t
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_diff_applied_gives_the_new_text() {
        for (old, new) in [
            ("abc\ndef\n", "abc\ndXf\n"),
            ("one\ntwo\nthree\n", "zero\none\nthree\nfour"),
            ("", "x"),
            ("é\nü\n", "é\n"),
        ] {
            assert_eq!(
                apply_prims(old, &diff_prims(old, new)),
                new,
                "{old:?} -> {new:?}"
            );
        }
        assert_eq!(
            diff_prims("abc\ndef\n", "abc\ndXf\n"),
            [
                Prim::Del { pos: 5, len: 1 },
                Prim::Ins {
                    pos: 5,
                    text: "X".into()
                }
            ]
        );
    }
}
