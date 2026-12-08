//! A language server's `WorkspaceEdit`, read one way for every client: the
//! workspace's own `workspace/applyEdit` (typically while running a command
//! a code action named), and a rename's or code action's edit each client
//! applies to its replicas, as its own undo steps (the browser's from
//! `lsp.call`'s answer, the terminal editor's from its language server's).
//!
//! The edit is read whole before anything is applied, so a malformed or
//! refused one changes nothing. It is a list of steps, in its order: the
//! text edits of a document, and the files it creates or renames, which
//! are the workspace's file operations (`fs.create`, `fs.rename`, which
//! never write over a file, and move the documents open on what they
//! rename). A file is deleted only by the user: an edit that asks for it
//! is refused.

use crate::model::ot::Prim;
use serde_json::Value;

/// One edit of a document's text, in the protocol's positions (line,
/// UTF-16 column) of the text before any of the document's edits.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TextEdit {
    pub start: (usize, usize),
    pub end: (usize, usize),
    pub text: String,
}

/// The edits to one document, named by its URI, made against `version`
/// of it (none: whatever it holds). The edits are in the order they are
/// applied in: the last position first, so each applies to the text the
/// protocol's positions were taken in (inserts at one position keep their
/// order); none overlap.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileEdit {
    pub uri: String,
    pub version: Option<u64>,
    pub edits: Vec<TextEdit>,
}

/// One step of a `WorkspaceEdit`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Step {
    /// Edit a document's text.
    Edit(FileEdit),
    /// Create the empty file `uri`; nothing when it exists and
    /// `ignore_if_exists`, else an existing file stops the edit there.
    Create { uri: String, ignore_if_exists: bool },
    /// Move the file or folder `from` to `to`; nothing when `to` exists and
    /// `ignore_if_exists`, else an existing `to` stops the edit there.
    Rename {
        from: String,
        to: String,
        ignore_if_exists: bool,
    },
}

/// Why an edit is not made.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Refused {
    /// It deletes the file `uri`: a file is deleted only by the user.
    Delete(String),
    /// It is not a `WorkspaceEdit` as the protocol has it, or a document's
    /// edits overlap.
    Malformed(String),
}

impl std::fmt::Display for Refused {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Refused::Delete(uri) => write!(
                f,
                "the language server asked to delete {uri}: files are deleted only by the user"
            ),
            Refused::Malformed(why) => f.write_str(why),
        }
    }
}

fn position(p: &Value) -> Option<(usize, usize)> {
    Some((
        p["line"].as_u64()? as usize,
        p["character"].as_u64()? as usize,
    ))
}

fn text_edit(e: &Value) -> Result<TextEdit, Refused> {
    let r = &e["range"];
    let (Some(start), Some(end), Some(text)) = (
        position(&r["start"]),
        position(&r["end"]),
        e["newText"].as_str(),
    ) else {
        return Err(Refused::Malformed(format!("not a text edit: {e}")));
    };
    Ok(TextEdit {
        start,
        end,
        text: text.to_string(),
    })
}

fn text_edits(es: &Value) -> Result<Vec<TextEdit>, Refused> {
    match es {
        Value::Array(a) => a.iter().map(text_edit).collect(),
        Value::Null => Ok(vec![]),
        other => Err(Refused::Malformed(format!(
            "not a list of text edits: {other}"
        ))),
    }
}

/// `edits` of one document (a [`FileEdit`]'s, a formatting's) in the
/// order they apply in: the last position first, inserts at one position
/// keeping their order. Edits that overlap, or end before they start, are
/// refused, as the protocol does.
pub fn ordered(edits: Vec<TextEdit>) -> Result<Vec<TextEdit>, Refused> {
    if let Some(e) = edits.iter().find(|e| e.end < e.start) {
        return Err(Refused::Malformed(format!(
            "an edit ends ({:?}) before it starts ({:?})",
            e.end, e.start
        )));
    }
    let mut edits: Vec<(usize, TextEdit)> = edits.into_iter().enumerate().collect();
    edits.sort_by_key(|(i, e)| (e.start, e.end, *i));
    if edits.windows(2).any(|w| w[0].1.end > w[1].1.start) {
        return Err(Refused::Malformed(
            "the language server's edits overlap".into(),
        ));
    }
    Ok(edits.into_iter().rev().map(|(_, e)| e).collect())
}

/// Whether a resource operation's `options` say to skip it when its target
/// exists.
fn ignore_if_exists(op: &Value) -> bool {
    op["options"]["ignoreIfExists"].as_bool().unwrap_or(false)
}

/// A `WorkspaceEdit`'s steps: its `changes` map, then its
/// `documentChanges`, in order. A document's edits named more than once
/// with no file operation between are joined, as made against one text.
pub fn steps(edit: &Value) -> Result<Vec<Step>, Refused> {
    /// Add a document's edits to `out`: to the step of its edits since the
    /// last file operation (`since_op`: where each document's are), else
    /// as a step of their own.
    fn add(
        out: &mut Vec<Step>,
        since_op: &mut Vec<(String, usize)>,
        uri: &str,
        version: Option<u64>,
        edits: Vec<TextEdit>,
    ) {
        match since_op.iter().find(|(u, _)| u == uri) {
            Some(&(_, i)) => {
                if let Step::Edit(f) = &mut out[i] {
                    f.edits.extend(edits);
                }
            }
            None => {
                since_op.push((uri.to_string(), out.len()));
                out.push(Step::Edit(FileEdit {
                    uri: uri.to_string(),
                    version,
                    edits,
                }));
            }
        }
    }
    // The edits joined, not yet ordered.
    let mut out: Vec<Step> = vec![];
    let mut since_op: Vec<(String, usize)> = vec![];
    if let Some(changes) = edit["changes"].as_object() {
        for (uri, es) in changes {
            add(&mut out, &mut since_op, uri, None, text_edits(es)?);
        }
    }
    let changes = match &edit["documentChanges"] {
        Value::Array(a) => a.as_slice(),
        Value::Null => &[],
        other => {
            return Err(Refused::Malformed(format!(
                "not a list of document changes: {other}"
            )))
        }
    };
    for dc in changes {
        let uri = |k: &str| {
            dc[k]
                .as_str()
                .map(str::to_string)
                .ok_or_else(|| Refused::Malformed(format!("not a file operation: {dc}")))
        };
        match dc["kind"].as_str() {
            Some("create") => {
                out.push(Step::Create {
                    uri: uri("uri")?,
                    ignore_if_exists: ignore_if_exists(dc),
                });
            }
            Some("rename") => {
                out.push(Step::Rename {
                    from: uri("oldUri")?,
                    to: uri("newUri")?,
                    ignore_if_exists: ignore_if_exists(dc),
                });
            }
            Some("delete") => {
                return Err(Refused::Delete(
                    dc["uri"].as_str().unwrap_or("?").to_string(),
                ));
            }
            Some(kind) => return Err(Refused::Malformed(format!("not a file operation: {kind}"))),
            None => {
                let Some(uri) = dc["textDocument"]["uri"].as_str() else {
                    return Err(Refused::Malformed(format!("not a document change: {dc}")));
                };
                add(
                    &mut out,
                    &mut since_op,
                    uri,
                    dc["textDocument"]["version"].as_u64(),
                    text_edits(&dc["edits"])?,
                );
                continue;
            }
        }
        // Edits after a file operation are of the files as it left them.
        since_op.clear();
    }
    out.into_iter()
        .map(|s| match s {
            Step::Edit(f) => Ok(Step::Edit(FileEdit {
                edits: ordered(f.edits)?,
                ..f
            })),
            other => Ok(other),
        })
        .collect()
}

/// `edits` (a [`FileEdit`]'s, in its order) as primitives of one edit of
/// a text, `byte` converting a protocol position to its offset.
pub fn prims(edits: &[TextEdit], byte: impl Fn((usize, usize)) -> usize) -> Vec<Prim> {
    edits
        .iter()
        .flat_map(|e| {
            let (s, end) = (byte(e.start), byte(e.end));
            let del = (end > s).then(|| Prim::Del {
                pos: s,
                len: end - s,
            });
            let ins = (!e.text.is_empty()).then(|| Prim::Ins {
                pos: s,
                text: e.text.as_str().into(),
            });
            del.into_iter().chain(ins)
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn r(l: u64, c: u64, el: u64, ec: u64) -> Value {
        json!({"start": {"line": l, "character": c}, "end": {"line": el, "character": ec}})
    }

    fn edits_of(s: &Step) -> (&str, Option<u64>, usize) {
        match s {
            Step::Edit(f) => (f.uri.as_str(), f.version, f.edits.len()),
            other => panic!("not an edit: {other:?}"),
        }
    }

    #[test]
    fn changes_and_document_changes_are_one_list() {
        let e = json!({
            "changes": {"file:///a.py": [{"range": r(0, 0, 0, 1), "newText": "y"}]},
            "documentChanges": [
                {"textDocument": {"uri": "file:///b.py", "version": 3}, "edits": [{"range": r(1, 0, 1, 0), "newText": "z"}]},
                {"textDocument": {"uri": "file:///a.py", "version": null}, "edits": [{"range": r(2, 0, 2, 0), "newText": "w"}]},
            ],
        });
        let s = steps(&e).unwrap();
        assert_eq!(
            s.iter().map(edits_of).collect::<Vec<_>>(),
            [("file:///a.py", None, 2), ("file:///b.py", Some(3), 1)]
        );
        assert_eq!(steps(&json!({})).unwrap(), vec![]);
    }

    #[test]
    fn edits_apply_last_first_and_may_not_overlap() {
        let e = json!({"changes": {"file:///a.py": [
            {"range": r(0, 0, 0, 0), "newText": "a"},
            {"range": r(2, 0, 2, 1), "newText": "c"},
            {"range": r(0, 0, 0, 0), "newText": "b"},
        ]}});
        let Step::Edit(f) = &steps(&e).unwrap()[0] else {
            panic!("an edit");
        };
        assert_eq!(
            f.edits.iter().map(|t| t.text.as_str()).collect::<Vec<_>>(),
            ["c", "b", "a"],
            "the last position first; inserts at one place keep their order once applied"
        );
        let overlapping = json!({"changes": {"file:///a.py": [
            {"range": r(0, 0, 0, 4), "newText": "x"},
            {"range": r(0, 2, 0, 6), "newText": "y"},
        ]}});
        assert!(steps(&overlapping)
            .unwrap_err()
            .to_string()
            .contains("overlap"));
    }

    #[test]
    fn files_are_created_and_renamed_in_order_and_never_deleted() {
        let e = json!({"documentChanges": [
            {"kind": "create", "uri": "file:///n.py", "options": {"ignoreIfExists": true}},
            {"textDocument": {"uri": "file:///n.py", "version": null}, "edits": [{"range": r(0, 0, 0, 0), "newText": "x"}]},
            {"kind": "rename", "oldUri": "file:///n.py", "newUri": "file:///m.py"},
            {"textDocument": {"uri": "file:///m.py", "version": null}, "edits": [{"range": r(0, 0, 0, 0), "newText": "y"}]},
        ]});
        let s = steps(&e).unwrap();
        assert_eq!(
            s[0],
            Step::Create {
                uri: "file:///n.py".into(),
                ignore_if_exists: true
            }
        );
        assert_eq!(edits_of(&s[1]), ("file:///n.py", None, 1));
        assert_eq!(
            s[2],
            Step::Rename {
                from: "file:///n.py".into(),
                to: "file:///m.py".into(),
                ignore_if_exists: false
            }
        );
        assert_eq!(edits_of(&s[3]), ("file:///m.py", None, 1));

        let delete = json!({"documentChanges": [{"kind": "delete", "uri": "file:///n.py"}]});
        assert_eq!(
            steps(&delete).unwrap_err(),
            Refused::Delete("file:///n.py".into())
        );
        let bad = json!({"changes": {"file:///a.py": [{"range": {}, "newText": "y"}]}});
        assert!(steps(&bad).is_err());
    }

    #[test]
    fn a_documents_edits_are_joined_until_a_file_operation() {
        let edit = |uri: &str, line: u64| json!({"textDocument": {"uri": uri, "version": null}, "edits": [{"range": r(line, 0, line, 0), "newText": "x"}]});
        let e = json!({"documentChanges": [
            edit("file:///a.py", 0),
            edit("file:///a.py", 1),
            {"kind": "create", "uri": "file:///n.py"},
            edit("file:///a.py", 2),
        ]});
        let s = steps(&e).unwrap();
        assert_eq!(s.len(), 3);
        assert_eq!(edits_of(&s[0]), ("file:///a.py", None, 2));
        assert_eq!(edits_of(&s[2]), ("file:///a.py", None, 1));
    }
}
