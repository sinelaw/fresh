//! A language server's `WorkspaceEdit`, as it asks the workspace to apply
//! one (`workspace/applyEdit`, typically while running a command a code
//! action named): the text edits it makes to each document.
//!
//! The edit is read whole before anything is applied, so a malformed or
//! refused one changes nothing. Files are created, renamed or deleted only
//! by the user: an edit that asks for it is refused (the capability is not
//! advertised, so a server that follows the protocol does not ask).

use crate::model::ot::Prim;
use crate::workspace_server::host::docs::Doc;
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
/// of it (none: whatever it holds).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FileEdit {
    pub uri: String,
    pub version: Option<u64>,
    pub edits: Vec<TextEdit>,
}

fn position(p: &Value) -> Option<(usize, usize)> {
    Some((
        p["line"].as_u64()? as usize,
        p["character"].as_u64()? as usize,
    ))
}

fn text_edit(e: &Value) -> Result<TextEdit, String> {
    let r = &e["range"];
    let (Some(start), Some(end), Some(text)) = (
        position(&r["start"]),
        position(&r["end"]),
        e["newText"].as_str(),
    ) else {
        return Err(format!("not a text edit: {e}"));
    };
    Ok(TextEdit {
        start,
        end,
        text: text.to_string(),
    })
}

fn text_edits(es: &Value) -> Result<Vec<TextEdit>, String> {
    match es {
        Value::Array(a) => a.iter().map(text_edit).collect(),
        Value::Null => Ok(vec![]),
        other => Err(format!("not a list of text edits: {other}")),
    }
}

/// A `WorkspaceEdit`'s edits, a document once (a document named twice has
/// its edits joined, as made against one text): its `changes` map, then
/// its `documentChanges`.
pub fn file_edits(edit: &Value) -> Result<Vec<FileEdit>, String> {
    let mut files: Vec<FileEdit> = vec![];
    let mut add = |uri: &str, version: Option<u64>, edits: Vec<TextEdit>| match files
        .iter_mut()
        .find(|f| f.uri == uri)
    {
        Some(f) => f.edits.extend(edits),
        None => files.push(FileEdit {
            uri: uri.to_string(),
            version,
            edits,
        }),
    };
    if let Some(changes) = edit["changes"].as_object() {
        for (uri, es) in changes {
            add(uri, None, text_edits(es)?);
        }
    }
    let changes = match &edit["documentChanges"] {
        Value::Array(a) => a.as_slice(),
        Value::Null => &[],
        other => return Err(format!("not a list of document changes: {other}")),
    };
    for dc in changes {
        if let Some(kind) = dc["kind"].as_str() {
            let uri = dc["uri"].as_str().or(dc["oldUri"].as_str()).unwrap_or("?");
            return Err(format!(
                "the language server asked to {kind} {uri}: files are created, renamed and deleted only by the user"
            ));
        }
        let Some(uri) = dc["textDocument"]["uri"].as_str() else {
            return Err(format!("not a document change: {dc}"));
        };
        add(
            uri,
            dc["textDocument"]["version"].as_u64(),
            text_edits(&dc["edits"])?,
        );
    }
    Ok(files)
}

/// `edits` of document `d` as one edit of its log: primitives, last
/// position first, so each applies to the text the protocol's positions
/// were taken in (inserts at one position keep their order). Overlapping
/// edits are refused, as the protocol does.
pub fn prims(d: &Doc, edits: &[TextEdit]) -> Result<Vec<Prim>, String> {
    let byte = |(l, c): (usize, usize)| d.buffer.lsp_position_to_byte(l, c);
    let mut spans: Vec<(usize, usize, usize, &str)> = edits
        .iter()
        .enumerate()
        .map(|(i, e)| (byte(e.start), byte(e.end), i, e.text.as_str()))
        .collect();
    if let Some((s, e, ..)) = spans.iter().find(|(s, e, ..)| e < s) {
        return Err(format!("an edit ends ({e}) before it starts ({s})"));
    }
    spans.sort_by_key(|&(s, e, i, _)| (s, e, i));
    if spans.windows(2).any(|w| w[0].1 > w[1].0) {
        return Err("the language server's edits overlap".into());
    }
    Ok(spans
        .iter()
        .rev()
        .flat_map(|&(s, e, _, text)| {
            let del = (e > s).then(|| Prim::Del { pos: s, len: e - s });
            let ins = (!text.is_empty()).then(|| Prim::Ins {
                pos: s,
                text: text.to_string(),
            });
            del.into_iter().chain(ins)
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn r(l: u64, c: u64, el: u64, ec: u64) -> Value {
        json!({"start": {"line": l, "character": c}, "end": {"line": el, "character": ec}})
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
        let f = file_edits(&e).unwrap();
        assert_eq!(
            f.iter()
                .map(|f| (f.uri.as_str(), f.version, f.edits.len()))
                .collect::<Vec<_>>(),
            [("file:///a.py", None, 2), ("file:///b.py", Some(3), 1)]
        );
        assert_eq!(file_edits(&json!({})).unwrap(), vec![]);
    }

    #[test]
    fn resource_operations_and_malformed_edits_are_refused() {
        let create = json!({"documentChanges": [{"kind": "create", "uri": "file:///n.py"}]});
        assert!(file_edits(&create)
            .unwrap_err()
            .contains("create file:///n.py"));
        let bad = json!({"changes": {"file:///a.py": [{"range": {}, "newText": "y"}]}});
        assert!(file_edits(&bad).is_err());
    }
}
