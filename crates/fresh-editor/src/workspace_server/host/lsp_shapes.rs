//! Language servers' answers in one shape each, for the client.
//!
//! The protocol lets a server answer most requests in several shapes: one
//! item, a list or `null`; a `Location` or a `LocationLink`; a
//! `DocumentSymbol` tree or flat `SymbolInformation`; a `Command` or a
//! `CodeAction`; hover contents as a string, a `MarkupContent` or a list of
//! `MarkedString`s. `lsp.call` answers in exactly one shape per method
//! (below), so the client reads a typed value instead of testing shapes.
//! A method not listed here is answered as the server answered.
//!
//! Positions and ranges stay the protocol's (`{line, character}`, UTF-16
//! columns); files are paths (a location outside the file system is
//! dropped).

use crate::workspace_server::host::lsp_edit;
use fresh_core::file_uri::file_uri_to_path;
use serde_json::{json, Value};

/// `r`, the server's answer to `method`, in its one shape; refused when
/// its edit is ([`lsp_edit::steps`]).
pub fn plain(method: &str, r: Value) -> Result<Value, String> {
    Ok(match method {
        // [{path, range}]
        "textDocument/definition"
        | "textDocument/declaration"
        | "textDocument/typeDefinition"
        | "textDocument/implementation"
        | "textDocument/references" => list(r).iter().filter_map(location).collect(),
        // [Symbol]: {name, kind, container, range, children: [Symbol]}
        "textDocument/documentSymbol" => list(r).iter().map(document_symbol).collect(),
        // [{name, kind, container, path, range}]
        "workspace/symbol" => list(r).iter().filter_map(workspace_symbol).collect(),
        // the contents as Markdown text, or null
        "textDocument/hover" => hover_text(&r["contents"]),
        // [{label, detail, insert, range, edits, documentation, resolve}]
        "textDocument/completion" => {
            let items = if r["items"].is_array() {
                r["items"].clone()
            } else {
                r
            };
            list(items).iter().map(completion).collect()
        }
        // the item filled in, in the same shape
        "completionItem/resolve" => completion(&r),
        // [{title, kind, edit: [EditStep] | null, command: {command, arguments} | null, resolve}]
        "textDocument/codeAction" => list(r)
            .iter()
            .map(code_action)
            .collect::<Result<Vec<_>, _>>()?
            .into(),
        // the action filled in, in the same shape
        "codeAction/resolve" => code_action(&r)?,
        // [EditStep], as `workspace_edit` reads it
        "textDocument/rename" => workspace_edit(&r)?,
        // {range, placeholder} (either null: the client's own word), or
        // null: nothing to rename there
        "textDocument/prepareRename" => prepare_rename(&r),
        // [{range, kind}]: kind 1 text, 2 read, 3 write
        "textDocument/documentHighlight" => list(r)
            .iter()
            .map(|h| json!({"range": range(&h["range"]), "kind": h["kind"].as_u64().unwrap_or(1)}))
            .collect(),
        // [{range, newText}]
        "textDocument/formatting" | "textDocument/rangeFormatting" => {
            list(r).iter().map(text_edit).collect()
        }
        // {label, documentation} of the active signature, or null
        "textDocument/signatureHelp" => signature(&r),
        // [{position, label, paddingLeft, paddingRight}]
        "textDocument/inlayHint" => list(r).iter().map(inlay_hint).collect(),
        // [{range, title, command, resolve}]
        "textDocument/codeLens" => list(r).iter().map(code_lens).collect(),
        // the lens filled in, in the same shape
        "codeLens/resolve" => code_lens(&r),
        // [{start, end}]: document lines
        "textDocument/foldingRange" => list(r)
            .iter()
            .map(|f| json!({"start": f["startLine"], "end": f["endLine"]}))
            .collect(),
        // [[range]]: each position's ranges, innermost first
        "textDocument/selectionRange" => list(r).iter().map(selection_ranges).collect(),
        _ => r,
    })
}

/// Semantic tokens (`{data}`: five numbers a token — its line and start
/// relative to the token before, its length, type and modifier bits) as
/// `[{line, character, length, type, modifiers}]`, the type and modifiers
/// named by the server's `legend` (a type it does not name is left out).
pub fn semantic_tokens(r: &Value, legend: &Value) -> Value {
    let names = |k: &str| -> Vec<&str> {
        legend[k]
            .as_array()
            .map(|a| a.iter().map(|t| t.as_str().unwrap_or_default()).collect())
            .unwrap_or_default()
    };
    let (types, modifiers) = (names("tokenTypes"), names("tokenModifiers"));
    let data: Vec<u64> = r["data"]
        .as_array()
        .map(|a| a.iter().map(|n| n.as_u64().unwrap_or(0)).collect())
        .unwrap_or_default();
    let (mut line, mut character) = (0, 0);
    let mut out = vec![];
    for t in data.chunks_exact(5) {
        let &[dl, dc, length, ty, bits] = t else {
            continue;
        };
        if dl > 0 {
            line += dl;
            character = dc;
        } else {
            character += dc;
        }
        let Some(ty) = types.get(ty as usize) else {
            continue;
        };
        let mods: Vec<&str> = modifiers
            .iter()
            .enumerate()
            .filter(|(i, _)| *i < 64 && bits & (1 << i) != 0)
            .map(|(_, m)| *m)
            .collect();
        out.push(json!({"line": line, "character": character, "length": length, "type": ty, "modifiers": mods}));
    }
    Value::Array(out)
}

/// One item, a list of them, or none, as a list.
fn list(r: Value) -> Vec<Value> {
    match r {
        Value::Array(a) => a,
        Value::Null => vec![],
        one => vec![one],
    }
}

/// A string field, or null.
fn text_or_null(v: &Value) -> Value {
    v.as_str().map_or(Value::Null, |s| json!(s))
}

/// A range, or the empty one at the start where there is none.
fn range(v: &Value) -> Value {
    if v["start"].is_object() && v["end"].is_object() {
        v.clone()
    } else {
        json!({"start": {"line": 0, "character": 0}, "end": {"line": 0, "character": 0}})
    }
}

/// A `file://` URI as a path.
fn path(uri: &Value) -> Option<String> {
    Some(
        file_uri_to_path(uri.as_str()?)?
            .to_string_lossy()
            .into_owned(),
    )
}

/// A `Location` or a `LocationLink` as `{path, range}`.
fn location(l: &Value) -> Option<Value> {
    let (uri, r) = if l["targetUri"].is_string() {
        (&l["targetUri"], &l["targetSelectionRange"])
    } else {
        (&l["uri"], &l["range"])
    };
    Some(json!({"path": path(uri)?, "range": range(r)}))
}

/// A `DocumentSymbol` (its range: the name's) or a `SymbolInformation`.
fn document_symbol(s: &Value) -> Value {
    let r = if s["selectionRange"].is_object() {
        &s["selectionRange"]
    } else if s["location"].is_object() {
        &s["location"]["range"]
    } else {
        &s["range"]
    };
    json!({
        "name": s["name"].as_str().unwrap_or_default(),
        "kind": s["kind"].as_u64().unwrap_or(0),
        "container": text_or_null(&s["containerName"]),
        "range": range(r),
        "children": list(s["children"].clone()).iter().map(document_symbol).collect::<Vec<_>>(),
    })
}

/// A `SymbolInformation` or `WorkspaceSymbol` in a file.
fn workspace_symbol(s: &Value) -> Option<Value> {
    Some(json!({
        "name": s["name"].as_str().unwrap_or_default(),
        "kind": s["kind"].as_u64().unwrap_or(0),
        "container": text_or_null(&s["containerName"]),
        "path": path(&s["location"]["uri"])?,
        "range": range(&s["location"]["range"]),
    }))
}

/// Hover contents (a string, `MarkupContent`, a `MarkedString` or a list
/// of them) as one Markdown text; null when empty.
fn hover_text(c: &Value) -> Value {
    let part = |x: &Value| match x {
        Value::String(s) => s.clone(),
        o => o["value"].as_str().unwrap_or_default().to_string(),
    };
    let text = match c {
        Value::Array(a) => a.iter().map(part).collect::<Vec<_>>().join("\n\n"),
        Value::Null => String::new(),
        one => part(one),
    };
    if text.trim().is_empty() {
        Value::Null
    } else {
        json!(text)
    }
}

/// Documentation (a string or a `MarkupContent`) as text, or null.
fn documentation(d: &Value) -> Value {
    match d {
        Value::String(t) => json!(t),
        o => text_or_null(&o["value"]),
    }
}

/// A completion item: its label, detail, the text it inserts, and the
/// range it replaces: a `TextEdit`'s, or an `InsertReplaceEdit`'s
/// `replace` (null: none given, the client replaces the word before the
/// cursor, as the protocol says); the edits it makes elsewhere (an
/// import), its documentation, and the item as the server gave it (JSON
/// text), which `completionItem/resolve` takes back to fill in.
fn completion(i: &Value) -> Value {
    let label = i["label"].as_str().unwrap_or_default();
    let edit = &i["textEdit"];
    let insert = edit["newText"]
        .as_str()
        .or(i["insertText"].as_str())
        .unwrap_or(label);
    let replaces = [&edit["range"], &edit["replace"]]
        .into_iter()
        .find(|r| r["start"].is_object() && r["end"].is_object())
        .cloned()
        .unwrap_or(Value::Null);
    json!({
        "label": label, "detail": text_or_null(&i["detail"]), "insert": insert, "range": replaces,
        "edits": list(i["additionalTextEdits"].clone()).iter().map(text_edit).collect::<Vec<_>>(),
        "documentation": documentation(&i["documentation"]),
        "resolve": i.to_string(),
    })
}

/// A `Command` as `{command, arguments}`, its arguments as JSON text (the
/// client sends them back as they are).
fn command(c: &Value) -> Value {
    let args = if c["arguments"].is_array() {
        c["arguments"].clone()
    } else {
        json!([])
    };
    json!({"command": c["command"], "arguments": args.to_string()})
}

/// A `CodeAction` or a bare `Command`. `resolve`: the action as JSON
/// text, when it is to be filled in by `codeAction/resolve` before it is
/// applied (it has `data`, and neither an edit nor a command, as the
/// terminal editor decides); null when it is complete.
fn code_action(a: &Value) -> Result<Value, String> {
    let bare = a["command"].is_string();
    let lazy = !a["data"].is_null() && a["edit"].is_null() && a["command"].is_null();
    Ok(json!({
        "resolve": if lazy { json!(a.to_string()) } else { Value::Null },
        "title": a["title"].as_str().unwrap_or_default(),
        "kind": text_or_null(&a["kind"]),
        "edit": if a["edit"].is_object() { workspace_edit(&a["edit"])? } else { Value::Null },
        "command": if bare { command(a) } else if a["command"].is_object() { command(&a["command"]) } else { Value::Null },
    }))
}

/// A code lens: its range, its command's title and the command (both
/// null until it is resolved), and the lens as JSON text, which
/// `codeLens/resolve` takes back to fill in.
fn code_lens(l: &Value) -> Value {
    let c = &l["command"];
    json!({
        "range": range(&l["range"]),
        "title": text_or_null(&c["title"]),
        "command": if c.is_object() { command(c) } else { Value::Null },
        "resolve": l.to_string(),
    })
}

fn text_edit(e: &Value) -> Value {
    json!({"range": range(&e["range"]), "newText": e["newText"].as_str().unwrap_or_default()})
}

/// A `WorkspaceEdit` as its steps, read as every client reads one
/// ([`lsp_edit::steps`]: a delete refuses it), each document a file:
/// `{kind: "edit", path, edits: [{range, newText}]}` (the edits in the
/// order they apply in), `{kind: "create", path, ignore}` and
/// `{kind: "rename", path, to, ignore}`, made with `fs.create` and
/// `fs.rename` (`ignore`: nothing when the target exists).
fn workspace_edit(e: &Value) -> Result<Value, String> {
    let at = |(line, character): (usize, usize)| json!({"line": line, "character": character});
    let file = |uri: &str| path(&json!(uri)).ok_or_else(|| format!("not a file: {uri}"));
    lsp_edit::steps(e)
        .map_err(|why| why.to_string())?
        .into_iter()
        .map(|s| {
            Ok(match s {
                lsp_edit::Step::Edit(f) => {
                    let edits: Vec<Value> = f
                        .edits
                        .iter()
                        .map(|t| json!({"range": {"start": at(t.start), "end": at(t.end)}, "newText": t.text}))
                        .collect();
                    json!({"kind": "edit", "path": file(&f.uri)?, "edits": edits})
                }
                lsp_edit::Step::Create {
                    uri,
                    ignore_if_exists,
                } => json!({"kind": "create", "path": file(&uri)?, "ignore": ignore_if_exists}),
                lsp_edit::Step::Rename {
                    from,
                    to,
                    ignore_if_exists,
                } => json!({
                    "kind": "rename", "path": file(&from)?, "to": file(&to)?, "ignore": ignore_if_exists,
                }),
            })
        })
        .collect::<Result<Vec<_>, String>>()
        .map(Value::from)
}

/// A `Range`, a `{range, placeholder}` or a `{defaultBehavior}`.
fn prepare_rename(r: &Value) -> Value {
    if r.is_null() {
        return Value::Null;
    }
    let at = if r["start"].is_object() {
        r
    } else {
        &r["range"]
    };
    json!({
        "range": if at["start"].is_object() { range(at) } else { Value::Null },
        "placeholder": text_or_null(&r["placeholder"]),
    })
}

fn signature(r: &Value) -> Value {
    let active = r["activeSignature"].as_u64().unwrap_or(0) as usize;
    let Some(s) = r["signatures"].get(active) else {
        return Value::Null;
    };
    json!({"label": s["label"].as_str().unwrap_or_default(), "documentation": documentation(&s["documentation"])})
}

fn inlay_hint(h: &Value) -> Value {
    let label = match &h["label"] {
        Value::String(s) => s.clone(),
        parts => list(parts.clone())
            .iter()
            .map(|p| p["value"].as_str().unwrap_or_default().to_string())
            .collect(),
    };
    json!({
        "position": h["position"],
        "label": label,
        "paddingLeft": h["paddingLeft"].as_bool().unwrap_or(false),
        "paddingRight": h["paddingRight"].as_bool().unwrap_or(false),
    })
}

/// A `SelectionRange` and its parents, innermost first.
fn selection_ranges(s: &Value) -> Value {
    let mut out = vec![];
    let mut x = s;
    while x.is_object() {
        out.push(range(&x["range"]));
        x = &x["parent"];
    }
    Value::Array(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `plain`, which these answers pass.
    fn plain(method: &str, r: Value) -> Value {
        super::plain(method, r).unwrap()
    }

    const R: fn(u64) -> Value =
        |l| json!({"start": {"line": l, "character": 0}, "end": {"line": l, "character": 3}});

    #[test]
    fn locations_and_links_are_one_list() {
        assert_eq!(plain("textDocument/definition", Value::Null), json!([]));
        let one = plain(
            "textDocument/definition",
            json!({"uri": "file:///a.rs", "range": R(1)}),
        );
        assert_eq!(one, json!([{"path": "/a.rs", "range": R(1)}]));
        let link = json!([{"targetUri": "file:///b.rs", "targetRange": R(0), "targetSelectionRange": R(2)}, {"uri": "jdt://x", "range": R(0)}]);
        assert_eq!(
            plain("textDocument/definition", link),
            json!([{"path": "/b.rs", "range": R(2)}])
        );
    }

    #[test]
    fn symbols_are_one_tree() {
        let tree = json!([{"name": "S", "kind": 23, "range": R(0), "selectionRange": R(1), "children": [{"name": "f", "kind": 8, "range": R(2), "selectionRange": R(2)}]}]);
        assert_eq!(
            plain("textDocument/documentSymbol", tree),
            json!([{"name": "S", "kind": 23, "container": null, "range": R(1), "children": [{"name": "f", "kind": 8, "container": null, "range": R(2), "children": []}]}])
        );
        let flat = json!([{"name": "g", "kind": 12, "containerName": "m", "location": {"uri": "file:///a.py", "range": R(4)}}]);
        assert_eq!(
            plain("textDocument/documentSymbol", flat),
            json!([{"name": "g", "kind": 12, "container": "m", "range": R(4), "children": []}])
        );
    }

    #[test]
    fn semantic_tokens_are_placed_and_named() {
        let legend = json!({"tokenTypes": ["function", "variable"], "tokenModifiers": ["declaration", "deprecated"]});
        // f at 1:4 (a declaration), x at 1:10 (deprecated), y at 3:2, then
        // a type the legend does not name.
        let r = json!({"data": [1, 4, 1, 0, 1, 0, 6, 1, 1, 2, 2, 2, 1, 1, 0, 0, 3, 1, 9, 0]});
        assert_eq!(
            semantic_tokens(&r, &legend),
            json!([
                {"line": 1, "character": 4, "length": 1, "type": "function", "modifiers": ["declaration"]},
                {"line": 1, "character": 10, "length": 1, "type": "variable", "modifiers": ["deprecated"]},
                {"line": 3, "character": 2, "length": 1, "type": "variable", "modifiers": []},
            ])
        );
        assert_eq!(semantic_tokens(&Value::Null, &legend), json!([]));
    }

    #[test]
    fn hover_is_text_or_null() {
        assert_eq!(
            plain(
                "textDocument/hover",
                json!({"contents": {"kind": "markdown", "value": "x"}})
            ),
            json!("x")
        );
        assert_eq!(
            plain(
                "textDocument/hover",
                json!({"contents": ["a", {"language": "rust", "value": "b"}]})
            ),
            json!("a\n\nb")
        );
        assert_eq!(plain("textDocument/hover", Value::Null), Value::Null);
    }

    #[test]
    fn actions_commands_and_edits() {
        let r = json!([
            {"title": "Run", "command": "x.run", "arguments": [1]},
            {"title": "Fix", "kind": "quickfix", "edit": {"changes": {"file:///a.rs": [{"range": R(0), "newText": "y"}]}}},
        ]);
        assert_eq!(
            plain("textDocument/codeAction", r),
            json!([
                {"title": "Run", "kind": null, "edit": null, "command": {"command": "x.run", "arguments": "[1]"}, "resolve": null},
                {"title": "Fix", "kind": "quickfix", "edit": [{"kind": "edit", "path": "/a.rs", "edits": [{"range": R(0), "newText": "y"}]}], "command": null, "resolve": null},
            ])
        );
        let lens = json!({"range": R(2), "command": {"title": "2 references", "command": "show", "arguments": [1]}});
        assert_eq!(
            plain(
                "textDocument/codeLens",
                json!([lens, {"range": R(3), "data": 1}])
            ),
            json!([
                {"range": R(2), "title": "2 references", "command": {"command": "show", "arguments": "[1]"}, "resolve": lens.to_string()},
                {"range": R(3), "title": null, "command": null, "resolve": json!({"range": R(3), "data": 1}).to_string()},
            ])
        );
        // Lazy: filled in by `codeAction/resolve`.
        let lazy = json!({"title": "Import", "data": 7});
        assert_eq!(
            plain("textDocument/codeAction", json!([lazy]))[0]["resolve"],
            json!(lazy.to_string())
        );
        let rename = json!({"documentChanges": [{"textDocument": {"uri": "file:///a.rs", "version": 1}, "edits": [{"range": R(1), "newText": "z"}]}]});
        assert_eq!(
            plain("textDocument/rename", rename),
            json!([{"kind": "edit", "path": "/a.rs", "edits": [{"range": R(1), "newText": "z"}]}])
        );
        // Files are created and renamed in order; deleted only by the user.
        let moving = json!({"documentChanges": [
            {"kind": "create", "uri": "file:///n.rs", "options": {"ignoreIfExists": true}},
            {"kind": "rename", "oldUri": "file:///n.rs", "newUri": "file:///m/n.rs"},
        ]});
        assert_eq!(
            plain("textDocument/rename", moving),
            json!([
                {"kind": "create", "path": "/n.rs", "ignore": true},
                {"kind": "rename", "path": "/n.rs", "to": "/m/n.rs", "ignore": false},
            ])
        );
        let deleting = json!({"documentChanges": [{"kind": "delete", "uri": "file:///n.rs"}]});
        assert!(super::plain("textDocument/rename", deleting).is_err());
        assert_eq!(plain("textDocument/rename", Value::Null), json!([]));
        for (answer, plained) in [
            (Value::Null, Value::Null),
            (R(1), json!({"range": R(1), "placeholder": null})),
            (
                json!({"range": R(2), "placeholder": "x"}),
                json!({"range": R(2), "placeholder": "x"}),
            ),
            (
                json!({"defaultBehavior": true}),
                json!({"range": null, "placeholder": null}),
            ),
        ] {
            assert_eq!(plain("textDocument/prepareRename", answer), plained);
        }
        assert_eq!(
            plain(
                "textDocument/documentHighlight",
                json!([{"range": R(1)}, {"range": R(2), "kind": 3}])
            ),
            json!([{"range": R(1), "kind": 1}, {"range": R(2), "kind": 3}])
        );
    }

    #[test]
    fn completion_hints_folds_and_selections() {
        let items = [
            json!({"label": "len", "detail": "fn", "textEdit": {"newText": "len()", "range": R(1)}}),
            json!({"label": "is", "textEdit": {"newText": "is_empty", "insert": R(2), "replace": R(3)},
                   "documentation": {"kind": "markdown", "value": "Empty?"},
                   "additionalTextEdits": [{"range": R(0), "newText": "use x;\n"}]}),
            json!({"label": "x"}),
        ];
        let c = json!({"isIncomplete": false, "items": items});
        let raw = |i: usize| json!(items[i].to_string());
        assert_eq!(
            plain("textDocument/completion", c),
            json!([
                {"label": "len", "detail": "fn", "insert": "len()", "range": R(1), "edits": [], "documentation": null, "resolve": raw(0)},
                {"label": "is", "detail": null, "insert": "is_empty", "range": R(3), "edits": [{"range": R(0), "newText": "use x;\n"}], "documentation": "Empty?", "resolve": raw(1)},
                {"label": "x", "detail": null, "insert": "x", "range": null, "edits": [], "documentation": null, "resolve": raw(2)},
            ])
        );
        assert_eq!(
            plain("completionItem/resolve", items[2].clone())["label"],
            "x"
        );
        let h = json!([{"position": {"line": 0, "character": 1}, "label": [{"value": ": "}, {"value": "i32"}], "paddingLeft": true}]);
        assert_eq!(
            plain("textDocument/inlayHint", h),
            json!([{"position": {"line": 0, "character": 1}, "label": ": i32", "paddingLeft": true, "paddingRight": false}])
        );
        assert_eq!(
            plain(
                "textDocument/foldingRange",
                json!([{"startLine": 1, "endLine": 4}])
            ),
            json!([{"start": 1, "end": 4}])
        );
        let s = json!([{"range": R(1), "parent": {"range": R(2)}}]);
        assert_eq!(
            plain("textDocument/selectionRange", s),
            json!([[R(1), R(2)]])
        );
        assert_eq!(
            plain(
                "textDocument/signatureHelp",
                json!({"signatures": [{"label": "f(a)", "documentation": {"value": "d"}}]})
            ),
            json!({"label": "f(a)", "documentation": "d"})
        );
    }
}
