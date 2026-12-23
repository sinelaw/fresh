//! The plugin API (`plugins/lib/fresh.d.ts`) as inty declarations: the
//! header a built-in plugin written in annotated JavaScript is checked
//! against (`plugins/lib/fresh.d.js`). A proof of concept, see
//! `docs/internal/shared-plugin-code-design.md`:
//!
//! ```sh
//! cargo run -p fresh-editor --features ts --bin generate_plugin_api_inty \
//!     > crates/fresh-editor/plugins/lib/fresh.d.js
//! inty fmt crates/fresh-editor/plugins/lib/fresh.d.js
//! cargo run -p fresh-editor --features ts --bin generate_plugin_api_inty -- --report
//! ```
//!
//! (`scripts/gen_schema.sh` does both.) Declarations are written one to a
//! line; `inty fmt` lays out the long ones, rather than this copying its
//! layout rules. Given API names (`getEditor`, `editor.setStatus`), only
//! those and the types they reach are written.
//!
//! It reads the generated `fresh.d.ts` rather than the Rust it is generated
//! from, so it sees exactly what TypeScript plugins see, the hand-written
//! `interface EditorAPI` blocks of `ts_export.rs` included. Types are read
//! and written by the wire types' translator ([`Ty`]). TypeScript that
//! inty cannot say is not guessed at: the declaration is left out and
//! named in [`Header::untranslated`]. Two deliberate widenings, each the
//! inty spelling of a TypeScript escape hatch the API already uses:
//!
//! - an `unknown` result (`getViewState`) is a type parameter of the
//!   method, so the caller names what it reads, as `as T` does in TS;
//! - an `unknown` or `Function` parameter (`registerHandler`'s `fn`)
//!   is a type parameter too: anything is taken.
//!
//! A nested `unknown` (`Record<string, unknown>`) is `Json`, as in the wire
//! types.

use std::collections::{BTreeMap, BTreeSet};

use crate::workspace_server::protocol::wire_types::{Parser, Ty};

/// The declarations, and what could not be translated.
pub struct Header {
    /// The `.d.js` text.
    pub text: String,
    /// Each declaration or `EditorAPI` member left out, with why.
    pub untranslated: Vec<(String, String)>,
    /// How many `EditorAPI` members were translated.
    pub methods: usize,
    /// How many named types were translated.
    pub types: usize,
}

/// One `EditorAPI` member or global function, translated.
struct Member {
    generics: Vec<String>,
    ty: Ty,
    /// An interface's `name?: T`.
    optional: bool,
}

impl Member {
    fn write(&self) -> String {
        if self.generics.is_empty() {
            self.ty.write()
        } else {
            format!("<{}>{}", self.generics.join(", "), self.ty.write())
        }
    }
}

/// Types the API takes as `unknown` but plugins build to a contract: the
/// widget library's (`mountWidgetPanel`'s spec, `widgetMutate`'s
/// mutation), which a host's widget runtime reads.
const CONTRACT_TYPES: &[&str] = &["WidgetSpec", "WidgetMutation", "WidgetPanelOptions"];

/// Members whose TypeScript inty cannot say, said another way (in
/// TypeScript, translated as the rest).
const OVERRIDES: &[(&str, &str)] = &[
    // `on(event, handlerName: string)` and `on<K>(event: K, handler:
    // (args: HookEventMap[K]) => ...)`: inty cannot index a type by a key,
    // so the handler is a type parameter (a name or a function), as
    // `registerHandler`'s is; the handler's own annotation types its
    // argument.
    ("on", "(eventName: string, handler: unknown): void"),
    ("off", "(eventName: string, handler: unknown): void"),
];

/// `fresh.d.ts` read: its named types, its global functions and the
/// members of `EditorAPI`, with what failed.
#[derive(Default)]
struct Api {
    types: BTreeMap<String, (Vec<String>, Ty)>,
    globals: BTreeMap<String, Member>,
    editor: BTreeMap<String, Member>,
    failed: Vec<(String, String)>,
}

/// The plugin API as a host implements it: `type NAME = {…}` with one
/// field per member `members` lists, for the web client's API object
/// (`web-client/types/editor_api.members` → `editor_api.d.js`).
///
/// A member is written in the host's view of its API signature: what a
/// plugin passes in that is more than a primitive (a record, a list of
/// records, a function) is the host's opaque `PluginValue`, which the host
/// reads defensively (`viewOf`), as plugin code is not trusted to follow
/// its types; what the host gives back is exactly the API's type. A line
/// `name: <inty type>  // why` gives a member's type by hand instead: a
/// known divergence (or one the header leaves out), seen in review; a line
/// `name exact` keeps the API's own parameter types, for a member whose
/// host takes them as typed, and `name unchecked` leaves a member not
/// checked yet (any types, the API's arity), its comment saying what
/// failed.
/// Blank lines and `//` lines are comments. Fails on a member the API does
/// not have, so the list can't name what the editor doesn't offer.
pub fn host_subset(dts: &str, name: &str, members: &str) -> Result<String, String> {
    let api = prepared(dts);
    let mut out = format!(
        "// The plugin API as the web client implements it: generated from\n\
         // plugins/lib/fresh.d.ts and types/editor_api.members by\n\
         //   cargo run -p fresh-editor --features ts --bin generate_plugin_api_inty -- \\\n\
         //     --host-subset crates/fresh-editor/web-client/types/editor_api.members\n\
         // (src/services/plugins/inty_header.rs). Do not edit: change the list or\n\
         // the API (CI checks it is current). What a plugin passes in that is more\n\
         // than a primitive is a `PluginValue`; what the client gives back is\n\
         // the API's type.\n\n/** type {name} = {{\n"
    );
    let mut errors = Vec::new();
    let mut seen = BTreeSet::new();
    // The API's own signature of every member checked as something else
    // (host view with `PluginValue`, unchecked, by hand), written after the
    // type: an API change then changes this file even where the type check
    // can't see it, and CI's "is it current" check sends it to review.
    let mut api_said = Vec::new();
    for (n, raw) in members.lines().enumerate() {
        let line = raw.trim();
        if line.is_empty() || line.starts_with("//") {
            continue;
        }
        let at = n + 1;
        let (line, reason) = match line.split_once("//") {
            Some((l, r)) => (l.trim(), Some(r.trim())),
            None => (line, None),
        };
        let (head, by_hand) = match line.split_once(':') {
            Some((m, ty)) => (m.trim(), Some(ty.trim().to_string())),
            None => (line, None),
        };
        let words: Vec<&str> = head.split_whitespace().collect();
        let (member, mode) = match words.as_slice() {
            [m] => (*m, ""),
            [m, mode @ ("exact" | "unchecked")] if by_hand.is_none() => (*m, *mode),
            _ => {
                errors.push(format!(
                    "line {at}: `{head}`: a name, then `exact` or `unchecked`, or `: <type>` (not both)"
                ));
                continue;
            }
        };
        if !seen.insert(member.to_string()) {
            errors.push(format!("line {at}: `{member}` is listed twice"));
            continue;
        }
        if (by_hand.is_some() || mode == "unchecked") && reason.is_none_or(str::is_empty) {
            errors.push(format!("line {at}: `{member}` says no why (`// ...`)"));
        }
        let api_member = api.editor.get(member);
        let host = match (&by_hand, api_member, mode) {
            (Some(ty), _, _) => ty.clone(),
            (None, Some(m), "unchecked") => match &m.ty {
                Ty::Func(params, _) => {
                    let names: Vec<String> = (0..params.len()).map(|i| format!("P{i}")).collect();
                    // Required, so any implementation fits (inty holds one
                    // that needs an argument to an optional one).
                    let ps: Vec<String> = params
                        .iter()
                        .zip(&names)
                        // (A rest parameter's type is an array of it.)
                        .map(|((n, _, _), t)| {
                            if n.starts_with("...") {
                                format!("{n}: {t}[]")
                            } else {
                                format!("{n}: {t}")
                            }
                        })
                        .collect();
                    {
                        let mut gens = names.clone();
                        gens.push("R".into());
                        format!("<{}>({}) => R", gens.join(", "), ps.join(", "))
                    }
                }
                _ => {
                    errors.push(format!("line {at}: `{member}` is not a function"));
                    continue;
                }
            },
            (None, Some(m), _) => Member {
                generics: m.generics.clone(),
                ty: if mode == "exact" {
                    m.ty.clone()
                } else {
                    host_view(&m.ty, &api.types)
                },
                optional: false,
            }
            .write(),
            (None, None, _) => {
                errors.push(format!(
                    "line {at}: `{member}` is not in the plugin API's inty declarations: give its type by hand, with why"
                ));
                continue;
            }
        };
        let mark = if api_member.is_some_and(|m| m.optional) && by_hand.is_none() {
            "?"
        } else {
            ""
        };
        out.push_str(&format!(" *   {member}{mark}: {host},\n"));
        let exact = api_member.map(Member::write);
        if exact.as_deref() != Some(host.as_str()) {
            api_said.push(format!(
                "//   {member}: {}",
                exact.unwrap_or_else(|| "(left out of the header)".into())
            ));
        }
    }
    out.push_str(" * } */\n");
    if !api_said.is_empty() {
        out.push_str(
            "\n// The API's own signatures of the members checked as something else\n\
             // above (a `PluginValue` in, unchecked, by hand): written here so that\n\
             // a change to them changes this file.\n",
        );
        for l in api_said {
            out.push_str(&l);
            out.push('\n');
        }
    }
    if errors.is_empty() {
        Ok(out)
    } else {
        Err(errors.join("\n"))
    }
}

/// A member's signature as a host receives it (see [`host_subset`]).
fn host_view(ty: &Ty, types: &BTreeMap<String, (Vec<String>, Ty)>) -> Ty {
    match ty {
        Ty::Func(params, result) => Ty::Func(
            params
                .iter()
                .map(|(n, opt, t)| {
                    let opaque = || Ty::Named("PluginValue".into(), Vec::new());
                    let t = match t {
                        // A rest parameter stays an array: of opaque values
                        // when its items are more than primitives.
                        Ty::Array(item)
                            if n.starts_with("...") && is_structured(item, types, 0) =>
                        {
                            Ty::Array(Box::new(opaque()))
                        }
                        t if is_structured(t, types, 0) => opaque(),
                        t => t.clone(),
                    };
                    (n.clone(), *opt, t)
                })
                .collect(),
            result.clone(),
        ),
        other => other.clone(),
    }
}

/// Whether a value of `ty` is more than a primitive (or a list of them, or
/// a union of them with `Null`/`Undefined`): a record, a map, a function.
fn is_structured(ty: &Ty, types: &BTreeMap<String, (Vec<String>, Ty)>, depth: usize) -> bool {
    if depth > 16 {
        return true;
    }
    match ty {
        Ty::Prim("Json") => true,
        Ty::Prim(_) | Ty::Literal(_) => false,
        Ty::Array(t) => is_structured(t, types, depth + 1),
        Ty::Union(ms) => ms.iter().any(|m| is_structured(m, types, depth + 1)),
        Ty::Named(n, _) => match types.get(n) {
            Some((_, t)) => is_structured(t, types, depth + 1),
            // A type parameter (`unknown` widened): anything is taken.
            None => false,
        },
        Ty::Object(_) | Ty::Dict(_) | Ty::Tuple(_) | Ty::Func(..) | Ty::Forall(..) => true,
    }
}

/// `fresh.d.ts` read, overridden, and made what inty can say: what both
/// the header and the host's view are written from.
fn prepared(dts: &str) -> Api {
    let mut api = read(dts);
    // Only members the file declares (and could not be translated as is).
    for (name, ts) in OVERRIDES {
        let key = format!("editor.{name}");
        if api.failed.iter().any(|(n, _)| n == &key) || api.editor.contains_key(*name) {
            api.failed.retain(|(n, _)| n != &key);
            api.editor
                .insert(name.to_string(), signature(Parser::new(ts)));
            api.failed
                .push((key, "said another way (OVERRIDES)".into()));
        }
    }
    expand_partial(&mut api);
    name_generic_results(&mut api);
    drop_dangling(&mut api);
    api
}

/// A member's result written as a record holding a generic function (a
/// `Promise<T> & {…}`, as `searchBuffer` answers, whose `then` is
/// `<R>(…) => Promise<R>`) as a named type, `<Member>Handle`: inty takes
/// type parameters only at a declaration's top, not nested in a function's
/// result.
fn name_generic_results(api: &mut Api) {
    let generic =
        |t: &Ty| matches!(t, Ty::Object(fs) if fs.iter().any(|f| matches!(f.ty, Ty::Forall(..))));
    for (name, m) in api.editor.iter_mut() {
        let Ty::Func(_, r) = &mut m.ty else { continue };
        if !generic(r) {
            continue;
        }
        let mut chars = name.chars();
        let named = match chars.next() {
            Some(c) => format!("{}{}Handle", c.to_uppercase(), chars.as_str()),
            None => continue,
        };
        assert!(
            !api.types.contains_key(&named),
            "`{named}` is a type already: name {name}'s result another way"
        );
        let record = std::mem::replace(&mut **r, Ty::Named(named.clone(), Vec::new()));
        api.types.insert(named, (Vec::new(), record));
    }
}

/// The declarations for `roots`: global functions by name (`getEditor`),
/// `EditorAPI` members as `editor.NAME`, and every named type they reach.
/// With no roots, everything that translates.
pub fn declarations(dts: &str, roots: &[String]) -> Header {
    let api = prepared(dts);
    let all = roots.is_empty();
    let wanted_global = |n: &str| all || roots.iter().any(|r| r == n);
    let wanted_member = |n: &str| all || roots.iter().any(|r| r == &format!("editor.{n}"));

    let mut untranslated = api.failed.clone();
    for r in roots {
        let found = match r.strip_prefix("editor.") {
            Some(m) => api.editor.contains_key(m),
            None => api.globals.contains_key(r.as_str()),
        };
        if !found && !untranslated.iter().any(|(n, _)| n == r) {
            untranslated.push((r.clone(), "not in fresh.d.ts, or not translated".into()));
        }
    }

    let globals: Vec<_> = api
        .globals
        .iter()
        .filter(|(n, _)| wanted_global(n))
        .collect();
    let members: Vec<_> = api
        .editor
        .iter()
        .filter(|(n, _)| wanted_member(n))
        .collect();

    // The named types reached, transitively.
    let mut reached = BTreeSet::new();
    let mut todo: Vec<String> = Vec::new();
    // Types a plugin builds that the API takes as `unknown` (a widget
    // spec), so no member reaches them: written all the same, as the
    // contract a host reads them by. `type:Name` roots add others.
    if all {
        todo.extend(CONTRACT_TYPES.iter().map(|t| t.to_string()));
    }
    todo.extend(
        roots
            .iter()
            .filter_map(|r| r.strip_prefix("type:"))
            .map(str::to_string),
    );
    for (_, m) in globals.iter().chain(members.iter()) {
        let mut found = Vec::new();
        names_in(&m.ty, &mut found);
        todo.extend(found.into_iter().filter(|n| !m.generics.contains(n)));
    }
    while let Some(n) = todo.pop() {
        if n == "EditorAPI" || !reached.insert(n.clone()) {
            continue;
        }
        if let Some((params, ty)) = api.types.get(&n) {
            let mut found = Vec::new();
            names_in(ty, &mut found);
            todo.extend(found.into_iter().filter(|n| !params.contains(n)));
        }
    }

    let mut out = String::new();
    // A nested `unknown` (`Record<string, unknown>`), as the wire types say it.
    out.push_str("\n/** type Json = Null | Boolean | Number | String | Json[] | Dict<Json> */\n");
    let mut types = 0;
    for n in &reached {
        match api.types.get(n) {
            Some((params, ty)) => {
                types += 1;
                let head = if params.is_empty() {
                    n.clone()
                } else {
                    format!("{n}<{}>", params.join(", "))
                };
                out.push_str(&format!("\n/** type {head} = {} */\n", ty.write()));
            }
            None if is_builtin(n) => {}
            None => {
                if !untranslated.iter().any(|(u, _)| u == n) {
                    untranslated.push((n.clone(), "referenced but not declared".into()));
                }
            }
        }
    }
    // The widget fields the contract marks as layout hints (`@layoutHint`
    // in fresh.d.ts), as `"kind.field"` names: what a client may lay out its
    // own way (web-client/app/test/widget_contract.test.mjs reads it).
    if reached.contains("WidgetSpec") {
        let hints = layout_hints(dts);
        if !hints.is_empty() {
            let names: Vec<String> = hints.iter().map(|h| format!("\"{h}\"")).collect();
            out.push_str(&format!(
                "\n// The widget fields marked as layout hints (`@layoutHint`): a client\n\
                 // may lay these out its own way.\n/** type WidgetLayoutHint = {} */\n",
                names.join(" | ")
            ));
        }
    }
    out.push_str("\n/** type EditorAPI = {\n");
    for (n, m) in &members {
        let mark = if m.optional { "?" } else { "" };
        out.push_str(&format!(" *   {n}{mark}: {},\n", m.write()));
    }
    out.push_str(" * } */\n");
    for (n, m) in &globals {
        out.push_str(&format!("\n/** const {n}: {} */\nconst {n};\n", m.write()));
    }
    let mut head = String::from(
        "// The plugin API (plugins/lib/fresh.d.ts) as inty declarations, for the\n\
         // web client and the built-in plugins written in annotated JavaScript.\n\
         // Generated by\n\
         //   cargo run -p fresh-editor --features ts --bin generate_plugin_api_inty \\\n\
         //     > crates/fresh-editor/plugins/lib/fresh.d.js\n\
         // (src/services/plugins/inty_header.rs). Do not edit: change the Rust\n\
         // API and generate it again (CI checks it is current).\n",
    );
    if !untranslated.is_empty() {
        head.push_str(
            "//\n// Left out, or said another way, as inty cannot say them as written\n// (see inty_header.rs):\n",
        );
        for (name, why) in &untranslated {
            head.push_str(&format!("//   {name}: {}\n", brief(why)));
        }
    }
    Header {
        text: head + &out,
        untranslated,
        methods: members.len(),
        types,
    }
}

/// `Partial<X>` (TypeScript's mapped type) written out: `X`'s fields,
/// each optional. inty has no mapped types; the API uses `Partial`
/// only of declared object types (`OverlayOptions`).
fn expand_partial(api: &mut Api) {
    fn walk(ty: &mut Ty, types: &BTreeMap<String, (Vec<String>, Ty)>) {
        if let Ty::Named(n, args) = ty {
            if n == "Partial" && args.len() == 1 {
                if let Ty::Named(inner, _) = &args[0] {
                    if let Some((_, Ty::Object(fields))) = types.get(inner) {
                        let fields = fields
                            .iter()
                            .map(|f| crate::workspace_server::protocol::wire_types::Field {
                                name: f.name.clone(),
                                ty: f.ty.clone(),
                                optional: true,
                            })
                            .collect();
                        *ty = Ty::Object(fields);
                        return;
                    }
                }
            }
        }
        match ty {
            Ty::Named(_, a) | Ty::Tuple(a) | Ty::Union(a) => {
                a.iter_mut().for_each(|t| walk(t, types))
            }
            Ty::Array(t) | Ty::Dict(t) => walk(t, types),
            Ty::Object(fs) => fs.iter_mut().for_each(|f| walk(&mut f.ty, types)),
            Ty::Func(ps, r) => {
                ps.iter_mut().for_each(|(_, _, t)| walk(t, types));
                walk(r, types);
            }
            Ty::Forall(_, t) => walk(t, types),
            Ty::Prim(_) | Ty::Literal(_) => {}
        }
    }
    let types = api.types.clone();
    for (_, (_, ty)) in api.types.iter_mut() {
        walk(ty, &types);
    }
    for m in api.editor.values_mut().chain(api.globals.values_mut()) {
        walk(&mut m.ty, &types);
    }
}

/// Leave out, to a fixed point, every type and member that refers to a
/// type that is not declared (one left out, or TypeScript's own, such as
/// `Partial`): inty refuses the whole file over one unknown name.
fn drop_dangling(api: &mut Api) {
    let dangling =
        |found: Vec<String>, params: &[String], types: &BTreeMap<String, (Vec<String>, Ty)>| {
            found.into_iter().find(|n| {
                !params.contains(n) && !is_builtin(n) && n != "EditorAPI" && !types.contains_key(n)
            })
        };
    loop {
        let mut gone = Vec::new();
        for (name, (params, ty)) in &api.types {
            let mut found = Vec::new();
            names_in(ty, &mut found);
            if let Some(d) = dangling(found, params, &api.types) {
                gone.push((name.clone(), d));
            }
        }
        if gone.is_empty() {
            break;
        }
        for (name, d) in gone {
            api.types.remove(&name);
            api.failed
                .push((name, format!("refers to `{d}`, left out")));
        }
    }
    for (prefix, members) in [("editor.", &mut api.editor), ("", &mut api.globals)] {
        let mut gone = Vec::new();
        for (name, m) in members.iter() {
            let mut found = Vec::new();
            names_in(&m.ty, &mut found);
            if let Some(d) = dangling(found, &m.generics, &api.types) {
                gone.push((name.clone(), d));
            }
        }
        for (name, d) in gone {
            members.remove(&name);
            api.failed.push((
                format!("{prefix}{name}"),
                format!("refers to `{d}`, left out"),
            ));
        }
    }
}

/// How the parser (`wire_types::Parser`, `Ty::parse`) refuses TypeScript
/// it does not read: its `expect`s and `assert`s.
const PARSE_REFUSALS: &[&str] = &[
    "assertion `left == right` failed",
    "unexpected `",
    "a name, not",
    "the type ends early",
    "an intersection with",
];

/// A refusal said shortly: the translator's own words where it has them
/// (a rest parameter, a constrained type parameter, a reference to what
/// was left out), else that it met TypeScript it does not read; `member
/// `x`: ` prefixes are kept.
fn brief(why: &str) -> String {
    if let Some(rest) = why.strip_prefix("member `") {
        if let Some((name, rest)) = rest.split_once("`: ") {
            return format!("member `{name}`: {}", brief(rest));
        }
    }
    let own = why.starts_with("a rest parameter")
        || why.starts_with("a constrained")
        || why.starts_with("an ambient")
        || why.starts_with("refers to")
        || why.starts_with("referenced")
        || why.starts_with("not in fresh.d.ts");
    if own {
        why.to_string()
    } else if why.starts_with("an intersection") {
        "an intersection with a non-object".to_string()
    } else if why.starts_with("an overload") || why.starts_with("said another way") {
        why.split(": ").next().unwrap_or(why).to_string()
    } else if PARSE_REFUSALS.iter().any(|r| why.starts_with(r)) {
        "TypeScript the translator does not read".to_string()
    } else {
        // Not one of the parser's refusals: a bug of the translator's own,
        // said as it is so that it is seen and fixed.
        format!("translator error: {why}")
    }
}

/// The fields of `WidgetSpec` whose doc comment carries `@layoutHint`, as
/// `kind.field`, in the order they are declared. Read from the declaration's
/// text, which keeps the comments the type translator drops.
fn layout_hints(dts: &str) -> Vec<String> {
    let Some(start) = dts.find("\ntype WidgetSpec = ") else {
        return Vec::new();
    };
    let decl = &dts[start..];
    // The declaration ends at the first `;` at depth 0 outside comments.
    let mut depth = 0i32;
    let mut in_comment = false;
    let bytes: Vec<char> = decl.chars().collect();
    let mut i = 0;
    let mut text = String::new();
    while i < bytes.len() {
        let c = bytes[i];
        if !in_comment && c == '/' && bytes.get(i + 1) == Some(&'*') {
            in_comment = true;
        } else if in_comment && c == '*' && bytes.get(i + 1) == Some(&'/') {
            in_comment = false;
            text.push_str("*/");
            i += 2;
            continue;
        }
        if !in_comment {
            match c {
                '{' | '(' | '[' | '<' => depth += 1,
                '}' | ')' | ']' | '>' => depth -= 1,
                ';' if depth == 0 => break,
                _ => {}
            }
        }
        text.push(c);
        i += 1;
    }
    let mut hints = Vec::new();
    let mut kind = String::new();
    let mut pending_hint = false;
    let mut comment = String::new();
    let mut in_doc = false;
    for line in text.lines() {
        let t = line.trim();
        if t.starts_with("/**") {
            in_doc = true;
            comment.clear();
        }
        if in_doc {
            comment.push_str(t);
            comment.push('\n');
            if t.ends_with("*/") {
                in_doc = false;
                pending_hint = comment.contains("@layoutHint");
            }
            continue;
        }
        if let Some(rest) = t.strip_prefix("\"kind\": \"") {
            kind = rest.split('"').next().unwrap_or_default().to_string();
            pending_hint = false;
            continue;
        }
        let name: String = t
            .chars()
            .take_while(|c| c.is_ascii_alphanumeric() || *c == '_')
            .collect();
        if !name.is_empty() && t[name.len()..].starts_with(['?', ':']) {
            if pending_hint && !kind.is_empty() {
                hints.push(format!("{kind}.{name}"));
            }
            pending_hint = false;
        }
    }
    hints
}

/// Names inty knows without a declaration.
fn is_builtin(n: &str) -> bool {
    matches!(
        n,
        "Promise" | "Map" | "Set" | "Dict" | "Json" | "Uint8Array"
    )
}

/// The declared names `ty` refers to.
fn names_in(ty: &Ty, out: &mut Vec<String>) {
    match ty {
        Ty::Named(n, args) => {
            out.push(n.clone());
            args.iter().for_each(|a| names_in(a, out));
        }
        Ty::Array(t) | Ty::Dict(t) => names_in(t, out),
        Ty::Tuple(ts) | Ty::Union(ts) => ts.iter().for_each(|t| names_in(t, out)),
        Ty::Object(fs) => fs.iter().for_each(|f| names_in(&f.ty, out)),
        Ty::Func(ps, r) => {
            ps.iter().for_each(|(_, _, t)| names_in(t, out));
            names_in(r, out);
        }
        // Its own type parameters are no declared names.
        Ty::Forall(ps, t) => {
            let mut inner = Vec::new();
            names_in(t, &mut inner);
            out.extend(inner.into_iter().filter(|n| !ps.contains(n)));
        }
        Ty::Prim(_) | Ty::Literal(_) => {}
    }
}

/// `f()` or, when it panics (the translator's way of refusing), why. (The
/// panic hook, which is the process's, is left alone: the binary quiets
/// it.)
fn attempt<T>(f: impl FnOnce() -> T) -> Result<T, String> {
    let r = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f));
    r.map_err(|e| {
        e.downcast_ref::<String>()
            .cloned()
            .or_else(|| e.downcast_ref::<&str>().map(|s| s.to_string()))
            .unwrap_or_else(|| "untranslatable".into())
            .lines()
            .next()
            .unwrap_or_default()
            .chars()
            .take(120)
            .collect()
    })
}

/// The file's top-level declarations, each as its tokens: up to a `;` or a
/// closing `}` at depth 0 (an `interface`, a `namespace`).
fn items(dts: &str) -> Vec<Vec<String>> {
    let tokens = Parser::new(dts).into_tokens();
    let mut out = Vec::new();
    let mut cur = Vec::new();
    let mut depth = 0i32;
    for t in tokens {
        let t_str = t.clone();
        cur.push(t);
        match t_str.as_str() {
            "{" | "(" | "[" => depth += 1,
            ")" | "]" => depth -= 1,
            "}" => {
                depth -= 1;
                // A block declaration (`interface X { }`, `declare
                // namespace N { }`) ends at its `}`; anything else (`type X
                // = { };`, `declare function f(): { };`) at its `;`.
                let block = matches!(
                    (
                        cur.first().map(String::as_str),
                        cur.get(1).map(String::as_str)
                    ),
                    (Some("interface"), _)
                        | (Some("declare"), Some("namespace" | "global" | "module"))
                );
                if depth == 0 && block {
                    out.push(std::mem::take(&mut cur));
                }
            }
            ";" if depth == 0 => out.push(std::mem::take(&mut cur)),
            _ => {}
        }
    }
    out
}

fn read(dts: &str) -> Api {
    let mut api = Api::default();
    for item in items(dts) {
        let head: Vec<&str> = item.iter().take(3).map(String::as_str).collect();
        match head.as_slice() {
            ["type", name, ..] => {
                let name = name.to_string();
                match attempt(|| type_decl(item.clone())) {
                    Ok(decl) => {
                        api.types.insert(name, decl);
                    }
                    Err(e) => api.failed.push((name, e)),
                }
            }
            ["interface", "EditorAPI", "{"] => {
                for (name, member) in interface_members(&item[3..item.len() - 1]) {
                    // TypeScript keeps every signature of a name (overloads,
                    // and the later `interface EditorAPI` blocks of
                    // ts_export.rs); inty has one. The first that translates
                    // is kept, and every other is reported, so that no call
                    // form goes missing unseen (`on(event, handler)`; such a
                    // member is given in OVERRIDES).
                    match member {
                        Ok(m) if !api.editor.contains_key(&name) => {
                            api.editor.insert(name, m);
                        }
                        Ok(_) => api.failed.push((
                            format!("editor.{name}"),
                            "an overload, not kept (inty has one signature per name)".into(),
                        )),
                        Err(e) => api.failed.push((
                            format!("editor.{name}"),
                            if api.editor.contains_key(&name) {
                                format!("an overload, left out: {e}")
                            } else {
                                e
                            },
                        )),
                    }
                }
            }
            ["interface", name, ..] => {
                let name = name.to_string();
                match attempt(|| interface_type(item.clone())) {
                    Ok(decl) => {
                        api.types.insert(name, decl);
                    }
                    Err(e) => api.failed.push((name, e)),
                }
            }
            ["declare", "function", name] => {
                let name = name.to_string();
                match attempt(|| signature(Parser::from_tokens(item[3..].to_vec()))) {
                    Ok(m) => {
                        api.globals.insert(name, m);
                    }
                    Err(e) => api.failed.push((name, e)),
                }
            }
            ["declare", kind, name] => api.failed.push((
                format!("{kind} {name}"),
                "an ambient block inty has no form for".into(),
            )),
            _ => api.failed.push((
                item.iter().take(4).cloned().collect::<Vec<_>>().join(" "),
                "unrecognised".into(),
            )),
        }
    }
    api
}

/// `type NAME<P> = T;`
fn type_decl(tokens: Vec<String>) -> (Vec<String>, Ty) {
    let mut p = Parser::from_tokens(tokens);
    p.expect("type");
    p.word();
    let params = type_params(&mut p);
    p.expect("=");
    let ty = Ty::parse(&mut p);
    p.eat(";");
    p.end();
    (params, ty)
}

/// `interface NAME<P> { members }` as a row. `extends PromiseLike<T>` is
/// the one base it takes (`ProcessHandle<T>`, awaited for its result): a
/// row with a `then` is awaitable to inty, so the base is written as that
/// member. Any other `extends` is refused: inty has no form for it.
fn interface_type(tokens: Vec<String>) -> (Vec<String>, Ty) {
    let mut p = Parser::from_tokens(tokens);
    p.expect("interface");
    p.word();
    let params = type_params(&mut p);
    let thenable = if p.eat("extends") {
        p.expect("PromiseLike");
        p.expect("<");
        let t = Ty::parse(&mut p);
        p.expect(">");
        Some(t)
    } else {
        None
    };
    p.expect("{");
    let mut fields = Vec::new();
    let mut body = Vec::new();
    let mut depth = 0;
    loop {
        let t = p.next();
        match t.as_str() {
            "{" | "(" | "[" => depth += 1,
            ")" | "]" => depth -= 1,
            "}" if depth == 0 => break,
            "}" => depth -= 1,
            _ => {}
        }
        body.push(t);
    }
    p.end();
    for (name, m) in interface_members(&body) {
        let m = m.unwrap_or_else(|e| panic!("member `{name}`: {e}"));
        assert!(m.generics.is_empty(), "member `{name}` is generic");
        fields.push(crate::workspace_server::protocol::wire_types::Field {
            name,
            ty: m.ty,
            optional: m.optional,
        });
    }
    if let Some(t) = thenable {
        fields.push(crate::workspace_server::protocol::wire_types::then_field(t));
    }
    (params, Ty::Object(fields))
}

/// `<A, B>`, if there.
fn type_params(p: &mut Parser) -> Vec<String> {
    let mut params = Vec::new();
    if p.eat("<") {
        loop {
            params.push(p.word());
            if p.eat("extends") {
                panic!("a constrained type parameter (`extends`)");
            }
            if !p.eat(",") {
                break;
            }
        }
        p.expect(">");
    }
    params
}

/// The members of an interface's body: `name(params): R;` or `name?: T;`.
fn interface_members(body: &[String]) -> Vec<(String, Result<Member, String>)> {
    // Split at `;` at depth 0.
    let mut out = Vec::new();
    let mut cur: Vec<String> = Vec::new();
    let mut depth = 0;
    for t in body {
        match t.as_str() {
            "{" | "(" | "[" => depth += 1,
            "}" | ")" | "]" => depth -= 1,
            _ => {}
        }
        if t == ";" && depth == 0 {
            out.push(std::mem::take(&mut cur));
        } else {
            cur.push(t.clone());
        }
    }
    if !cur.is_empty() {
        out.push(cur);
    }
    out.into_iter()
        .filter(|m| !m.is_empty())
        .map(|mut m| {
            if m[0] == "readonly" {
                m.remove(0);
            }
            let name = m[0].trim_matches('"').to_string();
            let r = attempt(|| member(m));
            (name, r)
        })
        .collect()
}

fn member(tokens: Vec<String>) -> Member {
    let mut p = Parser::from_tokens(tokens);
    p.next();
    if p.peek_is("(") || p.peek_is("<") {
        return signature(p);
    }
    let optional = p.eat("?");
    p.expect(":");
    let ty = Ty::parse(&mut p);
    p.end();
    Member {
        generics: Vec::new(),
        ty,
        optional,
    }
}

/// `<T>(a: A, b?: B): R` as a function type, `unknown` and `Function`
/// widened to type parameters (see the module's comment).
fn signature(mut p: Parser) -> Member {
    let mut generics = type_params(&mut p);
    let mut fresh = 0;
    let mut param_of = |generics: &mut Vec<String>| {
        let mut n;
        loop {
            n = format!("{}", (b'A' + fresh) as char);
            fresh += 1;
            if !generics.contains(&n) {
                break;
            }
        }
        generics.push(n.clone());
        Ty::Named(n, Vec::new())
    };
    p.expect("(");
    let mut params = Vec::new();
    while !p.eat(")") {
        // A rest parameter (`...args: T[]`) keeps its dots in its name, which
        // is how it is written back.
        let rest = p.peek_is(".");
        if rest {
            p.expect(".");
            p.expect(".");
            p.expect(".");
        }
        let name = if rest {
            format!("...{}", p.word())
        } else {
            p.word()
        };
        let optional = p.eat("?");
        p.expect(":");
        let mut ty = if p.peek_is("unknown") || p.peek_is("Function") {
            p.next();
            param_of(&mut generics)
        } else {
            Ty::parse(&mut p)
        };
        // `unknown[]` (a rest parameter's): an array of the parameter.
        while p.peek_is("[") && p.peek_at(1) == Some("]") {
            p.expect("[");
            p.expect("]");
            ty = Ty::Array(Box::new(ty));
        }
        params.push((name, optional, ty));
        p.eat(",");
    }
    p.expect(":");
    let result = if p.peek_is("unknown") {
        p.next();
        let t = param_of(&mut generics);
        if p.eat("|") {
            Ty::union(vec![t, Ty::parse(&mut p)])
        } else {
            t
        }
    } else {
        Ty::parse(&mut p)
    };
    p.eat(";");
    p.end();
    Member {
        generics,
        ty: Ty::Func(params, Box::new(result)),
        optional: false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const DTS: &str = r#"
/** Doc comments are dropped. */
declare function getEditor(): EditorAPI;
declare function registerHandler(name: string, fn: Function): void;
type Diff = { equal: boolean; byte_ranges: Array<[number, number]> };
type Style = { fg?: string; bold?: boolean };
type Unused = { x: number };
interface Handle<T> extends PromiseLike<T> { readonly result: Promise<T>; }
interface Base { x: number; }
interface Sub extends Base { y: number; }
interface EditorAPI {
	getDiff(bufferId: number): Diff | null;
	getViewState(bufferId: number, key: string): unknown;
	t(key: string, ...args: unknown[]): string;
	setStyle(style: Partial<Style>, cb?: (ok: boolean) => void): boolean;
	spawn(cmd: string): Handle<string>;
	sub(): Sub;
}
"#;

    fn roots(names: &[&str]) -> Vec<String> {
        names.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn the_api_reads_as_inty() {
        let h = declarations(
            DTS,
            &roots(&[
                "getEditor",
                "registerHandler",
                "editor.getDiff",
                "editor.getViewState",
                "editor.t",
                "editor.setStyle",
            ]),
        );
        // What was left out is listed in the file's head comment.
        assert!(h
            .text
            .contains("//   editor.sub: refers to `Sub`, left out\n"));
        let body = &h.text[h.text.find("\n/** type Json").unwrap()..];
        assert_eq!(
            body,
            "\n/** type Json = Null | Boolean | Number | String | Json[] | Dict<Json> */\n\
             \n/** type Diff = {equal: Boolean, byte_ranges: [Number, Number][]} */\n\
             \n/** type EditorAPI = {\n \
             *   getDiff: (bufferId: Number) => Diff | Null,\n \
             *   getViewState: <A>(bufferId: Number, key: String) => A,\n \
             *   setStyle: (style: {fg?: String, bold?: Boolean}, \
             cb?: (ok: Boolean) => Undefined) => Boolean,\n \
             *   t: <A>(key: String, ...args: A[]) => String,\n \
             * } */\n\
             \n/** const getEditor: () => EditorAPI */\nconst getEditor;\n\
             \n/** const registerHandler: <A>(name: String, fn: A) => Undefined */\nconst registerHandler;\n"
        );
    }

    #[test]
    fn what_inty_cannot_say_is_left_out_by_name() {
        let h = declarations(DTS, &[]);
        let out: Vec<&str> = h.untranslated.iter().map(|(n, _)| n.as_str()).collect();
        // An interface extending another, and what reaches it.
        assert!(out.contains(&"Sub"), "{out:?}");
        assert!(out.contains(&"editor.sub"), "{out:?}");
        assert!(!h.text.contains(" *   sub:"));
        // A thenable (`extends PromiseLike<T>`) is a row with a `then`,
        // which inty awaits.
        assert!(!out.contains(&"Handle"), "{out:?}");
        assert!(
            h.text.contains(
                "then: <R>(ok: (value: T) => R, fail?: (error: Error) => R) => Promise<R>"
            ),
            "{}",
            h.text
        );
        assert!(
            h.text
                .contains(" *   spawn: (cmd: String) => Handle<String>,"),
            "{}",
            h.text
        );
        assert_eq!(h.methods, 5);
    }

    /// The committed fresh.d.ts declares every type it refers to (it once
    /// used `TableCell`, `TabEntry` and `CompletionItem` without: tsc,
    /// with `skipLibCheck`, does not say so). What refers to a type left
    /// out must refer to one left out for a reason of its own.
    #[test]
    fn fresh_d_ts_declares_what_it_refers_to() {
        let dts = include_str!("../../../plugins/lib/fresh.d.ts");
        let h = declarations(dts, &[]);
        let left_out: Vec<&str> = h.untranslated.iter().map(|(n, _)| n.as_str()).collect();
        let undeclared: Vec<String> = h
            .untranslated
            .iter()
            .filter_map(|(n, why)| {
                let target = why.strip_prefix("refers to `")?.split('`').next()?;
                (!left_out.contains(&target)).then(|| format!("{n} -> {target}"))
            })
            .collect();
        assert!(
            undeclared.is_empty(),
            "fresh.d.ts refers to undeclared types: {undeclared:?}"
        );
        // Nor are there translator bugs hiding as refusals.
        let bugs: Vec<_> = h
            .untranslated
            .iter()
            .filter(|(_, why)| brief(why).starts_with("translator error"))
            .collect();
        assert!(bugs.is_empty(), "{bugs:?}");
    }

    /// A rest parameter stays an array in the host's view, unchecked too.
    #[test]
    fn a_rest_parameter_is_an_array_in_the_hosts_view() {
        let out = host_subset(DTS, "Host", "t unchecked  // not yet\n").unwrap();
        assert!(
            out.contains(" *   t: <P0, P1, R>(key: P0, ...args: P1[]) => R,"),
            "{out}"
        );
    }

    #[test]
    fn a_host_implements_the_api_in_its_own_view() {
        let members = "// a comment\n\
                       getDiff\n\
                       setStyle exact\n\
                       getViewState unchecked  // not yet\n\
                       t: (key: String) => String  // takes no arguments\n";
        let out = host_subset(DTS, "Host", members).unwrap();
        let body = &out[out.find("/** type Host").unwrap()..];
        assert_eq!(
            body,
            "/** type Host = {\n \
             *   getDiff: (bufferId: Number) => Diff | Null,\n \
             *   setStyle: (style: {fg?: String, bold?: Boolean}, cb?: (ok: Boolean) => Undefined) => Boolean,\n \
             *   getViewState: <P0, P1, R>(bufferId: P0, key: P1) => R,\n \
             *   t: (key: String) => String,\n \
             * } */\n\
             \n// The API's own signatures of the members checked as something else\n\
             // above (a `PluginValue` in, unchecked, by hand): written here so that\n\
             // a change to them changes this file.\n\
             //   getViewState: <A>(bufferId: Number, key: String) => A\n\
             //   t: <A>(key: String, ...args: A[]) => String\n"
        );
        // In the host's view, a record a plugin passes is a `PluginValue`,
        // and the API's own signature is written after the type.
        let out = host_subset(DTS, "Host", "setStyle\n").unwrap();
        assert!(out.contains(" *   setStyle: (style: PluginValue, cb?: PluginValue) => Boolean,"));
        assert!(out.contains("//   setStyle: (style: {fg?: String, bold?: Boolean}, cb?: "));
    }

    #[test]
    fn a_members_list_that_says_too_little_is_refused() {
        let refused = |members: &str| host_subset(DTS, "Host", members).unwrap_err();
        assert!(refused("nope\n").contains("not in the plugin API"));
        assert!(refused("getDiff\ngetDiff\n").contains("listed twice"));
        assert!(refused("getDiff unchecked\n").contains("says no why"));
        assert!(refused("t: (key: String) => String\n").contains("says no why"));
        assert!(refused("getDiff exact: (n: Number) => Null  // x\n").contains("not both"));
        assert!(refused("getDiff sometimes\n").contains("`exact` or `unchecked`"));
        // A tab before a comment is a comment's start too.
        assert!(host_subset(DTS, "Host", "getViewState unchecked\t// tab\n").is_ok());
    }

    #[test]
    fn layout_hints_are_read_from_the_widget_spec_docs() {
        let dts = "\ntype WidgetSpec = {\n\
                   \t\"kind\": \"text\";\n\
                   \t/**\n\t* The value.\n\t*/\n\
                   \tvalue: string;\n\
                   \t/**\n\t* Width.\n\t*\n\t* @layoutHint In cells.\n\t*/\n\
                   \tfieldWidth: number;\n\
                   } | {\n\
                   \t\"kind\": \"tree\";\n\
                   \t/** @layoutHint */\n\
                   \tindentCols?: number;\n\
                   \tkey?: string | null;\n\
                   };\n\
                   type After = {\n\t/** @layoutHint */\n\tnot: number;\n};\n";
        assert_eq!(
            layout_hints(dts),
            vec!["text.fieldWidth", "tree.indentCols"]
        );
        assert!(layout_hints("type Other = {};").is_empty());
    }
}
