//! The web client's wire types (`web-client/types/wire.d.js`), generated
//! from [`super::msg`]: every reply, and every type a reply holds, as
//! ts-rs describes it, written as the declarations the client's checker
//! (inty) reads. `generate_wire_types` prints them; CI checks the
//! committed file is what it prints.
//!
//! ts-rs writes TypeScript; inty's annotations are close to it, so its
//! declarations are read ([`Ty::parse`]) and written again ([`Ty::write`]):
//! `number` is `Number`, `Array<T>` is `T[]`, a map is a `Dict`, an optional
//! field may be `Undefined`, and `serde_json::Value` is the client's `Json`.

use std::any::TypeId;
use std::collections::{BTreeMap, HashSet};

use ts_rs::{Config, TypeVisitor, TS};

/// The declarations, as the committed `wire.d.js` holds them.
pub fn declarations() -> String {
    let cfg = Config::new().with_large_int("number");
    let mut found = Found {
        cfg: &cfg,
        seen: HashSet::new(),
        ids: BTreeMap::new(),
        decls: BTreeMap::new(),
    };
    super::msg::visit_replies(&mut found);
    let mut out = String::from(
        "// The workspace server's replies, as the web client reads them: generated\n\
         // from `src/workspace_server/protocol/msg.rs` (ts-rs) by\n\
         //   cargo run -p fresh-editor --features ts --bin generate_wire_types \\\n\
         //     > crates/fresh-editor/web-client/types/wire.d.js\n\
         // Do not edit: change the Rust types and generate it again (CI checks it\n\
         // is current). `Json` (`serde_json::Value`) is declared with the plugin\n\
         // API's types, in plugins/lib/fresh.d.js.\n",
    );
    for (_, (docs, decl)) in found.decls {
        out.push('\n');
        for line in docs {
            out.push_str(format!("// {line}").trim_end());
            out.push('\n');
        }
        out.push_str(&decl);
        out.push('\n');
    }
    out
}

/// The types met from the replies on: each declared one's docs and its
/// declaration, by name.
struct Found<'a> {
    cfg: &'a Config,
    seen: HashSet<TypeId>,
    ids: BTreeMap<String, &'static str>,
    decls: BTreeMap<String, (Vec<String>, String)>,
}

/// The names TypeScript itself gives (a primitive, an array, a map), which
/// have no declaration of their own.
const BUILT_IN: &[&str] = &[
    "number",
    "bigint",
    "string",
    "boolean",
    "null",
    "undefined",
    "unknown",
    "any",
    "never",
    "Array",
    "Record",
];

/// `serde_json::Value`: the client's `Json`.
const JSON_VALUE: &str = "JsonValue";

impl TypeVisitor for Found<'_> {
    fn visit<T: TS + 'static + ?Sized>(&mut self) {
        if !self.seen.insert(TypeId::of::<T>()) {
            return;
        }
        // The name up to its type arguments (`ident` is not defined for
        // every type).
        let name = T::name(self.cfg);
        let ident = name.split('<').next().unwrap_or_default().to_string();
        let declared = !wraps_its_argument::<T>(self.cfg, &name)
            && !BUILT_IN.contains(&ident.as_str())
            && ident != JSON_VALUE
            && ident.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
            && ident.starts_with(|c: char| c.is_ascii_uppercase());
        if declared {
            let id = std::any::type_name::<T::WithoutGenerics>();
            if let Some(other) = self.ids.insert(ident.clone(), id) {
                assert_eq!(
                    other, id,
                    "two types are named `{ident}`: give one a `#[ts(rename)]`"
                );
                return;
            }
            let decl = <T::WithoutGenerics as TS>::decl(self.cfg);
            let docs = T::docs().map(|d| doc_lines(&d)).unwrap_or_default();
            self.decls.insert(ident, (docs, declaration(&decl)));
        }
        T::visit_dependencies(self);
        T::visit_generics(self);
    }
}

/// Whether `T` is a wrapper (a `Box`, an `Arc`) that takes the name of its
/// type argument: it has no declaration of its own.
fn wraps_its_argument<T: TS + 'static + ?Sized>(cfg: &Config, name: &str) -> bool {
    struct Names<'a>(&'a Config, Vec<String>);
    impl TypeVisitor for Names<'_> {
        fn visit<A: TS + 'static + ?Sized>(&mut self) {
            self.1.push(A::name(self.0));
        }
    }
    let mut args = Names(cfg, Vec::new());
    T::visit_generics(&mut args);
    args.1.iter().any(|a| a == name)
}

/// A JSDoc comment's lines.
fn doc_lines(jsdoc: &str) -> Vec<String> {
    let body = jsdoc
        .trim()
        .trim_start_matches("/**")
        .trim_end_matches("*/");
    let lines: Vec<String> = body
        .lines()
        .map(|l| l.trim().trim_start_matches('*').trim().to_string())
        .collect();
    let first = lines
        .iter()
        .position(|l| !l.is_empty())
        .unwrap_or(lines.len());
    let last = lines
        .iter()
        .rposition(|l| !l.is_empty())
        .map_or(first, |i| i + 1);
    lines[first..last].to_vec()
}

/// ts-rs's `type Name<P> = T;` as inty's `/** type Name<P> = T */`.
fn declaration(ts: &str) -> String {
    let mut p = Parser::new(ts);
    p.expect_word("type");
    let name = p.word();
    let mut params = Vec::new();
    if p.eat("<") {
        loop {
            params.push(p.word());
            if !p.eat(",") {
                break;
            }
        }
        p.expect(">");
    }
    p.expect("=");
    // The client reads replies: a field that may be missing is one that
    // may be `Undefined`.
    let ty = Ty::parse(&mut p).optionals_as_undefined();
    p.eat(";");
    p.end();
    let head = if params.is_empty() {
        format!("type {name} =")
    } else {
        format!("type {name}<{}> =", params.join(", "))
    };
    let one_line = format!("/** {head} {} */", ty.write());
    if one_line.len() <= 100 {
        return one_line;
    }
    match &ty {
        Ty::Object(fields) => {
            let mut out = format!("/** {head} {{\n");
            for f in fields {
                out.push_str(&format!(" *   {},\n", f.write()));
            }
            out.push_str(" * } */");
            out
        }
        Ty::Union(members) => {
            let mut out = format!("/** {head}\n");
            for m in members {
                out.push_str(&format!(" *   | {}\n", m.write()));
            }
            out.pop();
            out.push_str(" */");
            out
        }
        _ => one_line,
    }
}

/// A type as ts-rs writes it.
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Ty {
    /// `Number`, `String`, `Boolean`, `Null`, `Undefined`, `Json`.
    Prim(&'static str),
    /// A string literal (an enum's tag or unit variant).
    Literal(String),
    /// A declared type, with its arguments.
    Named(String, Vec<Ty>),
    Array(Box<Ty>),
    Tuple(Vec<Ty>),
    Object(Vec<Field>),
    /// A map from strings.
    Dict(Box<Ty>),
    Union(Vec<Ty>),
    /// A function: its parameters (name, optional, type) and its result.
    /// (None of the wire types is one; the plugin API's are.)
    Func(Vec<(String, bool, Ty)>, Box<Ty>),
    /// A generic function type, `<R>(…) => …`: its type parameters, and
    /// the function (a `PromiseLike`'s `then`, [`then_field`]).
    Forall(Vec<String>, Box<Ty>),
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Field {
    pub(crate) name: String,
    pub(crate) ty: Ty,
    /// `name?: T`: it may be missing.
    pub(crate) optional: bool,
}

impl Field {
    pub(crate) fn write(&self) -> String {
        let name = if is_ident(&self.name) {
            self.name.clone()
        } else {
            format!("\"{}\"", self.name)
        };
        let mark = if self.optional { "?" } else { "" };
        format!("{name}{mark}: {}", self.ty.write())
    }
}

pub(crate) fn is_ident(s: &str) -> bool {
    s.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        && s.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
}

impl Ty {
    /// `A | B`, flattened, `Null` last.
    /// Each optional field (`x?: T`) as a required one that may be
    /// `Undefined` (`x: T | Undefined`), throughout.
    pub(crate) fn optionals_as_undefined(self) -> Ty {
        match self {
            Ty::Object(fields) => Ty::Object(
                fields
                    .into_iter()
                    .map(|f| {
                        let ty = f.ty.optionals_as_undefined();
                        Field {
                            name: f.name,
                            ty: if f.optional {
                                Ty::union(vec![ty, Ty::Prim("Undefined")])
                            } else {
                                ty
                            },
                            optional: false,
                        }
                    })
                    .collect(),
            ),
            Ty::Named(n, a) => {
                Ty::Named(n, a.into_iter().map(Ty::optionals_as_undefined).collect())
            }
            Ty::Tuple(a) => Ty::Tuple(a.into_iter().map(Ty::optionals_as_undefined).collect()),
            Ty::Union(a) => Ty::Union(a.into_iter().map(Ty::optionals_as_undefined).collect()),
            Ty::Array(t) => Ty::Array(Box::new(t.optionals_as_undefined())),
            Ty::Dict(t) => Ty::Dict(Box::new(t.optionals_as_undefined())),
            Ty::Func(ps, r) => Ty::Func(
                ps.into_iter()
                    .map(|(n, o, t)| (n, o, t.optionals_as_undefined()))
                    .collect(),
                Box::new(r.optionals_as_undefined()),
            ),
            Ty::Forall(ps, t) => Ty::Forall(ps, Box::new(t.optionals_as_undefined())),
            t @ (Ty::Prim(_) | Ty::Literal(_)) => t,
        }
    }

    pub(crate) fn union(members: Vec<Ty>) -> Ty {
        let mut flat = Vec::new();
        for m in members {
            match m {
                Ty::Union(ms) => flat.extend(ms),
                m if !flat.contains(&m) => flat.push(m),
                _ => {}
            }
        }
        let (nulls, mut rest): (Vec<Ty>, Vec<Ty>) = flat
            .into_iter()
            .partition(|t| matches!(t, Ty::Prim("Null" | "Undefined")));
        rest.extend(nulls);
        if rest.len() == 1 {
            rest.pop().expect("one member")
        } else {
            Ty::Union(rest)
        }
    }

    pub(crate) fn parse(p: &mut Parser) -> Ty {
        p.eat("|");
        let mut members = vec![Ty::parse_intersection(p)];
        while p.eat("|") {
            members.push(Ty::parse_intersection(p));
        }
        Ty::union(members)
    }

    /// `A & B`: objects merged (a flattened struct, an internally tagged
    /// variant). A `Promise<T>` merges as the `then` it has
    /// ([`then_field`]), so `Promise<T> & {cancel(): void}` is a row inty
    /// awaits.
    fn parse_intersection(p: &mut Parser) -> Ty {
        let first = Ty::parse_postfix(p);
        if !p.peek_is("&") {
            return first;
        }
        fn fields_of(t: Ty) -> Vec<Field> {
            match t {
                Ty::Object(fields) => fields,
                Ty::Named(n, mut a) if n == "Promise" && a.len() == 1 => {
                    vec![then_field(a.remove(0))]
                }
                other => panic!("an intersection with {other:?}: only objects merge"),
            }
        }
        let mut fields = fields_of(first);
        while p.eat("&") {
            fields.extend(fields_of(Ty::parse_postfix(p)));
        }
        Ty::Object(fields)
    }

    fn parse_postfix(p: &mut Parser) -> Ty {
        let mut t = Ty::parse_primary(p);
        while p.peek_is("[") && p.peek_at(1) == Some("]") {
            p.expect("[");
            p.expect("]");
            t = Ty::Array(Box::new(t));
        }
        t
    }

    fn parse_primary(p: &mut Parser) -> Ty {
        // A function type: `(a: T, b?: U) => R`.
        let is_func = p.peek_is("(")
            && (p.peek_at(1) == Some(")")
                || p.peek_at(1).is_some_and(is_ident) && matches!(p.peek_at(2), Some(":" | "?")));
        if is_func {
            p.expect("(");
            let mut params = Vec::new();
            while !p.eat(")") {
                let name = p.word();
                let optional = p.eat("?");
                p.expect(":");
                params.push((name, optional, Ty::parse(p)));
                p.eat(",");
            }
            p.expect("=");
            p.expect(">");
            return Ty::Func(params, Box::new(Ty::parse(p)));
        }
        if p.eat("(") {
            let t = Ty::parse(p);
            p.expect(")");
            return t;
        }
        if p.eat("[") {
            let mut items = Vec::new();
            while !p.eat("]") {
                items.push(Ty::parse(p));
                p.eat(",");
            }
            return Ty::Tuple(items);
        }
        if p.eat("{") {
            return Ty::parse_object(p);
        }
        let tok = p.next();
        if let Some(s) = tok.strip_prefix('"') {
            return Ty::Literal(s.trim_end_matches('"').to_string());
        }
        match tok.as_str() {
            "number" | "bigint" => Ty::Prim("Number"),
            "string" => Ty::Prim("String"),
            "boolean" => Ty::Prim("Boolean"),
            "null" => Ty::Prim("Null"),
            "undefined" | "void" => Ty::Prim("Undefined"),
            JSON_VALUE | "unknown" | "any" => Ty::Prim("Json"),
            "Array" => {
                p.expect("<");
                let t = Ty::parse(p);
                p.expect(">");
                Ty::Array(Box::new(t))
            }
            "Record" => {
                p.expect("<");
                let _key = Ty::parse(p);
                p.expect(",");
                // ts-rs's empty struct: `Record<symbol, never>`.
                if p.eat("never") {
                    p.expect(">");
                    return Ty::Object(Vec::new());
                }
                let t = Ty::parse(p);
                p.expect(">");
                Ty::Dict(Box::new(t))
            }
            name if is_ident(name) => {
                let mut args = Vec::new();
                if p.eat("<") {
                    loop {
                        args.push(Ty::parse(p));
                        if !p.eat(",") {
                            break;
                        }
                    }
                    p.expect(">");
                }
                Ty::Named(name.to_string(), args)
            }
            other => panic!("unexpected `{other}` in a type"),
        }
    }

    /// After `{`: fields, or a map's `[key in K]?: V`.
    fn parse_object(p: &mut Parser) -> Ty {
        if p.eat("[") {
            p.word();
            p.expect_word("in");
            let _key = Ty::parse(p);
            p.expect("]");
            p.eat("?");
            p.expect(":");
            let t = Ty::parse(p);
            p.eat(",");
            p.eat(";");
            p.expect("}");
            return Ty::Dict(Box::new(t));
        }
        let mut fields = Vec::new();
        while !p.eat("}") {
            let tok = p.next();
            let name = tok.trim_matches('"').to_string();
            let optional = p.eat("?");
            // A method, `name(a: T): R` (the API's `{ cancel(): void }`):
            // a field holding a function.
            let ty = if p.eat("(") {
                let mut params = Vec::new();
                while !p.eat(")") {
                    let name = p.word();
                    let optional = p.eat("?");
                    p.expect(":");
                    params.push((name, optional, Ty::parse(p)));
                    p.eat(",");
                }
                p.expect(":");
                Ty::Func(params, Box::new(Ty::parse(p)))
            } else {
                p.expect(":");
                Ty::parse(p)
            };
            fields.push(Field { name, ty, optional });
            if !p.eat(",") {
                p.eat(";");
            }
        }
        Ty::Object(fields)
    }

    /// As inty reads it.
    pub(crate) fn write(&self) -> String {
        match self {
            Ty::Prim(p) => p.to_string(),
            Ty::Literal(s) => format!("\"{s}\""),
            Ty::Named(n, args) if args.is_empty() => n.clone(),
            Ty::Named(n, args) => format!(
                "{n}<{}>",
                args.iter().map(Ty::write).collect::<Vec<_>>().join(", ")
            ),
            Ty::Array(t) => match **t {
                Ty::Union(_) | Ty::Func(..) | Ty::Forall(..) => format!("({})[]", t.write()),
                _ => format!("{}[]", t.write()),
            },
            Ty::Tuple(items) => format!(
                "[{}]",
                items.iter().map(Ty::write).collect::<Vec<_>>().join(", ")
            ),
            Ty::Object(fields) if fields.is_empty() => "{}".to_string(),
            Ty::Object(fields) => format!(
                "{{{}}}",
                fields
                    .iter()
                    .map(Field::write)
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Ty::Dict(t) => format!("Dict<{}>", t.write()),
            Ty::Union(ms) => ms
                .iter()
                .map(|m| match m {
                    Ty::Func(..) | Ty::Forall(..) => format!("({})", m.write()),
                    _ => m.write(),
                })
                .collect::<Vec<_>>()
                .join(" | "),
            Ty::Func(params, result) => format!(
                "({}) => {}",
                params
                    .iter()
                    .map(|(n, opt, t)| format!("{n}{}: {}", if *opt { "?" } else { "" }, t.write()))
                    .collect::<Vec<_>>()
                    .join(", "),
                result.write()
            ),
            Ty::Forall(ps, t) => format!("<{}>{}", ps.join(", "), t.write()),
        }
    }
}

/// `then`, as a `PromiseLike<T>` has it, for inty to await: the fulfilled
/// value is a `T`, the rejection an `Error`, and what the handlers answer
/// is the promise's: `<R>(ok: (value: T) => R, fail?: (error: Error) => R)
/// => Promise<R>`, so it chains as a promise does. A row with it is
/// awaitable.
pub(crate) fn then_field(t: Ty) -> Field {
    let r = || Ty::Named("R".into(), Vec::new());
    let ok = Ty::Func(vec![("value".into(), false, t)], Box::new(r()));
    let fail = Ty::Func(
        vec![("error".into(), false, Ty::Prim("Error"))],
        Box::new(r()),
    );
    Field {
        name: "then".into(),
        ty: Ty::Forall(
            vec!["R".into()],
            Box::new(Ty::Func(
                vec![("ok".into(), false, ok), ("fail".into(), true, fail)],
                Box::new(Ty::Named("Promise".into(), vec![r()])),
            )),
        ),
        optional: false,
    }
}

/// ts-rs's TypeScript as tokens, its comments dropped.
pub(crate) struct Parser {
    tokens: Vec<String>,
    at: usize,
}

impl Parser {
    /// Over tokens already split (a slice of another parser's).
    pub(crate) fn from_tokens(tokens: Vec<String>) -> Self {
        Parser { tokens, at: 0 }
    }

    /// The tokens, for splitting a file into its declarations.
    pub(crate) fn into_tokens(self) -> Vec<String> {
        self.tokens
    }

    pub(crate) fn new(ts: &str) -> Self {
        let mut tokens = Vec::new();
        let chars: Vec<char> = ts.chars().collect();
        let mut i = 0;
        while i < chars.len() {
            let c = chars[i];
            if c.is_whitespace() {
                i += 1;
            } else if c == '/' && chars.get(i + 1) == Some(&'*') {
                // A comment, to its end.
                i += 2;
                while i + 1 < chars.len() && !(chars[i] == '*' && chars[i + 1] == '/') {
                    i += 1;
                }
                i += 2;
            } else if c == '/' && chars.get(i + 1) == Some(&'/') {
                while i < chars.len() && chars[i] != '\n' {
                    i += 1;
                }
            } else if c == '"' {
                let start = i;
                i += 1;
                while i < chars.len() && chars[i] != '"' {
                    if chars[i] == '\\' {
                        i += 1;
                    }
                    i += 1;
                }
                i += 1;
                tokens.push(chars[start..i].iter().collect());
            } else if c.is_ascii_alphanumeric() || c == '_' || c == '$' {
                let start = i;
                while i < chars.len()
                    && (chars[i].is_ascii_alphanumeric() || chars[i] == '_' || chars[i] == '$')
                {
                    i += 1;
                }
                tokens.push(chars[start..i].iter().collect());
            } else {
                tokens.push(c.to_string());
                i += 1;
            }
        }
        Parser { tokens, at: 0 }
    }

    pub(crate) fn peek_at(&self, n: usize) -> Option<&str> {
        self.tokens.get(self.at + n).map(String::as_str)
    }

    pub(crate) fn peek_is(&self, tok: &str) -> bool {
        self.peek_at(0) == Some(tok)
    }

    pub(crate) fn next(&mut self) -> String {
        let tok = self
            .tokens
            .get(self.at)
            .cloned()
            .unwrap_or_else(|| panic!("the type ends early: {:?}", self.tokens));
        self.at += 1;
        tok
    }

    pub(crate) fn eat(&mut self, tok: &str) -> bool {
        let here = self.peek_is(tok);
        if here {
            self.at += 1;
        }
        here
    }

    pub(crate) fn expect(&mut self, tok: &str) {
        let got = self.next();
        assert_eq!(got, tok, "in {:?}", self.tokens);
    }

    fn expect_word(&mut self, word: &str) {
        self.expect(word);
    }

    pub(crate) fn word(&mut self) -> String {
        let w = self.next();
        assert!(is_ident(&w), "a name, not `{w}`");
        w
    }

    pub(crate) fn end(&self) {
        assert_eq!(
            self.at,
            self.tokens.len(),
            "left over: {:?}",
            &self.tokens[self.at..]
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn typescript_reads_as_inty() {
        assert_eq!(
            declaration(
                "type A = { /** Its id. */ id: number, path: string | null, \"t\": \"x\", \
                 tags: Array<string>, m: { [key in string]?: Array<B | null> }, \
                 p?: [number, number], };"
            ),
            // Past 100 columns, an object's fields go one to a line.
            "/** type A = {\n \
             *   id: Number,\n \
             *   path: String | Null,\n \
             *   t: \"x\",\n \
             *   tags: String[],\n \
             *   m: Dict<(B | Null)[]>,\n \
             *   p: [Number, Number] | Undefined,\n \
             * } */"
        );
        assert_eq!(
            declaration(
                "type P<T> = { \"t\": \"ins\", pos: number, text: T } | { \"t\": \"del\" };"
            ),
            "/** type P<T> = {t: \"ins\", pos: Number, text: T} | {t: \"del\"} */"
        );
        assert_eq!(
            declaration("type K = { \"kind\": \"a\" } & { n: number } | \"b\";"),
            "/** type K = {kind: \"a\", n: Number} | \"b\" */"
        );
        assert_eq!(
            declaration("type E = Record<symbol, never>;"),
            "/** type E = {} */"
        );
    }
}
