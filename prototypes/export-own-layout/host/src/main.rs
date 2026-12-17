//! Prototype of the editor-side half of a self-made export:
//!   measure: paragraphs (styled spans) -> shaped segments (fonts with fallback,
//!            bidi levels, break opportunities, hyphenation points)
//!   render:  a display list (glyph runs, rectangles) -> PDF (subset fonts) and PNG
//! JSON on stdin, JSON / files out. In the editor these would be two plugin APIs.

use pdf_writer::types::{CidFontType, FontFlags, SystemInfo, UnicodeCmap};
use pdf_writer::{Content, Filter, Finish, Name, Pdf, Rect, Ref, Str};
use rustybuzz::ttf_parser;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap};
use std::io::Read;

// ---------------------------------------------------------------- fonts

struct FontFace {
    path: String,
    index: u32,
    data: Vec<u8>,
    upem: f32,
    ascent: f32,
    descent: f32,
}

struct Fonts {
    db: fontdb::Database,
    faces: Vec<FontFace>,
    by_id: HashMap<fontdb::ID, usize>,
}

impl Fonts {
    fn new() -> Self {
        let mut db = fontdb::Database::new();
        db.load_system_fonts();
        Fonts { db, faces: vec![], by_id: HashMap::new() }
    }
    fn load(&mut self, id: fontdb::ID) -> usize {
        if let Some(&i) = self.by_id.get(&id) {
            return i;
        }
        let (src, index) = self.db.face_source(id).unwrap();
        let path = match src {
            fontdb::Source::File(p) => p.to_string_lossy().to_string(),
            _ => String::new(),
        };
        let data = std::fs::read(&path).unwrap();
        let f = ttf_parser::Face::parse(&data, index).unwrap();
        let face = FontFace {
            upem: f.units_per_em() as f32,
            ascent: f.ascender() as f32,
            descent: f.descender() as f32,
            path,
            index,
            data: data.clone(),
        };
        self.faces.push(face);
        self.by_id.insert(id, self.faces.len() - 1);
        self.faces.len() - 1
    }
    /// The faces of a style's family chain, then the global fallbacks.
    fn chain(&mut self, families: &[String], weight: u16, italic: bool) -> Vec<usize> {
        let mut out = vec![];
        let fallback = ["FreeSerif", "IPAGothic", "DejaVu Sans"];
        for fam in families.iter().map(|s| s.as_str()).chain(fallback) {
            let q = fontdb::Query {
                families: &[fontdb::Family::Name(fam)],
                weight: fontdb::Weight(weight),
                style: if italic { fontdb::Style::Italic } else { fontdb::Style::Normal },
                stretch: fontdb::Stretch::Normal,
            };
            if let Some(id) = self.db.query(&q) {
                let i = self.load(id);
                if !out.contains(&i) {
                    out.push(i);
                }
            }
        }
        out
    }
    fn has(&self, font: usize, c: char) -> bool {
        let f = &self.faces[font];
        let face = ttf_parser::Face::parse(&f.data, f.index).unwrap();
        face.glyph_index(c).is_some()
    }
}

// ---------------------------------------------------------------- measure

#[derive(Deserialize)]
struct Style {
    families: Vec<String>,
    #[serde(default = "w400")]
    weight: u16,
    #[serde(default)]
    italic: bool,
}
fn w400() -> u16 {
    400
}
#[derive(Deserialize)]
struct Span {
    text: String,
    style: String,
}
#[derive(Deserialize)]
struct Para {
    spans: Vec<Span>,
    #[serde(default)]
    lang: String,
}
#[derive(Deserialize)]
struct MeasureReq {
    styles: HashMap<String, Style>,
    paras: Vec<Para>,
}

/// One shaped piece: one font, one bidi level, one style. Advances in em.
#[derive(Serialize)]
struct Run {
    font: usize,
    style: String,
    level: u8,
    text: String,
    /// [glyph id, advance (em), x offset (em), y offset (em), cluster (byte in `text`)]
    glyphs: Vec<(u16, f32, f32, f32, usize)>,
    /// The hyphen in this font: [glyph id, advance (em)].
    hyphen: (u16, f32),
}
/// Text between two break opportunities.
#[derive(Serialize)]
struct Segment {
    runs: Vec<Run>,
    /// Trailing white space, as one advance (em) in the last run's font; 0 if none.
    space: f32,
    space_level: u8,
    /// Hyphenation points: (run index, byte offset in that run's text).
    hyphens: Vec<(usize, usize)>,
    /// A forced break after this segment.
    hard: bool,
}
#[derive(Serialize)]
struct ParaOut {
    rtl: bool,
    segments: Vec<Segment>,
}
#[derive(Serialize)]
struct FontInfo {
    path: String,
    ascent: f32,
    descent: f32,
}
#[derive(Serialize)]
struct MeasureResp {
    paras: Vec<ParaOut>,
    fonts: Vec<FontInfo>,
}

fn shape(fonts: &Fonts, font: usize, text: &str, rtl: bool) -> Vec<(u16, f32, f32, f32, usize)> {
    let f = &fonts.faces[font];
    let face = rustybuzz::Face::from_slice(&f.data, f.index).unwrap();
    let mut buf = rustybuzz::UnicodeBuffer::new();
    buf.push_str(text);
    buf.set_direction(if rtl { rustybuzz::Direction::RightToLeft } else { rustybuzz::Direction::LeftToRight });
    buf.guess_segment_properties();
    let out = rustybuzz::shape(&face, &[], buf);
    out.glyph_infos()
        .iter()
        .zip(out.glyph_positions())
        .map(|(i, p)| {
            (
                i.glyph_id as u16,
                p.x_advance as f32 / f.upem,
                p.x_offset as f32 / f.upem,
                p.y_offset as f32 / f.upem,
                i.cluster as usize,
            )
        })
        .collect()
}

fn hyphen_of(fonts: &Fonts, font: usize) -> (u16, f32) {
    let g = shape(fonts, font, "-", false);
    g.first().map(|g| (g.0, g.1)).unwrap_or((0, 0.3))
}

fn measure(req: MeasureReq) -> MeasureResp {
    let mut fonts = Fonts::new();
    let mut chains: HashMap<String, Vec<usize>> = HashMap::new();
    for (name, s) in &req.styles {
        chains.insert(name.clone(), fonts.chain(&s.families, s.weight, s.italic));
    }
    let mut paras = vec![];
    for p in &req.paras {
        let text: String = p.spans.iter().map(|s| s.text.as_str()).collect();
        // style of each byte
        let mut style_at = Vec::with_capacity(text.len());
        for s in &p.spans {
            style_at.extend(std::iter::repeat(s.style.clone()).take(s.text.len()));
        }
        let bidi = unicode_bidi::BidiInfo::new(&text, None);
        let rtl = bidi.paragraphs.first().map(|p| p.level.is_rtl()).unwrap_or(false);
        let levels: Vec<u8> = bidi.levels.iter().map(|l| l.number()).collect();
        let lang = match p.lang.as_str() {
            "en" | "" => Some(hypher::Lang::English),
            "de" => Some(hypher::Lang::German),
            _ => None,
        };
        let mut segments = vec![];
        let mut start = 0;
        for (end, op) in unicode_linebreak::linebreaks(&text) {
            let seg = &text[start..end];
            let trimmed = seg.trim_end_matches(|c: char| c.is_whitespace());
            let ws = &seg[trimmed.len()..];
            let hard = op == unicode_linebreak::BreakOpportunity::Mandatory && end < text.len();
            // runs: split where style, level or chosen font changes
            let mut runs: Vec<Run> = vec![];
            let mut run_start = start;
            let mut cur: Option<(String, u8, usize)> = None;
            let mut pieces: Vec<(usize, usize, String, u8, usize)> = vec![];
            for (off, c) in trimmed.char_indices() {
                let b = start + off;
                let style = style_at[b].clone();
                let chain = &chains[&style];
                let font = chain.iter().copied().find(|&f| fonts.has(f, c) || c.is_whitespace()).unwrap_or(chain[0]);
                // keep combining marks and spaces in the current font
                let font = match &cur {
                    Some((s, _, f)) if *s == style && (c.is_whitespace() || is_mark(c)) => *f,
                    _ => font,
                };
                let key = (style, levels[b], font);
                if cur.as_ref() != Some(&key) {
                    if let Some((s, l, f)) = cur.take() {
                        pieces.push((run_start, b, s, l, f));
                    }
                    run_start = b;
                    cur = Some(key);
                }
            }
            if let Some((s, l, f)) = cur.take() {
                pieces.push((run_start, start + trimmed.len(), s, l, f));
            }
            for (a, b, style, level, font) in pieces {
                let t = &text[a..b];
                runs.push(Run {
                    glyphs: shape(&fonts, font, t, level % 2 == 1),
                    hyphen: hyphen_of(&fonts, font),
                    text: t.to_string(),
                    font,
                    style,
                    level,
                });
            }
            let mut hyphens = vec![];
            if let Some(lang) = lang {
                for (ri, r) in runs.iter().enumerate() {
                    if r.level % 2 == 1 || r.text.chars().count() < 5 || !r.text.chars().all(|c| c.is_alphabetic()) {
                        continue;
                    }
                    let mut off = 0;
                    let syl: Vec<&str> = hypher::hyphenate(&r.text, lang).collect();
                    for s in &syl[..syl.len().saturating_sub(1)] {
                        off += s.len();
                        hyphens.push((ri, off));
                    }
                }
            }
            let space = if ws.is_empty() || runs.is_empty() {
                0.0
            } else {
                let f = runs.last().unwrap().font;
                shape(&fonts, f, " ", false).first().map(|g| g.1).unwrap_or(0.25) * ws.chars().count() as f32
            };
            let space_level = if ws.is_empty() { 0 } else { levels[start + trimmed.len()] };
            if !runs.is_empty() || hard {
                segments.push(Segment { runs, space, space_level, hyphens, hard });
            }
            start = end;
        }
        paras.push(ParaOut { rtl, segments });
    }
    let fonts_out = fonts
        .faces
        .iter()
        .map(|f| FontInfo { path: format!("{}#{}", f.path, f.index), ascent: f.ascent / f.upem, descent: f.descent / f.upem })
        .collect();
    MeasureResp { paras, fonts: fonts_out }
}

fn is_mark(c: char) -> bool {
    matches!(c as u32, 0x0300..=0x036F | 0x0591..=0x05C7 | 0x064B..=0x065F | 0x3099..=0x309A)
}

// ---------------------------------------------------------------- render

#[derive(Deserialize)]
#[serde(tag = "t")]
enum Item {
    /// Glyphs from one font: x, y = baseline origin (pt, from top-left).
    #[serde(rename = "glyphs")]
    Glyphs { font: usize, size: f32, x: f32, y: f32, color: [f32; 3], text: String, glyphs: Vec<(u16, f32, f32, f32)> },
    #[serde(rename = "rect")]
    Rect { x: f32, y: f32, w: f32, h: f32, color: [f32; 3] },
}
#[derive(Deserialize)]
struct Page {
    w: f32,
    h: f32,
    items: Vec<Item>,
}
#[derive(Deserialize)]
struct RenderReq {
    fonts: Vec<String>, // "path#index", as `measure` named them
    pages: Vec<Page>,
    pdf: String,
    png: String,
    px_per_pt: f32,
}

fn deflate(data: &[u8]) -> Vec<u8> {
    miniz_oxide::deflate::compress_to_vec_zlib(data, 6)
}

fn render(req: RenderReq) {
    let faces: Vec<(Vec<u8>, u32)> = req
        .fonts
        .iter()
        .map(|p| {
            let (path, idx) = p.rsplit_once('#').unwrap();
            (std::fs::read(path).unwrap(), idx.parse().unwrap())
        })
        .collect();
    // glyphs used per font, remapped to dense ids for the subset
    let mut remap: Vec<subsetter::GlyphRemapper> = faces.iter().map(|_| subsetter::GlyphRemapper::new()).collect();
    let mut unicode: Vec<BTreeMap<u16, char>> = faces.iter().map(|_| BTreeMap::new()).collect();
    for page in &req.pages {
        for it in &page.items {
            if let Item::Glyphs { font, glyphs, text, .. } = it {
                for g in glyphs {
                    remap[*font].remap(g.0);
                }
                // ToUnicode, approximately: each character's own glyph
                let face = ttf_parser::Face::parse(&faces[*font].0, faces[*font].1).unwrap();
                for c in text.chars() {
                    if let Some(gid) = face.glyph_index(c) {
                        let new = remap[*font].remap(gid.0);
                        unicode[*font].entry(new).or_insert(c);
                    }
                }
            }
        }
    }

    let mut pdf = Pdf::new();
    let mut next = 1;
    let mut alloc = || {
        next += 1;
        Ref::new(next - 1)
    };
    let catalog = alloc();
    let tree = alloc();
    let font_refs: Vec<Ref> = faces.iter().map(|_| alloc()).collect();
    let mut used = vec![false; faces.len()];
    for p in &req.pages {
        for it in &p.items {
            if let Item::Glyphs { font, .. } = it {
                used[*font] = true;
            }
        }
    }
    // fonts
    for (i, (data, index)) in faces.iter().enumerate() {
        if !used[i] {
            continue;
        }
        let face = ttf_parser::Face::parse(data, *index).unwrap();
        let upem = face.units_per_em() as f32;
        let to_pdf = |v: f32| v / upem * 1000.0;
        let sub = subsetter::subset(data, *index, &remap[i]).expect("subset");
        let sub_face = ttf_parser::Face::parse(&sub, 0).unwrap();
        let is_cff = sub_face.raw_face().table(ttf_parser::Tag::from_bytes(b"CFF ")).is_some();
        let program: Vec<u8> = if is_cff {
            sub_face.raw_face().table(ttf_parser::Tag::from_bytes(b"CFF ")).unwrap().to_vec()
        } else {
            sub.clone()
        };
        let name = face
            .names()
            .into_iter()
            .find(|n| n.name_id == ttf_parser::name_id::POST_SCRIPT_NAME)
            .and_then(|n| n.to_string())
            .unwrap_or_else(|| format!("Font{i}"));
        let base = format!("ABCDE{}+{}", (b'A' + i as u8) as char, name.replace(' ', ""));
        let (cid, desc, file, cmap) = (alloc(), alloc(), alloc(), alloc());
        pdf.type0_font(font_refs[i])
            .base_font(Name(base.as_bytes()))
            .encoding_predefined(Name(b"Identity-H"))
            .descendant_font(cid)
            .to_unicode(cmap);
        let mut c = pdf.cid_font(cid);
        c.subtype(if is_cff { CidFontType::Type0 } else { CidFontType::Type2 })
            .base_font(Name(base.as_bytes()))
            .system_info(SystemInfo { registry: Str(b"Adobe"), ordering: Str(b"Identity"), supplement: 0 })
            .font_descriptor(desc)
            .default_width(0.0);
        if !is_cff {
            c.cid_to_gid_map_predefined(Name(b"Identity"));
        }
        let mut w = c.widths();
        for (new, old) in remap[i].remapped_gids().enumerate() {
            let new = new as u16;
            let adv = face.glyph_hor_advance(ttf_parser::GlyphId(old)).unwrap_or(0) as f32;
            w.consecutive(new, [to_pdf(adv)]);
        }
        w.finish();
        c.finish();
        let bb = face.global_bounding_box();
        pdf.font_descriptor(desc)
            .name(Name(base.as_bytes()))
            .flags(FontFlags::NON_SYMBOLIC)
            .bbox(Rect::new(to_pdf(bb.x_min as f32), to_pdf(bb.y_min as f32), to_pdf(bb.x_max as f32), to_pdf(bb.y_max as f32)))
            .italic_angle(0.0)
            .ascent(to_pdf(face.ascender() as f32))
            .descent(to_pdf(face.descender() as f32))
            .cap_height(to_pdf(face.capital_height().unwrap_or(700) as f32))
            .stem_v(80.0)
            .pair(if is_cff { Name(b"FontFile3") } else { Name(b"FontFile2") }, file);
        let z = deflate(&program);
        let mut s = pdf.stream(file, &z);
        s.filter(Filter::FlateDecode);
        if is_cff {
            s.pair(Name(b"Subtype"), Name(b"CIDFontType0C"));
        }
        s.finish();
        let mut cm = UnicodeCmap::new(Name(b"Custom"), SystemInfo { registry: Str(b"Adobe"), ordering: Str(b"UCS"), supplement: 0 });
        for (g, ch) in &unicode[i] {
            cm.pair(*g, *ch);
        }
        let cmd = cm.finish();
        pdf.cmap(cmap, &cmd);
    }
    // pages
    let mut page_refs = vec![];
    for p in &req.pages {
        let (pr, cr) = (alloc(), alloc());
        page_refs.push(pr);
        let mut content = Content::new();
        for it in &p.items {
            match it {
                Item::Rect { x, y, w, h, color } => {
                    content.set_fill_rgb(color[0], color[1], color[2]);
                    content.rect(*x, p.h - y - h, *w, *h);
                    content.fill_nonzero();
                }
                Item::Glyphs { font, size, x, y, color, glyphs, .. } => {
                    let face = ttf_parser::Face::parse(&faces[*font].0, faces[*font].1).unwrap();
                    let upem = face.units_per_em() as f32;
                    content.set_fill_rgb(color[0], color[1], color[2]);
                    content.begin_text();
                    content.set_font(Name(format!("F{font}").as_bytes()), *size);
                    content.set_text_matrix([1.0, 0.0, 0.0, 1.0, *x, p.h - y]);
                    let mut show = content.show_positioned();
                    let mut items = show.items();
                    // glyphs: (gid, advance em, x offset em, y offset em); offsets ignored here except x
                    for (gid, adv, xo, _yo) in glyphs {
                        let natural = face.glyph_hor_advance(ttf_parser::GlyphId(*gid)).unwrap_or(0) as f32 / upem;
                        let new = remap[*font].get(*gid).unwrap();
                        if *xo != 0.0 {
                            items.adjust(-xo * 1000.0);
                        }
                        items.show(Str(&new.to_be_bytes()));
                        let delta = adv - natural - xo;
                        if delta.abs() > 1e-4 {
                            items.adjust(-delta * 1000.0);
                        }
                    }
                    items.finish();
                    show.finish();
                    content.end_text();
                }
            }
        }
        let data = deflate(&content.finish());
        pdf.stream(cr, &data).filter(Filter::FlateDecode);
        let mut page = pdf.page(pr);
        page.media_box(Rect::new(0.0, 0.0, p.w, p.h)).parent(tree).contents(cr);
        let mut res = page.resources();
        let mut fs = res.fonts();
        for (i, r) in font_refs.iter().enumerate() {
            if used[i] {
                fs.pair(Name(format!("F{i}").as_bytes()), *r);
            }
        }
    }
    pdf.pages(tree).kids(page_refs.iter().copied()).count(page_refs.len() as i32);
    pdf.catalog(catalog).pages(tree);
    std::fs::write(&req.pdf, pdf.finish()).unwrap();

    // preview: page 1, drawn from the same display list
    let p = &req.pages[0];
    let s = req.px_per_pt;
    let mut pm = tiny_skia::Pixmap::new((p.w * s) as u32, (p.h * s) as u32).unwrap();
    pm.fill(tiny_skia::Color::WHITE);
    let mut cache: HashMap<(usize, u16), Option<tiny_skia::Path>> = HashMap::new();
    for it in &p.items {
        match it {
            Item::Rect { x, y, w, h, color } => {
                let mut paint = tiny_skia::Paint::default();
                paint.set_color_rgba8((color[0] * 255.0) as u8, (color[1] * 255.0) as u8, (color[2] * 255.0) as u8, 255);
                if let Some(r) = tiny_skia::Rect::from_xywh(x * s, y * s, w * s, h * s) {
                    pm.fill_rect(r, &paint, tiny_skia::Transform::identity(), None);
                }
            }
            Item::Glyphs { font, size, x, y, color, glyphs, .. } => {
                let face = ttf_parser::Face::parse(&faces[*font].0, faces[*font].1).unwrap();
                let upem = face.units_per_em() as f32;
                let mut paint = tiny_skia::Paint::default();
                paint.anti_alias = true;
                paint.set_color_rgba8((color[0] * 255.0) as u8, (color[1] * 255.0) as u8, (color[2] * 255.0) as u8, 255);
                let mut pen = *x;
                for (gid, adv, xo, yo) in glyphs {
                    let path = cache.entry((*font, *gid)).or_insert_with(|| {
                        let mut b = PathOut(tiny_skia::PathBuilder::new());
                        face.outline_glyph(ttf_parser::GlyphId(*gid), &mut b)?;
                        b.0.finish()
                    });
                    if let Some(path) = path {
                        let k = size / upem * s;
                        let t = tiny_skia::Transform::from_row(k, 0.0, 0.0, -k, (pen + xo * size) * s, (y - yo * size) * s);
                        pm.fill_path(path, &paint, tiny_skia::FillRule::Winding, t, None);
                    }
                    pen += adv * size;
                }
            }
        }
    }
    pm.save_png(&req.png).unwrap();
}

struct PathOut(tiny_skia::PathBuilder);
impl ttf_parser::OutlineBuilder for PathOut {
    fn move_to(&mut self, x: f32, y: f32) {
        self.0.move_to(x, y)
    }
    fn line_to(&mut self, x: f32, y: f32) {
        self.0.line_to(x, y)
    }
    fn quad_to(&mut self, x1: f32, y1: f32, x: f32, y: f32) {
        self.0.quad_to(x1, y1, x, y)
    }
    fn curve_to(&mut self, x1: f32, y1: f32, x2: f32, y2: f32, x: f32, y: f32) {
        self.0.cubic_to(x1, y1, x2, y2, x, y)
    }
    fn close(&mut self) {
        self.0.close()
    }
}

fn main() {
    let mut input = String::new();
    std::io::stdin().read_to_string(&mut input).unwrap();
    let t = std::time::Instant::now();
    match std::env::args().nth(1).as_deref() {
        Some("measure") => {
            let r = measure(serde_json::from_str(&input).unwrap());
            println!("{}", serde_json::to_string(&r).unwrap());
        }
        Some("render") => render(serde_json::from_str(&input).unwrap()),
        _ => panic!("measure | render"),
    }
    eprintln!("host {}: {:?}", std::env::args().nth(1).unwrap(), t.elapsed());
}
