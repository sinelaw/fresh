//! `typesetRender`'s PDF: the laid-out pages written as they are drawn,
//! fonts embedded with only the glyphs used, and what makes the file read
//! well: text that copies out as it reads, links, an outline of the
//! headings, the title and language.

use super::fonts::Fonts;
use super::images;
use fresh_core::typeset::{TypesetGlyph, TypesetItem, TypesetRenderRequest};
use pdf_writer::types::{
    ActionType, AnnotationType, CidFontType, FontFlags, PageMode, SystemInfo, UnicodeCmap,
};
use pdf_writer::{Content, Filter, Finish, Name, Pdf, Rect, Ref, Str, TextStr};
use rustybuzz::ttf_parser;
use std::collections::{BTreeMap, HashMap};

/// `"rrggbb"` as PDF's 0–1 components (black when it is not a color).
pub fn rgb(hex: &str) -> (f32, f32, f32) {
    let hex = hex.trim_start_matches('#');
    let part = |i: usize| {
        hex.get(i..i + 2)
            .and_then(|p| u8::from_str_radix(p, 16).ok())
            .map_or(0.0, |v| f32::from(v) / 255.0)
    };
    if hex.len() == 6 {
        (part(0), part(2), part(4))
    } else {
        (0.0, 0.0, 0.0)
    }
}

fn deflate(data: &[u8]) -> Vec<u8> {
    use std::io::Write as _;
    let mut z = flate2::write::ZlibEncoder::new(Vec::new(), flate2::Compression::new(6));
    #[allow(clippy::let_underscore_must_use)] // writes to memory
    let _ = z.write_all(data);
    z.finish().unwrap_or_default()
}

/// The text each glyph of a run stands for, by its cluster: a ligature's
/// glyph the letters it joins, a glyph after the first of its cluster none.
pub fn glyph_texts<'a>(text: &'a str, end: Option<u32>, glyphs: &[TypesetGlyph]) -> Vec<&'a str> {
    let end = end.map_or(text.len(), |e| (e as usize).min(text.len()));
    let mut starts: Vec<usize> = glyphs.iter().map(|g| g.4 as usize).collect();
    starts.sort_unstable();
    starts.dedup();
    let mut seen = std::collections::HashSet::new();
    glyphs
        .iter()
        .map(|g| {
            let a = g.4 as usize;
            if !seen.insert(a) || a >= end {
                return "";
            }
            let b = starts
                .iter()
                .copied()
                .find(|&s| s > a)
                .unwrap_or(end)
                .min(end);
            text.get(a..b).unwrap_or("")
        })
        .collect()
}

/// A font as it goes in the file.
struct Used {
    remap: subsetter::GlyphRemapper,
    unicode: BTreeMap<u16, String>,
    font_ref: Ref,
}

/// The PDF of `req`'s pages.
pub fn write(fonts: &Fonts, req: &TypesetRenderRequest) -> Result<Vec<u8>, String> {
    let mut pdf = Pdf::new();
    let mut next = 1;
    let mut alloc = || {
        next += 1;
        Ref::new(next - 1)
    };
    let catalog = alloc();
    let tree = alloc();
    let info = alloc();

    // The fonts used, each glyph given its id in the subset.
    let mut used: BTreeMap<u32, Used> = BTreeMap::new();
    for page in &req.pages {
        for item in &page.items {
            let TypesetItem::Glyphs {
                font,
                glyphs,
                text,
                end,
                ..
            } = item
            else {
                continue;
            };
            if fonts.faces.get(*font as usize).is_none() {
                return Err(format!("no font {font}"));
            }
            let u = used.entry(*font).or_insert_with(|| {
                let mut remap = subsetter::GlyphRemapper::new();
                remap.remap(0);
                Used {
                    remap,
                    unicode: BTreeMap::new(),
                    font_ref: alloc(),
                }
            });
            for (g, t) in glyphs.iter().zip(glyph_texts(text, *end, glyphs)) {
                let new = u.remap.remap(g.0);
                if !t.is_empty() {
                    u.unicode.entry(new).or_insert_with(|| t.to_string());
                }
            }
        }
    }
    for (&font, u) in &used {
        write_font(&mut pdf, &mut alloc, &fonts.faces[font as usize], u)?;
    }

    // The images, each once.
    let sources: &[String] = req.images.as_deref().unwrap_or(&[]);
    let mut image_refs: HashMap<u32, Option<Ref>> = HashMap::new();
    for page in &req.pages {
        for item in &page.items {
            if let TypesetItem::Image { image, .. } = item {
                if image_refs.contains_key(image) {
                    continue;
                }
                let r = sources
                    .get(*image as usize)
                    .and_then(|src| write_image(&mut pdf, &mut alloc, src));
                image_refs.insert(*image, r);
            }
        }
    }

    // Where each anchor is, for the links that go to it.
    let page_refs: Vec<Ref> = req.pages.iter().map(|_| alloc()).collect();
    let mut anchors: HashMap<&str, (usize, f32)> = HashMap::new();
    for (pi, page) in req.pages.iter().enumerate() {
        for item in &page.items {
            if let TypesetItem::Anchor { name, y } = item {
                anchors
                    .entry(name.as_str())
                    .or_insert((pi, page.height - y));
            }
        }
    }

    for (pi, page) in req.pages.iter().enumerate() {
        let content_ref = alloc();
        let mut content = Content::new();
        let mut links = Vec::new();
        let mut xobjects: Vec<(String, Ref)> = Vec::new();
        for item in &page.items {
            match item {
                TypesetItem::Rect { x, y, w, h, color } => {
                    let (r, g, b) = rgb(color);
                    content.set_fill_rgb(r, g, b);
                    content.rect(*x, page.height - y - h, *w, *h);
                    content.fill_nonzero();
                }
                TypesetItem::Glyphs {
                    font,
                    size,
                    x,
                    y,
                    color,
                    glyphs,
                    ..
                } => {
                    let u = &used[font];
                    let face = &fonts.faces[*font as usize];
                    let parsed = face.parse();
                    let (r, g, b) = rgb(color);
                    content.set_fill_rgb(r, g, b);
                    content.begin_text();
                    content.set_font(Name(format!("F{font}").as_bytes()), *size);
                    show_glyphs(
                        &mut content,
                        glyphs,
                        |gid| u.remap.get(gid).unwrap_or(0),
                        |gid| {
                            parsed.as_ref().map_or(0.0, |f| {
                                f32::from(
                                    f.glyph_hor_advance(ttf_parser::GlyphId(gid)).unwrap_or(0),
                                ) / face.upem
                            })
                        },
                        *x,
                        page.height - y,
                        *size,
                    );
                    content.end_text();
                }
                TypesetItem::Image { x, y, w, h, image } => {
                    if let Some(Some(r)) = image_refs.get(image) {
                        let name = format!("Im{image}");
                        content.save_state();
                        content.transform([*w, 0.0, 0.0, *h, *x, page.height - y - h]);
                        content.x_object(Name(name.as_bytes()));
                        content.restore_state();
                        if !xobjects.iter().any(|(n, _)| *n == name) {
                            xobjects.push((name, *r));
                        }
                    }
                }
                TypesetItem::Link { x, y, w, h, href } => {
                    links.push((
                        Rect::new(*x, page.height - y - h, x + w, page.height - y),
                        href.clone(),
                    ));
                }
                TypesetItem::Anchor { .. } => {}
            }
        }
        pdf.stream(content_ref, &deflate(&content.finish()))
            .filter(Filter::FlateDecode);

        let mut annots = Vec::new();
        for (rect, href) in links {
            let target = href.strip_prefix('#').map(|n| anchors.get(n).copied());
            if matches!(target, Some(None)) {
                continue;
            }
            let id = alloc();
            annots.push(id);
            let mut a = pdf.annotation(id);
            a.subtype(AnnotationType::Link)
                .rect(rect)
                .border(0.0, 0.0, 0.0, None);
            match target {
                Some(Some((page, top))) => {
                    a.action()
                        .action_type(ActionType::GoTo)
                        .destination()
                        .page(page_refs[page])
                        .xyz(0.0, top + 4.0, None);
                }
                _ => {
                    a.action()
                        .action_type(ActionType::Uri)
                        .uri(Str(href.as_bytes()));
                }
            }
        }

        let mut p = pdf.page(page_refs[pi]);
        p.media_box(Rect::new(0.0, 0.0, page.width, page.height))
            .parent(tree)
            .contents(content_ref);
        if !annots.is_empty() {
            p.annotations(annots);
        }
        let mut res = p.resources();
        {
            let mut fs = res.fonts();
            for (font, u) in &used {
                fs.pair(Name(format!("F{font}").as_bytes()), u.font_ref);
            }
        }
        if !xobjects.is_empty() {
            let mut xs = res.x_objects();
            for (name, r) in &xobjects {
                xs.pair(Name(name.as_bytes()), *r);
            }
        }
    }
    pdf.pages(tree)
        .kids(page_refs.iter().copied())
        .count(page_refs.len() as i32);

    let outline = req.outline.as_deref().unwrap_or(&[]);
    let outline_ref = (!outline.is_empty())
        .then(|| write_outline(&mut pdf, &mut alloc, outline, &page_refs, req))
        .flatten();

    let mut c = pdf.catalog(catalog);
    c.pages(tree);
    if let Some(lang) = req.lang.as_deref().filter(|l| !l.is_empty()) {
        c.lang(TextStr(lang));
    }
    if let Some(r) = outline_ref {
        c.outlines(r).page_mode(PageMode::UseOutlines);
    }
    c.viewer_preferences().display_doc_title(true);
    c.finish();

    let mut d = pdf.document_info(info);
    if let Some(title) = req.title.as_deref().filter(|t| !t.is_empty()) {
        d.title(TextStr(title));
    }
    if let Some(author) = req.author.as_deref().filter(|t| !t.is_empty()) {
        d.author(TextStr(author));
    }
    d.creator(TextStr("Fresh")).producer(TextStr("Fresh"));
    d.finish();
    Ok(pdf.finish())
}

/// A run's glyphs shown from `x`, `y` (PDF's coordinates: up from the
/// foot), each placed by its own advance: where it differs from the
/// font's, the difference is a positioning adjustment. A glyph raised or
/// lowered (a mark) is placed on its own.
fn show_glyphs(
    content: &mut Content,
    glyphs: &[TypesetGlyph],
    cid: impl Fn(u16) -> u16,
    natural: impl Fn(u16) -> f32,
    x: f32,
    y: f32,
    size: f32,
) {
    let mut pen = 0.0;
    let mut i = 0;
    while i < glyphs.len() {
        // A stretch of glyphs on the baseline, shown as one.
        let start = i;
        while i < glyphs.len() && glyphs[i].3 == 0.0 {
            i += 1;
        }
        if i > start {
            content.set_text_matrix([1.0, 0.0, 0.0, 1.0, x + pen * size, y]);
            let mut show = content.show_positioned();
            let mut items = show.items();
            for &(gid, adv, xo, _, _) in &glyphs[start..i] {
                if xo != 0.0 {
                    items.adjust(-xo * 1000.0);
                }
                items.show(Str(&cid(gid).to_be_bytes()));
                let delta = adv - natural(gid) - xo;
                if delta.abs() > 1e-4 {
                    items.adjust(-delta * 1000.0);
                }
                pen += adv;
            }
            items.finish();
            show.finish();
        }
        // A glyph off the baseline.
        if let Some(&(gid, adv, xo, yo, _)) = glyphs.get(i) {
            content.set_text_matrix([1.0, 0.0, 0.0, 1.0, x + (pen + xo) * size, y + yo * size]);
            let mut show = content.show_positioned();
            show.items().show(Str(&cid(gid).to_be_bytes()));
            show.finish();
            pen += adv;
            i += 1;
        }
    }
}

/// A font embedded: its subset, widths and the text its glyphs stand for.
fn write_font(
    pdf: &mut Pdf,
    alloc: &mut impl FnMut() -> Ref,
    face: &super::fonts::Face,
    u: &Used,
) -> Result<(), String> {
    let parsed = face.parse().ok_or("a font that does not parse")?;
    let to_pdf = |v: f32| v / face.upem * 1000.0;
    let subset = if face.coords.is_empty() {
        subsetter::subset(&face.data, face.index, &u.remap)
    } else {
        let coords: Vec<(subsetter::Tag, f32)> = face
            .coords
            .iter()
            .map(|(t, v)| (subsetter::Tag::new(&t.to_bytes()), *v))
            .collect();
        subsetter::subset_with_variations(&face.data, face.index, &coords, &u.remap)
    }
    .map_err(|e| format!("cannot embed {}: {e}", face.info.name))?;
    let sub = ttf_parser::Face::parse(&subset, 0).map_err(|e| e.to_string())?;
    let cff = sub
        .raw_face()
        .table(ttf_parser::Tag::from_bytes(b"CFF "))
        .map(<[u8]>::to_vec);
    let program = cff.clone().unwrap_or_else(|| subset.clone());

    // A subset's name: six letters of its own, then the font's.
    let tag: String = {
        let mut h: u32 = 2166136261;
        for g in u.remap.remapped_gids() {
            h = (h ^ u32::from(g)).wrapping_mul(16777619);
        }
        h ^= u.font_ref.get() as u32;
        (0..6)
            .map(|k| (b'A' + ((h >> (k * 5)) % 26) as u8) as char)
            .collect()
    };
    let clean: String = face
        .info
        .name
        .chars()
        .filter(|c| c.is_ascii_alphanumeric() || *c == '-')
        .collect();
    let base = format!("{tag}+{clean}");
    let (cid, desc, file, cmap) = (alloc(), alloc(), alloc(), alloc());
    pdf.type0_font(u.font_ref)
        .base_font(Name(base.as_bytes()))
        .encoding_predefined(Name(b"Identity-H"))
        .descendant_font(cid)
        .to_unicode(cmap);
    let mut c = pdf.cid_font(cid);
    c.subtype(if cff.is_some() {
        CidFontType::Type0
    } else {
        CidFontType::Type2
    })
    .base_font(Name(base.as_bytes()))
    .system_info(SystemInfo {
        registry: Str(b"Adobe"),
        ordering: Str(b"Identity"),
        supplement: 0,
    })
    .font_descriptor(desc)
    .default_width(0.0);
    if cff.is_none() {
        c.cid_to_gid_map_predefined(Name(b"Identity"));
    }
    let mut w = c.widths();
    for (new, old) in u.remap.remapped_gids().enumerate() {
        let adv = f32::from(
            parsed
                .glyph_hor_advance(ttf_parser::GlyphId(old))
                .unwrap_or(0),
        );
        w.consecutive(new as u16, [to_pdf(adv)]);
    }
    w.finish();
    c.finish();

    let bb = parsed.global_bounding_box();
    let mut flags = FontFlags::NON_SYMBOLIC;
    if face.info.monospace {
        flags |= FontFlags::FIXED_PITCH;
    }
    if parsed.is_italic() {
        flags |= FontFlags::ITALIC;
    }
    pdf.font_descriptor(desc)
        .name(Name(base.as_bytes()))
        .flags(flags)
        .bbox(Rect::new(
            to_pdf(f32::from(bb.x_min)),
            to_pdf(f32::from(bb.y_min)),
            to_pdf(f32::from(bb.x_max)),
            to_pdf(f32::from(bb.y_max)),
        ))
        .italic_angle(parsed.italic_angle())
        .ascent(face.info.ascent * 1000.0)
        .descent(face.info.descent * 1000.0)
        .cap_height(face.info.cap_height * 1000.0)
        .stem_v(80.0)
        .pair(
            if cff.is_some() {
                Name(b"FontFile3")
            } else {
                Name(b"FontFile2")
            },
            file,
        );
    let z = deflate(&program);
    let mut s = pdf.stream(file, &z);
    s.filter(Filter::FlateDecode);
    if cff.is_some() {
        s.pair(Name(b"Subtype"), Name(b"CIDFontType0C"));
    }
    s.finish();

    let mut map = UnicodeCmap::new(
        Name(b"Custom"),
        SystemInfo {
            registry: Str(b"Adobe"),
            ordering: Str(b"UCS"),
            supplement: 0,
        },
    );
    for (g, text) in &u.unicode {
        map.pair_with_multiple(*g, text.chars());
    }
    pdf.cmap(cmap, &map.finish());
    Ok(())
}

/// An image embedded: a JPEG as it is, anything else as its pixels, with
/// its transparency as a soft mask.
fn write_image(pdf: &mut Pdf, alloc: &mut impl FnMut() -> Ref, src: &str) -> Option<Ref> {
    let bytes = images::bytes(src)?;
    let id = alloc();
    if images::is_jpeg(&bytes) {
        if let Some((w, h, comps @ (1 | 3))) = images::jpeg_header(&bytes) {
            let mut x = pdf.image_xobject(id, &bytes);
            x.filter(Filter::DctDecode);
            x.width(w as i32).height(h as i32).bits_per_component(8);
            if comps == 1 {
                x.color_space().device_gray();
            } else {
                x.color_space().device_rgb();
            }
            return Some(id);
        }
    }
    let rgba = images::decode(&bytes)?;
    let n = rgba.width as usize * rgba.height as usize;
    let mut rgb = Vec::with_capacity(n * 3);
    let mut alpha = Vec::with_capacity(n);
    for px in rgba.pixels.chunks_exact(4) {
        rgb.extend_from_slice(&px[..3]);
        alpha.push(px[3]);
    }
    let mask = alpha.iter().any(|&a| a < 255).then(|| {
        let m = alloc();
        let z = deflate(&alpha);
        let mut x = pdf.image_xobject(m, &z);
        x.filter(Filter::FlateDecode);
        x.width(rgba.width as i32)
            .height(rgba.height as i32)
            .bits_per_component(8);
        x.color_space().device_gray();
        m
    });
    let z = deflate(&rgb);
    let mut x = pdf.image_xobject(id, &z);
    x.filter(Filter::FlateDecode);
    x.width(rgba.width as i32)
        .height(rgba.height as i32)
        .bits_per_component(8);
    x.color_space().device_rgb();
    if let Some(m) = mask {
        x.s_mask(m);
    }
    Some(id)
}

/// The outline: each entry under the last one before it of a higher level.
fn write_outline(
    pdf: &mut Pdf,
    alloc: &mut impl FnMut() -> Ref,
    entries: &[fresh_core::typeset::TypesetOutlineEntry],
    pages: &[Ref],
    req: &TypesetRenderRequest,
) -> Option<Ref> {
    let entries: Vec<_> = entries
        .iter()
        .filter(|e| (e.page as usize) < pages.len())
        .collect();
    if entries.is_empty() {
        return None;
    }
    let root = alloc();
    let refs: Vec<Ref> = entries.iter().map(|_| alloc()).collect();
    // Each entry's parent (None: the root), by the levels before it.
    let mut parent: Vec<Option<usize>> = Vec::with_capacity(entries.len());
    let mut stack: Vec<usize> = Vec::new();
    for (i, e) in entries.iter().enumerate() {
        while stack.last().is_some_and(|&j| entries[j].level >= e.level) {
            stack.pop();
        }
        parent.push(stack.last().copied());
        stack.push(i);
    }
    let children = |p: Option<usize>| -> Vec<usize> {
        (0..entries.len()).filter(|&i| parent[i] == p).collect()
    };
    let descendants = |i: usize| -> i32 {
        let mut n = 0;
        let mut k = i + 1;
        while k < entries.len() && {
            let mut a = parent[k];
            let mut under = false;
            while let Some(x) = a {
                if x == i {
                    under = true;
                    break;
                }
                a = parent[x];
            }
            under
        } {
            n += 1;
            k += 1;
        }
        n
    };
    let top = children(None);
    for (i, e) in entries.iter().enumerate() {
        let kids = children(Some(i));
        let siblings = children(parent[i]);
        let at = siblings.iter().position(|&s| s == i).unwrap_or(0);
        let mut item = pdf.outline_item(refs[i]);
        item.title(TextStr(e.title.trim()))
            .parent(parent[i].map_or(root, |p| refs[p]));
        if at > 0 {
            item.prev(refs[siblings[at - 1]]);
        }
        if let Some(&n) = siblings.get(at + 1) {
            item.next(refs[n]);
        }
        if let (Some(&f), Some(&l)) = (kids.first(), kids.last()) {
            item.first(refs[f]).last(refs[l]).count(descendants(i));
        }
        let height = req.pages[e.page as usize].height;
        item.dest()
            .page(pages[e.page as usize])
            .xyz(0.0, height - e.y + 4.0, None);
    }
    let mut o = pdf.outline(root);
    o.first(refs[top[0]])
        .last(refs[*top.last()?])
        .count(entries.len() as i32);
    Some(root)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_ligature_copies_out_as_its_letters() {
        // "office": o, the "ffi" ligature (clusters 1..4), c, e.
        let glyphs = vec![
            (1, 0.5, 0.0, 0.0, 0),
            (2, 0.8, 0.0, 0.0, 1),
            (3, 0.4, 0.0, 0.0, 4),
            (4, 0.4, 0.0, 0.0, 5),
        ];
        assert_eq!(glyph_texts("office", None, &glyphs), ["o", "ffi", "c", "e"]);
        // The head of a hyphenated word ends where it was cut.
        assert_eq!(glyph_texts("office", Some(4), &glyphs[..2]), ["o", "ffi"]);
        // Two glyphs of one cluster (a letter and its mark): the first has it.
        let marks = vec![(1, 0.5, 0.0, 0.0, 0), (2, 0.0, 0.0, 0.1, 0)];
        assert_eq!(glyph_texts("é", None, &marks), ["é", ""]);
    }

    #[test]
    fn colors_are_read_from_hex() {
        assert_eq!(rgb("ff0000"), (1.0, 0.0, 0.0));
        assert_eq!(rgb("#000000"), (0.0, 0.0, 0.0));
        assert_eq!(rgb("nope"), (0.0, 0.0, 0.0));
    }
}
