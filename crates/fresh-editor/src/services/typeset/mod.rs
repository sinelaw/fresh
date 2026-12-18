//! The typesetter behind "Markdown: Export…"'s PDF and preview: the
//! editor's half of the `typesetMeasure`, `typesetRender` and
//! `typesetFonts` plugin APIs (see `fresh_core::typeset` for the split of
//! the work).
//!
//! Both run off the editor's thread. They share the fonts in use
//! ([`fonts::shared`]), so a run measured names a face the PDF and the
//! preview read later; one call at a time holds them.

pub mod fonts;
mod images;
mod measure;
mod pdf;
mod raster;

use base64::Engine as _;
use fresh_core::typeset::{
    TypesetFontList, TypesetMeasureRequest, TypesetMeasureResult, TypesetRenderRequest,
    TypesetRenderResult,
};
use std::path::{Path, PathBuf};

/// Fresh's own font folder, in its config folder: the font packages
/// downloaded for a page are in it (`fonts/packages/<family>`), and fonts
/// the user puts there are used as installed ones are.
pub fn own_font_dir(config_dir: &Path) -> PathBuf {
    config_dir.join("fonts")
}

/// `typesetMeasure`: the request's paragraphs shaped and cut, in the
/// installed fonts and those in `font_dir` (Fresh's own).
pub fn measure(
    req: &TypesetMeasureRequest,
    font_dir: &Path,
) -> Result<TypesetMeasureResult, String> {
    crate::services::contained_panic::contain(|| {
        let mut fonts = fonts::shared().lock().unwrap_or_else(|e| e.into_inner());
        fonts.use_dir(font_dir);
        measure::measure(&mut fonts, req)
    })
}

/// `typesetFonts`: the families there are, `font_dir`'s included.
pub fn font_list(font_dir: &Path) -> Result<TypesetFontList, String> {
    crate::services::contained_panic::contain(|| {
        let mut fonts = fonts::shared().lock().unwrap_or_else(|e| e.into_inner());
        fonts.use_dir(font_dir);
        TypesetFontList {
            families: fonts.families(),
            dir: font_dir.to_string_lossy().into_owned(),
            typesetter: true,
        }
    })
}

/// `typesetRender`: the PDF (base64) and the preview's picture, as asked.
pub fn render(req: &TypesetRenderRequest) -> Result<TypesetRenderResult, String> {
    crate::services::contained_panic::contain(|| {
        let fonts = fonts::shared().lock().unwrap_or_else(|e| e.into_inner());
        render_with(&fonts, req)
    })?
}

fn render_with(
    fonts: &fonts::Fonts,
    req: &TypesetRenderRequest,
) -> Result<TypesetRenderResult, String> {
    if let Some(preview) = &req.preview {
        let page = req
            .pages
            .get(preview.page as usize)
            .ok_or_else(|| format!("no page {}", preview.page + 1))?;
        let png = raster::png(
            fonts,
            page,
            preview.width,
            req.images.as_deref().unwrap_or(&[]),
        )?;
        std::fs::write(&preview.path, png).map_err(|e| format!("{}: {e}", preview.path))?;
    }
    let pdf = if req.pdf.unwrap_or(false) {
        let bytes = pdf::write(fonts, req)?;
        Some(base64::engine::general_purpose::STANDARD.encode(bytes))
    } else {
        None
    };
    Ok(TypesetRenderResult {
        pdf,
        pages: req.pages.len() as u32,
    })
}

#[cfg(test)]
mod tests {
    use super::fonts::{tests::HEBREW, Fonts};
    use super::*;
    use fresh_core::typeset::*;

    /// "Hello שלום" measured, then set on a page as one line.
    fn page(fonts: &mut Fonts) -> TypesetRenderRequest {
        let req = TypesetMeasureRequest {
            styles: [(
                "body".to_string(),
                TypesetStyle {
                    families: vec!["JetBrains Mono".into()],
                    ..Default::default()
                },
            )]
            .into_iter()
            .collect(),
            paragraphs: vec![TypesetParagraph {
                spans: vec![TypesetSpan {
                    text: "office שלום".into(),
                    style: "body".into(),
                }],
                ..Default::default()
            }],
            images: None,
        };
        let m = measure::measure(fonts, &req);
        let mut items = vec![TypesetItem::Rect {
            x: 0.0,
            y: 0.0,
            w: 200.0,
            h: 100.0,
            color: "fafafa".into(),
        }];
        let mut x = 10.0;
        for seg in &m.paragraphs[0].segments {
            for run in &seg.runs {
                items.push(TypesetItem::Glyphs {
                    font: run.font,
                    size: 12.0,
                    x,
                    y: 40.0,
                    color: "000000".into(),
                    text: run.text.clone(),
                    end: None,
                    glyphs: run.glyphs.clone(),
                });
                x += run.glyphs.iter().map(|g| g.1).sum::<f32>() * 12.0;
            }
            x += seg.space * 12.0;
        }
        items.push(TypesetItem::Anchor {
            name: "top".into(),
            y: 10.0,
        });
        items.push(TypesetItem::Link {
            x: 10.0,
            y: 30.0,
            w: 40.0,
            h: 12.0,
            href: "#top".into(),
        });
        TypesetRenderRequest {
            pages: vec![TypesetPage {
                width: 200.0,
                height: 100.0,
                items,
            }],
            pdf: Some(true),
            title: Some("Test".into()),
            lang: Some("en".into()),
            outline: Some(vec![TypesetOutlineEntry {
                title: "Top".into(),
                level: 1,
                page: 0,
                y: 10.0,
            }]),
            ..Default::default()
        }
    }

    #[test]
    fn a_page_is_written_as_a_pdf_with_its_fonts_embedded() {
        let mut fonts = Fonts::only(&[HEBREW]);
        let req = page(&mut fonts);
        let out = render_with(&fonts, &req).unwrap();
        assert_eq!(out.pages, 1);
        let pdf = base64::engine::general_purpose::STANDARD
            .decode(out.pdf.unwrap())
            .unwrap();
        let text = String::from_utf8_lossy(&pdf);
        assert!(text.starts_with("%PDF-"));
        // Two fonts (Latin and Hebrew), each a subset with a text map.
        assert_eq!(text.matches("/FontFile2").count(), 2, "{text:.2000}");
        assert_eq!(text.matches("/ToUnicode").count(), 2);
        assert!(text.contains("+JetBrainsMono"));
        // The link goes to the anchor, the outline to its heading.
        assert!(text.contains("/GoTo"));
        assert!(text.contains("/Outlines"));
        assert!(text.contains("/Lang (en)"));
    }

    #[test]
    fn a_page_is_drawn_as_a_picture() {
        let mut fonts = Fonts::only(&[HEBREW]);
        let mut req = page(&mut fonts);
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("page.png");
        req.pdf = None;
        req.preview = Some(TypesetPreview {
            page: 0,
            width: 400,
            path: path.to_string_lossy().into(),
        });
        let out = render_with(&fonts, &req).unwrap();
        assert!(out.pdf.is_none());
        let bytes = std::fs::read(&path).unwrap();
        let reader = png::Decoder::new(std::io::Cursor::new(&bytes))
            .read_info()
            .unwrap();
        assert_eq!((reader.info().width, reader.info().height), (400, 200));
        // Some ink: the text was drawn.
        let rgba = super::images::decode(&bytes).unwrap();
        assert!(rgba.pixels.chunks_exact(4).any(|p| p[0] < 100));
    }

    #[test]
    fn a_page_that_is_not_there_is_an_error() {
        let fonts = Fonts::only(&[]);
        let req = TypesetRenderRequest {
            preview: Some(TypesetPreview {
                page: 3,
                width: 100,
                path: String::new(),
            }),
            ..Default::default()
        };
        assert!(render_with(&fonts, &req).unwrap_err().contains("no page 4"));
    }
}
