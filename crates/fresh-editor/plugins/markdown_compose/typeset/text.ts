/**
 * The text a page needs measured: paragraphs of spans, each span in a
 * look (a face, weight and slant the editor measures it in, and the size,
 * color, link and the like the layout draws it with), gathered into one
 * `typesetMeasure` request; and the answer, read back by paragraph.
 */

import type { Face } from "./design.ts";

/** How a span is set and drawn. Sizes in points, colors six hex digits. */
export type Look = {
  face: Face;
  weight?: number;
  italic?: boolean;
  size: number;
  color: string;
  /** Small capitals: capitals, the lower-case letters' smaller. */
  smcp?: boolean;
  upper?: boolean;
  /** Letter spacing, ems. */
  track?: number;
  /** A background behind the span (inline code). */
  back?: string;
  underline?: string;
  strike?: boolean;
  /** A link: a URL, or `#name` for a heading of the page. */
  href?: string;
  /** Raised from the baseline (lowered when negative), points: a
   * formula's script, a superscript. */
  rise?: number;
};

/** A picture in a line of text: an image of the request's, `w` by `h`
 * points (unset: its own size) or `share` of the room's width, its middle on
 * the text's (`middle`, a formula) or its foot on the baseline. */
export type InlineObject = { image: number; w?: number; h?: number; share?: number; align: "middle" | "bottom" };

/** A span's look, and the picture it stands for. Spans of one look in a
 * paragraph share one `Attrs`, so a link or a code span broken across
 * pieces is drawn as one. */
export type Attrs = Look & { object?: InlineObject };

export type Span = { text: string; attrs: Attrs };

/** The character a picture's span is made of. */
export const OBJECT = "\uFFFC";

/** Requests to measure, built up. */
export class Collector {
  readonly styles: Record<string, TypesetStyle> = {};
  readonly paragraphs: TypesetParagraph[] = [];
  readonly attrs: Attrs[][] = [];
  readonly images: string[] = [];
  private readonly imageAt = new Map<string, number>();
  private readonly families: Record<Face, string[]>;

  constructor(families: Record<Face, string[]>) {
    this.families = families;
  }

  /** The style key the editor measures `look` in. */
  private key(look: Look): string {
    const weight = look.weight ?? 400;
    const key = `${look.face}-${weight}-${look.italic ? "i" : "n"}`;
    if (!this.styles[key]) this.styles[key] = { families: this.families[look.face], weight, italic: look.italic === true };
    return key;
  }

  /** A paragraph of `spans`; its index. */
  para(spans: Span[], o: { lang?: string; dir?: string; hyphenate?: boolean } = {}): number {
    const out: TypesetSpan[] = [];
    const attrs: Attrs[] = [];
    for (const s of spans) {
      for (const piece of cased(s)) {
        if (piece.text === "") continue;
        out.push({ text: piece.text, style: this.key(piece.attrs) });
        attrs.push(piece.attrs);
      }
    }
    this.paragraphs.push({ spans: out, lang: o.lang, dir: o.dir ?? "", hyphenate: o.hyphenate === true });
    this.attrs.push(attrs);
    return this.paragraphs.length - 1;
  }

  /** An image (`data:` URL or file); its index. */
  image(src: string): number {
    let i = this.imageAt.get(src);
    if (i === undefined) {
      i = this.images.length;
      this.images.push(src);
      this.imageAt.set(src, i);
    }
    return i;
  }

  request(): TypesetMeasureRequest {
    return { styles: this.styles, paragraphs: this.paragraphs, images: this.images };
  }
}

/** A span in capitals or small capitals, as pieces: a font's own small
 * capitals are rare, so they are made as CSS's `font-variant` makes them,
 * the lower-case letters as capitals a size smaller. */
function cased(s: Span): Span[] {
  const a = s.attrs;
  if (a.object) return [s];
  if (!a.smcp) return a.upper ? [{ text: s.text.toUpperCase(), attrs: a }] : [s];
  const small: Attrs = { ...a, size: a.size * 0.78, track: (a.track ?? 0) + 0.04 / 0.78, smcp: false, upper: false };
  const big: Attrs = { ...a, smcp: false, upper: false };
  const out: Span[] = [];
  for (const m of s.text.matchAll(/(\p{Ll}+)|([^\p{Ll}]+)/gu)) {
    out.push(m[1] ? { text: m[1].toUpperCase(), attrs: small } : { text: m[2], attrs: big });
  }
  return out;
}

/** `typesetMeasure`'s answer, with the looks the request gave. */
export class Measured {
  private readonly c: Collector;
  readonly result: TypesetMeasureResult;

  constructor(c: Collector, result: TypesetMeasureResult) {
    this.c = c;
    this.result = result;
  }

  para(id: number): { p: TypesetMeasuredParagraph; attrs: Attrs[] } {
    return { p: this.result.paragraphs[id] ?? { rtl: false, segments: [] }, attrs: this.c.attrs[id] ?? [] };
  }

  font(i: number): TypesetFont {
    return this.result.fonts[i] ?? { name: "", ascent: 0.8, descent: -0.2, capHeight: 0.7, xHeight: 0.5, monospace: false };
  }

  /** An image's size in pixels; null: it could not be read. */
  image(i: number): TypesetImageSize | null {
    return this.result.images[i] ?? null;
  }

  get images(): string[] {
    return this.c.images;
  }
}
