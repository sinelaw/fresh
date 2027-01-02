/**
 * A Markdown paragraph's inline content as spans to measure: emphasis as
 * the face's italic and bold, code in the code face, links in the link's
 * color, and pictures (images, formulas a program drew) as objects in the
 * line.
 */

import { drawKey, plainText, safeHref, type Drawing, type Inline } from "../export.ts";
import { decodeEntities, htmlContent, type HtmlLength } from "../html_image.ts";
import { formulaPieces } from "../math_text.ts";
import type { Spec } from "./design.ts";
import { OBJECT, type Attrs, type Collector, type InlineObject, type Look, type Span } from "./text.ts";

/** What inline content is turned into spans with. */
export type InlineContext = {
  spec: Spec;
  c: Collector;
  drawings: Map<string, Drawing>;
  images: Map<string, string>;
  /** How large a drawing's CSS pixel is, in points. */
  drawingScale: number;
};

/** A link's target as the PDF has it: a heading of the page (`#name`), or
 * a URL with a scheme; anything else (a path beside the document) none. */
export function linkTarget(href: string): string | undefined {
  const h = safeHref(href.trim());
  if (h.startsWith("#")) return h.length > 1 ? h : undefined;
  return /^(?:https?|mailto|ftp|file|tel):/i.test(h) ? h : undefined;
}

/** The size an image's `width` and `height` ask for: a CSS pixel is ¾ of a
 * point, a `%` width a share of the room's. */
export function askedSize(img: { width?: HtmlLength; height?: HtmlLength }): Pick<InlineObject, "w" | "h" | "share"> {
  const pt = (l: HtmlLength | undefined) => (l?.unit === "px" ? l.n * 0.75 : undefined);
  return { w: pt(img.width), h: pt(img.height), share: img.width?.unit === "%" ? img.width.n / 100 : undefined };
}

/** `nodes` as spans, starting from `look`. */
export function inlineSpans(nodes: Inline[], look: Look, ctx: InlineContext): Span[] {
  const out: Span[] = [];
  const s = ctx.spec;
  // One `Attrs` a look, so pieces of one span are drawn as one.
  const memo = new Map<string, Attrs>();
  const attrsOf = (l: Attrs): Attrs => {
    if (l.object) return l;
    const key = JSON.stringify(l);
    let a = memo.get(key);
    if (!a) memo.set(key, (a = l));
    return a;
  };
  const text = (v: string, l: Look) => out.push({ text: v, attrs: attrsOf(l) });
  const code = (v: string, l: Look) => {
    const cl: Look = { ...l, face: "code", weight: s.terminal ? l.weight : 400, italic: s.terminal ? l.italic : false,
      size: l.size * s.inlineCode.size, smcp: false, upper: false, track: 0 };
    if (s.inlineCode.back) cl.back = s.inlineCode.back;
    text(v, cl);
  };
  const walk = (ns: Inline[], l: Look) => {
    for (const n of ns) {
      switch (n.t) {
        case "text": text(n.v, l); break;
        case "soft": text(" ", l); break;
        case "br": text("\n", l); break;
        case "html": {
          // Raw HTML: its `<br>`s and images, and its text without the tags.
          for (const p of htmlContent(n.v)) {
            if (p.t === "image") walk([{ t: "img", ...p.image }], l);
            else if (p.t === "text") text(decodeEntities(p.v), l);
            else if (/^<br/i.test(n.v)) text("\n", l);
          }
          break;
        }
        case "code": code(n.v, l); break;
        case "em": walk(n.c, { ...l, italic: !l.italic }); break;
        case "strong": walk(n.c, { ...l, weight: Math.max(700, (l.weight ?? 400) + 300) }); break;
        case "del": walk(n.c, { ...l, strike: true }); break;
        case "sup": case "sub": walk(n.c, scriptLook(l, n.t === "sup")); break;
        // A footnote's number, raised (the note itself is after the text).
        case "note": text(String(n.n), scriptLook(l, true)); break;
        case "link": {
          const href = linkTarget(n.href);
          walk(n.c, href ? { ...l, href, color: s.link.color, underline: s.link.underline ?? undefined } : l);
          break;
        }
        case "img": {
          const src = ctx.images.get(n.src);
          if (src) {
            out.push({ text: OBJECT, attrs: { ...l, object: { image: ctx.c.image(src), ...askedSize(n), align: "bottom" } } });
          } else if (n.alt !== "") {
            text(`[${n.alt}]`, { ...l, color: s.ink.muted });
          }
          break;
        }
        case "math": {
          const d = ctx.drawings.get(drawKey("math", n.v, !n.display));
          if (d?.kind === "picture") {
            const k = ctx.drawingScale;
            out.push({ text: OBJECT, attrs: { ...l, object: { image: ctx.c.image(d.src), align: "middle",
              w: d.width > 0 ? d.width * k : undefined, h: d.height > 0 ? d.height * k : undefined } } });
          } else if (d?.kind === "text" && !d.text.includes("\n")) {
            text(d.text, l);
          } else {
            const f = formulaSpans(n.v, l);
            if (f) out.push(...f);
            else code(n.v, l);
          }
          break;
        }
      }
    }
  };
  walk(nodes, look);
  return out;
}

/** A formula no program drew, set as text in `look`: its variables in
 * italic, its scripts smaller, raised and lowered (`math_text.ts`). Null
 * when it isn't read, and it is shown as written. */
export function formulaSpans(formula: string, look: Look): Span[] | null {
  const pieces = formulaPieces(formula);
  if (pieces === null) return null;
  return pieces.map((p) => {
    // Each level raised (or lowered) from the one it is on.
    let l = look;
    for (let j = 0; j < Math.abs(p.script); j++) l = scriptLook(l, p.script > 0);
    return { text: p.text, attrs: { ...l, face: "text", italic: p.italic, rise: l.rise || undefined } };
  });
}

/** The look of a script on text in `look`: smaller, and raised (`up`) or
 * lowered from that text's baseline. */
export function scriptLook(look: Look, up: boolean): Look {
  return { ...look, size: look.size * 0.7, rise: (look.rise ?? 0) + look.size * (up ? 0.36 : -0.18) };
}

/** `nodes` as one plain string (a heading's outline entry). */
export function inlineText(nodes: Inline[]): string {
  return plainText(nodes).replace(/\s+/g, " ").trim();
}
