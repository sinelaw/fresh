/** The `<img>`s of a document's raw HTML, for the compose view and the export,
 * read tag by tag: a `>` in an `alt` ends nothing, and a comment holds none. */

/** A `width` or `height` attribute: CSS pixels, or a percentage. */
export type HtmlLength = { n: number; unit: "px" | "%" };

/** An `<img>`: its attributes, decoded. */
export type HtmlImage = { src: string; alt: string; title: string; width?: HtmlLength; height?: HtmlLength };

/** An attribute: its decoded value, and where the value is written in the
 * HTML, its quotes included. */
type Attr = { name: string; value: string; start: number; end: number };

/** A tag, or the text or a comment between two, at `[start, end)`. */
type Piece =
  | { t: "tag"; name: string; closing: boolean; attrs: Attr[]; start: number; end: number }
  | { t: "text" | "comment"; start: number; end: number };

const NAMED: Record<string, string> = {
  amp: "&", lt: "<", gt: ">", quot: "\"", apos: "'", nbsp: "\u00A0", mdash: "—", ndash: "–", hellip: "…",
};

/** `s` with its character references as the characters they name. */
export function decodeEntities(s: string): string {
  return s.replace(/&(#x[0-9a-f]+|#[0-9]+|[a-z]+);/gi, (m, e: string) => {
    if (e[0] === "#") {
      const n = e[1] === "x" || e[1] === "X" ? parseInt(e.slice(2), 16) : parseInt(e.slice(1), 10);
      return Number.isFinite(n) && n > 0 && n < 0x110000 ? String.fromCodePoint(n) : m;
    }
    return NAMED[e.toLowerCase()] ?? m;
  });
}

const isSpace = (ch: string) => ch === " " || ch === "\n" || ch === "\t" || ch === "\r" || ch === "\f";

/** The tag that opens at `at`, or null when none does or it is never closed. */
function tagAt(html: string, at: number): Extract<Piece, { t: "tag" }> | null {
  const closing = html[at + 1] === "/";
  let i = at + (closing ? 2 : 1);
  if (!/[A-Za-z]/.test(html[i] ?? "")) return null;
  const until = (stop: string): string => {
    const from = i;
    while (i < html.length && !isSpace(html[i]) && !stop.includes(html[i])) i++;
    return html.slice(from, i);
  };
  const blanks = () => { while (i < html.length && isSpace(html[i])) i++; };
  const name = until("/>").toLowerCase();
  const attrs: Attr[] = [];
  while (i < html.length) {
    if (isSpace(html[i]) || html[i] === "/") { i++; continue; }
    if (html[i] === ">") return { t: "tag", name, closing, attrs, start: at, end: i + 1 };
    const from = i++;
    until("/>=");
    const attr = html.slice(from, i).toLowerCase();
    blanks();
    if (html[i] !== "=") { attrs.push({ name: attr, value: "", start: i, end: i }); continue; }
    i++;
    blanks();
    const start = i;
    const quote = html[i];
    let raw: string;
    if (quote === "\"" || quote === "'") {
      const close = html.indexOf(quote, i + 1);
      if (close < 0) return null;
      raw = html.slice(i + 1, close);
      i = close + 1;
    } else raw = until(">");
    attrs.push({ name: attr, value: decodeEntities(raw), start, end: i });
  }
  return null;
}

/** What is no tag and shows nothing: how it opens, and closes. */
const COMMENTS: Array<[RegExp, string]> = [
  [/^<!--/, "-->"], [/^<!\[CDATA\[/, "]]>"], [/^<\?/, "?>"], [/^<![A-Za-z]/, ">"],
];

/** The end of the comment or declaration that opens at `at`, or -1. */
function commentEnd(html: string, at: number): number {
  const head = html.slice(at, at + 9);
  const kind = COMMENTS.find(([open]) => open.test(head));
  if (!kind) return -1;
  const close = html.indexOf(kind[1], at + (head.startsWith("<!--") ? 4 : 2));
  if (close >= 0) return close + kind[1].length;
  return head.startsWith("<!--") ? html.length : -1;
}

/** `html` as its tags and what is between them, in order. */
function pieces(html: string): Piece[] {
  const out: Piece[] = [];
  // No tag opens past the last `>`: one there is never closed.
  const lastClose = html.lastIndexOf(">");
  let i = 0;
  let text = 0;
  const flush = () => { if (i > text) out.push({ t: "text", start: text, end: i }); };
  while (i < html.length) {
    if (html[i] !== "<") { i++; continue; }
    const comment = commentEnd(html, i);
    const piece: Piece | null = comment >= 0 ? { t: "comment", start: i, end: comment } : i < lastClose ? tagAt(html, i) : null;
    if (piece === null) { i++; continue; }
    flush();
    out.push(piece);
    i = text = piece.end;
    // What a script or a style sheet holds is not markup.
    if (piece.t === "tag" && !piece.closing && (piece.name === "script" || piece.name === "style")) {
      const close = piece.name === "script" ? /<\/script/gi : /<\/style/gi;
      close.lastIndex = i;
      i = close.exec(html)?.index ?? html.length;
    }
  }
  flush();
  return out;
}

function attrOf(tag: Extract<Piece, { t: "tag" }>, name: string): Attr | undefined {
  return tag.attrs.find((a) => a.name === name);
}

function lengthOf(attr: Attr | undefined): HtmlLength | undefined {
  const m = /^\s*(\d+(?:\.\d+)?)\s*(px|%)?\s*$/i.exec(attr?.value ?? "");
  return m && Number(m[1]) > 0 ? { n: Number(m[1]), unit: m[2] === "%" ? "%" : "px" } : undefined;
}

/** The image `piece` shows: an `<img>` with a source. */
function imageOf(piece: Piece): HtmlImage | null {
  if (piece.t !== "tag" || piece.closing || piece.name !== "img") return null;
  const src = (attrOf(piece, "src")?.value ?? "").trim();
  if (src === "") return null;
  const image: HtmlImage = { src, alt: attrOf(piece, "alt")?.value ?? "", title: attrOf(piece, "title")?.value ?? "" };
  const width = lengthOf(attrOf(piece, "width"));
  const height = lengthOf(attrOf(piece, "height"));
  if (width) image.width = width;
  if (height) image.height = height;
  return image;
}

/** What an image may be wrapped in and still stand alone. */
const WRAPPERS = new Set(["div", "p", "a", "picture", "figure", "center"]);

/** An image and its wrappers, at `[start, end)`; its own tag is at `at`. */
export type LoneImage = { image: HtmlImage; start: number; at: number; end: number };

/** The images that are all `html` shows, each starting a line and bare or in
 * simple wrappers each closed; none for any other HTML. */
export function loneImages(html: string): LoneImage[] {
  const out: LoneImage[] = [];
  const open: string[] = [];
  let start = -1;
  let found: { image: HtmlImage; at: number } | null = null;
  let i = 0;
  // Read only as far as the first thing that rules images out.
  while (true) {
    const from = i;
    while (i < html.length && isSpace(html[i])) i++;
    if (i === html.length) return start < 0 ? out : [];
    if (start < 0) {
      if (out.length > 0 && !html.slice(from, i).includes("\n")) return [];
      start = i;
    }
    const tag = html[i] === "<" ? tagAt(html, i) : null;
    if (tag === null) return [];
    i = tag.end;
    const image = imageOf(tag);
    if (image) {
      if (found) return [];
      found = { image, at: tag.start };
    } else if (tag.name === "source" && !tag.closing && open.includes("picture")) {
      continue;
    } else if (!WRAPPERS.has(tag.name)) {
      return [];
    } else if (!tag.closing) {
      open.push(tag.name);
    } else if (open.pop() !== tag.name) {
      return [];
    }
    if (open.length === 0 && found) {
      out.push({ ...found, start, end: i });
      start = -1;
      found = null;
    }
  }
}

/** What ends the raw HTML `line` opens when a blank line does not: a comment,
 * `<pre>`, a script or a style sheet; null for other HTML, or one closed on
 * the line. */
export function rawHtmlEnd(line: string): RegExp | null {
  const t = line.trimStart();
  const end = t.startsWith("<!--") ? /-->/ : /^<(?:pre|script|style)(?:[\s>]|$)/i.test(t) ? /<\/(?:pre|script|style)>/i : null;
  return end === null || end.test(t) ? null : end;
}

/** What raw HTML shows as text and images: a run of text, an image, or a
 * line's end (a `<br>`, the edge of a block). */
export type HtmlContent = { t: "text"; v: string } | { t: "image"; image: HtmlImage } | { t: "break" };

export function htmlContent(html: string): HtmlContent[] {
  const out: HtmlContent[] = [];
  let hidden = false;
  for (const p of pieces(html)) {
    if (p.t === "text") {
      if (!hidden) out.push({ t: "text", v: html.slice(p.start, p.end) });
      continue;
    }
    if (p.t !== "tag") continue;
    const image = imageOf(p);
    if (image) out.push({ t: "image", image });
    else if (/^(?:br|p|div|li|h\d|figure|figcaption|center|tr)$/.test(p.name)) out.push({ t: "break" });
    if (p.name === "script" || p.name === "style") hidden = !p.closing;
  }
  return out;
}

/** A `srcset`'s candidates: each URL, and its size as written after it. */
function candidates(srcset: string): Array<{ url: string; size: string }> {
  const out: Array<{ url: string; size: string }> = [];
  // A URL runs to a space (it may hold commas), its size to a comma.
  const next = /[\s,]*(\S+)/g;
  for (let m = next.exec(srcset); m; m = next.exec(srcset)) {
    const url = m[1].replace(/,+$/, "");
    const size = url === m[1] ? /^[^,]*/.exec(srcset.slice(next.lastIndex))![0] : "";
    next.lastIndex += size.length;
    out.push({ url, size: size.trimEnd() });
  }
  return out;
}

/** The files `html`'s images name: every `src`, and with `sets` the
 * `srcset`s a browser may choose instead. */
export function htmlImageSources(html: string, sets: boolean): string[] {
  const out: string[] = [];
  for (const p of pieces(html)) {
    const image = imageOf(p);
    if (image) out.push(image.src);
    if (!sets || p.t !== "tag" || p.closing || (p.name !== "img" && p.name !== "source")) continue;
    for (const c of candidates(attrOf(p, "srcset")?.value ?? "")) out.push(c.url);
  }
  return out;
}

/** `html` with its images' files as the URLs `urls` has for them, and the
 * rest as written. */
export function withImageUrls(html: string, urls: Map<string, string>): string {
  if (urls.size === 0 || !/<(?:img|source)/i.test(html)) return html;
  let out = "";
  let at = 0;
  const put = (attr: Attr, value: string) => {
    out += `${html.slice(at, attr.start)}"${value.replace(/&/g, "&amp;").replace(/"/g, "&quot;")}"`;
    at = attr.end;
  };
  for (const p of pieces(html)) {
    if (p.t !== "tag" || p.closing || (p.name !== "img" && p.name !== "source")) continue;
    for (const attr of p.attrs) {
      if (attr.name === "src" && p.name === "img") {
        const url = urls.get(attr.value.trim());
        if (url !== undefined) put(attr, url);
      } else if (attr.name === "srcset") {
        const set = candidates(attr.value);
        if (set.some((c) => urls.has(c.url))) put(attr, set.map((c) => (urls.get(c.url) ?? c.url) + c.size).join(", "));
      }
    }
  }
  return out + html.slice(at);
}
