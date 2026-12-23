/**
 * The `<img>`s of a document's raw HTML, for the compose view and the
 * export: read from the HTML's tags, never by a pattern over its text, so a
 * `>` in an `alt` or a `src` in a comment is not taken for markup.
 */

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

/** `html` as its tags and what is between them, in order. */
function pieces(html: string): Piece[] {
  const out: Piece[] = [];
  let i = 0;
  let text = 0;
  const flush = () => { if (i > text) out.push({ t: "text", start: text, end: i }); };
  while (i < html.length) {
    if (html[i] !== "<") { i++; continue; }
    let piece: Piece | null = null;
    if (html.startsWith("<!--", i)) {
      const close = html.indexOf("-->", i + 4);
      piece = { t: "comment", start: i, end: close < 0 ? html.length : close + 3 };
    } else piece = tagAt(html, i);
    if (piece === null) { i++; continue; }
    flush();
    out.push(piece);
    i = text = piece.end;
    // What a script or a style sheet holds is not markup.
    if (piece.t === "tag" && !piece.closing && (piece.name === "script" || piece.name === "style")) {
      const close = html.toLowerCase().indexOf(`</${piece.name}`, i);
      i = close < 0 ? html.length : close;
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

/** The image that is all `html` shows, bare or in simple wrappers each
 * closed, and where its tag starts; null for any other HTML. */
export function loneImage(html: string): { image: HtmlImage; at: number } | null {
  if (!/<img/i.test(html)) return null;
  const open: string[] = [];
  let found: { image: HtmlImage; at: number } | null = null;
  for (const p of pieces(html)) {
    if (p.t === "text" && html.slice(p.start, p.end).trim() === "") continue;
    if (p.t !== "tag") return null;
    const image = imageOf(p);
    if (image) {
      if (found) return null;
      found = { image, at: p.start };
    } else if (p.name === "source" && !p.closing && open.includes("picture")) {
      continue;
    } else if (!WRAPPERS.has(p.name)) {
      return null;
    } else if (!p.closing) {
      open.push(p.name);
    } else if (open.pop() !== p.name) {
      return null;
    }
  }
  return open.length === 0 ? found : null;
}

/** What raw HTML shows as text and images: a run of text, an image, or a
 * line's end (a `<br>`, a closed paragraph or cell). */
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
    else if (p.name === "br" || (p.closing && /^(?:p|div|li|h\d|figure|figcaption|center|tr)$/.test(p.name))) out.push({ t: "break" });
    if (p.name === "script" || p.name === "style") hidden = !p.closing;
  }
  return out;
}

/** A `srcset`'s candidates: each URL, and its size as written after it. */
function candidates(srcset: string): Array<{ url: string; size: string }> {
  return srcset.split(/,\s+|,$/).map((c) => c.trim()).filter((c) => c !== "").map((c) => {
    const m = /^(\S+)([\s\S]*)$/.exec(c)!;
    return { url: m[1], size: m[2] };
  });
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
