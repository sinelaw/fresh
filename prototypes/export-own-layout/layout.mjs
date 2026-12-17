// Prototype of the plugin-side half of a self-made export: page layout in
// JavaScript (as the plugin would do in QuickJS), calling a host for text
// measurement and for writing the PDF / preview. Run: node layout.mjs <design>
import { execFileSync } from "node:child_process";
import { writeFileSync } from "node:fs";

const HOST = new URL("./host/target/release/host", import.meta.url).pathname;
const host = (cmd, req) => execFileSync(HOST, [cmd], { input: JSON.stringify(req), maxBuffer: 1 << 28, stdio: ["pipe", "pipe", "inherit"] }).toString();

// ------------------------------------------------------------------ the document
// What the plugin's Markdown reader already produces (blocks of styled spans).
const t = (text, style = "body") => ({ text, style });
const DOC = {
  title: "Exporting without a browser",
  subtitle: "A page laid out by the editor itself",
  blocks: [
    { kind: "h1", spans: [t("Why do it ourselves")] },
    { kind: "p", lead: true, spans: [
      t("Today a PDF needs a browser, WeasyPrint or wkhtmltopdf installed. This page was made with none of them: "),
      t("the plugin", "bold"), t(" decided where every word goes, and the editor only measured text and wrote the result. "),
      t("Nothing here was printed by Chrome.", "italic"),
    ] },
    { kind: "h2", spans: [t("Typesetting")] },
    { kind: "p", spans: [
      t("Paragraphs are broken into lines the way TeX does it, choosing the breaks for the whole paragraph at once, which keeps the spacing even. "),
      t("Long words such as internationalization, responsibilities and incomprehensibility are hyphenated where the patterns allow. Inline "),
      t("code()", "code"), t(" keeps its own face."),
    ] },
    { kind: "li", spans: [t("Fonts are found on the system, with a fallback for every script.")] },
    { kind: "li", spans: [t("Shaping gives kerning, ligatures (office, affluent) and joined scripts.")] },
    { kind: "li", spans: [t("Only the glyphs used are embedded, so the file stays small.")] },
    { kind: "h2", spans: [t("Other scripts")] },
    { kind: "p", lang: "he", spans: [t("עורך הטקסט כותב את הקובץ בעצמו, בלי דפדפן: שלושה שלבים בלבד, ו-PDF אחד בסוף. מילים באנגלית כמו Fresh ומספרים כמו 2026 נשארים בכיוון הנכון.")] },
    { kind: "p", lang: "ja", spans: [t("エディタが自分でページを組みます。行末の句読点や括弧の扱いも、改行の規則に従います。これは日本語の段落の例です。")] },
    { kind: "code", lines: ["let pdf = host.render(pages);", "preview.show(pdf.page(1));"] },
    { kind: "h2", spans: [t("Columns")] },
    { kind: "p", spans: [
      t("In the magazine design the text runs in two columns, and the last page is balanced so both columns end at the same height. "),
      t("A heading is never left alone at the foot of a column, and a paragraph never leaves a single line behind."),
    ] },
    { kind: "quote", spans: [t("The layout is ours, so the rules are ours.", "italic")] },
    { kind: "p", spans: [
      t("What this prototype leaves out: tables, images, footnotes, links, and real math. Each is more of the same work, not a new kind of problem."),
    ] },
  ],
};

// ------------------------------------------------------------------ designs (data, not CSS)
const A4 = { w: 595.28, h: 841.89 };
const DESIGNS = {
  article: {
    margin: { t: 70, r: 78, b: 70, l: 78 }, columns: 1, gap: 0, rule: false,
    ink: [0.1, 0.1, 0.1], accent: [0.13, 0.33, 0.6], muted: [0.45, 0.45, 0.45], shade: [0.95, 0.95, 0.95],
    body: 10.5, leading: 1.5, paraGap: 7, indent: 0,
    title: { size: 25, style: "heading" }, subtitle: { size: 12.5, style: "italic" },
    h1: { size: 15, style: "heading", before: 16, after: 5, upper: false, color: "ink" },
    h2: { size: 12, style: "heading", before: 13, after: 4, upper: false, color: "ink" },
    dropCap: false, folio: "center",
  },
  magazine: {
    margin: { t: 52, r: 46, b: 56, l: 46 }, columns: 2, gap: 20, rule: true,
    ink: [0.1, 0.1, 0.1], accent: [0.78, 0.06, 0.18], muted: [0.45, 0.45, 0.45], shade: [0.94, 0.94, 0.94],
    body: 9.6, leading: 1.42, paraGap: 0, indent: 12,
    title: { size: 34, style: "heavy" }, subtitle: { size: 13, style: "italic" },
    h1: { size: 19, style: "heavy", before: 10, after: 6, upper: false, color: "ink" },
    h2: { size: 9.5, style: "heading", before: 11, after: 3, upper: true, color: "accent" },
    dropCap: true, folio: "right",
  },
};
const STYLES = {
  body: { families: ["Liberation Serif"] },
  bold: { families: ["Liberation Serif"], weight: 700 },
  italic: { families: ["Liberation Serif"], italic: true },
  code: { families: ["JetBrains Mono"] },
  heading: { families: ["Inter"], weight: 700 },
  heavy: { families: ["Inter"], weight: 700 },
};

// ------------------------------------------------------------------ Knuth–Plass
const INF = 1e9;
function breakLines(items, widthOf, tolerance) {
  // prefix sums
  const n = items.length;
  const sw = [0], sy = [0], sz = [0];
  for (const it of items) {
    const g = it.type === "glue";
    const box = it.type === "box";
    sw.push(sw.at(-1) + (box || g ? it.w : 0));
    sy.push(sy.at(-1) + (g ? it.stretch : 0));
    sz.push(sz.at(-1) + (g ? it.shrink : 0));
  }
  let active = [{ pos: -1, line: 0, demerits: 0, prev: null, flagged: false }];
  const legal = (i) => {
    const it = items[i];
    if (it.type === "penalty") return it.p < INF;
    if (it.type === "glue") return i > 0 && items[i - 1].type === "box";
    return false;
  };
  for (let i = 0; i < n; i++) {
    if (!legal(i)) continue;
    const it = items[i];
    const next = [];
    let best = null;
    for (const a of active) {
      // natural width of the line from after a.pos to i, skipping leading glue/penalties
      let s = a.pos + 1;
      while (s < i && items[s].type !== "box") s++;
      const extra = it.type === "penalty" ? it.w : 0;
      const w = sw[i] - sw[s] + extra;
      const y = sy[i] - sy[s], z = sz[i] - sz[s];
      const L = widthOf(a.line);
      let r = w < L ? (y > 0 ? (L - w) / y : INF) : w > L ? (z > 0 ? (L - w) / z : -INF) : 0;
      if (r < -1 || (it.type === "penalty" && it.p === -INF && false)) { continue; }
      const forced = it.type === "penalty" && it.p <= -INF;
      if (r <= tolerance || forced) {
        const rr = Math.min(Math.abs(r), 10);
        let d = Math.pow(1 + 100 * rr * rr * rr, 2);
        if (it.type === "penalty" && it.p >= 0) d += it.p * it.p;
        else if (it.type === "penalty" && it.p > -INF) d -= it.p * it.p;
        const flagged = it.type === "penalty" && it.flagged;
        if (flagged && a.flagged) d += 3000;
        const total = a.demerits + d;
        if (!best || total < best.demerits) best = { pos: i, line: a.line + 1, demerits: total, prev: a, flagged, r };
      }
      if (!(r < -1) && !forced) next.push(a);
      else if (r >= -1 && !forced && false) next.push(a);
    }
    // drop nodes that can no longer reach (overfull) — those were skipped above via `continue`
    active = next.filter((a) => {
      let s = a.pos + 1;
      while (s < i && items[s].type !== "box") s++;
      return sw[i] - sw[s] <= widthOf(a.line) * 1.5;
    });
    if (best) active.push(best);
    if (it.type === "penalty" && it.p <= -INF) active = best ? [best] : active;
    if (active.length === 0) return null;
  }
  const end = active.find((a) => a.pos === n - 1) ?? active.sort((x, y) => x.demerits - y.demerits)[0];
  const breaks = [];
  for (let a = end; a && a.pos >= 0; a = a.prev) breaks.unshift(a.pos);
  return breaks;
}

// ------------------------------------------------------------------ paragraph → lines
const em = (g) => g[1];
function fragmentsOf(seg) {
  // split a segment's runs at its hyphenation points
  const cuts = new Map();
  for (const [ri, off] of seg.hyphens) (cuts.get(ri) ?? cuts.set(ri, []).get(ri)).push(off);
  const frags = [[]];
  seg.runs.forEach((run, ri) => {
    let glyphs = run.glyphs;
    for (const off of cuts.get(ri) ?? []) {
      const head = glyphs.filter((g) => g[4] < off);
      glyphs = glyphs.filter((g) => g[4] >= off);
      frags.at(-1).push({ run, glyphs: head });
      frags.push([]);
    }
    frags.at(-1).push({ run, glyphs });
  });
  return frags;
}

function paraItems(para, size, styleSize = () => size) {
  const items = [];
  para.segments.forEach((seg, si) => {
    const frags = fragmentsOf(seg);
    frags.forEach((pieces, fi) => {
      const w = pieces.reduce((s, p) => s + p.glyphs.reduce((t, g) => t + em(g), 0) * styleSize(p.run.style), 0);
      items.push({ type: "box", w, pieces });
      if (fi < frags.length - 1) {
        const last = pieces.at(-1).run;
        items.push({ type: "penalty", w: last.hyphen[1] * size, p: 50, flagged: true, hyphen: last });
      }
    });
    const last = si === para.segments.length - 1;
    if (seg.hard) items.push({ type: "penalty", w: 0, p: -INF }); // not used in the sample
    else if (seg.space > 0 && !last) items.push({ type: "glue", w: seg.space * size, stretch: seg.space * size * 0.6, shrink: seg.space * size * 0.28, level: seg.space_level });
    else if (!last) items.push({ type: "glue", w: 0, stretch: size * 0.06, shrink: 0, level: para.rtl ? 1 : 0 });
  });
  items.push({ type: "glue", w: 0, stretch: INF / 1e3, shrink: 0, level: para.rtl ? 1 : 0, fill: true });
  items.push({ type: "penalty", w: 0, p: -INF });
  return items;
}

/** Lines of a paragraph: each a list of positioned glyph runs (x relative to the line start). */
function setParagraph(para, { size, width, widthOf = () => width, offsetOf = () => 0, color, justify = true, styleSize }) {
  const items = paraItems(para, size, styleSize);
  let breaks = breakLines(items, widthOf, 2.5) ?? breakLines(items, widthOf, 12);
  if (!breaks) throw new Error("no breaks");
  const lines = [];
  let start = 0;
  breaks.forEach((b, li) => {
    let s = start;
    while (s < b && items[s].type !== "box") s++;
    const slice = items.slice(s, b + (items[b].type === "glue" ? 0 : 1)).filter((it) => it.type !== "penalty" || it.hyphen);
    const lastLine = li === breaks.length - 1;
    const hy = items[b].type === "penalty" && items[b].hyphen ? items[b] : null;
    const atoms = [];
    for (const it of slice) {
      if (it.type === "box") for (const p of it.pieces) atoms.push({ kind: "run", run: p.run, glyphs: p.glyphs, level: p.run.level });
      else if (it.type === "glue" && !it.fill) atoms.push({ kind: "glue", it, level: it.level });
      else if (it === hy) atoms.push({ kind: "run", run: hy.hyphen, glyphs: [[hy.hyphen.hyphen[0], hy.hyphen.hyphen[1], 0, 0, 0]], level: hy.hyphen.level });
    }
    // justification ratio
    const L = widthOf(li);
    const nat = atoms.reduce((s, a) => s + (a.kind === "run" ? a.glyphs.reduce((t, g) => t + em(g), 0) * (styleSize ? styleSize(a.run.style) : size) : a.it.w), 0);
    const st = atoms.reduce((s, a) => s + (a.kind === "glue" ? a.it.stretch : 0), 0);
    const sh = atoms.reduce((s, a) => s + (a.kind === "glue" ? a.it.shrink : 0), 0);
    let r = nat < L ? (st > 0 ? (L - nat) / st : 0) : sh > 0 ? (L - nat) / sh : 0;
    if (!justify || (lastLine && r > 0)) r = 0;
    // bidi: rule L1 (trailing white space to the paragraph level), then L2
    const base = para.rtl ? 1 : 0;
    while (atoms.length && atoms.at(-1).kind === "glue") atoms.pop();
    for (const a of atoms) if (a.level < base) a.level = base;
    const maxL = Math.max(base, ...atoms.map((a) => a.level));
    const minOdd = Math.max(1, Math.min(...atoms.map((a) => a.level).filter((l) => l % 2 === 1), maxL + 1) );
    for (let k = maxL; k >= Math.min(minOdd, maxL) && k >= 1; k--) {
      for (let i = 0; i < atoms.length; ) {
        if (atoms[i].level >= k) {
          let j = i;
          while (j < atoms.length && atoms[j].level >= k) j++;
          atoms.splice(i, j - i, ...atoms.slice(i, j).reverse());
          i = j;
        } else i++;
      }
    }
    let x = 0;
    const runs = [];
    for (const a of atoms) {
      if (a.kind === "glue") { x += a.it.w + (r > 0 ? r * a.it.stretch : r * a.it.shrink); continue; }
      const sz = styleSize ? styleSize(a.run.style) : size;
      runs.push({ font: a.run.font, size: sz, x, text: a.run.text, style: a.run.style, glyphs: a.glyphs.map((g) => [g[0], g[1], g[2], g[3]]) });
      x += a.glyphs.reduce((t, g) => t + em(g), 0) * sz;
    }
    const shift = para.rtl && r === 0 ? L - x : 0; // RTL: a short line sits at the right
    lines.push({ runs: runs.map((q) => ({ ...q, x: q.x + shift + offsetOf(li) })), color });
    start = b + 1;
  });
  return lines;
}

// ------------------------------------------------------------------ the page
function layout(designName) {
  const D = DESIGNS[designName];
  const color = (c) => D[c] ?? D.ink;
  const upper = (spans, on) => (on ? spans.map((s) => ({ ...s, text: s.text.toUpperCase() })) : spans);

  // 1. one batched host call measures every paragraph of the document
  const paras = [];
  const want = (spans, lang = "en") => (paras.push({ spans, lang }), paras.length - 1);
  const titleId = want([t(DOC.title, D.title.style)]);
  const subId = want([t(DOC.subtitle, D.subtitle.style)]);
  const bulletId = want([t("•", "body")]);
  const ids = DOC.blocks.map((b, bi) => {
    if (b.kind === "code") return b.lines.map((l) => want([t(l, "code")]));
    const h = D[b.kind];
    let spans = h ? upper(b.spans.map((s) => ({ ...s, style: h.style })), h.upper) : b.spans;
    if (b.lead && D.dropCap) {
      const first = spans[0].text;
      spans = [{ ...spans[0], text: first.slice(1) }, ...spans.slice(1)];
      return { cap: want([t(first[0], "heavy")]), rest: want(spans, b.lang) };
    }
    return want(spans, b.lang ?? "en");
  });
  const t0 = performance.now();
  const measured = JSON.parse(host("measure", { styles: STYLES, paras }));
  const tMeasure = performance.now() - t0;
  const P = measured.paras;

  const page = { w: A4.w, h: A4.h };
  const contentW = page.w - D.margin.l - D.margin.r;
  const colW = (contentW - D.gap * (D.columns - 1)) / D.columns;
  const lineH = D.body * D.leading;

  // 2. the title block spans the page
  const top = [];
  let y = D.margin.t;
  const head = (para, size, c) => setParagraph(para, { size, width: contentW, justify: false, color: c });
  for (const [id, spec, c] of [[titleId, D.title, "ink"], [subId, D.subtitle, "muted"]]) {
    for (const ln of head(P[id], spec.size, color(c))) {
      y += spec.size * 1.15;
      top.push({ ...ln, x: D.margin.l, y });
    }
    y += spec === D.title ? 6 : 0;
  }
  y += 10;
  top.push({ rect: { x: D.margin.l, y, w: contentW, h: D.rule ? 1.2 : 0.6, color: color(D.rule ? "ink" : "muted") } });
  y += 18;
  const bodyTop = y;

  // 3. blocks → a flat list of lines that know where they may break
  const flat = [];
  DOC.blocks.forEach((b, bi) => {
    const id = ids[bi];
    const afterHeading = bi > 0 && ["h1", "h2"].includes(DOC.blocks[bi - 1].kind);
    const add = (lines, { before = 0, h = lineH, breakable = true, kind = b.kind }) => {
      lines.forEach((ln, i) => {
        const n = lines.length;
        const canBreak = i === 0 ? !afterHeading : breakable && i >= 2 && n - i >= 2;
        flat.push({ ...ln, h: ln.h ?? h, before: i === 0 ? before : 0, canBreak, kind });
      });
    };
    if (b.kind === "h1" || b.kind === "h2") {
      const h = D[b.kind];
      add(setParagraph(P[id], { size: h.size, width: colW, justify: false, color: color(h.color) }), { before: h.before, h: h.size * 1.25 + h.after, breakable: false });
    } else if (b.kind === "code") {
      const size = D.body * 0.84;
      const lines = id.map((pid) => setParagraph(P[pid], { size, width: 1e4, justify: false, color: [0.15, 0.2, 0.3] })[0]);
      lines.forEach((ln) => (ln.indent = 8));
      lines[0].shadeStart = lines.length;
      add(lines, { before: 8, h: size * 1.5, breakable: false });
      flat.at(-1).after = 8;
    } else if (b.kind === "li") {
      const ind = 14;
      const lines = setParagraph(P[id], { size: D.body, width: colW - ind, color: D.ink });
      lines.forEach((ln) => (ln.indent = ind));
      const bullet = setParagraph(P[bulletId], { size: D.body, width: 20, justify: false, color: color("accent") })[0];
      lines[0].bullet = bullet;
      add(lines, { before: 2 });
    } else if (b.kind === "quote") {
      const lines = setParagraph(P[id], { size: D.body * 1.15, width: colW - 14, color: color("accent"), justify: false });
      lines.forEach((ln) => (ln.indent = 14, ln.bar = true));
      add(lines, { before: 8, h: D.body * 1.15 * 1.4, breakable: false });
      flat.at(-1).after = 6;
    } else if (id.cap !== undefined) {
      // a drop capital three lines tall, the first lines set beside it
      const capSize = (lineH * 2 + D.body * 0.66) / 0.727; // Inter's capitals are 0.727 em
      const cap = setParagraph(P[id.cap], { size: capSize, width: 100, justify: false, color: color("accent") })[0];
      const capW = cap.runs.reduce((s, r) => s + r.glyphs.reduce((t, g) => t + g[1], 0) * r.size, 0) + 4;
      const lines = setParagraph(P[id.rest], { size: D.body, width: colW, widthOf: (l) => (l < 3 ? colW - capW : colW), offsetOf: (l) => (l < 3 ? capW : 0), color: D.ink });
      lines[0].cap = cap;
      add(lines, { before: 0 });
    } else {
      const prevP = bi > 0 && DOC.blocks[bi - 1].kind === "p";
      const ind = D.indent && prevP ? D.indent : 0;
      const lines = setParagraph(P[id], { size: D.body, width: colW, widthOf: (l) => (l === 0 ? colW - ind : colW), offsetOf: (l) => (l === 0 && !P[id].rtl ? ind : 0), color: D.ink });
      add(lines, { before: D.paraGap || 0 });
    }
  });

  // 4. flow into columns; the last page's columns balanced
  const flow = (H, from = 0) => {
    const cols = [[]];
    let cy = 0;
    for (let i = from; i < flat.length; i++) {
      const ln = flat[i];
      const need = (cols.at(-1).length ? ln.before : 0) + ln.h;
      if (cy + need > H + 0.01 && cols.at(-1).length) {
        // move back to the nearest line we may break before
        let j = i;
        const col = cols.at(-1);
        while (j > i - col.length + 1 && !flat[j].canBreak) j--;
        const moved = j > i - col.length ? col.splice(col.length - (i - j)) : [];
        cols.push(moved);
        cy = moved.reduce((s, m, k) => s + (k ? flat[m].before : 0) + flat[m].h, 0);
        i = i; // fall through: place line i in the new column
      }
      cols.at(-1).push(i);
      cy += (cols.at(-1).length > 1 ? ln.before : 0) + ln.h + (ln.after ?? 0);
    }
    return cols;
  };
  const avail = page.h - D.margin.b - bodyTop;
  let cols = flow(avail);
  let H = avail;
  if (D.columns > 1 && cols.length <= D.columns) {
    let lo = flat.reduce((s, l) => s + l.h, 0) / D.columns, hi = avail;
    while (hi - lo > 0.5) { const mid = (lo + hi) / 2; if (flow(mid).length <= D.columns) hi = mid; else lo = mid; }
    H = hi;
    cols = flow(H);
  }
  if (cols.length > D.columns) throw new Error(`${designName}: content needs ${cols.length} columns; the prototype makes one page`);

  // 5. the display list
  const items = [];
  const glyphs = (run, x, y, c) => items.push({ t: "glyphs", font: run.font, size: run.size, x, y, color: c, text: run.text, glyphs: run.glyphs });
  for (const it of top) {
    if (it.rect) items.push({ t: "rect", ...it.rect });
    else for (const r of it.runs) glyphs(r, it.x + r.x, it.y, it.color);
  }
  cols.forEach((col, ci) => {
    const x0 = D.margin.l + ci * (colW + D.gap);
    let cy = bodyTop;
    col.forEach((i, k) => {
      const ln = flat[i];
      if (k) cy += ln.before;
      const base = cy + ln.h * 0.72 - (ln.kind === "h1" || ln.kind === "h2" ? 0 : 0);
      if (ln.shadeStart) items.push({ t: "rect", x: x0, y: cy - 4, w: colW, h: ln.h * ln.shadeStart + 8, color: D.shade });
      if (ln.bar) items.push({ t: "rect", x: x0, y: cy, w: 2.2, h: ln.h, color: DESIGNS[designName].accent });
      if (ln.bullet) for (const r of ln.bullet.runs) glyphs(r, x0 + 3, base, ln.bullet.color);
      if (ln.cap) for (const r of ln.cap.runs) glyphs(r, x0 - 1, base + lineH * 2, ln.cap.color); // its baseline on the third line's
      for (const r of ln.runs) glyphs(r, x0 + (ln.indent ?? 0) + r.x, base, ln.color);
      cy += ln.h + (ln.after ?? 0);
    });
  });
  if (D.rule && cols.length > 1) items.push({ t: "rect", x: D.margin.l + colW + D.gap / 2 - 0.3, y: bodyTop, w: 0.6, h: H, color: [0.75, 0.75, 0.75] });
  // the folio
  const folioPara = JSON.parse(host("measure", { styles: STYLES, paras: [{ spans: [t("1", designName === "magazine" ? "heading" : "body")], lang: "en" }] }));
  const fr = setParagraph(folioPara.paras[0], { size: 9, width: 50, justify: false, color: D.muted })[0].runs[0];
  // fonts of the folio's own measurement: map to the main font table by path
  const fpath = folioPara.fonts[fr.font].path;
  let fidx = measured.fonts.findIndex((f) => f.path === fpath);
  if (fidx < 0) { measured.fonts.push(folioPara.fonts[fr.font]); fidx = measured.fonts.length - 1; }
  const fw = fr.glyphs.reduce((s, g) => s + g[1], 0) * 9;
  const fx = D.folio === "center" ? page.w / 2 - fw / 2 : page.w - D.margin.r - fw;
  glyphs({ ...fr, font: fidx }, fx, page.h - D.margin.b / 2, D.muted);

  const t1 = performance.now();
  const out = `${designName}`;
  host("render", { fonts: measured.fonts.map((f) => f.path), pages: [{ w: page.w, h: page.h, items }], pdf: `${out}.pdf`, png: `${out}.png`, px_per_pt: 1.6 });
  const tRender = performance.now() - t1;
  console.error(`${designName}: measure ${tMeasure.toFixed(0)} ms (incl. process start), layout+render ${tRender.toFixed(0)} ms, ${flat.length} lines, ${cols.length} column(s), column height ${H.toFixed(0)} pt`);
}

layout(process.argv[2] ?? "article");
