/**
 * Lines poured into columns and pages: a column ends where a line would
 * pass its foot, moved back to the last place one may (not between a
 * heading and what it heads, nor leaving a paragraph's single line
 * behind); a run of columns that ends on a page is balanced, its columns
 * as tall as each other; a line across the page (a magazine's headline)
 * ends the columns above it.
 */

import { moved, type FlowLine } from "./draw.ts";

/** Where the text goes on a page: its left and width, its top and foot,
 * its columns and the gap and rule between them, and which way they run. */
export type Frame = {
  x: number;
  width: number;
  top: number;
  bottom: number;
  columns: number;
  gap: number;
  rule: string | null;
  dir: "ltr" | "rtl";
};

export type Flowed = { pages: TypesetItem[][]; outline: TypesetOutlineEntry[] };

type Filled = { cols: number[][]; next: number; heights: number[] };

/** Lines `from..to` in `ncols` columns `H` tall: which go in each, and the
 * first left over. A column takes at least one line, unless it is the
 * first and `room` is false (the page has other things on it: the line
 * goes to the next page instead). */
export function fill(lines: FlowLine[], from: number, to: number, H: number, ncols: number, room: boolean): Filled {
  const cols: number[][] = [[]];
  const heights = [0];
  let i = from;
  while (i < to) {
    const c = cols.length - 1;
    const col = cols[c];
    const ln = lines[i];
    const before = col.length > 0 ? ln.before : 0;
    if (c === 0 && col.length === 0 && !room && ln.h > H + 0.01) return { cols, next: from, heights };
    if (heights[c] + before + ln.h <= H + 0.01 || (col.length === 0 && (c > 0 || room))) {
      col.push(i);
      heights[c] += before + ln.h;
      i++;
      continue;
    }
    // The column is full: end it before the last line a column may begin
    // with, but keep at least its first line in it.
    let j = i;
    while (col.length > 0 && j > col[0] && !lines[j].canBreak) j--;
    if (col.length === 0 || j === col[0]) j = i;
    while (col.length > 0 && col[col.length - 1] >= j) {
      const k = col.pop()!;
      heights[c] -= lines[k].h + (col.length > 0 ? lines[k].before : 0);
    }
    if (cols.length === ncols) return { cols, next: j, heights };
    cols.push([]);
    heights.push(0);
    i = j;
  }
  return { cols, next: to, heights };
}

/** The pages `lines` make in `f`. */
export function flow(lines: FlowLine[], f: Frame): Flowed {
  // A line that keeps with the next: the next may not begin a column.
  for (let k = 1; k < lines.length; k++) if (lines[k - 1].keep && !lines[k - 1].span) lines[k].canBreak = false;
  const pages: TypesetItem[][] = [];
  const outline: TypesetOutlineEntry[] = [];
  let items: TypesetItem[] = [];
  let y = f.top;
  const newPage = () => {
    items = [];
    pages.push(items);
    y = f.top;
  };
  newPage();
  const colW = (f.width - f.gap * (f.columns - 1)) / f.columns;
  const colX = (c: number) => (f.dir === "rtl" ? f.x + f.width - (c + 1) * colW - c * f.gap : f.x + c * (colW + f.gap));
  const place = (ln: FlowLine, x: number, top: number, before: number) => {
    for (const b of ln.bars ?? []) {
      const extra = b.before ? before : 0;
      items.push({ t: "rect", x: x + b.x, y: top - extra, w: b.w, h: ln.h + extra, color: b.color });
    }
    for (const one of moved(ln.items, x, top)) items.push(one);
    if (ln.outline) outline.push({ title: ln.outline.title, level: ln.outline.level, page: pages.length - 1, y: top });
  };
  const spans = f.columns > 1;
  const n = lines.length;
  let i = 0;
  while (i < n) {
    if (spans && lines[i].span) {
      // Lines across the page, kept with two lines of what follows them.
      let j = i;
      while (j < n && lines[j].span) j++;
      let need = 0;
      for (let k = i; k < j; k++) need += (k > i || y > f.top ? lines[k].before : 0) + lines[k].h;
      for (let k = j; k < Math.min(n, j + 2); k++) need += lines[k].h;
      if (y > f.top && y + need > f.bottom) newPage();
      for (let k = i; k < j; k++) {
        if (y > f.top && y + lines[k].before + lines[k].h > f.bottom) newPage();
        const before = y > f.top ? lines[k].before : 0;
        y += before;
        place(lines[k], f.x, y, before);
        y += lines[k].h;
      }
      i = j;
      continue;
    }
    let j = i;
    while (j < n && !(spans && lines[j].span)) j++;
    const before = y > f.top ? lines[i].before : 0;
    const top = y + before;
    const H = f.bottom - top;
    let res = fill(lines, i, j, H, f.columns, y === f.top);
    if (res.next === i) {
      newPage();
      continue;
    }
    if (res.next === j && f.columns > 1) {
      // The run ends here: its columns balanced, the shortest height that
      // still holds it.
      let lo = 0;
      let hi = H;
      for (let step = 0; step < 24 && hi - lo > 0.5; step++) {
        const mid = (lo + hi) / 2;
        if (fill(lines, i, j, mid, f.columns, true).next === j) hi = mid;
        else lo = mid;
      }
      res = fill(lines, i, j, hi, f.columns, true);
    }
    res.cols.forEach((col, c) => {
      let cy = top;
      col.forEach((idx, k) => {
        const b = k > 0 ? lines[idx].before : 0;
        cy += b;
        place(lines[idx], colX(c), cy, b);
        cy += lines[idx].h;
      });
    });
    const tallest = res.heights.reduce((a, b) => Math.max(a, b), 0);
    if (f.rule && res.cols.filter((c) => c.length > 0).length > 1) {
      for (let c = 1; c < res.cols.length; c++) {
        if (res.cols[c].length === 0) continue;
        const x = f.dir === "rtl" ? colX(c) + colW + f.gap / 2 : colX(c) - f.gap / 2;
        items.push({ t: "rect", x: x - 0.25, y: top, w: 0.5, h: tallest, color: f.rule });
      }
    }
    y = top + tallest;
    i = res.next;
    if (i < j) newPage();
  }
  // A last page left empty by a break at its end.
  if (pages.length > 1 && pages[pages.length - 1].length === 0) pages.pop();
  return { pages, outline };
}
