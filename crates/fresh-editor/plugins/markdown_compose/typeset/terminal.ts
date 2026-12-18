/**
 * The terminal style's frames and tables as rows of text, as the compose
 * view draws them in box-drawing characters; each row is set in the one
 * monospace face, so the lines meet.
 */

import { displayWidth, plainText, type Align, type Inline } from "../export.ts";

/** A row: pieces of text, the frame's (`rail`) and the content's, which
 * may be bold (a table's head). */
export type Row = { text: string; rail?: boolean; bold?: boolean }[];

const pad = (s: string, width: number) => s + " ".repeat(Math.max(0, width - displayWidth(s)));

/** `line` cut into pieces at most `width` columns wide. */
export function cutToWidth(line: string, width: number): string[] {
  if (displayWidth(line) <= width) return [line];
  const out: string[] = [];
  let cur = "";
  let w = 0;
  for (const ch of line) {
    const cw = displayWidth(ch);
    if (w + cw > width && cur !== "") {
      out.push(cur);
      cur = "";
      w = 0;
    }
    cur += ch;
    w += cw;
  }
  out.push(cur);
  return out;
}

/** `rows` in a frame `width` columns wide, `label` in its top line when it
 * fits: a code block as the compose view frames one. */
export function framedRows(rows: string[], width: number, label = ""): Row[] {
  const w = Math.max(6, width);
  const inner = w - 4;
  const lbl = label ? ` ${label} ` : "";
  const top = lbl && w - 2 >= displayWidth(lbl) + 3
    ? "┌──" + lbl + "─".repeat(w - 4 - displayWidth(lbl)) + "┐"
    : "┌" + "─".repeat(w - 2) + "┐";
  const out: Row[] = [[{ text: top, rail: true }]];
  for (const row of rows) {
    for (const piece of cutToWidth(row, inner)) {
      out.push([{ text: "│ ", rail: true }, { text: pad(piece, inner) }, { text: " │", rail: true }]);
    }
  }
  out.push([{ text: `└${"─".repeat(w - 2)}┘`, rail: true }]);
  return out;
}

/** A table in box-drawing lines, each cell padded to its column's widest. */
export function boxTable(align: Align[], head: Inline[][], rows: Inline[][][]): Row[] {
  const all = [head, ...rows];
  const widths = head.map((_, k) => Math.max(1, ...all.map((r) => displayWidth(plainText(r[k] ?? [])))) + 2);
  const line = (l: string, m: string, r: string): Row => [{ text: l + widths.map((w) => "─".repeat(w)).join(m) + r, rail: true }];
  const cells = (r: Inline[][], bold: boolean): Row => {
    const out: Row = [{ text: "│", rail: true }];
    widths.forEach((w, k) => {
      const text = plainText(r[k] ?? []);
      const room = w - 2 - displayWidth(text);
      const left = align[k] === "right" ? room : align[k] === "center" ? Math.floor(room / 2) : 0;
      out.push({ text: " " + " ".repeat(left) }, { text, bold }, { text: " ".repeat(room - left) + " " }, { text: "│", rail: true });
    });
    return out;
  };
  return [line("┌", "┬", "┐"), cells(head, true), line("├", "┼", "┤"), ...rows.map((r) => cells(r, false)), line("└", "┴", "┘")];
}
