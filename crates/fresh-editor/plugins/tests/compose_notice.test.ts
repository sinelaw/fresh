/** A click on the notice's links (`markdown_compose/trust.ts`): which
 *  columns are on a link, double-width characters included. */
import { linkAt } from "../markdown_compose/trust.ts";

let failures = 0;
function eq(actual: unknown, expected: unknown, name: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) {
    console.log(`FAIL ${name}\n  got      ${a}\n  expected ${e}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

/** A row's cells as the screen holds them: a double-width character in
 *  its first cell, the second one empty. */
function cells(text: string): { ch: string }[] {
  const out: { ch: string }[] = [];
  for (const ch of text) {
    out.push({ ch });
    if (/[　-鿿가-힯＀-￯]/.test(ch)) out.push({ ch: "" });
  }
  return out;
}

/** The columns of a row on `link`. */
function on(text: string, link: string): number[] {
  const row = cells(text);
  return row.map((_, col) => col).filter((col) => linkAt(row, col, link));
}

eq(on("│ Install help…    Don't show again │", "Install help…"), [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14], "an ASCII link");
eq(on("│ Install help…    Don't show again │", "Don't show again"),
  [19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34], "the second link");
eq(on("│ ワークスペースの信頼…    閉じる │", "閉じる"), [27, 28, 29, 30, 31, 32], "a double-width link, both cells of each character");
eq(on("│ ワークスペースの信頼…    閉じる │", "ワークスペースの信頼…"),
  [2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22], "a link of wide characters and an ellipsis");
eq(on("│ 安装帮助…    不再显示 │", "关闭"), [], "a link the row doesn't show");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
