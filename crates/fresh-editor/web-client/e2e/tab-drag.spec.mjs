// Dragging a tab, as a user does it: along its strip, into another split,
// and against an edge of a split, which makes a new split on that side (as
// the terminal editor's drag does, tab_drag.rs).
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const server = useServer({
  "left.txt": "left side\n",
  "right.txt": "right side\n",
});

// The page box of `locator`.
async function box(locator) {
  const b = await locator.boundingBox();
  if (b === null) throw new Error("not on the page");
  return b;
}

// left.txt and right.txt, tabs of one split (right.txt opened from the
// explorer, kept).
async function twoTabs(page, ed) {
  await ed.open("left.txt");
  await page.locator("#sidebar .ui-list-row", { hasText: /^\s*right\.txt$/ }).dblclick();
  await expect(page.locator("#editor-area .pane .tab")).toHaveText(["left.txt×", "right.txt×"]);
}

// Press on `tab`, and move the pointer (in steps) to `to` without letting go.
async function dragTo(page, tab, to) {
  const t = await box(tab);
  await page.mouse.move(t.x + t.width / 2, t.y + t.height / 2);
  await page.mouse.down();
  await page.mouse.move(to.x, to.y, { steps: 8 });
}

test("a tab dragged to an edge of a split marks the half a new split there takes, and dropped there, makes it", async ({ page }) => {
  const ed = new Editor(page, server());
  await twoTabs(page, ed);
  const panes = page.locator("#editor-area .pane");
  await expect(panes).toHaveCount(1);
  const tab = (name) => page.locator(".pane .tab", { hasText: name });

  // Near the right edge of the split's text: the right half is marked.
  const p = await box(panes.first());
  await dragTo(page, tab("right.txt"), { x: p.x + p.width - 10, y: p.y + p.height / 2 });
  await expect(panes.first()).toHaveClass(/\bdrop-right\b/);
  const shade = await panes.first().evaluate((el) => {
    const s = getComputedStyle(el, "::after");
    return { left: s.left, right: s.right, top: s.top, bottom: s.bottom };
  });
  expect(parseFloat(shade.left)).toBeCloseTo(p.width / 2, 0);
  expect(shade.right).toBe("0px");
  // Back in the middle: into the split it is in, which is no move at all.
  await page.mouse.move(p.x + p.width / 2, p.y + p.height / 2, { steps: 4 });
  await expect(panes.first()).not.toHaveClass(/\bdrop-/);
  // To the right edge again, and let go: a new split on the right shows it.
  await page.mouse.move(p.x + p.width - 10, p.y + p.height / 2, { steps: 4 });
  await expect(panes.first()).toHaveClass(/\bdrop-right\b/);
  await page.mouse.up();

  await expect(panes).toHaveCount(2);
  await expect(panes.nth(0).locator(".tab")).toHaveText(["left.txt×"]);
  await expect(panes.nth(1).locator(".tab")).toHaveText(["right.txt×"]);
  await expect(panes.nth(1)).toHaveClass(/\bactive\b/);
  await expect(page.locator("#editor-area .pane[class*='drop-']")).toHaveCount(0);
  const [a, b] = [await box(panes.nth(0)), await box(panes.nth(1))];
  expect(b.x).toBeGreaterThan(a.x);
  expect(Math.abs(a.y - b.y)).toBeLessThan(2);

  // A split's only tab against its own edge: nowhere to drop.
  await dragTo(page, tab("left.txt"), { x: a.x + 10, y: a.y + a.height / 2 });
  await expect(panes.nth(0)).not.toHaveClass(/\bdrop-/);
  // Against the bottom of the other split: its lower half is marked; let
  // go, and the split it left (now empty) closes.
  await page.mouse.move(b.x + b.width / 2, b.y + b.height - 10, { steps: 8 });
  await expect(panes.nth(1)).toHaveClass(/\bdrop-bottom\b/);
  await page.mouse.up();

  await expect(panes).toHaveCount(2);
  await expect(panes.nth(0).locator(".tab")).toHaveText(["right.txt×"]);
  await expect(panes.nth(1).locator(".tab")).toHaveText(["left.txt×"]);
  const [top, bottom] = [await box(panes.nth(0)), await box(panes.nth(1))];
  expect(bottom.y).toBeGreaterThan(top.y);
  expect(Math.abs(top.x - bottom.x)).toBeLessThan(2);
  await ed.expectLines(["left side"]);
});

test("a tab dragged into the middle of another split moves there, the whole split marked", async ({ page }) => {
  const ed = new Editor(page, server());
  await twoTabs(page, ed);
  const panes = page.locator("#editor-area .pane");
  const tab = (name) => page.locator(".pane .tab", { hasText: name });
  // Make a second split (on the right) and drag the other tab into its middle.
  const p = await box(panes.first());
  await dragTo(page, tab("right.txt"), { x: p.x + p.width - 10, y: p.y + p.height / 2 });
  await page.mouse.up();
  await expect(panes).toHaveCount(2);
  const b = await box(panes.nth(1));
  await dragTo(page, tab("left.txt"), { x: b.x + b.width / 2, y: b.y + b.height / 2 });
  await expect(panes.nth(1)).toHaveClass(/\bdrop-into\b/);
  await page.mouse.up();
  await expect(panes).toHaveCount(1);
  await expect(panes.first().locator(".tab")).toHaveText(["right.txt×", "left.txt×"]);
});
