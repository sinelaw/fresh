// A file growing on disk (a build log), its view's lone cursor at the end:
// the cursor follows the end and the view keeps it in sight, as `tail -f`
// does; moving off the end stops following, and coming back resumes it; a
// view scrolled away from the cursor stays where it was scrolled to
// (sinelaw/fresh#3963; the editor's `CursorsBeforeReread`).
import { appendFileSync } from "node:fs";
import { join } from "node:path";
import { test, expect, useServer, Editor } from "./fixtures.mjs";

const lines = (from, to, tag) => Array.from({ length: to - from + 1 }, (_, i) => `${tag} ${from + i}\n`).join("");
const server = useServer({ "grow.log": lines(1, 5, "line") });

test("a view at the end of a file follows it as it grows on disk, until the cursor moves off the end", async ({ page }) => {
  const ed = new Editor(page, server());
  const grow = (text) => appendFileSync(join(server().project, "grow.log"), text);
  // The page has the text grown on disk and has drawn it: the scrollbar's
  // thumb, on screen, is another size for a longer file (wherever the view
  // is, following the end or not).
  const thumb = page.locator(".pane.active .scrollbar .thumb");
  const size = () => thumb.evaluate((el) => el.getBoundingClientRect().height);
  const grown = async (text) => {
    const was = await size();
    grow(text);
    await expect.poll(size).not.toBe(was);
  };
  await ed.open("grow.log");
  await ed.press("Control+End");
  await expect(ed.facts).toContainText("Ln 6");

  // Far more than the screen holds: the newest line is on screen.
  grow(lines(6, 200, "line"));
  await expect.poll(async () => (await ed.lines()).includes("line 200")).toBe(true);
  await expect(ed.facts).toContainText("Ln 201");
  expect(await ed.lines()).not.toContain("line 1");

  // Off the end: the view stays where it is.
  await ed.press("ArrowUp");
  await expect(ed.facts).toContainText("Ln 200");
  await grown(lines(201, 400, "more"));
  expect(await ed.lines()).toContain("line 200");
  expect(await ed.lines()).not.toContain("more 400");
  await expect(ed.facts).toContainText("Ln 200");

  // Back at the end: following again.
  await ed.press("Control+End");
  grow(lines(401, 600, "again"));
  await expect.poll(async () => (await ed.lines()).includes("again 600")).toBe(true);
  await expect(ed.facts).toContainText("Ln 601");

  // Scrolled up with the wheel to read what came earlier: the view stays
  // there as the file grows.
  await page.locator(".surface").first().hover();
  for (let i = 0; i < 5; i++) await page.mouse.wheel(0, -100);
  await expect.poll(async () => (await ed.lines()).includes("again 600")).toBe(false);
  const scrolled = await ed.lines();
  await grown(lines(601, 800, "last"));
  expect(await ed.lines()).toEqual(scrolled);
});
