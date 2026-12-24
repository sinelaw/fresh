// A theme's colours as the page's variables (plugins/themes.js).
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { themeVars } from "../plugins/themes.js";

test("a terminal's ANSI colours are the theme's; one it leaves unset is the stylesheet's", () => {
  const vars = themeVars({ ui: { terminal_ansi_red: "#010203", terminal_ansi_bright_blue: "LightRed", terminal_ansi_green: null, terminal_ansi_cyan: "Default" } });
  const css = readFileSync(new URL("../style.css", import.meta.url), "utf8");
  const ansi = Object.entries(vars).filter(([name]) => name.startsWith("--terminal-ansi-"));
  assert.equal(ansi.length, 16);
  const set = Object.fromEntries(ansi.filter(([, value]) => value !== ""));
  assert.deepEqual(set, { "--terminal-ansi-red": "#010203", "--terminal-ansi-bright-blue": "#f14c4c" });
  for (const [name] of ansi) assert.match(css, new RegExp(`${name}: #[0-9a-f]{6};`));
});
