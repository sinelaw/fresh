// The skin reference's run (skin-reference.gen.mjs): not a test, so not
// in the suite's config. Run: npm run skin-reference
import { defineConfig } from "@playwright/test";

export default defineConfig({
  testDir: ".",
  testMatch: "skin-reference.gen.mjs",
  outputDir: "test-results/skin-reference",
  timeout: 0,
  expect: { timeout: 15_000 },
  workers: 1,
  reporter: "list",
  use: {
    trace: "off",
    launchOptions: process.env.CHROMIUM ? { executablePath: process.env.CHROMIUM } : {},
  },
});
