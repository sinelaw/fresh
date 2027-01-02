// The web client's end-to-end suite: each spec file starts its own
// workspace server on a throwaway project (fixtures.mjs), and each test
// gets a fresh browser context (its own localStorage).
//
// Run (from this folder, after `cargo build -p fresh-editor --features web`):
//   npm ci && npx playwright install chromium
//   npx playwright test --trace off
// CI: .github/workflows/web-poc.yml.
import { defineConfig, devices } from "@playwright/test";

const ci = !!process.env.CI;

export default defineConfig({
  testDir: ".",
  testMatch: "*.spec.mjs",
  outputDir: "test-results",
  timeout: 60_000,
  // An assertion waits as long as its test has (`timeout` above): a slow
  // machine is not a failure. Tests set no timeouts and no fixed waits of
  // their own (CONTRIBUTING.md, Testing).
  expect: { timeout: 0 },
  forbidOnly: ci,
  retries: 0,
  workers: ci ? 2 : undefined,
  reporter: ci ? [["list"], ["html", { open: "never", outputFolder: "playwright-report" }]] : "list",
  use: {
    // A trace and a screenshot of each failing test (CI uploads them);
    // `--trace off` skips recording altogether.
    trace: "retain-on-failure",
    screenshot: "only-on-failure",
    // CHROMIUM: a Chromium binary to use instead of Playwright's own.
    launchOptions: process.env.CHROMIUM ? { executablePath: process.env.CHROMIUM } : {},
  },
  projects: [{ name: "chromium", use: { ...devices["Desktop Chrome"], viewport: { width: 1280, height: 800 } } }],
});
