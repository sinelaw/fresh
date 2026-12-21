import { defineConfig } from "vitepress";
import { genFeed } from "./genFeed";

export default defineConfig({
  title: "Fresh",
  description:
    "Fresh is a fast, modern terminal text editor with intuitive keybindings, syntax highlighting, and instant startup.",
  base: "/docs/",
  srcDir: ".",
  outDir: "../dist/docs",
  srcExclude: ["internal/**"],

  head: [
    ["link", { rel: "icon", href: "/docs/logo.svg" }],
    [
      "link",
      {
        rel: "alternate",
        type: "application/rss+xml",
        title: "Fresh Blog",
        href: "/docs/feed.rss",
      },
    ],
  ],

  cleanUrls: true,
  lastUpdated: true,
  appearance: "force-dark",

  buildEnd: genFeed,

  themeConfig: {
    logo: { light: "/logo.svg", dark: "/logo.svg" },

    nav: [
      { text: "Homepage", link: "https://getfresh.dev" },
      { text: "Getting Started", link: "/getting-started" },
      { text: "Blog", link: "/blog/" },
      { text: "Download", link: "https://github.com/sinelaw/fresh/releases/latest" },
    ],

    sidebar: [
      {
        text: "Blog",
        link: "/blog/",
        items: [
          { text: "Slimming Down for Debian", link: "/blog/slimming-down-for-debian/" },
          { text: "Packaging for Linux", link: "/blog/packaging-for-linux/" },
          { text: "One Editor, Every Worktree", link: "/blog/orchestrator-worktrees/" },
          { text: "Fresh 0.4.0", link: "/blog/fresh-0.4.0/" },
          { text: "The Architecture of Fresh", link: "/blog/fresh-pipeline/" },
          { text: "Fresh 0.3.0", link: "/blog/fresh-0.3.0/" },
          { text: "More…", link: "/blog/" },
          { text: "RSS Feed", link: "/feed.rss", target: "_blank", rel: "noopener" },
        ],
      },
      {
        text: "Getting Started",
        link: "/getting-started/",
      },
      {
        text: "Features",
        items: [
          { text: "Overview", link: "/features/" },
          { text: "Editing", link: "/features/editing" },
          { text: "Markdown", link: "/features/markdown" },
          { text: "Command Palette", link: "/features/command-palette" },
          { text: "Navigation", link: "/features/navigation" },
          { text: "File Explorer", link: "/features/file-explorer" },
          { text: "Search and Replace", link: "/features/search-replace" },
          { text: "Integrated Terminal", link: "/features/terminal" },
          { text: "Scripting the Editor", link: "/features/scripting" },
          { text: "Guided Code Tours", link: "/features/code-tours" },
          { text: "Language Support", link: "/features/languages" },
          { text: "LSP Integration", link: "/features/lsp" },
          { text: "Git", link: "/features/git" },
          { text: "Compare Files", link: "/features/compare-files" },
          { text: "Themes", link: "/features/themes" },
          { text: "Web Client Skins", link: "/features/web-ui-skins" },
          { text: "Encoding", link: "/features/encoding" },
          { text: "Right-to-Left Text", link: "/features/right-to-left" },
          { text: "Workspace Trust", link: "/features/workspace-trust" },
          { text: "Remote Editing (SSH)", link: "/features/ssh" },
          { text: "Devcontainers", link: "/features/devcontainer" },
          { text: "Daemon Mode", link: "/features/session-persistence" },
          { text: "Orchestrator", link: "/features/orchestrator" },
          { text: "Workboard", link: "/features/workboard" },
          { text: "Keybinding Editor", link: "/features/keybinding-editor" },
          { text: "Emacs Keymap", link: "/features/emacs-keymap" },
          { text: "Vi Mode", link: "/features/vi-mode" },
          { text: "Dashboard", link: "/features/dashboard" },
        ],
      },
      {
        text: "Guides",
        items: [
          { text: "Internationalization", link: "/i18n" },
          { text: "Privacy & Telemetry", link: "/privacy" },
          { text: "Troubleshooting", link: "/troubleshooting" },
        ],
      },
      {
        text: "Configuration",
        items: [
          { text: "Overview", link: "/configuration/" },
          { text: "Startup Script (init.ts)", link: "/configuration/init" },
          { text: "Keyboard", link: "/configuration/keyboard" },
          { text: "Actions", link: "/configuration/actions" },
        ],
      },
      {
        text: "Plugins",
        items: [
          { text: "Plugins", link: "/plugins/" },
          {
            text: "Development",
            collapsed: true,
            items: [
              { text: "Introduction", link: "/plugins/development/" },
              { text: "Project Setup (TypeScript)", link: "/plugins/development/setup" },
              { text: "Language Packs", link: "/plugins/development/language-packs" },
              { text: "Common Patterns", link: "/plugins/development/patterns" },
              { text: "Plugin Settings", link: "/plugins/development/config" },
              { text: "Asking for Input", link: "/plugins/examples/asking-for-input/" },
              { text: "Utilities Library", link: "/plugins/development/utilities" },
              { text: "Internationalization", link: "/plugins/development/i18n" },
            ],
          },
          {
            text: "API Reference",
            collapsed: true,
            items: [
              { text: "Overview & Core Concepts", link: "/plugins/api/" },
              // Generated pages: keep in the order of METHOD_PAGES in
              // crates/fresh-plugin-runtime/src/api_docs.rs (a test checks).
              { text: "Plugin Runtime", link: "/plugins/api/runtime" },
              { text: "Status, Logging & Translation", link: "/plugins/api/status-logging" },
              { text: "Buffers & Editing", link: "/plugins/api/buffer" },
              { text: "Commands, Prompts & Dialogs", link: "/plugins/api/ui" },
              { text: "Decorations", link: "/plugins/api/overlays" },
              { text: "Virtual Buffers & Panels", link: "/plugins/api/virtual-buffers" },
              { text: "Windows, Splits & Terminals", link: "/plugins/api/windows" },
              { text: "Files, Paths & Environment", link: "/plugins/api/filesystem" },
              { text: "Processes, Timers & Network", link: "/plugins/api/processes" },
              { text: "Config, Themes & Languages", link: "/plugins/api/config" },
              { text: "Events & Hooks", link: "/plugins/api/events" },
              { text: "Types", link: "/plugins/api/types" },
            ],
          },
        ],
      },
      {
        text: "Developer Docs",
        items: [
          { text: "Architecture", link: "/architecture" },
          { text: "Adding a Language", link: "/development/adding-languages" },
          { text: "WASM Compatibility", link: "/wasm" },
          { text: "QuickJS Migration", link: "/quickjs" },
          {
            text: "Visual Regression Tests",
            collapsed: true,
            items: [
              { text: "Comprehensive UI A", link: "/visual-regression/tests/Comprehensive_UI_A" },
              { text: "Comprehensive UI B", link: "/visual-regression/tests/Comprehensive_UI_B" },
            ],
          },
        ],
      },
    ],

    outline: { level: "deep" },

    socialLinks: [{ icon: "github", link: "https://github.com/sinelaw/fresh" }],

    search: { provider: "local" },

    editLink: {
      pattern: "https://github.com/sinelaw/fresh/edit/master/docs/:path",
    },

    footer: {
      message: "Released under the GNU General Public License v3.0 or later",
    },
  },
});
