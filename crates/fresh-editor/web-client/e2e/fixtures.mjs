// What the specs share: the web client's server (`fresh --web`) on a throwaway project (one per
// spec file), a page that fails its test on an uncaught error, and the
// steps a user takes (open a file, run a command from the palette) with
// what they see (the lines on screen, the status bar, the carets).
//
// The server binary is $FRESH_BIN, else fresh under $CARGO_TARGET_DIR
// (default: the workspace's target/) in the debug profile: build it first
// with `cargo build -p fresh-editor --features web`.

import { test as base, expect } from "@playwright/test";
import { spawn, spawnSync } from "node:child_process";
import { mkdtempSync, mkdirSync, writeFileSync, readFileSync, readdirSync, rmSync, existsSync, chmodSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, dirname, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import net from "node:net";

const WORKSPACE = resolve(dirname(fileURLToPath(import.meta.url)), "../../../..");

/** The fresh binary the suite runs (`fresh --web`). */
export function binary() {
  if (process.env.FRESH_BIN) return process.env.FRESH_BIN;
  const target = process.env.CARGO_TARGET_DIR ? resolve(WORKSPACE, process.env.CARGO_TARGET_DIR) : join(WORKSPACE, "target");
  return join(target, "debug", "fresh");
}

/** The project every server starts on: ASCII, multi-byte UTF-8, emoji
 * (a skin-tone modifier, a ZWJ family), CJK, Rust and Markdown. A spec adds
 * its own files; each test that edits uses a file of its own, since the
 * server keeps a document's unsaved edits for the next client. */
export const PROJECT = {
  "main.rs": 'fn main() {\n    let x = 1;\n    println!("{}", x);\n}\n',
  "notes.md": "# Title\n\nSome *text*.\n\n## Second\n\nMore.\n",
  "ascii.txt": "hello world\nfoo bar foo baz foo\n",
  "utf8.txt": "café naïve über\nx中y\n",
  "emoji.txt": "a👍🏽\n👨‍👩‍👧x中y\n",
};

/** A free TCP port on loopback. */
function freePort() {
  return new Promise((ok, fail) => {
    const s = net.createServer();
    s.unref();
    s.on("error", fail);
    s.listen(0, "127.0.0.1", () => {
      const { port } = /** @type {net.AddressInfo} */ (s.address());
      s.close(() => ok(port));
    });
  });
}

/**
 * Start the server (`fresh --web`, the session daemon serving the web
 * client) in a new project holding PROJECT and `files` (name -> content),
 * with a HOME of its own (what the editor keeps, it keeps there). The
 * project is trusted, as a user trusts the folder they work in. The project is a git repository with everything committed, so
 * the git plugins have nothing to say about it. `fakeLsp`, when given, is
 * the capabilities (over its defaults) of testdata/fake-lsp.py, which then
 * is the host's python language server. `config`, when given, is more of
 * the user's configuration (`{editor: {...}, plugins: {...}}`), as the
 * editor reads it from its config.json. `trusted: false` leaves the project
 * as a folder nobody has trusted yet. A file's content is text or bytes
 * (a Buffer).
 */
export async function startServer(files = {}, fakeLsp = null, config = null, { trusted = true } = {}) {
  const bin = binary();
  if (!existsSync(bin)) throw new Error(`${bin} not found: run \`cargo build -p fresh-editor --features web\` (or set FRESH_BIN)`);
  const root = mkdtempSync(join(tmpdir(), "fresh-web-e2e-"));
  const project = join(root, "project");
  const home = join(root, "home");
  mkdirSync(project);
  mkdirSync(home);
  for (const [name, text] of Object.entries({ ...PROJECT, ...files })) {
    mkdirSync(dirname(join(project, name)), { recursive: true });
    writeFileSync(join(project, name), text);
  }
  const env = {
    ...process.env,
    HOME: home,
    XDG_CONFIG_HOME: join(home, ".config"),
    XDG_DATA_HOME: join(home, ".local/share"),
    XDG_STATE_HOME: join(home, ".local/state"),
    XDG_CACHE_HOME: join(home, ".cache"),
    // The daemon's sockets, beside the rest of what it keeps.
    XDG_RUNTIME_DIR: join(root, "run"),
    GIT_CONFIG_NOSYSTEM: "1",
  };
  delete env.FRESH_WEB_CLIENT;
  /** @type {Record<string, unknown>} */
  const userConfig = { ...(config ?? {}) };
  if (fakeLsp !== null) {
    // The editor's config names it as python's server (in the user's
    // config, which the server reads as the editor does), started with
    // the first python file.
    const bin = join(root, "bin");
    mkdirSync(bin);
    const script = resolve(dirname(fileURLToPath(import.meta.url)), "../testdata/fake-lsp.py");
    const quote = (s) => `'${s.replace(/'/g, "'\\''")}'`;
    const server = join(bin, "fake-lsp");
    writeFileSync(server, `#!/bin/sh\nexec python3 ${quote(script)} ${quote(JSON.stringify(fakeLsp))}\n`);
    chmodSync(server, 0o755);
    userConfig.lsp = { python: { command: server, args: [], enabled: true, auto_start: true } };
  }
  if (Object.keys(userConfig).length > 0) {
    const dir = join(env.XDG_CONFIG_HOME, "fresh");
    mkdirSync(dir, { recursive: true });
    writeFileSync(join(dir, "config.json"), JSON.stringify(userConfig));
  }
  const git = (...args) => spawnSync("git", ["-c", "user.name=e2e", "-c", "user.email=e2e@example.invalid", "-c", "commit.gpgsign=false", ...args], { cwd: project, env, stdio: "ignore" });
  git("init", "-q");
  git("add", "-A");
  git("commit", "-q", "-m", "fixture");

  let port = 0;
  let output = "";
  // The token the server printed in its address (a new one each start).
  let token = "";
  // The server, started (again) on the same port, project and HOME.
  const launch = async () => {
    const proc = spawn(bin, ["--web", `127.0.0.1:${port}`], { cwd: project, env, stdio: ["ignore", "pipe", "pipe"] });
    const from = output.length;
    await new Promise((ok, fail) => {
      const timer = setTimeout(() => fail(new Error(`the server did not start within 30s:\n${output}`)), 30_000);
      const seen = (chunk) => {
        output += chunk;
        const printed = output.slice(from).match(new RegExp(`http://127\\.0\\.0\\.1:${port}/\\?token=(\\w+)`));
        if (printed !== null) { token = printed[1]; clearTimeout(timer); ok(undefined); }
      };
      proc.stdout.on("data", (c) => { output += c; });
      proc.stderr.on("data", seen);
      proc.on("exit", (code) => { clearTimeout(timer); fail(new Error(`the server exited (${code}) before serving:\n${output}`)); });
    });
    return proc;
  };
  // Stop it as the user does (SIGTERM: it stops its workspaces, keeping
  // their unsaved text), or kill it after 5s.
  const halt = async (proc) => {
    if (proc.exitCode !== null) return;
    const exited = new Promise((ok) => proc.once("exit", ok));
    proc.kill("SIGTERM");
    await Promise.race([exited, new Promise((ok) => setTimeout(ok, 5_000))]);
    if (proc.exitCode === null) proc.kill("SIGKILL");
  };
  // A free port can be taken by another test's server before this one
  // binds it (the server then stops, saying so): another port, then.
  let proc = null;
  for (let attempt = 0; proc === null; attempt += 1) {
    port = await freePort();
    try {
      proc = await launch();
    } catch (e) {
      if (attempt === 4 || !output.includes(`cannot serve the web client on 127.0.0.1:${port}`)) throw e;
    }
  }
  // The project trusted, as a user trusts it (Workspace: Trust): processes,
  // terminals and language servers run in it. The decision is kept, so a
  // restart finds it.
  const api = async (op, client, args = {}) => {
    const r = await fetch(`http://127.0.0.1:${port}/api`, {
      method: "POST",
      headers: { "content-type": "application/json", authorization: `Bearer ${token}` },
      body: JSON.stringify({ op, client, ...args }),
    });
    const answer = await r.json();
    if (answer.error !== undefined) throw new Error(`${op}: ${JSON.stringify(answer.error)}`);
    return answer.ok;
  };
  // (The server's one workspace, the project, named as every request
  // about a workspace names it.)
  const hello = await api("hello", null);
  if (trusted) await api("workspace.trust", hello.client, { workspace: hello.workspaces[0].id });
  // This client never opens an event stream, so the server forgets it once
  // that is overdue (http.rs `UNOPENED_FOR`), with what it owned (its
  // scratch directories, its session settings): a later request says hello
  // again, as a new client (`hello` then names it), and is made once more.
  // (A held stream would keep it, but a page then finds a client already
  // attached and starts as one that attaches.) A test that needs state the
  // suite's client owns to outlive that window can't rely on it.
  const asClient = async (op, args) => {
    try {
      return await api(op, hello.client, args);
    } catch (e) {
      if (!String(e.message).includes('"unknown_client"')) throw e;
      Object.assign(hello, await api("hello", null));
      return api(op, hello.client, args);
    }
  };
  return {
    url: `http://127.0.0.1:${port}/`,
    /** The token of the running server, which a page is given in its first
     * address (`?token=`) and a program sends as `Authorization: Bearer`. */
    token: () => token,
    /** The address the server printed: the page's first address, from
     * which it keeps the token as a cookie; `query` (`?open=…`) is added. */
    entry: (query = "") => `http://127.0.0.1:${port}/?token=${token}${query.replace(/^\?/, "&")}`,
    project,
    /** The server's HOME (its config, data and user skins are under it). */
    home,
    /** A request to the server's API as this suite's client (said hello
     * again when the server has forgotten it); its answer. */
    api: (op, args = {}) => asClient(op, args),
    /** The server's greeting: its client id and its workspaces. */
    hello,
    /** A project file's text on disk. */
    read: (name) => readFileSync(join(project, name), "utf8"),
    /** A project file's bytes on disk. */
    readBytes: (name) => readFileSync(join(project, name)),
    /** The view state kept for project file `name` (a plain name) in the
     * editor's data folder, its per-file store (`file_states/`, named by
     * the file's encoded path), as the editor writes it: `{version, state,
     * saved_at}`; null while none is kept. */
    viewState: (name) => {
      const dir = join(home, ".local/share/fresh/file_states");
      if (!existsSync(dir)) return null;
      const file = readdirSync(dir).find((f) => f.endsWith(`_project_${name}.json`));
      return file === undefined ? null : JSON.parse(readFileSync(join(dir, file), "utf8"));
    },
    log: () => output,
    /** Stop the server and start it again on the same port, project and
     * HOME (what it keeps there, such as unsaved text, it finds again);
     * `meanwhile` runs while it is stopped. */
    async restart(meanwhile = () => {}) {
      await halt(proc);
      meanwhile();
      proc = await launch();
    },
    /** Write project file `name` on disk, as another program would. */
    write: (name, text) => writeFileSync(join(project, name), text),
    async stop() {
      await halt(proc);
      rmSync(root, { recursive: true, force: true });
    },
  };
}

/** One server for the tests of the spec file (or `describe`) that calls
 * this (`files`, `fakeLsp`, `config` and `opts` as `startServer` takes them). */
export function useServer(files = {}, fakeLsp = null, config = null, opts = {}) {
  /** @type {{server: Awaited<ReturnType<typeof startServer>> | null}} */
  const held = { server: null };
  test.beforeAll(async () => { held.server = await startServer(files, fakeLsp, config, opts); });
  test.afterAll(async () => { await held.server?.stop(); held.server = null; });
  return () => {
    if (held.server === null) throw new Error("no server");
    return held.server;
  };
}

const escapeRe = (s) => s.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");

/** What a user does to the editor, and what they see of it. */
export class Editor {
  constructor(page, server) {
    this.page = page;
    this.server = server;
    /** The console's error lines since the page opened. */
    this.consoleErrors = [];
    page.on("console", (m) => { if (m.type() === "error") this.consoleErrors.push(`${m.text()} (${m.location().url})`); });
  }

  // The page never fires `load` (its event stream stays open).
  async goto(query = "") {
    await this.page.goto(this.server.entry(query), { waitUntil: "domcontentloaded" });
    await this.ready();
  }
  // Started: a tab is showing and the editor has the keyboard.
  async ready() {
    await expect(this.page.locator(".pane.active .tab").first()).toBeVisible();
    await expect(this.page.locator("#input")).toBeFocused();
  }
  async reload() {
    await this.page.reload({ waitUntil: "domcontentloaded" });
    await this.ready();
  }
  /** Open project file `name` (through the page's `?open=`), in front, with the keyboard. */
  async open(name) {
    await this.goto(`?open=${encodeURIComponent(name)}`);
    await expect(this.activeTab).toHaveText(new RegExp(`^(● )?${escapeRe(name.split("/").pop())}×$`));
    // Its text is on screen (every fixture file has some): keys pressed
    // before would find nothing to move over.
    await expect.poll(async () => (await this.lines()).join("")).not.toBe("");
  }

  get activeTab() { return this.page.locator(".pane.active .tab.active"); }
  get rows() { return this.page.locator(".pane.active .surface .text .row"); }
  get carets() { return this.page.locator(".pane.active .caret"); }
  // The status bar's message (its `messages` element's first), and the
  // whole bar (the cursor, the language, the counts: the facts).
  get status() { return this.page.locator('#status [data-element="messages"]').first(); }
  get facts() { return this.page.locator("#status"); }
  get hint() { return this.page.locator("#topbar .hint"); }
  get prompt() { return this.page.locator("#prompt"); }
  /** The menu bar's title `label`. */
  menuTitle(label) { return this.page.locator("#menubar .mtop", { hasText: new RegExp(`^${escapeRe(label)}$`) }); }

  /** The lines on screen, as text (an empty line's placeholder dropped). */
  async lines() {
    return (await this.rows.allInnerTexts()).map((s) => s.replace(/\u200b/g, ""));
  }
  /** Wait until the screen's lines start with `expected`. */
  async expectLines(expected) {
    await expect.poll(async () => (await this.lines()).slice(0, expected.length)).toEqual(expected);
  }
  /** Wait until line `i` (0-based) on screen reads `text`. */
  async expectLine(i, text) {
    await expect.poll(async () => (await this.lines())[i]).toBe(text);
  }

  async press(...keys) {
    for (const k of keys) await this.page.keyboard.press(k);
  }
  async type(text) { await this.page.keyboard.type(text); }

  /** Run command `title` from the command palette, opened from the View
   * menu (the palette's key is the keymap's: Ctrl+P in the editor's
   * default, Alt+X in Emacs). */
  async command(title) {
    const menu = await this.openMenu("View");
    await this.menuItem(menu, "Command Palette…").click();
    const input = this.prompt.locator("input");
    await expect(input).toBeFocused();
    await expect(input).toHaveValue(">");
    await this.page.keyboard.type(title);
    await expect(this.prompt.locator(".list .item.sel .t")).toHaveText(title);
    await this.page.keyboard.press("Enter");
    await expect(this.prompt).toBeHidden();
  }

  /** Open menu `label` from the menu bar; the open menu's element. */
  async openMenu(label) {
    await this.menuTitle(label).click();
    const menu = this.page.locator(".ctxmenu.of-bar");
    await expect(menu).toBeVisible();
    return menu;
  }
  /** Row `label` of an open menu. */
  menuItem(menu, label) {
    return menu.locator(".menu-item", { has: this.page.locator(".label", { hasText: new RegExp(`^${escapeRe(label)}$`) }) });
  }
}

/** `page` fails its test on any uncaught error in it; `editor` drives it
 * against the spec file's server (`useServer`). */
export const test = base.extend({
  page: async ({ page }, use) => {
    const errors = [];
    page.on("pageerror", (e) => { errors.push(`${e.name}: ${e.message}\n${e.stack ?? ""}`); });
    await use(page);
    expect(errors, "uncaught errors in the page").toEqual([]);
  },
});

export { expect };
