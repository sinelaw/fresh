// Git, through the workspace host's own `git` (so it is the remote's git
// for a remote workspace). The branch in the status bar, the gutter of
// changes against HEAD, next / previous change and blame are the editor's
// own plugins' (git_statusbar, git_gutter, diff_nav, git_blame: run by
// editor_plugins.js). Here:
//   * the log in a panel; a commit's diff in a buffer of its own;
//   * the diff of the current file, unsaved edits included.

import { unifiedDiff } from "../js/diff.js";
import * as fresh from "../js/api.js";
import { listOf } from "../js/api.js";
import * as ui from "../js/ui.js";

export function activate(app) {
  const root = fresh.root(app);
  // A path from the root (a list of at most one: none when not under it).
  /** const rel: (String) => String[] */
  const rel = (p) => fresh.under(root, p);
  // A buffer's file in the workspace: its path, and from the root (a list
  // of at most one: none for a buffer of no file, or one outside).
  /** const fileOf: (BufferHandle) => {path: String, rel: String}[] */
  const fileOf = (b) => b.path().flatMap((path) => rel(path).map((r) => ({ path, rel: r })));
  // git in the workspace (a restricted workspace refuses it: the command
  // that asked says so).
  const git = (args) => fresh.runProcess(app, "git", args, { cwd: root });

  // ---------------------------------------------------------------- log and diffs

  // A diff in a tab. Its language is the diff grammar's, which colours each
  // file's hunks in that file's language (from its `diff --git` header).
  const showDiff = (name, text) => fresh.createVirtual(app, {
    name, entries: [{ text, props: {}, style: null }],
    mode: null, readOnly: true, language: "diff", keep: false, place: "tab", lineNumbers: false,
  });

  // The log of the workspace, or of one file (`path`).
  // (`of`: the file's path from the root; none: the whole workspace.)
  /** const log: (String[]) => Promise<Undefined> */
  const log = async (of) => {
    const format = ["log", "-n", "500", "--format=%H%x1f%h%x1f%an%x1f%ar%x1f%s"];
    const r = await git([...format, ...of.flatMap((x) => ["--", x])]);
    if (r.code !== 0) { fresh.message(app, r.stderr.trim() || "git log failed"); return; }
    const items = r.stdout.trim().split("\n").filter(Boolean).map((l) => { const [hash, short, author, when, subject] = l.split("\x1f"); return { hash, short, author, when, subject }; });
    const logPanel = fresh.panel(app, { id: "git-log", title: of.map((x) => `Log: ${x}`).at(0) ?? "Git Log", place: "bottom", onClose: null });
    logPanel.render(ui.list({
      ...ui.listProps("log", items, (c) => ui.row(ui.BOX, [ui.text({ ...ui.TEXT, color: ["ui.accent_fg"], mono: true }, c.short), ui.text(ui.TEXT, c.subject), ui.spacer(), ui.text({ ...ui.TEXT, dim: true }, `${c.author}, ${c.when}`)])),
      onActivate: async (c) => {
        const s = await git(["show", "--stat", "-p", "--format=commit %H%nAuthor: %an <%ae>%nDate:   %ad%n%n    %s%n%n%b", c.hash]);
        showDiff(`${c.short} ${c.subject}`.slice(0, 40), s.stdout);
      },
    }));
    logPanel.focus("log");
  };

  // The buffer as it is against HEAD, so unsaved edits show too.
  /** const diffFile: () => Promise<Undefined> */
  const diffFile = async () => {
    const b = fresh.activeBuffer(app);
    if (b === null) return;
    for (const f of fileOf(b)) await diffOf(b, f);
  };
  /** const diffOf: (BufferHandle, {path: String, rel: String}) => Promise<Undefined> */
  const diffOf = async (b, f) => {
    const L = b.lines();
    const file = f.rel;
    if (L === null) return;
    if (!b.whole()) { fresh.message(app, "Diff needs the whole file"); return; }
    const there = await git(["ls-tree", "--name-only", "HEAD", "--", `./${file}`]);
    if (there.code !== 0) { fresh.message(app, `git: ${there.stderr.trim()}`); return; }
    if (there.stdout.trim() === "") { fresh.message(app, "Not in HEAD"); return; }
    const head = await git(["show", `HEAD:./${file}`]);
    if (head.code !== 0) { fresh.message(app, `git: ${head.stderr.trim()}`); return; }
    const text = unifiedDiff(head.stdout.replace(/\n$/, "").split("\n"), fresh.textLines(L), `a/${file}`, `b/${file}`);
    if (text === null) { fresh.message(app, "Too many changes to diff here"); return; }
    if (!text) { fresh.message(app, "No changes against HEAD"); return; }
    showDiff(`diff ${b.name()}`, `diff --git a/${file} b/${file}\n${text}`);
  };

  fresh.registerKeyed(app, "git.log", "C-S-g", { title: "Git: Log", hidden: false, run: () => log([]) });
  fresh.register(app, "git.logFile", { title: "Git: Log of Current File", hidden: false, run: async () => { for (const b of listOf(fresh.activeBuffer(app))) await log(fileOf(b).map((f) => f.rel)); } });
  fresh.register(app, "git.diffFile", { title: "Git: Diff Current File", hidden: false, run: diffFile });
}
