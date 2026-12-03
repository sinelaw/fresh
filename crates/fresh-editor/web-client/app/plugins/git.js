// Git, through the workspace host's own `git` (so it is the remote's git
// for a remote workspace). The branch in the status bar, the gutter of
// changes against HEAD, next / previous change and blame are the editor's
// own plugins' (git_statusbar, git_gutter, diff_nav, git_blame, git_log:
// run by editor_plugins.js). Here, the diff of the current file, unsaved
// edits included.

import { unifiedDiff } from "../js/diff.js";
import * as fresh from "../js/api.js";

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

  // ---------------------------------------------------------------- the diff

  // A diff in a tab. Its language is the diff grammar's, which colours each
  // file's hunks in that file's language (from its `diff --git` header).
  const showDiff = (name, text) => fresh.createVirtual(app, {
    name, entries: [{ text, props: {}, style: null, inline: [] }],
    mode: null, readOnly: true, language: "diff", keep: false, place: "tab", lineNumbers: false,
  });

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

  fresh.register(app, "git.diffFile", { title: "Git: Diff Current File", hidden: false, run: diffFile });
}
