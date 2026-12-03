// Git, through the workspace host's own `git` (so it is the remote's git
// for a remote workspace). The branch in the status bar, the gutter of
// changes against HEAD and next / previous change are the editor's own
// plugins' (git_statusbar, git_gutter, diff_nav: run by
// editor_plugins.js). Here:
//   * blame, as text at the end of each line (lines edited since the file
//     was saved show as not committed);
//   * the log in a panel; a commit's diff in a buffer of its own;
//   * the diff of the current file, unsaved edits included.

import { mapLines, unifiedDiff } from "../js/diff.js";
import * as fresh from "../js/api.js";
import { found, listOf } from "../js/api.js";
import * as ui from "../js/ui.js";

// A line's blame, at the row's end.
/** const BLAME: Style */
const BLAME = { fg: "editor.line_number_fg", bg: null, bold: false, italic: true, underline: false, strike: false, mono: false, extendToLineEnd: false };

// A line's blame (git blame --line-porcelain): its commit, its line in the
// file on disk, and who, when and why.
/** type Blamed = {hash: String, line: Number, author: String, time: String, summary: String} */

// One porcelain entry's lines (a header, then "key value" lines).
/** function blameEntry(lines: String[]) => Blamed | Null */
function blameEntry(lines) {
  const head = /^([0-9a-f]{40}) \d+ (\d+)/.exec(lines.length ? lines[0] : "");
  if (!head) return null;
  const field = (k) => { const l = lines.find((x) => x.startsWith(`${k} `)); return l ? l.slice(k.length + 1) : ""; };
  const at = Number(field("author-time"));
  return {
    hash: head[1], line: Number(head[2]) - 1, author: field("author"),
    time: at ? new Date(at * 1000).toISOString().slice(0, 10) : "", summary: field("summary"),
  };
}

// Each entry ends with its line's text, tab first.
/** function parseBlame(text: String) => Blamed[] */
function parseBlame(text) {
  /** const out: Blamed[] */
  const out = [];
  /** let entry: String[] */
  let entry = [];
  for (const l of text.split("\n")) {
    if (!l.startsWith("\t")) { entry.push(l); continue; }
    const e = blameEntry(entry);
    if (e) out.push(e);
    entry = [];
  }
  return out;
}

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

  // ---------------------------------------------------------------- blame

  const blamed = new Set();
  const blame = async () => {
    const b = fresh.activeBuffer(app);
    if (b === null) return;
    for (const f of fileOf(b)) await blameFile(b, f);
  };
  /** const blameFile: (BufferHandle, {path: String, rel: String}) => Promise<Undefined> */
  const blameFile = async (b, f) => {
    const file = f.rel;
    const d = b.decorations("blame");
    if (blamed.has(b.id)) { blamed.delete(b.id); d.clear(); b.render(); return; }
    const r = await git(["blame", "--line-porcelain", "--", file]);
    if (r.code !== 0) { fresh.message(app, r.stderr.trim() || "Not tracked by git"); return; }
    const L = b.lines();
    if (L === null || !b.whole()) { fresh.message(app, "Blame needs the whole file"); return; }
    // Blame describes the file on disk; the buffer's lines map onto it.
    const disk = (await fresh.read(app, f.path)).replace(/\n$/, "").split("\n");
    const map = mapLines(disk, fresh.textLines(L));
    const info = parseBlame(r.stdout);
    /** const byLine: Map<Number, Blamed> */
    const byLine = new Map();
    for (const x of info) byLine.set(x.line, x);
    d.clear();
    fresh.textLines(L).forEach((text, i) => {
      // The line on disk it is (none: changed since), and its blame.
      const onDisk = map === null ? [i] : found(map.get(i));
      const x = onDisk.flatMap((k) => found(byLine.get(k)));
      const note = x.filter((y) => !/^0+$/.test(y.hash)).map((y) => ` ${y.author}, ${y.time} · ${y.summary}`).at(0) ?? " (not committed)";
      d.inline(L.starts[i] + fresh.byteLen(text), note, { style: BLAME, side: "before", edge: true, when: "always" });
    });
    blamed.add(b.id);
    b.render();
  };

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
  fresh.register(app, "git.blame", { title: "Git: Toggle Blame", hidden: false, run: blame });
  fresh.register(app, "git.diffFile", { title: "Git: Diff Current File", hidden: false, run: diffFile });
}
