// Find and replace in a buffer, as the editor's: the matches are the
// editor's buffer search's (run by the server on the buffer's document, so
// a regex is the editor's and a huge file is searched whole), a regex
// replacement the editor's expansion (`$1`, `${name}`).
//
// A bar above the editor with match case, whole word, regex and
// in-selection toggles, a match count, previous/next, replace and replace
// all. Every match on screen is marked; the current one more strongly. As
// in the editor: Find in Selection (and Find or Replace opened over a
// selection of several lines) searches only that range, shaded while it is
// searched; Find Selection Next / Previous (Ctrl+F3, Alt+N /
// Ctrl+Shift+F3, Alt+P) search for the selection or the word at the cursor
// without the bar; Query Replace (Ctrl+Alt+R) asks at each match: y
// replace, n skip, a or ! replace the rest, q or c stop.
//
// The workspace is searched by the editor's own Search and Replace
// (search_replace, run here as the editor runs it).

import * as fresh from "../js/api.js";
import { insOp, delOp } from "../js/api.js";
import * as ui from "../js/ui.js";

// The searched range, the matches and the current match.
/** const SCOPE: Style */
const SCOPE = { fg: null, bg: "search.scope_bg", bold: false, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: true, reverse: false, url: null };
/** const MATCH: Style */
const MATCH = { fg: "search.match_fg", bg: "search.match_bg", bold: false, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false, reverse: false, url: null };
/** const CURRENT: Style */
const CURRENT = { fg: "search.current_fg", bg: "search.current_bg", bold: true, italic: false, underline: false, strike: false, mono: false, extendToLineEnd: false, reverse: false, url: null };

// A match: its bytes.
/** type Match = {pos: Number, len: Number} */
// A query replace's question in a buffer: where it started, whether it
// went round the end, how many were replaced, of how many asked.
/** type Question = {start: Number, wrapped: Boolean, done: Number, of: Number} */

// The most matches looked for in a buffer.
const MATCH_LIMIT = 20000;

export function activate(app) {
  const opts = { case: false, word: false, regex: false };
  let query = "";
  let replacement = "";
  /** let matches: Match[] */
  let matches = []; // in the active buffer
  let current = -1;
  // More matches than MATCH_LIMIT, and why none were looked for.
  let truncated = false;
  let error = "";
  // The searches asked, the latest last: an answer to an older one is
  // dropped.
  let asked = 0;
  let showReplace = false;
  // Query replace: whether a replacement asks at each match, the question
  // being asked in a buffer ({start, wrapped, done, of}) by buffer id, and
  // the replacement it shows.
  let confirmEach = false;
  /** const asking: Map<Number, Question> */
  const asking = new Map();
  let shown = "";
  /** const questionIn: (BufferHandle | Null) => Question | Undefined */
  const questionIn = (b) => (b === null ? undefined : asking.get(b.id));
  // The find bar, if it is on screen.
  const findBar = () => fresh.shown(app, "find");

  const buffer = () => fresh.activeBuffer(app);
  const deco = (b) => b.decorations("search");
  // The range searched (Find in Selection): an overlay, so edits move it.
  const scopeDeco = (b) => b.decorations("search-scope");
  const scopeOf = (b) => {
    if (b == null) return null;
    const ranges = scopeDeco(b).overlays();
    return ranges.length ? ranges[0] : null;
  };
  const setScope = (b, s) => {
    scopeDeco(b).clear();
    scopeDeco(b).overlay(s.start, s.end, SCOPE, { when: "always", mark: false, above: false });
    b.render();
  };
  const clearScope = (b) => {
    scopeDeco(b).clear();
    b.render();
  };

  // The status bar's `{search_nav}`: next and previous arrows while a
  // search has matches, as the editor shows them.
  const navNext = fresh.statusItem(app, "search_nav#next");
  const navPrev = fresh.statusItem(app, "search_nav#prev");
  const nav = () => {
    const on = matches.length > 0;
    navNext.set(on ? "↓" : "", { title: "Find Next", onClick: () => { void go(1); } });
    navPrev.set(on ? "↑" : "", { title: "Find Previous", onClick: () => { void go(-1); } });
  };
  const mark = () => {
    nav();
    const b = buffer();
    if (!b) return;
    const d = deco(b);
    d.clear();
    matches.forEach((m, i) => d.overlay(m.pos, m.pos + m.len, i === current ? CURRENT : MATCH, { when: "always", mark: true, above: true }));
    b.render();
  };

  // The active buffer's matches (within the range searched, if any) asked
  // again, the current one the first at or after the cursor.
  /** const update: () => Promise<Undefined> */
  const update = async () => {
    const b = buffer();
    if (!b) return;
    const n = ++asked;
    /** let found: Match[] */
    let found = [];
    let more = false;
    let why = "";
    if (query) {
      try {
        const r = await fresh.findInBuffer(app, b, query, { regex: opts.regex, case: opts.case, whole: opts.word }, MATCH_LIMIT);
        found = r.matches;
        more = r.truncated;
        why = r.error;
      } catch (e) { why = fresh.errorText(e); }
    }
    if (n !== asked) return;
    const scope = scopeOf(b);
    matches = scope == null ? found : found.filter((m) => m.pos >= scope.start && m.pos + m.len <= scope.end);
    truncated = more;
    error = why;
    const v = fresh.activeView(app);
    current = matches.findIndex((m) => m.pos >= (v ? v.cursor() : 0));
    if (current < 0 && matches.length) current = 0;
    mark();
    renderBar();
  };

  const go = async (dir) => {
    const v = fresh.activeView(app);
    if (!v || !query) return;
    if (!matches.length) { fresh.message(app, error || `Not found: ${query}`); renderBar(); return; }
    const sel = v.selection();
    if (dir > 0) {
      const cur = matches[current];
      const start = sel != null && cur != null && sel.start === cur.pos ? sel.end : v.cursor();
      current = matches.findIndex((m) => m.pos >= start && !(sel != null && m.pos === sel.start && sel.end === m.pos + m.len));
      if (current < 0) current = 0;
    } else {
      const start = sel ? sel.start : v.cursor();
      let k = -1;
      for (let i = 0; i < matches.length; i++) if (matches[i].pos < start) k = i;
      current = k < 0 ? matches.length - 1 : k;
    }
    const m = matches[current];
    await v.select(m.pos, m.pos + m.len, { center: true });
    mark();
    renderBar();
  };

  // The replacements for matches `ms` of buffer `b`: the replacement, or
  // with a regex its template expanded per match by the editor's
  // expansion.
  /** const replacements: (BufferHandle, Match[]) => Promise<String[]> */
  const replacements = (b, ms) => (opts.regex
    ? fresh.expandReplacements(app, b, query, { case: opts.case, whole: opts.word }, ms, replacement)
    : Promise.resolve(ms.map((_m) => replacement)));
  // Matches `ms` of buffer `b` replaced, as one edit (the last first, so
  // the earlier offsets stay as they were); the replacements made.
  /** const replaceIn: (BufferHandle, Match[]) => Promise<String[]> */
  const replaceIn = async (b, ms) => {
    const sorted = [...ms].sort((p, q) => q.pos - p.pos);
    const texts = await replacements(b, sorted);
    /** const ops: Op[] */
    const ops = [];
    sorted.forEach((m, i) => {
      ops.push(delOp(m.pos, m.len));
      if (texts[i]) ops.push(insOp(m.pos, texts[i]));
    });
    if (ops.length) b.edit(ops);
    return texts;
  };

  // Query replace: ask about the match at or after the cursor (wrapping
  // once, back to where it started), and the answer acts on it.
  const ask = async (from) => {
    const b = buffer();
    const v = fresh.activeView(app);
    const q = questionIn(b);
    if (!q || !b) return;
    await update();
    let i = matches.findIndex((m) => m.pos >= from);
    if (i >= 0 && q.wrapped && matches[i].pos >= q.start) i = -1;
    if (i < 0 && !q.wrapped) { q.wrapped = true; i = matches.length && matches[0].pos < q.start ? 0 : -1; }
    if (i < 0 || !v) { finishAsking(); return; }
    current = i;
    const m = matches[i];
    try { shown = (await replacements(b, [m]))[0]; } catch (e) { fresh.message(app, fresh.errorText(e)); finishAsking(); return; }
    await v.select(m.pos, m.pos + m.len, { center: true });
    mark();
    renderBar();
  };
  const startAsking = async () => {
    const b = buffer();
    const v = fresh.activeView(app);
    if (!b || !v || !query) return;
    const sel = v.selection();
    const q = { start: sel ? sel.start : v.cursor(), wrapped: false, done: 0, of: 0 };
    asking.set(b.id, q);
    await ask(q.start);
    const bar = findBar();
    if (bar) bar.focus("replace");
  };
  const finishAsking = () => {
    const b = buffer();
    const q = questionIn(b);
    if (!b || !q) return;
    const { done, of } = q;
    asking.delete(b.id);
    renderBar();
    fresh.message(app, of ? `Replaced ${done} of ${of} match${of === 1 ? "" : "es"}` : `Not found: ${query}`);
  };
  // An answer to the question: y, n, a (or !), q (or c).
  const answer = async (k) => {
    const b = buffer();
    const q = questionIn(b);
    const m = matches[current];
    if (!b || !q || !m) { finishAsking(); return; }
    try {
      if (k === "y") {
        const [text] = await replaceIn(b, [m]);
        q.done++; q.of++;
        await ask(m.pos + fresh.byteLen(text));
      } else if (k === "n") {
        q.of++;
        await ask(m.pos + Math.max(1, m.len));
      } else if (k === "a" || k === "!") {
        // This match and every one after it, back round to where it started.
        const rest = matches.filter((x) => (q.wrapped ? x.pos >= m.pos && x.pos < q.start : x.pos >= m.pos || x.pos < q.start));
        await replaceIn(b, rest);
        q.done += rest.length; q.of += rest.length;
        finishAsking();
        await update();
      } else finishAsking();
    } catch (e) { fresh.message(app, `Not replaced: ${fresh.errorText(e)}`); finishAsking(); }
  };

  // Replace the current match (marked in the buffer) and go to the next.
  const replaceOne = async () => {
    const b = buffer();
    const v = fresh.activeView(app);
    const m = matches[current];
    if (!b || !v || !m) { await go(1); return; }
    try {
      const [text] = await replaceIn(b, [m]);
      await v.setCursor(m.pos + fresh.byteLen(text), { center: false });
    } catch (e) { fresh.message(app, `Not replaced: ${fresh.errorText(e)}`); return; }
    await update();
    await go(1);
  };

  const replaceAll = async () => {
    const b = buffer();
    if (!b || !matches.length) return;
    const n = matches.length;
    const more = truncated ? " (the first ones found: Replace All again for more)" : "";
    try { await replaceIn(b, matches); } catch (e) { fresh.message(app, `Not replaced: ${fresh.errorText(e)}`); return; }
    await update();
    fresh.message(app, `Replaced ${fresh.plural(n, "occurrence")}${more}`);
  };

  // The match case / whole word / regex toggles; `after` runs on a change.
  const toggles = (after) => [
    ui.toggle({ ...ui.TOGGLE, key: "case", on: opts.case, title: "Match case", onChange: (on) => { opts.case = on; after(); } }, "Aa"),
    ui.toggle({ ...ui.TOGGLE, key: "word", on: opts.word, title: "Whole word", onChange: (on) => { opts.word = on; after(); } }, "ab"),
    ui.toggle({ ...ui.TOGGLE, key: "regex", on: opts.regex, title: "Regular expression", onChange: (on) => { opts.regex = on; after(); } }, ".*"),
  ];
  // Search the selection only (on: the selection now becomes the range).
  const scopeToggle = () => {
    const b = buffer();
    return ui.toggle({
      ...ui.TOGGLE,
      key: "scope",
      on: !!scopeOf(b),
      title: "Find in selection",
      onChange: (on) => {
        if (!b) return;
        const av = fresh.activeView(app);
        const sel = av === null ? null : av.selection();
        if (on && !sel) { fresh.message(app, "Select the text to search in first"); return; }
        if (on && sel != null) setScope(b, sel);
        else clearScope(b);
        void update();
      },
    }, "⊂");
  };
  // While asking: the replace field takes y, n, a, !, q, c and Escape as
  // answers (and types nothing).
  const askKey = (e) => {
    if (!questionIn(buffer())) return false;
    const k = e.key === "Escape" ? "q" : e.key.toLowerCase();
    if (["y", "n", "a", "!", "q", "c"].includes(k)) answer(k);
    return e.key.length === 1 || e.key === "Escape" || e.key === "Enter";
  };

  const renderBar = () => {
    const bar = findBar();
    if (!bar) return;
    const q = questionIn(buffer());
    const count = !query ? "" : error || (matches.length ? `${current + 1} of ${matches.length}${truncated ? "+" : ""}` : "no results");
    bar.render(ui.col(ui.BOX, [
      ui.row({ ...ui.BOX, class: "ui-bar" }, [
        ui.input({
          ...ui.INPUT,
          key: "find",
          value: query,
          placeholder: "Find",
          grow: true,
          onInput: (q) => { query = q; void update(); },
          onEnter: (_q, e) => { go(e.shiftKey ? -1 : 1); },
          onKey: (e) => { if (e.key !== "Escape") return false; close(); return true; },
        }),
        ...toggles(() => { void update(); }),
        scopeToggle(),
        ui.text({ ...ui.TEXT, dim: true }, count),
        ui.button({ ...ui.BUTTON, title: "Previous (Shift+Enter)", onClick: () => { go(-1); } }, "↑"),
        ui.button({ ...ui.BUTTON, title: "Next (Enter)", onClick: () => { go(1); } }, "↓"),
        ui.button({ ...ui.BUTTON, title: "Toggle replace", onClick: () => { showReplace = !showReplace; renderBar(); } }, "⇄"),
        ui.button({ ...ui.BUTTON, title: "Close (Esc)", onClick: () => { close(); } }, "×"),
      ]),
      ...(showReplace ? [ui.row({ ...ui.BOX, class: "ui-bar" }, [
        ui.input({
          ...ui.INPUT,
          key: "replace",
          value: replacement,
          placeholder: q ? "y n a q" : "Replace",
          grow: true,
          onInput: (r) => { if (!q) replacement = r; },
          onEnter: () => { if (q) return; if (confirmEach) startAsking(); else replaceOne(); },
          onKey: (e) => { if (askKey(e)) return true; if (e.key !== "Escape") return false; close(); return true; },
        }),
        ui.toggle({ ...ui.TOGGLE, key: "ask", on: confirmEach, title: "Ask at each match (Query Replace): y, n, a, q", onChange: (on) => { confirmEach = on; renderBar(); } }, "?"),
        ui.button({ ...ui.BUTTON, onClick: () => (confirmEach ? startAsking() : replaceOne()), disabled: !!q }, confirmEach ? "Replace…" : "Replace"),
        ui.button({ ...ui.BUTTON, onClick: () => { replaceAll(); }, disabled: !matches.length || !!q }, "Replace All"),
      ])] : []),
      ...(q ? [ui.row({ ...ui.BOX, class: "search-ask ui-bar" }, [
        ui.text(ui.TEXT, `Replace with “${shown}”?`),
        ui.button({ ...ui.BUTTON, title: "Replace this one (y)", onClick: () => answer("y") }, "Yes  y"),
        ui.button({ ...ui.BUTTON, title: "Skip this one (n)", onClick: () => answer("n") }, "No  n"),
        ui.button({ ...ui.BUTTON, title: "Replace this and the rest (a, !)", onClick: () => answer("a") }, "All  a"),
        ui.button({ ...ui.BUTTON, title: "Stop (q, c, Esc)", onClick: () => answer("q") }, "Quit  q"),
        ui.text({ ...ui.TEXT, dim: true }, `${q.done} replaced`),
      ])] : []),
    ]));
  };

  // The bar: a selection of one line is the query; one of several lines
  // (or `inSelection`) is the range searched. `ask`: a replacement asks at
  // each match.
  const open = (replace, { inSelection, ask }) => {
    const v = fresh.activeView(app);
    const b = buffer();
    const sel = v === null ? null : v.selection();
    const t = v !== null && sel !== null && v.buffer.whole() ? v.buffer.text(sel.start, sel.end) : null;
    if (b) {
      if (sel != null && (inSelection || (t != null && t.includes("\n")))) setScope(b, sel);
      else clearScope(b);
    }
    if (t != null && !t.includes("\n") && scopeOf(b) == null) query = t;
    showReplace = replace;
    confirmEach = ask;
    asking.clear();
    const bar = fresh.panel(app, { id: "find", title: "Find", place: "bar", onClose: () => { asking.clear(); const ab = buffer(); if (ab) { deco(ab).clear(); clearScope(ab); } } });
    void update();
    bar.focus(replace && query ? "replace" : "find");
  };
  const close = () => { const bar = findBar(); if (bar) bar.close(); };

  // Find Selection Next / Previous: the selection (or the word at the
  // cursor) is the query, searched as it is written; its matches are
  // marked until Escape.
  const findSelection = async (dir) => {
    const v = fresh.activeView(app);
    const b = buffer();
    if (!v || !b) return;
    const sel = v.selection();
    const at = matches[current];
    const onMatch = sel != null && at != null && sel.start === at.pos && sel.end === at.pos + at.len;
    if (!onMatch) {
      const word = sel ?? fresh.wordAt(app, b, v.cursor());
      const t = word === null ? null : b.text(word.start, word.end);
      if (word === null || t === null || t.includes("\n")) { fresh.message(app, "Select the text to find first"); return; }
      query = opts.regex ? t.replace(/[.*+?^${}()|[\]\\]/g, "\\$&") : t;
      if (findBar()) clearScope(b);
      if (sel == null) await v.select(word.start, word.end, { center: false });
      await update();
    }
    await go(dir);
  };
  fresh.register(app, "search.find", { title: "Find…", hidden: false, run: () => open(false, { inSelection: false, ask: false }) });
  fresh.register(app, "search.replace", { title: "Replace…", hidden: false, run: () => open(true, { inSelection: false, ask: false }) });
  fresh.register(app, "search.findInSelection", { title: "Find in Selection…", hidden: false, run: () => open(false, { inSelection: true, ask: false }) });
  fresh.register(app, "search.queryReplace", { title: "Query Replace…", hidden: false, run: () => open(true, { inSelection: false, ask: true }) });
  fresh.register(app, "search.findNext", { title: "Find Next", hidden: false, run: () => go(1) });
  fresh.register(app, "search.findPrevious", { title: "Find Previous", hidden: false, run: () => go(-1) });
  fresh.register(app, "search.findSelectionNext", { title: "Find Selection Next", hidden: false, run: () => findSelection(1) });
  fresh.register(app, "search.findSelectionPrevious", { title: "Find Selection Previous", hidden: false, run: () => findSelection(-1) });
  fresh.register(app, "search.clear", { title: "Clear Search Highlights", hidden: false, run: () => clearMarks() });
  // The search commands have the editor's keys (`search`, `replace`,
  // `find_next`, … : keymap.js).
  // The marks of a search made without the bar go with Escape.
  const clearMarks = () => { const b = buffer(); matches = []; current = -1; nav(); if (b) { deco(b).clear(); b.render(); } };
  fresh.onBuffer(app, "buffer.changed", (b) => { const a = buffer(); if (findBar() != null && a != null && b.id === a.id) void update(); });
  fresh.onBuffer(app, "buffer.activated", (_b) => { if (findBar()) void update(); });
  fresh.on(app, "escape", () => { if (findBar()) close(); else clearMarks(); });
}
