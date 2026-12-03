// Markdown contents: the active Markdown buffer's headings, in the
// sidebar; click one to go there. (Compose is the editor's own
// markdown_compose plugin, run by editor_plugins.js; this panel stays
// until the editor's markdown_toc runs here.)
//
// A heading is a prose line's: where code fences and tables are comes from
// the syntax engine (the line roles it records as it parses,
// `fresh.lineRoles`), and a line whose roles are not known yet waits for
// them (`onColours`).

import * as fresh from "../js/api.js";
import { listOf } from "../js/api.js";
import * as ui from "../js/ui.js";

/** const isMarkdown: (BufferHandle) => Boolean */
const isMarkdown = (b) => b.language() === "markdown";

// Whether a line is known to be plain prose: in no fence and no table.
/** function prose(r: LineRoles) => Boolean */
function prose(r) { return r.kind === "known" && r.region === "none" && r.table === null; }

/** const HEADING: RegExp */
const HEADING = /^(#{1,6})(\s+)/;

export function activate(app) {
  const later = fresh.debouncer();
  const renderContents = () => {
    const contents = fresh.shown(app, "md-contents");
    if (!contents || !contents.open) return;
    const items = [];
    for (const b of listOf(fresh.activeBuffer(app)).filter(isMarkdown)) {
      for (const L of listOf(b.lines())) {
        const roles = fresh.lineRoles(app, b, 0, L.lines.length);
        L.lines.forEach((t, i) => {
          const m = prose(roles[i]) ? HEADING.exec(t) : null;
          if (m) items.push({ level: m[1].length, text: t.slice(m[0].length).trim(), pos: L.starts[i] });
        });
      }
    }
    contents.render(items.length
      ? ui.list({
        ...ui.listProps("toc", items, (it) => ui.text({ ...ui.TEXT, bold: it.level === 1 }, "  ".repeat(it.level - 1) + it.text)),
        onActivate: (it) => fresh.activeView(app)?.setCursor(it.pos, { center: true }),
        activateOnClick: true,
      })
      : ui.text({ ...ui.TEXT, dim: true }, "No headings"));
  };
  const showContents = () => {
    fresh.panel(app, { id: "md-contents", title: "Contents", place: "sidebar", onClose: null });
    renderContents();
  };
  fresh.onBuffer(app, "buffer.activated", (_b) => { renderContents(); });
  fresh.onBuffer(app, "buffer.changed", (_b) => { later("toc", 300, renderContents); });
  fresh.onColours(app, (_b) => { later("toc", 300, renderContents); });

  fresh.register(app, "markdown.contents", { title: "Markdown: Contents", hidden: false, run: showContents });
}
