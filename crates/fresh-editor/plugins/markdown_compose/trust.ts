/**
 * The notice at the top of a composed document whose blocks are shown as
 * their text because a program can't draw them. It says one of two things:
 *
 *   * The folder isn't trusted: no program draws or checks a block until
 *     the user trusts the folder themselves. The frame names the programs
 *     that wait, with a link that opens Workspace Trust.
 *   * The folder is trusted, but a language's programs are not installed
 *     (none of its tools could be run). The frame names the programs, with
 *     a link that opens the install help (see `install.ts`).
 *
 * One notice says so for the whole document, in either dialect, rather
 * than one under each block. Beside its link, a second one puts it away:
 * "Dismiss" takes the trust notice off the document until it is opened
 * again, "Don't show again" stops the notice naming those programs (as the
 * install help's row does). "Markdown: Hide Document Notice" does the same
 * from the keyboard. What its blocks are is read from the whole
 * text (the dialect's `drawnLanguages`), since the lines a batch draws are
 * only some of the document.
 */

import type { Dialect } from "./types.ts";

/** The virtual lines' namespace. */
const TRUST_NS = "md-trust";

/** The notice's links, in the user's language: the one that opens
 * Workspace Trust (named as the command palette names it) or the install
 * help, and the one that puts the notice away ("Dismiss" for the trust
 * notice, "Don't show again" for the install notice). A click is read from
 * the screen, against the words drawn. */
function noticeLinks(kind: "trust" | "install"): [string, string] {
  const editor = getEditor();
  return kind === "trust"
    ? [editor.t("notice.trust_link"), editor.t("notice.dismiss")]
    : [editor.t("notice.install_link"), editor.t("notice.hide")];
}

/** How long typing settles before the document is read again. */
const TRUST_READ_SETTLE_MS = 400;

/** One virtual line of the notice, styled. */
export interface NoticeLine {
  text: string;
  options: Record<string, unknown>;
}

/** What the notice asks of the compose plugin. */
export interface TrustHost {
  dialectOf(bufferId: number): Dialect;
  /** Whether a buffer is composed in some split: only then is it read. */
  isComposing(bufferId: number): boolean;
  /** The most of a buffer read. */
  byteLimit(): number;
  /** Whether tools may run on this folder's documents. */
  toolsMayRun(): boolean;
  /** The program that would draw or check `lang` in a trusted folder, by
   * its name, or null when none would. */
  waitingCommand(lang: string): string | null;
  /** In a trusted folder: the programs, by name, that `lang` has none of
   * its tools for because they could not be run (not installed), less the
   * ones the user asked not to be told about. Empty when `lang` is drawn. */
  missingCommands(lang: string): string[];
  /** Find out which of the programs `langs` would use are installed (the
   * notice is redrawn once that's known). */
  probe(langs: string[]): Promise<void>;
  /** Open the install help for a buffer's missing programs. */
  openInstallHelp(bufferId: number): void;
  /** Stop the notice naming these programs, in every document. */
  hidePrograms(programs: string[]): void;
  /** A frame as wide as a page `measure` columns wide, titled `label`, with
   * `text` wrapped in it and then `links` on a row of their own, each shown
   * as a link. */
  frame(measure: number, label: string, text: string, links: string[]): NoticeLine[];
}

export interface TrustNotice {
  /** Read a buffer's text again for its blocks' languages, and redraw on a change. */
  refresh(bufferId: number): Promise<void>;
  /** After an edit: read again once typing settles. */
  afterEdit(bufferId: number): Promise<void>;
  /** Draw the notice above the buffer's first line, or take it away, for
   * a batch that starts there. */
  draw(bufferId: number, measure: number): void;
  /** A click: on the notice's links, open Workspace Trust or the install
   * help, or put the notice away. */
  click(ev: MouseClickHookArgs): Promise<void>;
  /** Put a buffer's notice away, as its "Dismiss" or "Don't show again"
   * does; false when it shows none. */
  hide(bufferId: number): boolean;
  /** Take the notice off a buffer no longer composed. */
  clear(bufferId: number): void;
  /** Forget a buffer (closed). */
  forget(bufferId: number): void;
  /** The languages of a buffer's blocks, as last read. */
  languagesOf(bufferId: number): string[];
}

export function createTrustNotice(host: TrustHost): TrustNotice {
  // The languages a buffer's blocks are in, as last read, joined.
  const languages = new Map<number, string>();
  const edits = new Map<number, number>();
  const shown = new Set<number>();

  async function refresh(bufferId: number): Promise<void> {
    const editor = getEditor();
    try {
      // Compose is turned on by a command, which the editor's state shows
      // only once it has run: asked right after the call that turned it on,
      // the buffer would not be composed yet.
      await editor.flush();
      if (!editor.getBufferInfo(bufferId) || !host.isComposing(bufferId)) return;
      const text = await editor.getBufferText(bufferId, 0, host.byteLimit());
      const langs = host.dialectOf(bufferId).drawnLanguages(text);
      const read = langs.join(" ");
      const changed = languages.get(bufferId) !== read;
      languages.set(bufferId, read);
      if (changed) editor.refreshLines(bufferId);
      // Which of their programs are installed: the probe redraws what it
      // finds missing.
      if (host.toolsMayRun()) await host.probe(langs);
    } catch (e) {
      editor.debug(`Blocks waiting for trust not read for buffer ${bufferId}: ${e}`);
    }
  }

  function languagesOf(bufferId: number): string[] {
    return (languages.get(bufferId) ?? "").split(" ").filter((l) => l !== "");
  }

  /** What the notice says for a buffer, if anything: the programs that
   * wait for trust, or, in a trusted folder, the programs not installed
   * and the languages shown as written for want of them, each once. */
  function waiting(bufferId: number): { trust: boolean; commands: string[]; langs: string[] } {
    const langs = languagesOf(bufferId);
    if (!host.toolsMayRun()) {
      const commands = langs.map((lang) => host.waitingCommand(lang)).filter((c): c is string => c !== null);
      return { trust: true, commands: [...new Set(commands)], langs: [] };
    }
    const commands: string[] = [];
    const missing: string[] = [];
    for (const lang of langs) {
      const these = host.missingCommands(lang);
      if (these.length === 0) continue;
      missing.push(lang);
      commands.push(...these);
    }
    return { trust: false, commands: [...new Set(commands)], langs: missing };
  }

  /** Which notice is on a buffer, and the programs it names, for a click. */
  const shownKind = new Map<number, "trust" | "install">();
  const shownCommands = new Map<number, string[]>();
  /** The links as drawn, in the language of the time. */
  const shownLinks = new Map<number, [string, string]>();
  /** Buffers whose trust notice was dismissed: off until they're opened again. */
  const dismissed = new Set<number>();

  function hide(bufferId: number): boolean {
    const kind = shownKind.get(bufferId);
    if (kind === "trust") dismissed.add(bufferId);
    else if (kind === "install") host.hidePrograms(shownCommands.get(bufferId) ?? []);
    else return false;
    getEditor().refreshLines(bufferId);
    return true;
  }

  return {
    refresh,
    async afterEdit(bufferId) {
      if (!languages.has(bufferId)) return;
      const edit = (edits.get(bufferId) ?? 0) + 1;
      edits.set(bufferId, edit);
      await getEditor().delay(TRUST_READ_SETTLE_MS);
      if (edits.get(bufferId) !== edit) return;
      await refresh(bufferId);
    },
    draw(bufferId, measure) {
      const editor = getEditor();
      editor.clearVirtualLinesInRange(bufferId, TRUST_NS, 0, 1);
      shown.delete(bufferId);
      shownKind.delete(bufferId);
      // Drawn before the buffer was read (or the read found it not composed
      // yet): read it now; the notice comes with the redraw.
      if (!languages.has(bufferId)) void refresh(bufferId);
      const { trust, commands, langs } = waiting(bufferId);
      if (commands.length === 0 || (trust && dismissed.has(bufferId))) return;
      const links = noticeLinks(trust ? "trust" : "install");
      const text = trust ? editor.t("trust.notice") : editor.t("install.notice", { langs: langs.join(", ") });
      const frame = host.frame(measure, commands.join(", "), text, links);
      const lines = [...frame, { text: "", options: {} }];
      lines.forEach(({ text, options }, i) => {
        editor.addVirtualLine(bufferId, 0, text, options, true, TRUST_NS, i - lines.length);
      });
      shown.add(bufferId);
      shownKind.set(bufferId, trust ? "trust" : "install");
      shownCommands.set(bufferId, commands);
      shownLinks.set(bufferId, links);
    },
    async click(ev) {
      if (ev.button !== "left" || ev.modifiers !== "" || ev.buffer_id === null) return;
      if (!shown.has(ev.buffer_id)) return;
      // The notice is no text of the buffer's: what was clicked is read from
      // the screen, a row the buffer has no text on with the link under the
      // pointer. A client that can't say what its screen shows, or has no
      // trust dialog, leaves the click as it was.
      const editor = getEditor();
      try {
        const pane = await editor.getRenderedRows();
        if (!pane || pane.bufferId !== ev.buffer_id) return;
        const row = pane.rows[ev.row - ev.content_y];
        if (!row || row.sourceByte !== null) return;
        const kind = shownKind.get(ev.buffer_id);
        const links = shownLinks.get(ev.buffer_id);
        if (!kind || !links) return;
        const col = ev.column - ev.content_x;
        if (linkAt(row.cells, col, links[0])) {
          if (kind === "trust") editor.executeAction("workspace_trust_prompt");
          else host.openInstallHelp(ev.buffer_id);
        } else if (linkAt(row.cells, col, links[1])) {
          hide(ev.buffer_id);
        }
      } catch (e) {
        editor.debug(`A click on the notice not read: ${e}`);
      }
    },
    clear(bufferId) {
      getEditor().clearVirtualTextNamespace(bufferId, TRUST_NS);
      shown.delete(bufferId);
      shownKind.delete(bufferId);
      shownCommands.delete(bufferId);
      shownLinks.delete(bufferId);
      languages.delete(bufferId);
    },
    forget(bufferId) {
      shown.delete(bufferId);
      shownKind.delete(bufferId);
      shownCommands.delete(bufferId);
      shownLinks.delete(bufferId);
      dismissed.delete(bufferId);
      languages.delete(bufferId);
      edits.delete(bufferId);
    },
    hide,
    languagesOf,
  };
}

/** Whether column `col` of a row is on `link`, where the row shows it. A
 * double-width character (a translated link's, in Japanese say) is in the
 * first of its two cells, the second one empty: a column on either is on it. */
export function linkAt(cells: { ch: string }[], col: number, link: string): boolean {
  // The characters drawn, each with the columns it covers.
  const drawn: { ch: string; start: number; end: number }[] = [];
  cells.forEach((cell, i) => {
    if (cell.ch !== "") drawn.push({ ch: cell.ch, start: i, end: i + 1 });
    else if (drawn.length > 0) drawn[drawn.length - 1].end = i + 1;
  });
  const chars = [...link];
  for (let i = 0; i + chars.length <= drawn.length; i++) {
    if (chars.every((ch, k) => drawn[i + k].ch === ch)) {
      return col >= drawn[i].start && col < drawn[i + chars.length - 1].end;
    }
  }
  return false;
}
