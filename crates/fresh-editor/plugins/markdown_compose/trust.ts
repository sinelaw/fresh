/**
 * The notice that a composed document's blocks are shown as their text
 * because a program can't draw them: a popup in the bottom-right corner,
 * shown with the document (wherever it is scrolled to). It says one of
 * two things:
 *
 *   * The folder isn't trusted: no program draws or checks a block until
 *     the user trusts the folder themselves. The popup names the programs
 *     that wait, with a button that opens Workspace Trust.
 *   * The folder is trusted, but a language's programs are not installed
 *     (none of its tools could be run). The popup names the programs, with
 *     a button that opens the install help (see `install.ts`).
 *
 * One popup says so for the whole document, in either dialect, rather
 * than one under each block. Beside its first button, "Don't show again"
 * stops the install notice naming those programs (as the install help's
 * row does), and "Dismiss" (or Esc) puts the popup away until what it says
 * changes, or the trust notice until the document is opened again. It pops
 * up when what it says changes, not each time the document is drawn, and
 * without the keyboard: typing goes on into the document (the popup-focus
 * key gives it the keyboard). It closes by itself once there's nothing to
 * say: the programs installed, or the folder trusted. What
 * its blocks are is read from the whole text (the dialect's
 * `drawnLanguages`), since the lines a batch draws are only some of the
 * document.
 */

import type { Dialect } from "./types.ts";

/** A popup's id, for its answer (`action_popup_result`) and to close it:
 * each buffer's its own, so closing one leaves the others', and each
 * showing its own, so an answer to a notice since shown again applies to
 * what the user read, not to what it says now. */
const NOTICE_POPUP_ID = "markdown-compose-notice:";
let showings = 0;
function nextPopupId(bufferId: number): string {
  showings += 1;
  return `${NOTICE_POPUP_ID}${bufferId}:${showings}`;
}

/** The popup's width in columns: narrow, in the corner, its text wrapped. */
const NOTICE_WIDTH = 44;
/** Columns of the notice's top row its title may take: the rest is its
 * frame's, with the popup-focus key's hint and the close button. */
const NOTICE_TITLE_WIDTH = NOTICE_WIDTH - 24;

/** `names` joined with ", ", as many as fit `width` columns, the rest said
 * by "…" (the install help lists them all). */
export function fitList(names: string[], width: number): string {
  let out = "";
  for (let i = 0; i < names.length; i++) {
    const next = out === "" ? names[i] : `${out}, ${names[i]}`;
    const more = i < names.length - 1 ? ", …" : "";
    if (next.length + more.length > width) return out === "" ? `${names[i].slice(0, Math.max(1, width - 1))}…` : `${out}, …`;
    out = next;
  }
  return out;
}

/** How long typing settles before the document is read again. */
const TRUST_READ_SETTLE_MS = 400;

/** What the notice asks of the compose plugin. */
export interface TrustHost {
  dialectOf(bufferId: number): Dialect;
  /** Whether a buffer is composed in some split: only then is it read. */
  isComposing(bufferId: number): boolean;
  /** The most of a buffer read. */
  byteLimit(): number;
  /** Whether tools may run on a buffer's document: its project is trusted. */
  toolsMayRun(bufferId: number): boolean;
  /** The program that would draw or check `lang` in a trusted folder, by
   * its name, or null when none would. */
  waitingCommand(bufferId: number, lang: string): string | null;
  /** In a trusted folder: the programs, by name, that `lang` has none of
   * its tools for because they could not be run (not installed), less the
   * ones the user asked not to be told about. Empty when `lang` is drawn. */
  missingCommands(bufferId: number, lang: string): string[];
  /** Find out which of the programs `langs` would use are installed (the
   * notice is shown again once that's known). */
  probe(langs: string[]): Promise<void>;
  /** Open the install help for a buffer's missing programs. */
  openInstallHelp(bufferId: number): void;
  /** Stop the notice naming these programs, in every document. */
  hidePrograms(programs: string[]): void;
}

export interface TrustNotice {
  /** Read a buffer's text again for its blocks' languages, and show the
   * notice when what it says changed. */
  refresh(bufferId: number): Promise<void>;
  /** After an edit: read again once typing settles. */
  afterEdit(bufferId: number): Promise<void>;
  /** A composed buffer was drawn: read it if it hasn't been yet. */
  drawn(bufferId: number): void;
  /** Show a buffer's notice if what it says changed since it was last
   * shown (a program found missing, or named again). */
  update(bufferId: number): void;
  /** The user's answer to the popup. */
  answer(popupId: string, actionId: string): void;
  /** Take the notice off a buffer no longer composed: composed again, it
   * shows again. */
  clear(bufferId: number): void;
  /** Forget a buffer (closed). */
  forget(bufferId: number): void;
  /** The languages of a buffer's blocks, as last read. */
  languagesOf(bufferId: number): string[];
}

/** What a notice says: for the folder's trust or for programs to install. */
interface Said {
  trust: boolean;
  commands: string[];
  langs: string[];
}

export function createTrustNotice(host: TrustHost): TrustNotice {
  // The languages a buffer's blocks are in, as last read, joined.
  const languages = new Map<number, string>();
  const edits = new Map<number, number>();
  /** Buffers being read, so a read isn't started again meanwhile. */
  const reading = new Set<number>();
  /** What each buffer's notice last said, as a key: shown again only when
   * that changes. */
  const shownKey = new Map<number, string>();
  /** The id of each buffer's popup that is up. */
  const shownId = new Map<number, string>();
  /** What each popup shown said, by its id, until its answer: one shown
   * again is answered for what it said when the user read it. */
  const open = new Map<string, { bufferId: number; said: Said }>();
  /** Buffers whose trust notice was dismissed: off until they're opened again. */
  const dismissed = new Set<number>();

  async function refresh(bufferId: number): Promise<void> {
    const editor = getEditor();
    reading.add(bufferId);
    try {
      // Compose is turned on by a command, which the editor's state shows
      // only once it has run: asked right after the call that turned it on,
      // the buffer would not be composed yet.
      await editor.flush();
      if (!editor.getBufferInfo(bufferId) || !host.isComposing(bufferId)) return;
      const text = await editor.getBufferText(bufferId, 0, host.byteLimit());
      const langs = host.dialectOf(bufferId).drawnLanguages(text);
      languages.set(bufferId, langs.join(" "));
      // Which of their programs are installed: what's found missing is
      // shown once known.
      if (host.toolsMayRun(bufferId)) await host.probe(langs);
      update(bufferId);
    } catch (e) {
      editor.debug(`Blocks waiting for trust not read for buffer ${bufferId}: ${e}`);
    } finally {
      reading.delete(bufferId);
    }
  }

  function languagesOf(bufferId: number): string[] {
    return (languages.get(bufferId) ?? "").split(" ").filter((l) => l !== "");
  }

  /** What the notice says for a buffer, if anything: the programs that
   * wait for trust, or, in a trusted folder, the programs not installed
   * and the languages shown as written for want of them, each once. */
  function waiting(bufferId: number): Said {
    const langs = languagesOf(bufferId);
    if (!host.toolsMayRun(bufferId)) {
      const commands = langs.map((lang) => host.waitingCommand(bufferId, lang)).filter((c): c is string => c !== null);
      return { trust: true, commands: [...new Set(commands)], langs: [] };
    }
    const commands: string[] = [];
    const missing: string[] = [];
    for (const lang of langs) {
      const these = host.missingCommands(bufferId, lang);
      if (these.length === 0) continue;
      missing.push(lang);
      commands.push(...these);
    }
    return { trust: false, commands: [...new Set(commands)], langs: missing };
  }

  function update(bufferId: number): void {
    const editor = getEditor();
    if (!languages.has(bufferId) || !editor.getBufferInfo(bufferId) || !host.isComposing(bufferId)) return;
    const said = waiting(bufferId);
    if (said.commands.length === 0 || (said.trust && dismissed.has(bufferId))) {
      // Nothing to say: the popup goes, and the next thing it has to say
      // pops up.
      close(bufferId);
      return;
    }
    const key = `${said.trust ? "trust" : "install"}:${said.commands.join(",")}:${said.langs.join(",")}`;
    if (shownKey.get(bufferId) === key) return;
    shownKey.set(bufferId, key);
    const actions = said.trust
      ? [
          { id: "trust", label: editor.t("notice.trust_link") },
          { id: "dismiss", label: editor.t("notice.dismiss") },
        ]
      : [
          { id: "install", label: editor.t("notice.install_link") },
          { id: "hide", label: editor.t("notice.hide") },
          { id: "dismiss", label: editor.t("notice.dismiss") },
        ];
    // The notice shown before goes: this one takes its place. What it said
    // stays in `open`, for an answer already on its way.
    const before = shownId.get(bufferId);
    if (before !== undefined) editor.closeActionPopup(before);
    const id = nextPopupId(bufferId);
    shownId.set(bufferId, id);
    open.set(id, { bufferId, said });
    editor.showActionPopup({
      id,
      title: fitList(said.commands, NOTICE_TITLE_WIDTH),
      message: said.trust ? editor.t("trust.notice") : editor.t("install.notice", { langs: said.langs.join(", ") }),
      actions,
      buffer_id: bufferId,
      focus: false,
      width: NOTICE_WIDTH,
    });
  }

  /** Take a buffer's popup away, if it shows one (closing one the user's
   * answer already took down does nothing). */
  function close(bufferId: number): void {
    shownKey.delete(bufferId);
    const id = shownId.get(bufferId);
    if (id === undefined) return;
    shownId.delete(bufferId);
    open.delete(id);
    getEditor().closeActionPopup(id);
  }

  function answer(id: string, actionId: string): void {
    const shown = open.get(id);
    if (!shown) return;
    open.delete(id);
    const { bufferId, said } = shown;
    if (actionId === "trust") getEditor().executeAction("workspace_trust_prompt");
    else if (actionId === "install") host.openInstallHelp(bufferId);
    else if (actionId === "hide") host.hidePrograms(said.commands);
    else if (said.trust) dismissed.add(bufferId); // "dismiss", or Esc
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
    drawn(bufferId) {
      if (!languages.has(bufferId) && !reading.has(bufferId)) void refresh(bufferId);
    },
    update,
    answer,
    clear(bufferId) {
      close(bufferId);
      languages.delete(bufferId);
    },
    forget(bufferId) {
      shownKey.delete(bufferId);
      dismissed.delete(bufferId);
      languages.delete(bufferId);
      edits.delete(bufferId);
      shownId.delete(bufferId);
      for (const [id, shown] of open) if (shown.bufferId === bufferId) open.delete(id);
    },
    languagesOf,
  };
}
