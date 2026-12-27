/**
 * Where to get the programs the built-in renderer tools run, and the one
 * Check Spelling does (`spell_check.ts`): each one's official site, which says how to install it on every system. A program a
 * user's own tool runs, not listed here, is named with the plain advice to
 * put it on the PATH.
 *
 * A composed document's notice names the programs its blocks need that
 * could not be run; its "Install help…" button, and the command
 * "Markdown: Install Help for Renderers", open a popup with a row per
 * program showing its site, which copies the link when chosen, and under
 * it the command that probably installs it on this computer
 * (`install_methods.ts`), labelled a guess, which types the command into a
 * new terminal without running it.
 */

/** The official site of each program the built-in tools run, by command name. */
export const PROGRAM_SITES: Record<string, string> = {
  termaid: "https://github.com/fasouto/termaid",
  utftex: "https://github.com/bartp5/libtexprintf",
  pdflatex: "https://tug.org/texlive/",
  pdftocairo: "https://poppler.freedesktop.org/",
  typst: "https://github.com/typst/typst",
  lean: "https://lean-lang.org/install",
  lilypond: "https://lilypond.org/download.html",
  kitten: "https://sw.kovidgoyal.net/kitty/",
  "harper-ls": "https://writewithharper.com/docs/integrations/language-server",
};

/** A program's name, by its command (a path's last part names it). */
export function programName(command: string): string {
  return (command.split(/[\\/]/).pop() ?? "").replace(/\.exe$/i, "");
}

/** The site of a program, by its command; null for one Fresh doesn't know. */
export function programSite(command: string): string | null {
  const name = programName(command);
  return Object.prototype.hasOwnProperty.call(PROGRAM_SITES, name) ? PROGRAM_SITES[name] : null;
}

/** One program to install: its name, and the languages that wait for it. */
export interface Needed {
  program: string;
  languages: string[];
}

/** A row of the install popup. */
export interface InstallRow {
  id: string;
  label: string;
}

/** How the popup's rows read, in the user's language. */
export interface InstallLabels {
  /** A row copying a program's site. */
  copyUrl(program: string, url: string): string;
  /** A row with a program's probable install command, labelled a guess. */
  maybe(program: string, command: string): string;
  /** What a program Fresh doesn't know is: not on the PATH. */
  notOnPath: string;
}

/** The popup's rows for `needed`: per program with a known site,
 * `copy:<n>`, which copies `texts[n]`, its site; then, when `commandFor`
 * has one for it, `type:<n>`, the command that probably installs it here
 * (`texts[n]`), to be typed into a terminal; `unknown:<name>` for a program
 * Fresh doesn't know. */
export function installRows(
  needed: Needed[],
  labels: InstallLabels,
  commandFor: (program: string) => string | null = () => null,
): { rows: InstallRow[]; texts: string[] } {
  const rows: InstallRow[] = [];
  const texts: string[] = [];
  const row = (kind: "copy" | "type", label: string, text: string) => {
    rows.push({ id: `${kind}:${texts.length}`, label });
    texts.push(text);
  };
  for (const { program } of needed) {
    const site = programSite(program);
    if (site) {
      row("copy", labels.copyUrl(program, site), site);
      const command = commandFor(programName(program));
      if (command) row("type", labels.maybe(program, command), command);
    } else {
      rows.push({ id: `unknown:${program}`, label: `${program} - ${labels.notOnPath}` });
    }
  }
  return { rows, texts };
}
