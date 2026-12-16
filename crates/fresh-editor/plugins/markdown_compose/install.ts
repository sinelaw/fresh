/**
 * Where to get the programs the built-in renderer tools run: each one's
 * official site, which says how to install it on every system. A program a
 * user's own tool runs, not listed here, is named with the plain advice to
 * put it on the PATH.
 *
 * A composed document's notice names the programs its blocks need that
 * could not be run; its "Install help…" button, and the command
 * "Markdown: Install Help for Renderers", open a popup with a row per
 * program showing its site, which copies the link when chosen.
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

/** The popup's rows for `needed`: a row per program, `site:<n>` copying
 * `sites[n]` for a program with a known site, `unknown:<name>` for one
 * without (`notOnPath` is how that row says so). */
export function installRows(needed: Needed[], notOnPath: string): { rows: InstallRow[]; sites: string[] } {
  const rows: InstallRow[] = [];
  const sites: string[] = [];
  for (const { program } of needed) {
    const site = programSite(program);
    if (site) {
      rows.push({ id: `site:${sites.length}`, label: `${program} - ${site}` });
      sites.push(site);
    } else {
      rows.push({ id: `unknown:${program}`, label: `${program} - ${notOnPath}` });
    }
  }
  return { rows, sites };
}
