/**
 * What to install for a block to be drawn: the programs the built-in
 * renderer tools run, each with what it does, where it comes from and the
 * commands that install it on common systems. A program a user's own tool
 * runs, not listed here, is named with the plain advice to install it.
 *
 * The notice at the top of a composed document names the programs its
 * blocks need that could not be run; its link, and the command
 * "Markdown: Install Help for Renderers", open this help: a popup with a row
 * per program, and for each program a popup whose rows copy a command that
 * installs it to the clipboard. (A popup is a few rows high: the commands
 * for every program at once would not fit.)
 */

/** A command that installs a program, copied by a row of the popup. */
export interface InstallCommand {
  /** Where the command applies, for the row: "Debian/Ubuntu", "macOS". */
  where: string;
  command: string;
}

export interface ProgramHelp {
  /** What the program draws, as a phrase: "Mermaid diagrams, as text". */
  draws: string;
  /** Its home page, for what the commands don't cover. */
  url: string;
  install: InstallCommand[];
}

const TEX_LIVE: InstallCommand[] = [
  // `standalone`, the class a formula is typeset in, is in latex-extra;
  // TikZ in pictures.
  { where: "Debian/Ubuntu", command: "sudo apt install texlive-latex-extra texlive-pictures" },
  { where: "Fedora", command: "sudo dnf install texlive-scheme-medium" },
  { where: "Arch", command: "sudo pacman -S texlive-latexextra texlive-pictures" },
  { where: "macOS", command: "brew install --cask mactex-no-gui" },
];

/** The programs the built-in tools run, by command name. */
export const PROGRAM_HELP: Record<string, ProgramHelp> = {
  termaid: {
    draws: "Mermaid diagrams, as text",
    url: "https://github.com/fasouto/termaid",
    install: [
      { where: "pip", command: "pip install termaid" },
      { where: "pipx", command: "pipx install termaid" },
      { where: "macOS", command: "brew install termaid" },
    ],
  },
  utftex: {
    draws: "math and LaTeX formulas, as text",
    url: "https://github.com/bartp5/libtexprintf",
    install: [
      { where: "Fedora", command: "sudo dnf install libtexprintf-tools" },
      { where: "Arch (AUR)", command: "yay -S libtexprintf-git" },
    ],
  },
  pdflatex: {
    draws: "LaTeX formulas and TikZ figures, as pictures (TeX Live or MiKTeX)",
    url: "https://tug.org/texlive/",
    install: TEX_LIVE,
  },
  pdftocairo: {
    draws: "the page TeX typesets, turned into a picture (Poppler)",
    url: "https://poppler.freedesktop.org/",
    install: [
      { where: "Debian/Ubuntu", command: "sudo apt install poppler-utils" },
      { where: "Fedora", command: "sudo dnf install poppler-utils" },
      { where: "Arch", command: "sudo pacman -S poppler" },
      { where: "macOS", command: "brew install poppler" },
    ],
  },
  typst: {
    draws: "Typst markup and math, as pictures (0.13 or later)",
    url: "https://github.com/typst/typst",
    install: [
      { where: "Cargo", command: "cargo install --locked typst-cli" },
      { where: "macOS", command: "brew install typst" },
      { where: "Arch", command: "sudo pacman -S typst" },
      { where: "Windows", command: "winget install --id Typst.Typst" },
    ],
  },
  lean: {
    draws: "Lean 4 blocks, checked (installed with elan)",
    url: "https://lean-lang.org/install",
    install: [
      {
        where: "Linux/macOS",
        command: "curl https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh -sSf | sh",
      },
    ],
  },
  lilypond: {
    draws: "LilyPond and ABC music, engraved (2.24 or later)",
    url: "https://lilypond.org/download.html",
    install: [
      { where: "Debian/Ubuntu", command: "sudo apt install lilypond" },
      { where: "Fedora", command: "sudo dnf install lilypond" },
      { where: "Arch", command: "sudo pacman -S lilypond" },
      { where: "macOS", command: "brew install lilypond" },
    ],
  },
  kitten: {
    draws: "images Fresh doesn't read itself (comes with kitty)",
    url: "https://sw.kovidgoyal.net/kitty/binary/",
    install: [
      { where: "Linux/macOS", command: "curl -L https://sw.kovidgoyal.net/kitty/installer.sh | sh /dev/stdin" },
      { where: "macOS", command: "brew install --cask kitty" },
    ],
  },
};

/** The help for a program, by its command (a path's last part names it). */
export function programHelp(command: string): ProgramHelp | null {
  const name = (command.split(/[\\/]/).pop() ?? "").replace(/\.exe$/i, "");
  return Object.prototype.hasOwnProperty.call(PROGRAM_HELP, name) ? PROGRAM_HELP[name] : null;
}

/** One program to install: its name, and the languages that wait for it. */
export interface Needed {
  program: string;
  languages: string[];
}

/** An action of an install popup. */
export interface InstallAction {
  id: string;
  label: string;
}

/** The popup for one program: what it draws and for which languages, with
 * rows `copy:<n>` that copy `copies[n]` (an install command, then its home
 * page). A program with no help here is named with the plain advice. */
export function programPopup(needed: Needed): {
  message: string;
  actions: InstallAction[];
  copies: string[];
} {
  const help = programHelp(needed.program);
  const actions: InstallAction[] = [];
  const copies: string[] = [];
  const copy = (label: string, value: string) => {
    actions.push({ id: `copy:${copies.length}`, label });
    copies.push(value);
  };
  const blocks = needed.languages.length > 0 ? ` Needed for: ${needed.languages.join(", ")}.` : "";
  if (!help) {
    return {
      message:
        `${needed.program} was not found.${blocks} Install it so it is on your PATH, or give its full path ` +
        "as the tool's command in the renderer_tools setting.",
      actions,
      copies,
    };
  }
  for (const step of help.install) copy(`Copy (${step.where}): ${step.command}`, step.command);
  copy(`Copy: ${help.url}`, help.url);
  return { message: `Draws ${help.draws}.${blocks}`, actions, copies };
}
