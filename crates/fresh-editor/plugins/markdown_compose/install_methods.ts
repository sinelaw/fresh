/**
 * How the programs the built-in renderer tools run are probably installed
 * on this computer: a single command per program and platform, shown in the
 * install help beside the program's site (`install.ts`) as a guess. Choosing
 * it types the command into a terminal on this computer, without running it:
 * the user reads it and presses Enter.
 *
 * The programs run where the editor runs (`spawnHostProcess`), whatever the
 * window's authority: a devcontainer or SSH window still draws its blocks
 * with this computer's programs. So the platform is this computer's: its OS
 * as the editor reports it, and on Linux the distribution named by
 * `/etc/os-release` (`ID`, then `ID_LIKE`). When either can't be learned,
 * nothing is suggested. (Harper, which checks spelling, is a language server
 * and runs where the window's files are, so its platform is that machine's.)
 *
 * A method is kept only when it is one command and the package name was
 * checked against the platform's own package index (December 2026); each
 * entry says where. A platform with no such command has no entry, and the
 * row isn't shown: the site says how.
 */

/** The platforms a command is written for. `linux` is any Linux but NixOS
 * whose distribution has no entry (a language's own installer, say); `any`
 * is every platform without an entry of its own. */
export type InstallTarget =
  | "arch"
  | "debian"
  | "fedora"
  | "opensuse"
  | "alpine"
  | "nixos"
  | "macos"
  | "windows"
  | "linux"
  | "any";

/** The computer to install on, as far as the install help needs to know it. */
export interface HostPlatform {
  /** As the editor reports it: "linux", "macos", "windows" or "other". */
  os: string;
  /** On Linux, `ID` then `ID_LIKE` from `/etc/os-release`; empty when unknown. */
  distro: string[];
}

/** A program's install command for each platform that has one. */
export const INSTALL_METHODS: Record<string, Partial<Record<InstallTarget, string>>> = {
  termaid: {
    // Homebrew core formula `termaid` (formulae.brew.sh/api/formula/termaid.json).
    macos: "brew install termaid",
    // PyPI package `termaid` (pypi.org/project/termaid; the README says
    // `pip install termaid`); pipx installs a Python CLI where pip is
    // refused for the system's Python. No distribution packages it.
    any: "pipx install termaid",
  },
  utftex: {
    // Fedora 43 `libtexprintf-tools` owns /usr/bin/utftex (Everything primary.xml).
    fedora: "sudo dnf install libtexprintf-tools",
    // nixpkgs pkgs/by-name/li/libtexprintf: upstream's src/Makefile.am
    // installs utftex as a bin_PROGRAM.
    nixos: "nix-env -iA nixos.libtexprintf",
    // Homebrew core formula `utftex` (formulae.brew.sh/api/formula/utftex.json).
    macos: "brew install utftex",
  },
  pdflatex: {
    // The built-in TeX tools use the standalone class, amsmath, amssymb,
    // array, xcolor and TikZ. Arch: `texlive-latexextra` has standalone.cls
    // and depends on texlive-latexrecommended (xcolor), texlive-pictures
    // (tikz.sty), texlive-latex and texlive-bin (pdflatex), per the
    // archlinux.org package files and dependencies.
    arch: "sudo pacman -S texlive-latexextra",
    // Debian trixie / Ubuntu noble Contents: standalone.cls is in
    // texlive-latex-extra, which depends on -latex-recommended, -pictures
    // and -latex-base (/usr/bin/pdflatex).
    debian: "sudo apt install texlive-latex-extra",
    // Fedora 43 primary.xml: /usr/bin/pdflatex in texlive-latex; the
    // tex(…) provides of standalone.cls, tikz.sty, xcolor.sty, amsmath.sty,
    // amssymb.sty and array.sty name the other packages.
    fedora:
      "sudo dnf install texlive-latex texlive-standalone texlive-pgf texlive-xcolor texlive-amsmath texlive-amsfonts texlive-tools",
    // openSUSE Tumbleweed primary.xml: the same tex(…) provides, and
    // texlive-latex-bin for the pdflatex format and binary.
    opensuse:
      "sudo zypper install texlive-latex-bin texlive-standalone texlive-pgf texlive-xcolor texlive-amsmath texlive-amsfonts texlive-tools",
    // Alpine v3.23 contents: /usr/bin/pdflatex in texlive, standalone.cls in
    // texmf-dist-latexextra, tikz.sty in texmf-dist-pictures, xcolor.sty in
    // texmf-dist-latexrecommended.
    alpine: "sudo apk add texlive texmf-dist-latexextra texmf-dist-latexrecommended texmf-dist-pictures",
    // TeX Live's tlpdb: standalone is only in collection-latexextra, which
    // no scheme but full includes; nixpkgs top-level `texliveFull`.
    nixos: "nix-env -iA nixos.texliveFull",
    // Homebrew core formula `texlive`: all of TeX Live's texmf tree, with
    // bin/pdflatex.
    macos: "brew install texlive",
    // MiKTeX's winget id `MiKTeX.MiKTeX` (MiKTeX docs, winget catalog);
    // MiKTeX fetches standalone and pgf the first time they're used.
    windows: "winget install --id MiKTeX.MiKTeX",
  },
  pdftocairo: {
    // archlinux.org: /usr/bin/pdftocairo in extra/poppler.
    arch: "sudo pacman -S poppler",
    // Debian trixie and Ubuntu noble Contents: utils/poppler-utils.
    debian: "sudo apt install poppler-utils",
    // Fedora 43 primary.xml: /usr/bin/pdftocairo in poppler-utils.
    fedora: "sudo dnf install poppler-utils",
    // openSUSE Tumbleweed primary.xml: /usr/bin/pdftocairo in poppler-tools.
    opensuse: "sudo zypper install poppler-tools",
    // Alpine v3.23 contents: /usr/bin/pdftocairo in poppler-utils (main).
    alpine: "sudo apk add poppler-utils",
    // nixpkgs top-level `poppler-utils` (`poppler_utils` is a removed alias).
    nixos: "nix-env -iA nixos.poppler-utils",
    // Homebrew core formula `poppler`.
    macos: "brew install poppler",
    // Scoop Main bucket `poppler`: bin\pdftocairo.exe is on its bin list.
    windows: "scoop install poppler",
  },
  typst: {
    // archlinux.org: /usr/bin/typst in extra/typst.
    arch: "sudo pacman -S typst",
    // openSUSE Tumbleweed primary.xml: /usr/bin/typst in typst.
    opensuse: "sudo zypper install typst",
    // Alpine v3.23 contents: /usr/bin/typst in typst (community).
    alpine: "sudo apk add typst",
    // nixpkgs pkgs/by-name/ty/typst; Typst's README names the package.
    nixos: "nix-env -iA nixos.typst",
    // Typst's README: `brew install typst`.
    macos: "brew install typst",
    // Typst's README: `winget install --id Typst.Typst`.
    windows: "winget install --id Typst.Typst",
    // Typst's README, for anywhere else (Debian, Ubuntu and Fedora don't
    // package it): `cargo install --locked typst-cli`.
    any: "cargo install --locked typst-cli",
  },
  lean: {
    // nixpkgs pkgs/by-name/el/elan; elan's README: on NixOS use the Nixpkgs
    // elan, which patches the toolchains it downloads.
    nixos: "nix-env -iA nixos.elan",
    // Scoop Main bucket `elan`: runs elan-init -y, which installs the
    // stable toolchain, and puts .elan\bin (lean) on the PATH.
    windows: "scoop install elan",
    // lean-lang.org/install/manual and elan's README: this script installs
    // elan and the stable toolchain on Linux and macOS. (The manual says
    // not to use Debian's `elan` package; Homebrew's elan-init leaves no
    // default toolchain, so `lean` doesn't run.)
    linux: "curl https://elan.lean-lang.org/elan-init.sh -sSf | sh",
    macos: "curl https://elan.lean-lang.org/elan-init.sh -sSf | sh",
  },
  lilypond: {
    // The abc tool runs lilypond too (abc2ly is in the same packages).
    // archlinux.org: /usr/bin/lilypond in extra/lilypond.
    arch: "sudo pacman -S lilypond",
    // Debian trixie (tex/lilypond) and Ubuntu noble (universe/tex/lilypond) Contents.
    debian: "sudo apt install lilypond",
    // Fedora 43 primary.xml: /usr/bin/lilypond in lilypond.
    fedora: "sudo dnf install lilypond",
    // openSUSE Tumbleweed primary.xml: /usr/bin/lilypond in lilypond.
    opensuse: "sudo zypper install lilypond",
    // Alpine v3.23 contents: /usr/bin/lilypond in lilypond (community).
    alpine: "sudo apk add lilypond",
    // nixpkgs pkgs/by-name/li/lilypond.
    nixos: "nix-env -iA nixos.lilypond",
    // Homebrew core formula `lilypond`.
    macos: "brew install lilypond",
    // Scoop Main bucket `lilypond`: bin\lilypond.exe.
    windows: "scoop install lilypond",
  },
  kitten: {
    // archlinux.org: /usr/bin/kitten in extra/kitty.
    arch: "sudo pacman -S kitty",
    // Debian trixie and Ubuntu noble Contents: /usr/bin/kitten in x11/kitty.
    debian: "sudo apt install kitty",
    // Fedora 43 primary.xml: /usr/bin/kitten in kitty-kitten.
    fedora: "sudo dnf install kitty-kitten",
    // openSUSE Tumbleweed primary.xml: /usr/bin/kitten in kitty.
    opensuse: "sudo zypper install kitty",
    // Alpine v3.23 contents: /usr/bin/kitten in kitty-kitten.
    alpine: "sudo apk add kitty-kitten",
    // nixpkgs pkgs/by-name/ki/kitty.
    nixos: "nix-env -iA nixos.kitty",
    // Homebrew cask `kitty`: wraps kitty.app's kitten as bin/kitten.
    macos: "brew install --cask kitty",
    // kitty doesn't run on Windows (Chocolatey's `kitty` is KiTTY, a PuTTY fork).
  },
  "harper-ls": {
    // archlinux.org: /usr/bin/harper-ls in extra/harper.
    arch: "sudo pacman -S harper",
    // nixpkgs pkgs/by-name/ha/harper builds harper-ls.
    nixos: "nix-env -iA nixos.harper",
    // Homebrew core formula `harper`; Harper's site: `brew install harper`.
    macos: "brew install harper",
    // Scoop Main bucket `harper`: harper-ls.exe is on its bin list.
    windows: "scoop install harper",
    // Harper's site, for anywhere else (Debian, Fedora and openSUSE don't
    // package it, and Alpine only in edge's testing repository).
    any: "cargo install harper-ls --locked",
  },
};

/** The distribution `/etc/os-release` describes, as a target. Only a
 * distribution whose package names were checked counts: an `ID_LIKE` of
 * `debian`, `ubuntu` or `arch` (Mint, Pop!_OS, Manjaro, EndeavourOS…) uses
 * the same packages; a `fedora` or `suse` likeness (RHEL, SLES) has other
 * repositories, so only Fedora and openSUSE themselves count. */
export function distroTarget(distro: string[]): InstallTarget | null {
  const [id = "", ...like] = distro;
  if (id === "nixos") return "nixos";
  if (id === "fedora") return "fedora";
  if (id.startsWith("opensuse")) return "opensuse";
  if (id === "alpine") return "alpine";
  for (const name of [id, ...like]) {
    if (name === "arch") return "arch";
    if (name === "debian" || name === "ubuntu") return "debian";
  }
  return null;
}

/** The platforms whose entries apply on `host`, most specific first. */
export function installTargets(host: HostPlatform): InstallTarget[] {
  if (host.os === "macos") return ["macos", "any"];
  if (host.os === "windows") return ["windows", "any"];
  if (host.os !== "linux") return [];
  const distro = distroTarget(host.distro);
  if (distro === "nixos") return ["nixos", "any"];
  return distro ? [distro, "linux", "any"] : ["linux", "any"];
}

/** The probable install command for `program` on `host`; null when there is
 * no simple one (or Fresh doesn't know the program or the platform). */
export function installCommand(program: string, host: HostPlatform | null): string | null {
  if (!host || !Object.prototype.hasOwnProperty.call(INSTALL_METHODS, program)) return null;
  const methods = INSTALL_METHODS[program];
  for (const target of installTargets(host)) {
    const command = methods[target];
    if (command) return command;
  }
  return null;
}

/** `ID`, then the words of `ID_LIKE`, from an os-release file's text. */
export function parseOsRelease(text: string): string[] {
  const field = (key: string): string => {
    const m = text.match(new RegExp(`^${key}=(.*)$`, "m"));
    return m ? m[1].trim().replace(/^(["'])(.*)\1$/, "$2").toLowerCase() : "";
  };
  const id = field("ID");
  if (!id) return [];
  return [id, ...field("ID_LIKE").split(/\s+/).filter((w) => w.length > 0)];
}

/** What `hostPlatform` asks of the editor. */
export interface PlatformProbe {
  /** This computer's OS ("linux", "macos", "windows", "other"); null if unknown. */
  localOs(): Promise<string | null>;
  /** A file on this computer; null when it can't be read. */
  readLocalFile(path: string): Promise<string | null>;
}

/** This computer's platform; null when its OS can't be learned. On Linux,
 * an os-release that can't be read leaves the distribution unknown. */
export async function hostPlatform(probe: PlatformProbe): Promise<HostPlatform | null> {
  const os = await probe.localOs();
  if (!os) return null;
  if (os !== "linux") return { os, distro: [] };
  for (const path of ["/etc/os-release", "/usr/lib/os-release"]) {
    const text = await probe.readLocalFile(path);
    if (text !== null) return { os, distro: parseOsRelease(text) };
  }
  return { os, distro: [] };
}
