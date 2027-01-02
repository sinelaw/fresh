/** Which install command the install help suggests on which computer
 *  (`markdown_compose/install_methods.ts`). */
import { PROGRAM_SITES } from "../markdown_compose/install.ts";
import {
  distroTarget, type HostPlatform, hostPlatform, INSTALL_METHODS, installCommand, installTargets, parseOsRelease,
} from "../markdown_compose/install_methods.ts";

let failures = 0;
function eq(actual: unknown, expected: unknown, name: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) {
    console.log(`FAIL ${name}\n  got      ${a}\n  expected ${e}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

const linux = (osRelease: string): HostPlatform => ({ os: "linux", distro: parseOsRelease(osRelease) });

// os-release: ID, then ID_LIKE's words, unquoted and lower-cased.
eq(parseOsRelease('NAME="Arch Linux"\nID=arch\n'), ["arch"], "arch");
eq(parseOsRelease('NAME="Linux Mint"\nID=linuxmint\nID_LIKE="ubuntu debian"\n'), ["linuxmint", "ubuntu", "debian"], "mint");
eq(parseOsRelease("ID='opensuse-tumbleweed'\nID_LIKE=\"opensuse suse\"\n"), ["opensuse-tumbleweed", "opensuse", "suse"], "single quotes");
eq(parseOsRelease("VERSION_ID=1\n"), [], "no ID");
eq(parseOsRelease("ID=Fedora\nPLATFORM_ID=x\n"), ["fedora"], "ID, not a key ending in ID");

// Distributions: by ID, and by ID_LIKE only for the families whose
// packages are the same.
eq(distroTarget(["arch"]), "arch", "Arch");
eq(distroTarget(["endeavouros", "arch"]), "arch", "like Arch");
eq(distroTarget(["ubuntu", "debian"]), "debian", "Ubuntu");
eq(distroTarget(["pop", "ubuntu", "debian"]), "debian", "like Ubuntu");
eq(distroTarget(["fedora"]), "fedora", "Fedora");
eq(distroTarget(["rhel", "centos", "fedora"]), null, "RHEL is not Fedora");
eq(distroTarget(["opensuse-leap", "suse", "opensuse"]), "opensuse", "openSUSE Leap");
eq(distroTarget(["sles", "suse"]), null, "SLES is not openSUSE");
eq(distroTarget(["alpine"]), "alpine", "Alpine");
eq(distroTarget(["nixos"]), "nixos", "NixOS");
eq(distroTarget(["gentoo"]), null, "Gentoo");
eq(distroTarget([]), null, "unknown");

eq(installTargets({ os: "linux", distro: ["nixos"] }), ["nixos", "any"], "NixOS skips the generic Linux installers");
eq(installTargets({ os: "linux", distro: [] }), ["linux", "any"], "unknown distribution");
eq(installTargets({ os: "other", distro: [] }), [], "an OS Fresh has no commands for");

// The command for each platform.
const arch = linux("ID=arch\n");
const ubuntu = linux("ID=ubuntu\nID_LIKE=debian\n");
const fedora = linux("ID=fedora\n");
const nixos = linux("ID=nixos\n");
const macos: HostPlatform = { os: "macos", distro: [] };
const windows: HostPlatform = { os: "windows", distro: [] };
eq(installCommand("lilypond", arch), "sudo pacman -S lilypond", "lilypond on Arch");
eq(installCommand("lilypond", ubuntu), "sudo apt install lilypond", "lilypond on Ubuntu");
eq(installCommand("lilypond", macos), "brew install lilypond", "lilypond on macOS");
eq(installCommand("lilypond", windows), "scoop install lilypond", "lilypond on Windows");
eq(installCommand("kitten", fedora), "sudo dnf install kitty-kitten", "kitten on Fedora");
eq(installCommand("kitten", windows), null, "no kitty on Windows");
eq(installCommand("termaid", arch), "pipx install termaid", "termaid from PyPI on Linux");
eq(installCommand("termaid", nixos), "pipx install termaid", "termaid from PyPI on NixOS");
eq(installCommand("termaid", macos), "brew install termaid", "termaid from Homebrew on macOS");
eq(installCommand("typst", ubuntu), "cargo install --locked typst-cli", "typst from crates.io where apt has none");
eq(installCommand("lean", ubuntu), "curl https://elan.lean-lang.org/elan-init.sh -sSf | sh", "lean through elan");
eq(installCommand("lean", nixos), "nix-env -iA nixos.elan", "lean on NixOS: Nixpkgs' elan");
eq(installCommand("lean", { os: "linux", distro: ["gentoo"] }), "curl https://elan.lean-lang.org/elan-init.sh -sSf | sh", "lean elsewhere");
eq(installCommand("utftex", ubuntu), null, "no simple command: nothing");
eq(installCommand("pdftocairo", { os: "other", distro: [] }), null, "unknown OS: nothing");
eq(installCommand("harper-ls", arch), "sudo pacman -S harper", "Harper on Arch");
eq(installCommand("harper-ls", nixos), "nix-env -iA nixos.harper", "Harper on NixOS");
eq(installCommand("harper-ls", macos), "brew install harper", "Harper on macOS");
eq(installCommand("harper-ls", windows), "scoop install harper", "Harper on Windows");
eq(installCommand("harper-ls", ubuntu), "cargo install harper-ls --locked", "Harper from crates.io where apt has none");
eq(installCommand("lilypond", null), null, "unknown platform: nothing");
eq(installCommand("my-renderer", arch), null, "a program Fresh doesn't know");
eq(installCommand("constructor", arch), null, "not a property of every object");

// Every program in the table has a site, and every command is one line.
for (const [program, methods] of Object.entries(INSTALL_METHODS)) {
  eq(Object.prototype.hasOwnProperty.call(PROGRAM_SITES, program), true, `${program} has a site`);
  for (const command of Object.values(methods)) eq(/^[^\n]+$/.test(command ?? ""), true, `${program}: one line`);
}

// Learning the platform: the OS, then on Linux the os-release.
async function platformTests(): Promise<void> {
  const files: Record<string, string> = { "/usr/lib/os-release": "ID=debian\n" };
  const probe = (os: string | null) => ({
    localOs: async () => os,
    readLocalFile: async (path: string) => files[path] ?? null,
  });
  eq(await hostPlatform(probe("linux")), { os: "linux", distro: ["debian"] }, "falls back to /usr/lib/os-release");
  files["/etc/os-release"] = "ID=arch\n";
  eq(await hostPlatform(probe("linux")), { os: "linux", distro: ["arch"] }, "reads /etc/os-release first");
  eq(await hostPlatform(probe("macos")), { os: "macos", distro: [] }, "macOS");
  eq(await hostPlatform(probe(null)), null, "OS unknown: no platform");
  delete files["/etc/os-release"];
  delete files["/usr/lib/os-release"];
  eq(await hostPlatform(probe("linux")), { os: "linux", distro: [] }, "no os-release: the distribution is unknown");
}

platformTests().then(() => {
  if (failures > 0) {
    console.log(`${failures} failed`);
    process.exit(1);
  }
});
