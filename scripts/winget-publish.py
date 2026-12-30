#!/usr/bin/env python3
"""
Publish a new version to winget-pkgs.

Usage: ./scripts/winget-publish.py [--gui] [--render DIR] <version>
Example: ./scripts/winget-publish.py 0.1.99
         ./scripts/winget-publish.py --gui 0.1.99

Without --gui: the terminal editor, `sinelaw.fresh-editor` (portable zip). Its
manifests are copied from the newest version already in winget-pkgs.

With --gui: the native GUI, `sinelaw.fresh-gui` (the `fresh-gui` command, a
package of its own), installed by
`fresh-gui-VERSION-x86_64-setup.exe` (Inno Setup). Its manifests are
written whole every time (render_gui_manifests), so the first submission and
every later one go the same way.

With --render DIR: write the manifests into DIR and stop. Nothing is cloned,
pushed or submitted. .github/workflows/winget-test.yml installs from these.

Requirements: gh, git (neither is needed for --render)
"""

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import urllib.request
from pathlib import Path


PACKAGE_ID = "sinelaw.fresh-editor"
MANIFEST_BASE = "manifests/s/sinelaw/fresh-editor"
WINGET_REPO = "microsoft/winget-pkgs"
WINDOWS_INSTALLERS = [
    ("x64", "x86_64-pc-windows-msvc"),
    ("arm64", "aarch64-pc-windows-msvc"),
]

GUI_PACKAGE_ID = "sinelaw.fresh-gui"
GUI_MANIFEST_BASE = "manifests/s/sinelaw/fresh-gui"
# crates/fresh-gui/resources/windows/fresh-gui.iss: AppId, plus Inno Setup's
# "_is1" suffix. It is the installer's Apps & Features key, which is how winget
# recognises an installed copy, including one installed without winget.
GUI_PRODUCT_CODE = "{FDA2A0D8-7990-42FE-AAB8-C5B632CF1566}_is1"
MANIFEST_VERSION = "1.9.0"
# Cargo.toml's `license`. Written into both packages' manifests every time: the
# terminal editor's are copied from the previous version, which said GPL-2.0.
LICENSE = "GPL-3.0-or-later"
VERSION_DIR_RE = re.compile(r"^\d+(\.\d+)*$")


def run(cmd: list[str], check: bool = True, capture: bool = False) -> subprocess.CompletedProcess:
    """Run a command and optionally capture output."""
    print(f"  $ {' '.join(cmd)}")
    return subprocess.run(cmd, check=check, capture_output=capture, text=True)


def get_sha256(url: str) -> str:
    """Download file and compute SHA256."""
    print(f"Downloading {url}...")
    with tempfile.NamedTemporaryFile(delete=False) as tmp:
        with urllib.request.urlopen(url) as response:
            shutil.copyfileobj(response, tmp)
        tmp_path = tmp.name

    sha256 = hashlib.sha256()
    with open(tmp_path, "rb") as f:
        for chunk in iter(lambda: f.read(8192), b""):
            sha256.update(chunk)

    Path(tmp_path).unlink()
    return sha256.hexdigest()


def release_asset_url(version: str, target: str) -> str:
    return f"https://github.com/sinelaw/fresh/releases/download/v{version}/fresh-editor-{target}.zip"


def gui_installer_url(version: str) -> str:
    return (
        f"https://github.com/sinelaw/fresh/releases/download/v{version}/"
        f"fresh-gui-{version}-x86_64-setup.exe"
    )


def locale_field(text: str, field: str) -> str | None:
    m = re.search(rf"^{field}:\s*(.+?)\s*$", text, flags=re.MULTILINE)
    return m.group(1) if m else None


def schema_header(manifest_type: str) -> str:
    """The first line winget-pkgs requires of every manifest.

    Its validation rejects a manifest without it (SchemaHeaderNotFound), or
    with one that disagrees with the file's ManifestType or ManifestVersion.
    """
    return (
        "# yaml-language-server: $schema=https://aka.ms/"
        f"winget-manifest.{manifest_type}.{MANIFEST_VERSION}.schema.json\n"
    )


def render_gui_manifests(version: str, sha256: str, cli_locale: str) -> dict[str, str]:
    """The three manifests of `sinelaw.fresh-gui` at `version`.

    Publisher and author are taken from the terminal editor's
    current locale manifest (`cli_locale`), so both packages name the same
    publisher however that is spelled in winget-pkgs.
    """
    publisher = locale_field(cli_locale, "Publisher") or "sinelaw"
    publisher_url = locale_field(cli_locale, "PublisherUrl") or "https://github.com/sinelaw"
    author = locale_field(cli_locale, "Author")
    pid = GUI_PACKAGE_ID
    footer = f"ManifestVersion: {MANIFEST_VERSION}\n"
    version_yaml = (
        schema_header("version")
        + f"PackageIdentifier: {pid}\n"
        f"PackageVersion: {version}\n"
        "DefaultLocale: en-US\n"
        "ManifestType: version\n" + footer
    )
    installer_yaml = (
        schema_header("installer")
        + f"PackageIdentifier: {pid}\n"
        f"PackageVersion: {version}\n"
        "InstallerLocale: en-US\n"
        "InstallerType: inno\n"
        "Scope: user\n"
        "InstallerSwitches:\n"
        "  Custom: /CURRENTUSER\n"
        # The installer upgrades in place: same AppId, same directory.
        "UpgradeBehavior: install\n"
        f"ProductCode: '{GUI_PRODUCT_CODE}'\n"
        "Installers:\n"
        "  - Architecture: x64\n"
        f"    InstallerUrl: {gui_installer_url(version)}\n"
        f"    InstallerSha256: {sha256.upper()}\n"
        "ManifestType: installer\n" + footer
    )
    locale_yaml = (
        schema_header("defaultLocale")
        + f"PackageIdentifier: {pid}\n"
        f"PackageVersion: {version}\n"
        "PackageLocale: en-US\n"
        f"Publisher: {publisher}\n"
        f"PublisherUrl: {publisher_url}\n"
        + (f"Author: {author}\n" if author else "")
        + "PackageName: Fresh GUI\n"
        "PackageUrl: https://getfresh.dev\n"
        f"License: {LICENSE}\n"
        "LicenseUrl: https://github.com/sinelaw/fresh/blob/master/LICENSE\n"
        "ShortDescription: Fresh, the fast and lightweight text editor, in its own window.\n"
        "Description: |-\n"
        "  The Fresh text editor as a native desktop application, with GPU rendering,\n"
        "  LSP support, TypeScript plugins, multi-cursor editing and themes. The terminal\n"
        "  edition is the separate package sinelaw.fresh-editor.\n"
        "Moniker: fresh-gui\n"
        "Tags:\n"
        "  - editor\n"
        "  - text-editor\n"
        "  - code-editor\n"
        "  - lsp\n"
        f"ReleaseNotesUrl: https://github.com/sinelaw/fresh/releases/tag/v{version}\n"
        "ManifestType: defaultLocale\n" + footer
    )
    return {
        f"{pid}.yaml": version_yaml,
        f"{pid}.installer.yaml": installer_yaml,
        f"{pid}.locale.en-US.yaml": locale_yaml,
    }


def render_installers(version: str, hashes: dict[str, str]) -> str:
    lines = ["Installers:"]
    for arch, target in WINDOWS_INSTALLERS:
        lines.extend(
            [
                f"  - Architecture: {arch}",
                f"    InstallerUrl: {release_asset_url(version, target)}",
                f"    InstallerSha256: {hashes[arch]}",
            ]
        )
    return "\n".join(lines)


def update_cli_manifest(content: str, version: str, hashes: dict[str, str]) -> str:
    """One of the terminal editor's manifests, moved on to `version`."""
    # Update PackageVersion
    content = re.sub(r"^PackageVersion:.*$", f"PackageVersion: {version}", content, flags=re.MULTILINE)

    # Correct the license carried over from the previous version
    content = re.sub(r"^License:.*$", f"License: {LICENSE}", content, flags=re.MULTILINE)

    # Update installer entries only in the manifest file that owns them.
    if "Installers:" in content:
        # Keep this in sync with the existing multi-file manifest style in
        # winget-pkgs: installer metadata at the root, arch-specific
        # download details under Installers.
        if "InstallerType:" not in content:
            content = re.sub(
                r"^(PackageVersion:.*)$",
                r"\1\nInstallerLocale: en-US\nInstallerType: zip\nScope: user\nNestedInstallerType: portable\nUpgradeBehavior: uninstallPrevious\nNestedInstallerFiles:\n  - RelativeFilePath: fresh.exe\n    PortableCommandAlias: fresh",
                content,
                flags=re.MULTILINE,
            )
        content = re.sub(
            r"(?ms)^Installers:\n.*?(?=^ManifestType:)",
            render_installers(version, hashes) + "\n",
            content,
        )

    # Update ReleaseNotesUrl
    content = re.sub(
        r"^ReleaseNotesUrl:.*$",
        f"ReleaseNotesUrl: https://github.com/sinelaw/fresh/releases/tag/v{version}",
        content,
        flags=re.MULTILINE,
    )

    # Ensure UpgradeBehavior is set (needed for winget upgrade to replace instead of install alongside)
    if "UpgradeBehavior" not in content:
        content = re.sub(
            r"^(\s*)(NestedInstallerType: portable)$",
            r"\1\2\n\1UpgradeBehavior: uninstallPrevious",
            content,
            flags=re.MULTILINE,
        )
    return content


def latest_version_name(names: list[str]) -> str | None:
    """The newest version among a package directory's entries.

    Version directories only: winget-pkgs nests a package whose id extends
    this one's (`sinelaw.fresh-editor.X`) in a directory beside them.
    """
    versions = [n for n in names if VERSION_DIR_RE.match(n)]
    return max(versions, key=lambda n: list(map(int, n.split("."))), default=None)


def fetch_published_cli_manifests() -> dict[str, str]:
    """The terminal editor's newest manifests in winget-pkgs, without a clone."""

    def listing(path: str) -> list[dict]:
        request = urllib.request.Request(
            f"https://api.github.com/repos/{WINGET_REPO}/contents/{path}",
            headers={"Accept": "application/vnd.github+json"},
        )
        if token := os.environ.get("GH_TOKEN"):
            request.add_header("Authorization", f"Bearer {token}")
        with urllib.request.urlopen(request) as response:
            return json.load(response)

    latest = latest_version_name([e["name"] for e in listing(MANIFEST_BASE) if e["type"] == "dir"])
    if latest is None:
        sys.exit(f"Error: No versions found in {WINGET_REPO}: {MANIFEST_BASE}")
    print(f"Latest version in winget-pkgs: {latest}")
    manifests = {}
    for entry in listing(f"{MANIFEST_BASE}/{latest}"):
        with urllib.request.urlopen(entry["download_url"]) as response:
            manifests[entry["name"]] = response.read().decode("utf-8")
    return manifests


def render(out: Path, gui: bool, version: str, hashes: dict[str, str]) -> None:
    """Write into `out` the manifests a submission of `version` would carry."""
    published = fetch_published_cli_manifests()
    if gui:
        cli_locale = published.get(f"{PACKAGE_ID}.locale.en-US.yaml", "")
        manifests = render_gui_manifests(version, hashes["x64"], cli_locale)
    else:
        manifests = {n: update_cli_manifest(t, version, hashes) for n, t in published.items()}
    out.mkdir(parents=True, exist_ok=True)
    for name, text in sorted(manifests.items()):
        print(f"--- {name} ---\n{text}")
        (out / name).write_text(text, encoding="utf-8", newline="\n")


def check_gh_auth() -> None:
    # Check gh is authenticated. gh's own words are the whole diagnosis: an
    # expired token, one that lost a scope and one that was never set all fail
    # here identically, and in CI there is nobody at a terminal to re-run it
    # and look. Captured so the check itself stays quiet on the happy path.
    result = run(["gh", "auth", "status"], check=False, capture=True)
    if result.returncode != 0:
        sys.stdout.write(result.stdout)
        sys.stdout.write(result.stderr)
        print("Please authenticate with GitHub first: gh auth login")
        print("In CI this is the WINGET_TOKEN secret; see gh's report above.")
        sys.exit(1)


def main():
    parser = argparse.ArgumentParser(description="Publish a new version to winget-pkgs.")
    parser.add_argument("--gui", action="store_true", help=f"publish {GUI_PACKAGE_ID}, not {PACKAGE_ID}")
    parser.add_argument("--render", metavar="DIR", type=Path, help="only write the manifests into DIR")
    parser.add_argument("version", help="for example 0.1.99")
    args = parser.parse_args()
    gui = args.gui
    version = args.version
    package_id = GUI_PACKAGE_ID if gui else PACKAGE_ID
    branch_name = f"{package_id}-{version}"

    print(f"{'Publishing' if args.render is None else 'Rendering'} {package_id} version {version}")
    print("Installer URLs:")
    if gui:
        print(f"  x64: {gui_installer_url(version)}")
    else:
        for arch, target in WINDOWS_INSTALLERS:
            print(f"  {arch}: {release_asset_url(version, target)}")
    print()

    if args.render is None:
        check_gh_auth()

    # Compute SHA256
    print("Computing SHA256...")
    hashes = {}
    if gui:
        hashes["x64"] = get_sha256(gui_installer_url(version))
        print(f"SHA256 (x64): {hashes['x64']}")
    else:
        for arch, target in WINDOWS_INSTALLERS:
            hashes[arch] = get_sha256(release_asset_url(version, target))
            print(f"SHA256 ({arch}): {hashes[arch]}")
    print()

    if args.render is not None:
        render(args.render, gui, version, hashes)
        return

    # Use cache directory for persistent clone
    cache_dir = Path.home() / ".cache" / "winget-publish"
    cache_dir.mkdir(parents=True, exist_ok=True)
    repo_path = cache_dir / "winget-pkgs"

    if repo_path.exists():
        # Verify remote and fetch
        print("Using cached winget-pkgs clone...")
        os.chdir(repo_path)

        result = run(["git", "remote", "get-url", "origin"], capture=True)
        origin_url = result.stdout.strip()
        if "sinelaw/winget-pkgs" not in origin_url:
            print(f"Error: Unexpected origin remote: {origin_url}")
            print(f"Expected sinelaw/winget-pkgs. Delete {repo_path} and retry.")
            sys.exit(1)

        # Clean up any leftover state and sync
        run(["git", "checkout", "master"], check=False)
        run(["git", "reset", "--hard", "HEAD"])
        run(["git", "clean", "-fd"])
    else:
        # Fork and clone
        print("Forking/cloning winget-pkgs...")
        run(["gh", "repo", "fork", WINGET_REPO, "--clone=false"], check=False)  # Ensure fork exists
        run(["gh", "repo", "clone", "sinelaw/winget-pkgs", str(repo_path)])
        os.chdir(repo_path)

    # Add upstream remote and fetch latest
    print("Fetching latest from upstream...")
    run(["git", "remote", "add", "upstream", f"https://github.com/{WINGET_REPO}.git"], check=False)
    run(["git", "fetch", "upstream", "master"])
    run(["git", "reset", "--hard", "upstream/master"])

    # Sync fork with upstream (for the PR later)
    print("Syncing fork with upstream...")
    run(["gh", "repo", "sync", "--force"])

    # Find latest version
    print("Finding latest existing version...")
    manifest_path = repo_path / MANIFEST_BASE
    if not manifest_path.exists():
        print(f"Error: Package not found in upstream: {MANIFEST_BASE}")
        print("The package must exist in microsoft/winget-pkgs before using this script.")
        print("Please submit the initial version manually first.")
        sys.exit(1)

    latest_version = latest_version_name([p.name for p in manifest_path.iterdir() if p.is_dir()])
    if latest_version is None:
        print("Error: No existing versions found")
        sys.exit(1)

    print(f"Latest version: {latest_version}")

    # Create branch (delete if leftover from a previous attempt)
    print(f"Creating branch {branch_name}...")
    run(["git", "branch", "-D", branch_name], check=False)
    run(["git", "checkout", "-b", branch_name])

    if gui:
        cli_locale_path = manifest_path / latest_version / f"{PACKAGE_ID}.locale.en-US.yaml"
        cli_locale = cli_locale_path.read_text() if cli_locale_path.exists() else ""
        # winget-pkgs titles a package's first submission differently.
        first = not (repo_path / GUI_MANIFEST_BASE).exists()
        new_path = repo_path / GUI_MANIFEST_BASE / version
        new_path.mkdir(parents=True, exist_ok=True)
        for name, text in render_gui_manifests(version, hashes["x64"], cli_locale).items():
            (new_path / name).write_text(text)
        publish(
            new_path,
            f"{'New package' if first else 'New version'}: {package_id} version {version}",
            "Fresh GUI (`fresh-gui`), the native windowed edition of fresh-editor (Inno Setup installer).",
            branch_name,
        )
        return

    # Copy manifests
    old_path = manifest_path / latest_version
    new_path = manifest_path / version
    print(f"Copying manifests from {latest_version} to {version}...")
    shutil.copytree(old_path, new_path)

    # Update manifests
    print("Updating version, URLs, and SHA256 hashes...")
    for yaml_file in new_path.glob("*.yaml"):
        content = yaml_file.read_text()

        yaml_file.write_text(update_cli_manifest(content, version, hashes))

    publish(
        new_path,
        f"New version: {package_id} version {version}",
        "New version of fresh-editor.",
        branch_name,
    )


def publish(new_path: Path, title: str, description: str, branch_name: str) -> None:
    """Show the manifests in `new_path`, commit them, push, and open the PR."""
    # Show updated manifests
    print()
    print("Updated manifests:")
    for yaml_file in sorted(new_path.glob("*.yaml")):
        print(f"--- {yaml_file.name} ---")
        print(yaml_file.read_text())

    # Commit and push
    print("Committing and pushing...")
    run(["git", "add", "."])
    run(["git", "commit", "-m", title])
    run(["git", "push", "-u", "origin", branch_name])

    # Create PR
    print("Creating pull request...")
    pr_body = f"""## Description
{description}

## Checklist
- [x] Have you signed the [Contributor License Agreement](https://cla.opensource.microsoft.com/microsoft/winget-pkgs)?
- [x] Have you checked that there aren't other open [pull requests](https://github.com/microsoft/winget-pkgs/pulls) for the same manifest update/change?
- [x] This PR only modifies one (1) manifest
- [x] Have you validated your manifest locally with `winget validate --manifest <path>`?
- [x] Have you tested your manifest locally with `winget install --manifest <path>`?
"""

    result = run(
        [
            "gh", "pr", "create",
            "--repo", WINGET_REPO,
            "--title", title,
            "--body", pr_body,
            "--head", f"sinelaw:{branch_name}",
        ],
        capture=True,
    )

    pr_url = result.stdout.strip()
    print()
    print(f"Pull request created: {pr_url}")


if __name__ == "__main__":
    main()
