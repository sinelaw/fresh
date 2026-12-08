#!/usr/bin/env bash
# Set up a Windows-host dev-container test bed on Linux: the Windows build of
# Fresh under Wine, npm's Windows `devcontainer` CLI on Windows Node, the
# Windows `docker.exe`, and a Linux dockerd behind a proxy that does Docker
# Desktop's Windows path translation. See README.md.
#
#   scripts/wine-devcontainer/setup.sh <root-dir>
#
# Idempotent: re-running skips what is already there. Needs root (apt,
# dockerd) and network access to apt, WineHQ, download.docker.com,
# nodejs.org and the npm registry. Ubuntu only. Meant for a disposable
# machine (a sandbox or VM): it installs packages, unpacks a .deb over /
# and runs dockerd as root behind an unauthenticated TCP proxy.
set -euo pipefail

. /etc/os-release
if [ "${ID:-}" != ubuntu ]; then
  echo "setup.sh: Ubuntu only (WineHQ's apt source is per Ubuntu release); this is ${ID:-unknown}" >&2
  exit 1
fi

ROOT="${1:?usage: setup.sh <root-dir>}"
mkdir -p "$ROOT"
ROOT="$(cd "$ROOT" && pwd)"
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
DOCKER_WIN_VERSION="${DOCKER_WIN_VERSION:-28.5.1}"
NODE_WIN_VERSION="${NODE_WIN_VERSION:-22.12.0}"
BASE_IMAGE="debian:bookworm-slim"

step() { printf '\n==> %s\n' "$*"; }

step "packages: mingw-w64, WineHQ wine-devel (64-bit only)"
export DEBIAN_FRONTEND=noninteractive
if ! command -v x86_64-w64-mingw32-gcc >/dev/null; then
  apt-get update -qq
  apt-get install -y -qq gcc-mingw-w64-x86-64 unzip >/dev/null
fi
if [ ! -x /opt/wine-devel/bin/wine ]; then
  # WineHQ's build, not the distro's: Wine 9's ConPTY never delivers output,
  # so the integrated terminal cannot be exercised on it.
  mkdir -p /etc/apt/keyrings
  curl -sSfL -o /etc/apt/keyrings/winehq-archive.key https://dl.winehq.org/wine-builds/winehq.key
  echo "deb [arch=amd64 signed-by=/etc/apt/keyrings/winehq-archive.key] https://dl.winehq.org/wine-builds/ubuntu/ ${VERSION_CODENAME} main" \
    > /etc/apt/sources.list.d/winehq.list
  apt-get update -qq
  apt-get install -y -qq wine-devel-amd64 >/dev/null
  # `wine-devel` (launchers, wineserver) depends on the i386 half; WoW64
  # mode does not need it, so unpack it instead of adding i386 multiarch.
  tmp="$(mktemp -d)"
  (cd "$tmp" && apt-get download wine-devel >/dev/null 2>&1 && dpkg-deb -x wine-devel_*.deb /)
  rm -rf "$tmp"
fi
# Some Wine builds abort ("free(): invalid pointer") when there is no
# XDG runtime dir.
mkdir -p "/run/user/$(id -u)" && chmod 700 "/run/user/$(id -u)"

step "rust target x86_64-pc-windows-gnu"
(cd "$REPO" && rustup target add x86_64-pc-windows-gnu >/dev/null)

step "dockerd"
if ! docker info >/dev/null 2>&1; then
  nohup dockerd >"$ROOT/dockerd.log" 2>&1 &
  for _ in $(seq 1 30); do docker info >/dev/null 2>&1 && break; sleep 1; done
  docker info >/dev/null
fi
if ! docker image inspect "$BASE_IMAGE" >/dev/null 2>&1; then
  # Docker Hub rate-limits shared egress IPs; fall back to public mirrors.
  docker pull "$BASE_IMAGE" >/dev/null 2>&1 ||
    { docker pull "mirror.gcr.io/library/$BASE_IMAGE" >/dev/null &&
      docker tag "mirror.gcr.io/library/$BASE_IMAGE" "$BASE_IMAGE"; } ||
    { docker pull "public.ecr.aws/docker/library/$BASE_IMAGE" >/dev/null &&
      docker tag "public.ecr.aws/docker/library/$BASE_IMAGE" "$BASE_IMAGE"; }
fi

step "downloads"
DL="$ROOT/downloads"
mkdir -p "$DL"
[ -f "$DL/docker.zip" ] ||
  curl -sSfL -o "$DL/docker.zip" "https://download.docker.com/win/static/stable/x86_64/docker-${DOCKER_WIN_VERSION}.zip"
[ -f "$DL/node.zip" ] ||
  curl -sSfL -o "$DL/node.zip" "https://nodejs.org/dist/v${NODE_WIN_VERSION}/node-v${NODE_WIN_VERSION}-win-x64.zip"
# Windows Node does not go through this machine's HTTPS proxy, so the CLI is
# fetched here and installed offline under Wine.
ls "$DL"/devcontainers-cli-*.tgz >/dev/null 2>&1 || (cd "$DL" && npm pack @devcontainers/cli >/dev/null 2>&1)
CLI_TGZ="$(ls "$DL"/devcontainers-cli-*.tgz | tail -1)"

export WINE_DC_ROOT="$ROOT"
# shellcheck source=env.sh
. "$HERE/env.sh"

step "wine prefix $WINEPREFIX"
if [ ! -d "$WINEPREFIX/drive_c/windows" ]; then
  "$WINE" wineboot -i >"$ROOT/wineboot.log" 2>&1
fi
C="$WINEPREFIX/drive_c"
mkdir -p "$C/tools"
if [ ! -f "$C/tools/docker.exe" ]; then
  unzip -q -o "$DL/docker.zip" docker/docker.exe -d "$ROOT/unzip"
  cp "$ROOT/unzip/docker/docker.exe" "$C/tools/"
fi
if [ ! -f "$C/tools/node/node.exe" ]; then
  unzip -q -o "$DL/node.zip" -d "$ROOT/unzip"
  rm -rf "$C/tools/node"
  cp -r "$ROOT/unzip/node-v${NODE_WIN_VERSION}-win-x64" "$C/tools/node"
fi
if [ ! -f "$C/tools/node/devcontainer.cmd" ]; then
  cp "$CLI_TGZ" "$C/devcontainers-cli.tgz"
  # Output to a file: Windows Node under Wine fails on a pipe for stdout.
  "$WINE" cmd /c 'npm install -g --offline --prefix C:\tools\node C:\devcontainers-cli.tgz > C:\npm-install.log 2>&1' \
    </dev/null >/dev/null 2>&1 || true
  [ -f "$C/tools/node/devcontainer.cmd" ] || { cat "$C/npm-install.log"; exit 1; }
fi
# portable-pty builds a terminal's environment from the registry, not from
# the editor process, so docker must be on the registry PATH as an
# installer puts it (see README: that difference is a bug in itself).
"$WINE" reg add 'HKCU\Environment' /v PATH /t REG_EXPAND_SZ /d 'C:\tools;C:\tools\node' /f >/dev/null 2>&1

step "conpty.dll shim"
x86_64-w64-mingw32-gcc -shared -o "$ROOT/conpty.dll" "$HERE/conpty_shim.c"

step "Docker Desktop path proxy on ${DOCKER_HOST}"
if ! pgrep -f "docker_desktop_proxy.py.*$WINEPREFIX" >/dev/null; then
  nohup python3 "$HERE/docker_desktop_proxy.py" \
    --listen "${DOCKER_HOST#tcp://}" --wineprefix "$WINEPREFIX" --log "$ROOT/proxy.log" \
    >/dev/null 2>&1 &
  sleep 1
fi

step "check: devcontainer.cmd and docker.exe under Wine"
"$WINE" cmd /c 'devcontainer --version > C:\check.txt 2>&1 & docker version --format client={{.Client.Os}}/{{.Client.Version}},daemon={{.Server.Os}}/{{.Server.Version}} >> C:\check.txt 2>&1' \
  </dev/null >/dev/null 2>&1 || true
cat "$C/check.txt"
echo
echo "Ready. Run: scripts/wine-devcontainer/run-test.sh $ROOT"
