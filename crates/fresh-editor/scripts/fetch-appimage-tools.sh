#!/bin/bash
# Download the pinned appimagetool and AppImage runtime, checked against
# known SHA-256 digests.
#
# Usage: ./scripts/fetch-appimage-tools.sh <dest-dir> <arch>
#
# Leaves <dest-dir>/appimagetool (runs on x86_64 hosts, builds for any arch)
# and <dest-dir>/runtime-<arch>, to be passed as
# `appimagetool --runtime-file <dest-dir>/runtime-<arch>`.
#
# Both used to come from the projects' rolling `continuous` releases, so a
# release built with whatever was uploaded that day, and appimagetool also
# fetched the runtime itself at build time. Pinning them makes AppImage builds
# reproducible and stops an upstream change from breaking a release. To move
# to newer versions, change the tags below and the digests with them (run this
# script: a mismatch prints the digest it got).

set -euo pipefail

APPIMAGETOOL_VERSION="1.9.1"
APPIMAGETOOL_SHA256="ed4ce84f0d9caff66f50bcca6ff6f35aae54ce8135408b3fa33abfc3cb384eb0"
RUNTIME_VERSION="20251108"
RUNTIME_SHA256_x86_64="2fca8b443c92510f1483a883f60061ad09b46b978b2631c807cd873a47ec260d"
RUNTIME_SHA256_aarch64="00cbdfcf917cc6c0ff6d3347d59e0ca1f7f45a6df1a428a0d6d8a78664d87444"

DEST="${1:?usage: fetch-appimage-tools.sh <dest-dir> <arch>}"
ARCH="${2:?usage: fetch-appimage-tools.sh <dest-dir> <arch>}"

case "$ARCH" in
    x86_64) RUNTIME_SHA256="$RUNTIME_SHA256_x86_64" ;;
    aarch64) RUNTIME_SHA256="$RUNTIME_SHA256_aarch64" ;;
    *) echo "Error: unsupported architecture: $ARCH (x86_64 or aarch64)" >&2; exit 1 ;;
esac

mkdir -p "$DEST"

fetch() {
    local url="$1" out="$2" want="$3" got
    curl -fsSL --retry 3 -o "$out" "$url"
    got=$(sha256sum "$out" | cut -d' ' -f1)
    if [ "$got" != "$want" ]; then
        echo "Error: $(basename "$out") from $url" >&2
        echo "  expected sha256 $want" >&2
        echo "  got      sha256 $got" >&2
        rm -f "$out"
        exit 1
    fi
}

fetch "https://github.com/AppImage/appimagetool/releases/download/${APPIMAGETOOL_VERSION}/appimagetool-x86_64.AppImage" \
    "$DEST/appimagetool" "$APPIMAGETOOL_SHA256"
chmod +x "$DEST/appimagetool"

fetch "https://github.com/AppImage/type2-runtime/releases/download/${RUNTIME_VERSION}/runtime-${ARCH}" \
    "$DEST/runtime-${ARCH}" "$RUNTIME_SHA256"

echo "appimagetool ${APPIMAGETOOL_VERSION} and runtime ${RUNTIME_VERSION} (${ARCH}) in ${DEST}"
