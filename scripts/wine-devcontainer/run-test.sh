#!/usr/bin/env bash
# Build Fresh's e2e tests for Windows and run them under Wine against the
# real dev-container CLI. Run setup.sh first.
#
#   scripts/wine-devcontainer/run-test.sh <root-dir> [test-filter]
#
# The default filter runs `devcontainer_real_cli`. Other filters run any e2e
# test on the Windows build, e.g. `devcontainer_` (the fake-CLI ones need
# Git for Windows' POSIX userland and are not set up here).
set -euo pipefail

ROOT="$(cd "${1:?usage: run-test.sh <root-dir> [filter]}" && pwd)"
FILTER="${2:-devcontainer_real_cli}"
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"

export WINE_DC_ROOT="$ROOT"
# shellcheck source=env.sh
. "$HERE/env.sh"

echo "==> building the Windows test binary"
EXE="$(cd "$REPO" &&
  CARGO_TARGET_X86_64_PC_WINDOWS_GNU_LINKER=x86_64-w64-mingw32-gcc \
    cargo test --no-run --message-format=json --target x86_64-pc-windows-gnu \
    -p fresh-editor --features test-fakes --test all_tests 2>/dev/null |
  python3 -c 'import json,sys
for l in sys.stdin:
    m = json.loads(l)
    if m.get("reason") == "compiler-artifact" and m.get("executable") and m["target"]["name"] == "all_tests":
        print(m["executable"])')"
[ -n "$EXE" ] || { echo "build failed; rerun the cargo command above without 2>/dev/null"; exit 1; }
# conpty.dll beside the exe: portable-pty sideloads it (see conpty_shim.c).
cp "$EXE" "$ROOT/all_tests.exe"

echo "==> running '$FILTER' under $("$WINE" --version)"
# From the crate dir, on Wine's Z: drive, so the CARGO_MANIFEST_DIR paths
# compiled into the tests (plugin sources) resolve.
cd "$REPO/crates/fresh-editor"
FRESH_REAL_DEVCONTAINER=1 "$WINE" "$ROOT/all_tests.exe" "$FILTER" --include-ignored --nocapture --test-threads=1 \
  </dev/null 2>&1 | tee "$ROOT/test.log"
