# Source this: environment for running the Windows build of Fresh under Wine
# against a Linux dockerd, with the Windows devcontainer CLI and docker.exe.
# See README.md in this directory.

: "${WINE_DC_ROOT:?set WINE_DC_ROOT to the directory setup.sh populated}"

export WINEPREFIX="$WINE_DC_ROOT/wineprefix"
# Wine 11+ (WineHQ's wine-devel, unpacked to /opt/wine-devel): Wine 9's
# ConPTY never delivers output, so the integrated terminal cannot be tested
# on it.
WINE="${WINE:-/opt/wine-devel/bin/wine}"
export WINESERVER="${WINESERVER:-$(dirname "$WINE")/wineserver}"
export WINEDEBUG="${WINEDEBUG:--all}"
# No X display: Fresh runs headless (test harness) and Wine must not try to
# open windows.
export DISPLAY=
# Wine prepends these to the Windows PATH of the process: docker.exe,
# node.exe and the devcontainer.cmd shim. setup.sh also writes them to
# HKCU\Environment, as an installer does, because portable-pty builds the
# terminal's environment from the registry.
export WINEPATH='C:\tools;C:\tools\node'
# The Windows docker.exe talks to the path-translating proxy, not dockerd.
export DOCKER_HOST="tcp://127.0.0.1:${WINE_DC_PROXY_PORT:-2376}"
