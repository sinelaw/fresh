# Testing dev containers on a Windows host, from Linux (Wine)

CI only covers Windows dev containers with the fake CLI
(`src/bin/fake_devcontainer.rs`). This directory runs the **Windows build of
Fresh** against the **real** Windows tool chain a user has, on a Linux box:

```
Fresh e2e harness (x86_64-pc-windows-gnu, under Wine 11+)
  ├─ spawnHostProcess ─► npm's devcontainer.cmd ─► Windows node.exe ─► @devcontainers/cli
  │                                                         └─► docker.exe ┐
  └─ terminal (portable-pty / ConPTY) ─► docker.exe exec -it … bash -l     │
                                                                           ▼
                                        docker_desktop_proxy.py (C:\… → /…/drive_c/…)
                                                                           ▼
                                                               Linux dockerd
```

Everything Windows-side is the real binary: `cmd.exe` (Wine's), npm's
`devcontainer.cmd` shim, Windows Node, the static Windows `docker.exe`, ConPTY,
and Fresh's own `cfg(windows)` code (verbatim `\\?\C:\` paths, `cmd /d /s /c`
host shell, `.cmd` resolution, PATHEXT, …).

## Use

Run this only on a disposable machine (a sandbox or VM): `setup.sh` installs
packages as root, and the proxy gives anyone who can reach its port control
of the root Docker daemon.

```sh
scripts/wine-devcontainer/setup.sh  /tmp/wine-dc            # once; idempotent
scripts/wine-devcontainer/run-test.sh /tmp/wine-dc           # devcontainer_real_cli
scripts/wine-devcontainer/run-test.sh /tmp/wine-dc <filter>  # any e2e test, Windows build
```

The test (`tests/e2e/plugins/devcontainer_real_cli.rs`) is ignored by default
and a no-op unless `FRESH_REAL_DEVCONTAINER=1` (`run-test.sh` passes both
`--include-ignored` and the variable), so it is harmless in CI; the same test runs on a
real Windows or Linux machine that has `devcontainer` and `docker`. It attaches
through the "Reopen in Container" popup, opens the integrated terminal and
runs a command in the container's shell, edits the Dockerfile, runs
`Dev Container: Rebuild`, and checks the new container runs the new image.

To poke at a scenario by hand, source `env.sh` (with `WINE_DC_ROOT` set) and
run `"$WINE" cmd /c "…"`, e.g. `devcontainer up --workspace-folder C:\proj`.

## Where Wine differs from Windows, and what this does about it

| Gap | Effect | Workaround here |
| --- | --- | --- |
| Plain `dockerd` rejects `source=C:\proj` bind mounts (Docker Desktop translates them) | `devcontainer up` fails: "mount path must be absolute" | `docker_desktop_proxy.py` rewrites drive paths in `/containers/create` to Wine's `drive_c` |
| Wine 9's ConPTY delivers no output | integrated terminal shows nothing | use WineHQ Wine 11+ (`setup.sh` unpacks `wine-devel` to `/opt/wine-devel`) |
| Wine's conhost rejects `--inheritcursor` (portable-pty's `PSEUDOCONSOLE_INHERIT_CURSOR`) and exits | terminal reads EOF at once | `conpty_shim.c`: sideloaded `conpty.dll` that clears that flag |
| Wine's console can't render Fresh's TUI (VT output mangled) | can't drive `fresh.exe` interactively | use the e2e harness, which renders to an in-memory screen |
| Windows Node doesn't use this machine's HTTPS proxy | `npm install` under Wine can't reach the registry | `npm pack` on Linux, install the tarball offline |
| Wine 9's `cmd` can't run npm's `devcontainer.cmd` (`goto` trick) | silent no-op | fixed in Wine 11+ |
| Some Wine builds abort without `/run/user/$UID` | `free(): invalid pointer` at startup | `setup.sh` creates it |

What this cannot tell you: anything about Docker Desktop itself (WSL2
backend, file-sharing performance, its own path edge cases such as `\\wsl$`
workspaces), or Windows Terminal / real conhost rendering.

## Findings so far

1. **Shell fails to open when `docker` is not on the *registry* PATH.**
   portable-pty (0.9) builds a child's environment on Windows from
   `HKLM\…\Session Manager\Environment` + `HKCU\Environment`, replacing the
   editor process's `PATH`, and passes the resolved program as
   `lpApplicationName` (bare `docker` if its own search misses, which
   `CreateProcessW` then neither searches for nor suffixes with `.exe`).
   Attach, the env probe and `devcontainer up` resolve `docker` with the
   process `PATH`, so they work, and then the terminal fails with
   `Failed to open terminal: Failed to spawn shell 'docker': CreateProcessW … File not found`.
   Reproduce: `"$WINE" reg delete 'HKCU\Environment' /v PATH /f`, then
   `run-test.sh`. Hits anyone whose `docker` comes from a PATH set in a shell
   profile (e.g. PowerShell `$env:PATH += …`), a dev shell or a portable Docker CLI.
2. Rebuild **does** rebuild the image for a changed Dockerfile (both `build`
   and `dockerComposeFile` configs, via `up --remove-existing-container`).
   Candidates for "rebuild doesn't rebuild" that remain open:
   - there is no "rebuild without cache" (`--build-no-cache`), so cached
     layers (`apt-get install`, a moved `:latest` base) survive a Rebuild;
   - on a `cmd` host the build log is written only when `up` exits (it stays
     empty for the whole build);
   - cancelling on Windows kills `cmd.exe` but not the Node process under
     it, so a cancelled `up` keeps building and can race a following Rebuild.
