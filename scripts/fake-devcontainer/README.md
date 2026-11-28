# Fake devcontainer / docker CLI

Stand-in for `devcontainer` and `docker` so Fresh's devcontainer plugin
flows can be exercised without Node, `@devcontainers/cli`, a Docker
daemon, or any container images. It is one Rust program,
[`crates/fresh-editor/src/bin/fake_devcontainer.rs`](../../crates/fresh-editor/src/bin/fake_devcontainer.rs),
built by the `test-fakes` feature and run under the names `devcontainer`
and `docker`. It is the same on every platform, Windows included.

The e2e tests get it through `HarnessOptions::with_fake_devcontainer()`.
The program's own documentation lists its state files and knobs.

The suites that use it are compiled only with that feature, which is not
a default one (a default feature would install the fake with Fresh). CI
turns it on; to run them locally:

```bash
cargo test -p fresh-editor --features test-fakes --test all_tests devcontainer
```

## Manual use

```bash
source scripts/fake-devcontainer/activate.sh
mkdir -p /tmp/wkspc/.devcontainer
cat > /tmp/wkspc/.devcontainer/devcontainer.json <<'JSON'
{
  "name": "fake",
  "image": "mcr.microsoft.com/devcontainers/base:ubuntu",
  "forwardPorts": [8080, 5432],
  "initializeCommand": "echo init >&2",
  "postCreateCommand": "echo postcreate >&2"
}
JSON
./target/debug/fresh /tmp/wkspc
```

`activate.sh` builds the fake, links it into
`target/fake-devcontainer-bin` as `devcontainer` and `docker`, prepends
that to `$PATH`, and sets `FAKE_DEVCONTAINER_STATE` if unset (default
`$XDG_CACHE_HOME/fake-devcontainer`).

## Limitations

- `docker exec` runs the command on the **host**, in a POSIX userland:
  the system's on Unix, Git for Windows' `usr\bin` on Windows
  (`FAKE_DC_POSIX_BIN`). There is no isolation, no in-container PATH,
  no in-container filesystem. Good enough for the Fresh-side flows
  (terminal, lifecycle commands, log surfaces); not good enough to
  validate that the LSP available *inside* a real image works.
- On Windows a Linux `PATH` passed with `docker exec -e` is recorded but
  not applied: programs are found through the userland and the host's
  `PATH`.
- The plugin's filesystem authority is `kind: "local"` so file I/O never
  goes through Docker — that's faithfully captured by the fake.
- Port mappings are text only; nothing actually listens.
- The fake is intentionally forgiving about unknown flags (real
  `@devcontainers/cli` accepts dozens). If the plugin grows a flag we
  must act on, add it explicitly.
