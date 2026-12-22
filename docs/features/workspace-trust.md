# Workspace Trust

Opening a folder can expose Fresh to repo-controlled code execution — language servers, build scripts, task runners, and environment activation all run programs the project chooses. Workspace Trust gates that execution per folder.

## Trust Levels

A workspace is always in one of three levels, shown by the `{trust}` element at the left of the status bar:

| Level | What runs |
|-------|-----------|
| **Restricted** (default) | System tools found on `$PATH` (`ripgrep`, the system `python`), and `git` outside a repository. Blocks `git` inside a repository (a repository's settings can name programs git runs), executables and scripts *inside* the project (`./gradlew`, `.venv/bin/python`, `node_modules/.bin/*`), environment activation, and language servers. |
| **Trusted** | Everything: language servers, build scripts, tasks, environment activation, and the programs Markdown runs on code blocks. |
| **Blocked** | Nothing — no system tools, language servers, scripts, or tasks. |

Every folder opens **Restricted** until you decide, whatever it contains: what a folder holds when you open it says nothing about what it holds after the next `git pull`. Fresh never trusts a folder on your behalf.

The programs [Markdown](./markdown.md#trusted-folders-only) runs on a document's code blocks (diagrams, math, Lean) wait for the same decision: a document's text can ask them to run code.

## Granting Trust

Opening a folder asks nothing. The first time something needs trust in a folder you haven't decided about — git in a repository, a language server set to start by itself, activating the project's environment, `dotnet restore` — Fresh asks, naming what wants to run (for example *Wants to run: git*). There are three choices: **Trust folder & Allow Tooling** (`T`), **Keep Restricted (Default)** (`K`), **Block All Execution** (`B`). Select one with the arrow keys or its letter, then press `Enter` to confirm. A folder where nothing ever needs trust is never asked about.

**Cancel** (`Esc`) puts the question off: the folder stays Restricted and undecided, and Fresh doesn't ask again until you restart it or open the dialog yourself. **Keep Restricted** is an answer: it is remembered, and Fresh stops asking.

Once you trust a folder, what waited starts: language servers for the files already open, git's status in the status bar, file explorer and gutter, the project's environment. Lowering a folder's trust, in the terminal or in a browser on the same folder, stops its language servers and deactivates the project's environment in both; trusting it again starts them again.

You can change the level any time:

- Click the `{trust}` element in the status bar.
- Run **Workspace Trust…** from the command palette (`Ctrl+P`) to reopen the dialog. In a folder with no executable markers (a folder of documents) it is titled **Workspace Trust** rather than a security warning, since nothing was found that would run.

In the browser (`fresh --web`), the same question comes up the same way, with the same three choices; **Trust Workspace** in the File menu trusts the folder. The decision belongs to the folder, not the window you answered in: answering in a browser closes the question in the terminal editor and in every other page on the folder, and putting it off there puts it off everywhere.

The decision is remembered per folder across restarts. Changing the level resets only the active workspace, not the whole editor.

A folder on another machine (`fresh user@host:path`, an SSH session from the Orchestrator, a workspace on an SSH host in the browser) has a decision of its own, remembered for that host. Trusting `/home/me/proj` on your machine does not trust `/home/me/proj` on a server, and a session opened from a trusted project does not inherit its trust. Each remote folder is asked about the first time something needs it there. Until it is trusted, git does not run there under Restricted, since this machine can't tell whether the folder is in a repository. Opening a file (`fresh user@host:path/file.rs`) decides for the folder that holds it. Decisions made by earlier versions for remote folders are not carried over, so those folders ask once more.

Each workspace's decision covers what runs for it, whichever window is in front: the Orchestrator dock runs a workspace's git (its branch, changes and linked worktrees) under that workspace's own trust, so a repository nobody trusted is not read on a trusted window's behalf, and a trusted one is not asked about as the window in front.

::: tip
Plugins can *ask* for trust (`editor.requestWorkspaceTrust`) but can never grant it themselves — only you can.
:::

Folders that an earlier version of Fresh trusted automatically (they had no project files when first opened) count as undecided, and are asked about the first time something needs trust.

## Environments

When a workspace is trusted, Fresh detects and activates a project environment so terminals, formatters, and language servers see the right `PATH` and variables. Detection is marker-based:

| Detector | Markers | Kind |
|----------|---------|------|
| `.venv` / `venv` | `.venv/` or `venv/` with an interpreter inside | path-only |
| direnv | `.envrc` | shell |
| mise | `mise.toml`, `.mise.toml`, `.tool-versions` | shell |
| pipenv | `Pipfile` | shell |
| poetry | `poetry.lock` | shell |

The first matching detector wins. **Path-only** environments (a virtualenv) activate silently once the workspace is trusted — no extra prompt. **Shell** environments (direnv/mise/pipenv/poetry) run a snippet and are gated on trust. A bare `.venv` directory with no interpreter does not auto-activate.

The active environment applies uniformly across every backend — the integrated terminal, Docker / devcontainers, Kubernetes, and SSH. To see it in the status bar, add the **Environment** element (see [Status Bar](../configuration/index.md#status-bar)); clicking it activates the detected environment, asking for trust first if needed.

### Customizing detectors

Detectors are listed in **Settings → Env → Detectors** and are user-extensible: **[+] Add new** adds one, and opening a row edits it. Each entry has a **Name** (the pill label), a list of **Markers**, a **Kind** (`path-only` or `shell`), an activation **Snippet**, and an optional **Require** list of evidence paths:

![Settings at Env, with the Detectors list: .venv, venv, direnv, mise, pipenv and poetry, then Add new](/images/settings-env-detectors.png)

::: details Show JSON
```jsonc
{
  "env": {
    "detectors": [
      {
        "name": "conda",
        "markers": ["environment.yml"],
        "kind": "shell",
        "snippet": "eval \"$(conda shell.bash hook)\" && conda activate ."
      }
    ]
  }
}
```
:::

Listing `detectors` replaces the built-in set, so re-add the defaults you still want. Most users never need to touch this — the built-ins cover the common Python and shell tools.

See also [Remote Editing (SSH)](./ssh.md) and [Devcontainers](./devcontainer.md).
