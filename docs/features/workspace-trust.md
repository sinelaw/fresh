# Workspace Trust

Opening a folder can expose Fresh to repo-controlled code execution — language servers, build scripts, task runners, and environment activation all run programs the project chooses. Workspace Trust gates that execution per project: a program that works on a file needs that file's project to be trusted.

A project is the git repository around a file, or without git the nearest folder with project files (`Cargo.toml`, `package.json`, `.envrc`, …). Your home folder never counts as one. A folder in no project is decided on by itself. A decision covers the whole project: opening `proj/src` uses the decision for `proj`, unless you decided on `proj/src` itself with an earlier version.

## Trust Levels

A project is always in one of three levels. The `{trust}` element at the left of the status bar shows the level of the active file's project:

| Level | What runs |
|-------|-----------|
| **Restricted** (default) | System tools found on `$PATH` (`ripgrep`, the system `python`), and `git` outside a repository. Blocks `git` inside a repository (a repository's settings can name programs git runs), executables and scripts *inside* the project (`./gradlew`, `.venv/bin/python`, `node_modules/.bin/*`), environment activation, language servers, formatters and `on_save` commands, and [project settings that run programs](#project-settings). |
| **Trusted** | Everything: language servers, build scripts, tasks, environment activation, and the programs Markdown runs on code blocks. |
| **Blocked** | Nothing — no system tools, language servers, scripts, or tasks. |

Every folder opens **Restricted** until you decide, whatever it contains: what a folder holds when you open it says nothing about what it holds after the next `git pull`. Fresh never trusts a folder on your behalf, unless you make that your [default](#default-for-new-folders).

The programs [Markdown](./markdown.md#trusted-folders-only) runs on a document's code blocks (diagrams, math, Lean) wait for the same decision: a document's text can ask them to run code.

## Granting Trust

Opening a folder, and opening and saving files in it, asks nothing and records nothing. What would start by itself there and needs trust — a language server, git for the gutter and status bar, the project's environment, `dotnet restore`, format on save — stays off, and the status bar shows **Restricted**.

Fresh asks when *you* do something that needs trust in a project you haven't decided about: a git command such as **Git Log**, **Format Buffer**, **Env: Activate**, attaching to the project's dev container. Where it is one program, it names it (for example *Wants to run: git*). Run the command again once you've trusted the project.

To trust a project without waiting for a question, click **Restricted** in the status bar.

| Choice | Effect |
|--------|--------|
| **Trust** | Everything can run. What was waiting starts at once. |
| **Keep restricted** (preselected) | Programs that could run the project's code stay off. |
| **Not now** (`Esc`) | Puts the question off (below). |

Click one, or go to it with the arrow keys or `Tab` and press `Enter`. Tick **Do this for every folder and don't ask again** (`Space` when it has the focus, or a click) to make the choice your [default for new folders](#default-for-new-folders).

**Not now** puts the question off: the folder stays Restricted and undecided, and Fresh doesn't ask again until you restart it or open the dialog yourself. **Keep restricted** is an answer: it is remembered, and Fresh stops asking. Either way, a command that needs trust says so in the status bar.

Once you trust a folder, what waited starts: language servers for the files already open, git's status in the status bar, file explorer and gutter, the project's environment. Lowering a folder's trust, in the terminal or in a browser on the same folder, stops its language servers, drops the project's settings that run programs and deactivates its environment in both; trusting it again starts them again.

You can change the level any time:

- Click the `{trust}` element in the status bar.
- Run **Workspace Trust…** from the command palette (`Ctrl+P`) to reopen the dialog.
- Run **Block Process Execution** from the command palette to block it.

Each is about the active file's project, which the dialog names.

In the browser (`fresh --web`), the same question comes up the same way: trust or keep restricted, this project or every folder. **Trust Workspace** in the File menu trusts the active file's project. The decision belongs to the folder, not the window you answered in: answering in a browser closes the question in the terminal editor and in every other page on the folder, and putting it off there puts it off everywhere.

The decision is remembered per folder across restarts. Changing the level resets only the active workspace, not the whole editor.

A folder on another machine (`fresh user@host:path`, an SSH session from the Orchestrator, a workspace on an SSH host in the browser) has a decision of its own, remembered for that host. Trusting `/home/me/proj` on your machine does not trust `/home/me/proj` on a server, and a session opened from a trusted project does not inherit its trust. Each remote folder is asked about the first time you do something that needs it there. Until it is trusted, git does not run there under Restricted, since this machine can't tell whether the folder is in a repository. Opening a file (`fresh user@host:path/file.rs`) decides for the folder that holds it. Decisions made by earlier versions for remote folders are not carried over, so those folders are undecided again.

Each workspace's decision covers what runs for it, whichever window is in front: the Orchestrator dock runs a workspace's git (its branch, changes and linked worktrees) under that workspace's own trust, so a repository nobody trusted is not read on a trusted window's behalf, and a trusted one is not asked about as the window in front.

::: tip
Plugins can *ask* for trust (`editor.requestWorkspaceTrust`) but can never grant it themselves — only you can.
:::

Versions up to 0.5.11 trusted some folders by themselves, and up to 0.5.13 the record doesn't say who decided. Since that can't be told from your own decision, a folder recorded as **Trusted** by any of those versions opens **Restricted** and undecided, and the status bar says *Trust project again*. **Restricted** and **Blocked** from those versions still count.

## Project Settings

A project's own config (`.fresh/config.json`, `.fresh/session.json`, or `config.json` in its root) applies as you open it, except for what decides which programs run. Until you trust the project, these are ignored there, and your own settings and the defaults apply:

- `lsp` and `universal_lsp`
- in `languages`: `formatter`, `format_on_save` and `on_save`
- `terminal.shell`, resuming programs in restored terminals, and `terminal.clipboard_write`
- `plugins`, `packages` and `env`
- `keybindings` and keybinding maps
- `editor.external_image_programs`

When a project has such settings, the status bar says that they are off as it opens. They take effect as soon as you trust the project, without a restart, and stop when you restrict it again. (Only turning a plugin on or off waits for the next start.) With several projects open, each window goes by its own project's settings.

Changing one of them in the `[ Project ]` layer of Settings is refused until you trust the project; editing anything else there keeps them as they are.

Your own formatters and `on_save` commands run in the folder of the file's project, and wait for its trust too, since most formatters run code from the project (its plugins, a config script). Saving a file always works: it is saved unformatted, and the status bar says why.

## Files from Other Projects

A file you open from elsewhere (`fresh ../other/main.rs`) goes by its own project's trust: its language server, git, formatter and Markdown programs.

| The file is in | What decides |
|----------------|--------------|
| The open folder, or its project | The open folder's level |
| Another project | That project's own decision, else your default level; else Fresh asks about it when you run something that needs it |
| A folder elsewhere that is in no project | The open folder's level |

- A project you trust stays trusted when you open its files from a folder you kept **Restricted**. **Blocked** is for the whole window: nothing runs, for any file.
- Opening a file of another project, or going to a definition in one (a dependency), never asks about it. A server already running gets the file; git stays off there until you decide.
- A server already running doesn't get files from projects you restricted or blocked. Starting a server yourself is your own decision and isn't gated this way.
- Terminals and the project environment belong to the window, and go by the open folder's level.

## Default for New Folders

To stop being asked, tick the checkbox in the dialog, or set **Settings → Workspace Trust → Default Level** (in the `[ User ]` layer). It decides how every folder you have made no decision for opens:

| Value | Folders without a decision |
|-------|----------------------------|
| `ask` (default) | Open **Restricted**; you are asked when you do something that needs trust |
| `trusted` | Open **Trusted**, no prompt |
| `restricted` | Open **Restricted**, no prompt |
| `blocked` | Open **Blocked**, no prompt |

::: details Show JSON
```json
{
  "workspace_trust": {
    "default_level": "trusted"
  }
}
```
:::

- A level you choose for a folder (status bar or **Workspace Trust…**) always wins over the default, and stays when you change the default.
- The default is not recorded per folder: change it, and every folder you haven't decided on follows it the next time it opens. With the checkbox, open folders follow at once.
- With `trusted`, Markdown code-block programs run without waiting too.
- It is read only from your user config (or the `--config` file). It is ignored in a project's `.fresh/config.json`, so a repository can't trust itself, and plugins can't set it.

::: warning
With `trusted`, any repository you open, including one you just downloaded, can run its code right away.
:::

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
