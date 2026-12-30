# Daemon Mode

> **Formerly "Session Mode" / "Session Persistence".** Daemon mode was
> previously called *session mode*, and this page was titled *Session
> Persistence*. The terminology changed to avoid the overloaded word
> "session"; the old CLI form `fresh --cmd session …` still works as an
> alias, and this page keeps its `/features/session-persistence` URL so
> existing links and bookmarks continue to work.

> **Palette:** `Detach`. **CLI:** `fresh`, `fresh -a`, `fresh --cmd daemon list|new|kill`, `fresh --restore`, `fresh --no-restore`. **Config:** `auto_attach`, `open_last_workspace`, `editor.hot_exit`, `editor.restore_previous_session`, `editor.ephemeral_file_patterns`.

Detach from Fresh and reattach later, similar to tmux. The Fresh daemon keeps running in the background, so your editor state survives even after you close the terminal.

## Auto Attach (a bare `fresh`)

Typing `fresh` with nothing after it opens the workspace for the directory
you typed it in, with the workspace dock on screen if you opened it yourself
(View ▸ Orchestrator Dock). It runs as a daemon, so the session outlives the
terminal, and a second bare `fresh` anywhere reattaches to that same editor
instead of starting a second one — switched to the workspace for *that*
directory. Your other workspaces stay open in the daemon; the dock lists them (see
[Orchestrator](./orchestrator.md)).

```bash
fresh            # this directory's workspace, in the shared daemon
fresh notes.md   # unaffected: an editor here, on this file
```

Typed in one of Fresh's own terminals — whether the editor around it is the
daemon or a plain one, so whatever Auto Attach says — nothing starts a second
editor inside that terminal: you are already in Fresh. A bare `fresh` or `fresh -a` says so and
exits; `fresh --simple`, `fresh -a NAME` and piped input (`cmd | fresh`) are
refused the same way, with an error. `fresh FILE` and `fresh DIR` still open
files and workspaces in that editor. To start a separate editor in the terminal
anyway, clear `FRESH_SESSION` for the command, as the message suggests:
`FRESH_SESSION= fresh --simple`.

To have a bare `fresh` reopen the workspace you used last instead, wherever
you type it, turn on **Open Last Workspace** (`"open_last_workspace": true`).
It works with Auto Attach on or off, and changes nothing for `fresh
DIR`, `fresh FILE` or any other run with arguments.

The rule is exactly "the command line is empty". A file, or any flag, means
*just this, here*, and behaves as it always has. A first run — no saved
workspaces — sets up a workspace for the current directory and opens the
welcome screen beside an empty buffer, as any launch does.

Turn it off with **Auto Attach** in the Settings UI, the checkbox at the
bottom of the welcome screen, or `"auto_attach": false` in `config.json` (the
setting was called `orchestrator_mode` before; that name is still read).
With it off, a bare `fresh` is a plain editor in this terminal, in this
directory, with no daemon.

Under the hood this is one shared daemon named `orchestrator`, so it shows up
in `fresh --cmd daemon list` and `fresh -a orchestrator` attaches to it
explicitly.

See also: [Remote Editing (SSH)](./ssh.md) for pairing daemon mode with remote backends, and [Devcontainers](./devcontainer.md) for routing through a container.

## Hot Exit

All buffers — including unnamed scratch buffers — can keep their unsaved changes across restarts. When you quit with unsaved changes, choose **Quit (recoverable)** and they come back the next time you open Fresh; detaching from a daemon keeps them too. Configurable via the `editor.hot_exit` setting (default: on).

With `editor.hot_exit` off, quitting asks you to save or discard every unsaved buffer, unnamed ones included, and offers no way to keep them for later. Fresh only drops unsaved work you chose to discard: work left by a crash, by an exit that asked nothing (Force Quit, a daemon shutting down, the GUI window closing) or by a workspace window closed from the Orchestrator is kept and comes back the next time that project is opened.

Unsaved changes belong to the workspace they were last edited or opened in, and come back with it. A file's also come back wherever the file is opened, from any project and however Fresh is launched, and are that workspace's from then on; if the file changed on disk since you opened or last saved it, it opens as it is on disk and its unsaved version comes back in a tab beside it, marked "(unsaved copy)". What a launch that saves no workspace leaves (`fresh FILE`, `--no-restore`) goes to the next workspace opened on its folder. An unsaved change shown by `--no-restore` stays its own workspace's until you edit it. **Recover Unsaved Buffer** in the command palette, in the terminal and the browser, lists every unnamed buffer left anywhere, with the folder it was left in, and brings the one you pick into the current window: from any launch, `fresh FILE` included, and even if that folder is gone. While the editor that holds them is still running — a detached daemon, say — they stay with it.

A file has one buffer across all of an editor's workspaces. Opening a file that another workspace already has open takes you to it there, and a workspace restored after another took the file comes back without its own tab for it. A second Fresh opening a file the first has open gets it read-only until the first closes it, so a file never has two unsaved versions.

## Workspace Storage

Each workspace's state (open files, split layout, plugin state) is restored on startup by default. Control this with:

- **Restore Previous Session** (Settings UI; `editor.restore_previous_session`, default on) — when off, Fresh starts without your last tabs and splits, but still saves the workspace when you quit, and still brings back unsaved "hot-exit" content (dirty files and unnamed buffers).
- **`--no-restore`** (CLI) — for this one launch, neither restores nor saves the workspace. Unsaved hot-exit content still comes back.
- **`--restore`** (CLI) — force a full workspace restore even when the config flag is off. Mutually exclusive with `--no-restore`.

### Ephemeral files

Some files are rewritten behind the editor's back, so a remembered cursor or scroll position would point into content that no longer exists. `editor.ephemeral_file_patterns` (default `["**/.git/**"]`) lists those files; their per-file state is never saved and never restored. The default covers git's scratch files — `COMMIT_EDITMSG`, `MERGE_MSG`, `TAG_EDITMSG`, rebase todo lists — which matters when Fresh is your `core.editor`.

Entries use the same dialect as `languages.*.filenames`: a literal entry matches the file name exactly, an entry containing `*` or `?` is a glob, matched against the whole path when it names directories (`**/.git/**`, `build/**`) and against the file name otherwise (`*.tmp`). Set it to `[]` to remember state for every file.

## Quick Start

```bash
# Start or attach to the background editor
# (with Auto Attach on, this is the shared one, the same as a bare `fresh`)
fresh -a

# Detach: File > Detach (or Command Palette > "Detach")
# Terminal closes, but the Fresh daemon keeps running in the background

# Reattach later
fresh -a

# List all running daemons
fresh --cmd daemon list
```

The `daemon` subcommand is an alias for the older `session` subcommand; both forms work (e.g. `fresh --cmd session list` is equivalent to `fresh --cmd daemon list`).

## Direct vs Daemon Mode

| Command | Mode | Description |
|---------|------|-------------|
| `fresh myfile.txt` | Direct | Just that file: no background process, no workspace restored or saved, no dock. See [Opening Files](#opening-files). |
| `fresh --simple` | Direct | The same, with or without files: an empty buffer in this terminal. |
| `fresh --diff A B` | Direct | The two files side by side, both editable. See [Compare Files](./compare-files.md). |
| `fresh` | Daemon | Auto Attach: the shared `orchestrator` daemon, in this directory's workspace, and the dock once you have opened it. Direct when `auto_attach` is off. |
| `fresh -a` | Daemon | With Auto Attach on, a bare `fresh` *is* `fresh -a`: the one shared background editor (files given with `-a` open there too) — unless a per-directory daemon is already running in this directory, or the files name a remote host, which keep their own daemon. With it off, `fresh -a` is a background daemon for this directory. Supports detach/reattach. |
| `fresh --web [ADDR]` | Daemon | Foreground daemon that also serves the browser UI (experimental). |

Use daemon mode for long-running tasks or remote work where the connection may drop.

`--web` (available in builds with the experimental `web` feature) starts the same
daemon and additionally serves the editor to a browser. It is one editor with two
front ends: `fresh -a` in that directory attaches a terminal to the session the
browser is looking at, edits made in either show up in the other, and closing one
leaves the session running for the other. The rendered grid fits the smallest
connected viewport, so a larger window letterboxes. If a daemon is already running
in the directory, `--web` says so rather than shadowing it — name a separate one
with `--session-name NAME`.

## Opening Files

`fresh FILE…` is about those files, not a session. It:

- opens only the files you named — the project's workspace (tabs, splits, layout) is neither restored nor saved, so quitting leaves it as your last full session left it;
- brings back those files' own unsaved changes (hot exit), but no other file's or unnamed buffer's — those stay stashed for the next `fresh` in the project, and **Recover Unsaved Buffer** lists the unnamed ones;
- does not open the dock, even if you left it open last time, and does not read the list of saved workspaces until you open the dock;
- runs in this terminal and returns when you quit — no daemon.

Search history, crash recovery, remembered cursor positions and the Workspace Trust question work as in any launch.

`fresh --simple` is the same launch without needing a file: with no arguments it opens an empty buffer in this terminal, with no session restored or saved, no dock, no file explorer (`fresh --simple DIR` included) and no daemon. The dock and the rest of the Orchestrator stay available — open the dock from the command palette and your workspaces load then.

A bare `fresh`, `fresh DIR` and `fresh -a` are sessions: they restore and save the workspace. `fresh DIR` also opens the file explorer, unless you closed it in that directory yourself. To make `fresh FILE` a session too, pass `--restore`, or turn off `editor.skip_session_restore_when_files_passed` to do it for every launch.

## How It Works

With `-a`, Fresh starts a background daemon. The terminal is a lightweight client relaying input/output.

```
Terminal (Client)  ←→  Unix Socket  ←→  Fresh Daemon (Background)
     ↓                                        ↓
  Your keyboard                         Editor state
  Your screen                           Open files
                                        Running terminals
```

Detaching exits only the client; the daemon keeps running. It never shuts itself down: it runs until you quit it (Ctrl+Q ▸ Quit and Stop All, or `fresh --cmd daemon kill`), however long nothing is attached.

## Commands

| Command | Description |
|---------|-------------|
| `fresh -a` | Attach to the background editor, starting it if needed: the shared one with Auto Attach on (unless this directory has its own daemon running), else this directory's |
| `fresh -a <name>` | Attach to a named daemon |
| `fresh --cmd daemon list` | List running daemons |
| `fresh --cmd daemon new <name>` | Start a new named daemon and attach to it |
| `fresh --cmd daemon open-file <name> <files> [--wait]` | Open files in a daemon (starts and attaches if needed) |
| `fresh --cmd daemon kill` | Kill the daemon for the current directory |
| `fresh --cmd daemon kill <name>` | Kill a named daemon |
| `fresh --cmd daemon kill --all` | Kill all daemons |

### Named Daemons

For multiple daemons in the same directory:

```bash
fresh --cmd daemon new feature-work
fresh --cmd daemon list
fresh -a feature-work
```

### Opening Files in a Daemon

Open files in a running daemon without attaching to it. If no daemon is running, one is started and the client attaches interactively. `.` names the current directory's own daemon; to open files in the shared Auto Attach editor, use `orchestrator` as the name:

```bash
# Open file in the current directory's daemon (use "." for the name)
fresh --cmd daemon open-file . src/main.rs

# Open file at specific line and column
fresh --cmd daemon open-file myproject src/lib.rs:42:10

# Open multiple files
fresh --cmd daemon open-file . file1.rs file2.rs
```

This is useful for integrating Fresh with file managers or other tools—files open in the existing editor without starting a new terminal.

### Blocking Until Done (`--wait`)

The `--wait` flag keeps the CLI process alive until the user is done with the file. The process exits when:

- The **popup is dismissed** (press Escape) — if the file was opened with an `@"message"`
- The **buffer is closed** — if no message was given

```bash
# Open a file and block until the user closes the buffer
fresh --cmd daemon open-file . src/main.rs --wait

# Open at a line with a popup message — blocks until popup is dismissed
fresh --cmd daemon open-file . 'src/main.rs:42@"Review this function"' --wait
```

If no daemon is running, one is started automatically and the client attaches interactively (`--wait` is ignored in this case — quit or detach normally).

#### Use as Git's Editor

```bash
git config --global core.editor fresh
```

`git commit`, `git rebase -i` and friends then [open just that file](#opening-files) in the terminal git started, and git continues when you quit. `fresh --wait` is accepted and does nothing, for tools that add it.

Routing git through a daemon (`fresh --cmd daemon open-file . --wait`) still works, but the file then opens in that daemon's workspace, next to whatever else it has open. If nothing is attached to the daemon, your terminal attaches to it rather than leaving git waiting on an editor nobody can see.

#### Annotated Code Walkthroughs

Combine `--wait` with [range selection and popup messages](../getting-started/#selecting-a-range-and-showing-a-message) to walk a user through code one location at a time. Each command blocks until the user presses Escape, then the next location opens:

```bash
fresh --cmd daemon open-file . 'src/parse.rs:10-25@"Step 1: The parser entry point"' --wait
fresh --cmd daemon open-file . 'src/eval.rs:80-95@"Step 2: Expression evaluation"' --wait
fresh --cmd daemon open-file . 'src/emit.rs:5@"Step 3: Code generation starts here"' --wait
```

Popup messages support markdown. Use `$'...'` quoting for multi-line messages:

```bash
fresh --cmd daemon open-file . \
  $'src/main.rs:1-15@"**Overview**\n\nThis is the entry point.\nNote the error handling on line 12."' --wait
```

#### Programmatic Integration

The `--wait` blocking behavior makes `daemon open-file` composable with any tool that needs to present files to a user and wait for acknowledgement:

```bash
# Code review script
for file in $(git diff --name-only HEAD~1); do
  fresh --cmd daemon open-file . "$file@\"Review this file\"" --wait
done

# Step through grep matches
grep -rn "TODO" src/ | while IFS=: read -r file line _; do
  fresh --cmd daemon open-file . "$file:$line@\"TODO found here\"" --wait
done
```

### Detaching

- **Detach** (File → Detach, or "Detach" in the command palette): the client exits and the daemon keeps running.
- `Ctrl+Q` asks first: **Detach** (the default) closes Fresh in this terminal only and leaves it running, and **Quit and Stop All** closes it everywhere, with its terminals and what runs in them.

### More Than One Terminal

A `fresh` run in another terminal joins the editor that is already open rather than starting its own. Both terminals then show the same files, and what is typed in either one goes to the editor. When a terminal joins, every terminal showing the editor gets a notice that says so ("Open in 2 terminals"), with **Detach** in it. The notice doesn't take the keyboard: **Alt+T** focuses it, or keep typing. When one leaves, the status bar says how many are left. After a restore, the status bar says how many files came back, and from which daemon if you named it (`fresh -a NAME`).

## Terminals That Restore Running Programs (OSC 7577)

Some terminals can reopen their tabs after they restart — an update, a crash, a reboot — and bring back the *program* each tab was running, not just a shell in the right directory. They do it with the [Program Resume protocol](https://www.superlogical.com/rex/docs/build/program-resume) (OSC 7577): the terminal hands each tab a secret in `OSC7577_TOKEN`, and a program running there tells the terminal, signed with that secret, the command that resumes it.

Fresh speaks it on its own when the terminal offers it; there is nothing to set up. To turn it off, use **Settings → Editor → Startup → Resume In Terminal** (`editor.resume_in_terminal`, default on). The command it reports depends on how it was started:

| Launch | Reported command | Brings back |
|---|---|---|
| `fresh`, `fresh DIR` (direct mode) | `fresh --restore` in that directory | the workspace, as it was saved |
| `fresh FILE…` | `fresh /abs/FILE…` | the same files |
| `fresh --diff A B` | `fresh --diff /abs/A /abs/B` | the same comparison |
| bare `fresh` with Auto Attach | `fresh` | this terminal, attached to the shared daemon |
| `fresh -a [NAME]`, `--cmd daemon attach/new NAME` | `fresh -a [NAME]` | the daemon if it is still running, else a new one that restores its workspace |

`--config`, `--no-plugins`, `--no-init` and `--safe` are carried along. `--locale` is not, because Fresh saves it to your config when you pass it. Fresh reports again after it is suspended and resumed (`Ctrl+Z`, `fg`), and withdraws the report when you **quit** — or detach — so the terminal doesn't bring back an editor you closed on purpose. Being killed with the terminal (`SIGHUP`, `SIGTERM`, a lost connection), or a daemon that dies under its clients, keeps it.

Nothing is reported for launches that can't be reproduced or aren't yours to resume: `--wait` (an `$EDITOR` for git and friends), reading stdin, an SSH remote, and `--no-restore`.

Fresh also plays the terminal's part for its own terminals: see [Programs That Resume Themselves](./terminal.md#programs-that-resume-themselves).

## Limitations and Pitfalls

### Resource Usage

Each daemon consumes memory for open files, terminal scrollback, and LSP servers. Use `fresh --cmd daemon list` periodically to check for forgotten daemons.

### Terminal State

When reattaching, terminal size may differ and some applications may not render correctly after resize. Scrollback is preserved but limited by buffer size.

### Platform Differences

| Platform | IPC Mechanism |
|----------|---------------|
| Linux/macOS | Unix domain sockets |
| Windows | Named pipes |

### Known Issues

1. **Stale sockets**: If Fresh crashes, socket files may remain. See [Socket Locations](#socket-locations) for cleanup.
2. **Signal handling**: Some signals don't propagate to daemon terminals.

## Troubleshooting

### "Connection refused"

The daemon may have crashed. Run `fresh --cmd daemon list` to clean up its leftover sockets, then `fresh -a` again.

### Daemon not found

Unnamed daemons are keyed by working directory, so `fresh -a` and `fresh --cmd daemon kill` only find one when run from the directory it was started in. From anywhere else, pass the daemon's name as shown by `fresh --cmd daemon list`.

### High memory usage

Check for forgotten daemons with `fresh --cmd daemon list`.

## Socket Locations

| Platform | Location |
|----------|----------|
| Linux | `$XDG_RUNTIME_DIR/fresh/` or `/tmp/fresh-$UID/` |
| macOS | `/tmp/fresh-$UID/` |
| Windows | `%LOCALAPPDATA%\fresh\sockets\` |
