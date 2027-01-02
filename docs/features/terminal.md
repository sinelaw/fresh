# Integrated Terminal

Fresh includes a built-in terminal emulator.

## Opening a Terminal

All from the command palette (`Ctrl+P`):

*   **Open Terminal** — a terminal in the current split.
*   **Open Terminal to the Right** — a terminal in a new vertical split beside the active pane.
*   **Open Terminal Below** — a terminal in a new horizontal split below the active pane.
*   **Open Terminal in Utility Dock** (`Alt`+backtick) — a terminal in the shared bottom dock, creating the dock if needed.

You can open multiple terminal tabs and switch between them like regular file buffers. The tab bar's **+** button also offers New Terminal / New File.

![A terminal opened to the right of a source file, showing git status, git diff and a syntax check for the file being edited](/images/terminal-split.png)

## Send to Terminal

**Send Selection to Terminal** runs the selected text — or the current line if there's no selection — in the most recently used terminal, and switches focus to it.

## Clickable Paths

`Ctrl+Click` (or `Ctrl`-hover, which underlines the target) opens file paths from terminal output, including scrollback. Paths resolve as absolute (with `~` expansion), then relative to the terminal's working directory, then relative to Fresh's working directory. When the shell reports its working directory with OSC 7 (many prompt setups do; stock bash does not), relative paths also resolve after `cd`, over SSH too.

## Restarting an Exited Terminal

When a terminal's process quits, the tab is marked `claude (exited)` and the buffer stays open as read-only scrollback, frozen exactly on the process's last screen — nothing is written into the output, so the top of that screen isn't pushed out of view. The status bar shows a clickable restart indicator on the bottom-left — `⟳ Restart terminal`, or `⟳ Restart npm` / `⟳ Resume claude` named after whatever was running. A non-zero exit code rides along: `⟳ Resume claude (exit 3)`.

Restart it three ways — all equivalent:

*   **Click the indicator**
*   **Command palette** → **Restart Terminal Process**
*   **View → Terminal → Restart Terminal Process**

The process comes back **in the same buffer**, appending below the existing transcript, so what was there stays where it was and you don't have to open a new terminal and lose your place. The tab drops its `(exited)` marker. This is the same mechanism that reattaches a workspace's terminals when you reopen the editor, now available per buffer and on demand — including the same argv precedence:

1.  the terminal's **agent-resume** argv, if it has one (e.g. `claude --resume <id>`), so a coding agent *rejoins its conversation* rather than starting a fresh one;
2.  otherwise the **launch command** it was started with;
3.  otherwise a plain interactive shell.

Agent resume obeys the `terminal.resume_agents` setting (default on); turn it off to always re-run the launch command instead.

The offer survives the editor, too: quit with a dead terminal and the workspace comes back showing that pane's transcript with the indicator still on it. It comes back *dead* on purpose — reopening a workspace never silently re-runs a process you had finished with, which for an agent would mean resuming the conversation (and spending tokens) unasked. The restart stays one click away.

A **running** terminal is never restarted — the indicator only appears once the process has quit, and asking anyway (from the palette while the split sits in scrollback) reports "Terminal process is still running" rather than killing what's there.

The indicator is the `{terminal_restart}` status-bar element and can be moved or removed via `editor.status_bar.left` / `.right` like any other.

To have a shell's tab close when you `exit` it (or press `Ctrl+D`) instead, turn on **Close On Exit** under **Settings → Terminal** (`terminal.close_on_exit`). A pane the terminal was the only tab of closes with it, like clicking the tab's ×. Terminals running a command — an agent, a plugin's build output — keep their scrollback either way, since reading it is the point.

In a terminal pane, `Ctrl+V` pastes the system clipboard's text. When the clipboard holds no text, for example an image you copied, `Ctrl+V` goes to the program instead, so an agent CLI such as Claude Code can read the image from the clipboard itself. Turn off **Pass Ctrl V Without Text** under **Settings → Terminal** (`terminal.pass_ctrl_v_without_text`) to paste your last yank in that case instead. When the system clipboard can't be read at all (no display, over SSH), `Ctrl+V` pastes your last yank either way.

## Programs That Resume Themselves

Fresh's terminals implement the [Program Resume protocol](https://www.superlogical.com/rex/docs/build/program-resume) (OSC 7577). Each local terminal gives its shell a secret token in `OSC7577_TOKEN`. A program that supports the protocol uses it to tell Fresh how to resume itself, for example `nvim -S <session>` or `lazygit` in a given directory. When the workspace is reopened, that terminal comes back **running the program** in the directory it named, instead of a bare shell. Once the program quits, the terminal is its shell again.

*   Only a signed report counts. Anything else that prints the sequence (a log being `cat`'d, a remote host) is ignored.
*   The report must come from a process still running in that terminal when the workspace is saved. A program you quit, or one that sent `clear`, leaves nothing behind.
*   A resumed program keeps its record across further restarts until it reports again or exits.
*   Records are saved as they change (within a second), not only at quit, so a program still comes back after Fresh is killed — logout, reboot, a crash. A program that exits a second or two before Fresh does (as at logout) still counts as running.
*   A resumed program starts in the directory it reported, else the one it was in when it reported, else the workspace root — never a directory a shell merely announced (OSC 7).
*   Nothing is resumed when the directory it reported is gone, or when Fresh runs as root unless `terminal.resume_programs_as_root` is on. Container and SSH terminals never get a token, and neither does a `terminal.shell` that leaves the machine or the user (`ssh`, `distrobox`, `toolbox`, `sudo`, … — also behind `env` or `nice`). It is off on Windows. A program that can't be started (no longer installed, say) leaves the terminal as the shell it was.
*   A terminal with an Orchestrator agent-resume spec comes back the way its launcher configured (`terminal.resume_agents`), whatever the agent itself reported.
*   The program runs directly, never through shell source. It starts with the terminal's environment, not your shell's startup files.

Turn it off with **Settings → Terminal → Resume Programs** (`terminal.resume_programs`, default on): terminals then get no token, so nothing is recorded or resumed, and restored terminals come back as shells.

Fresh is also a resumable program itself, in any terminal that offers the protocol; see [Daemon Mode](./session-persistence.md#terminals-that-restore-running-programs-osc-7577).

## Terminal Modes

The terminal has two modes, and a status message announces each switch:

1.  **Terminal Mode**: Your keyboard input goes directly to the shell. The scrollbar is hidden and the grid uses the full split width.

2.  **Scrollback Mode**: The terminal output becomes a read-only buffer that you can scroll through, search, and copy text from.

**Per-split:** The mode is a property of each split, not the terminal as a whole. If you show the same terminal in two splits, one can sit in scrollback (frozen at some point in history) while the other keeps streaming the live output — and each split keeps its own mode even when it isn't focused. Disable **Automatic Scroll** (below) to hold a split in scrollback while output keeps arriving.

## Switching Between Modes

*   **`Ctrl+Space`**: Toggle between terminal mode and scrollback mode
*   **`Ctrl+]`**: Exit terminal mode (same as `Ctrl+Space`)
*   Typing a character in scrollback mode also returns to terminal mode, and the character goes to the program.
*   **Mouse wheel**: Scrolling up on a terminal whose program hasn't asked for the mouse (and isn't full-screen) enters scrollback. A view scrolled up into history keeps its place while the program goes on printing, as in any terminal emulator, and scrolling back down past its end returns to terminal mode, following the output again. The view is a snapshot of the moment you scrolled up: lines printed meanwhile appear once you're back at the live terminal, and scrolling up again reaches them. A wheel-down on a live terminal leaves it live. Programs that enable mouse reporting get the wheel themselves, and full-screen programs such as `less` get it as arrow keys.

## Keyboard Capture

While a terminal has focus, only the editor's top-level keys reach the editor, such as the command palette and Quick Open (`Ctrl+P`), the menus, moving between splits and tabs, quitting, and the terminal's own keys listed on this page. Every other key goes to the program. That includes `Ctrl+B` and `Ctrl+E`, which the shell uses for line editing, so they don't toggle or focus the file explorer from a terminal.

To send the remaining editor keys to the terminal too:

*   **`F9`**: Toggle keyboard capture mode
*   When keyboard capture is enabled, all keys except `F9` are sent to the terminal
*   **Visual indicator:** The UI dims (menu bar, status bar, other splits) to clearly show focus is exclusively on the terminal

To hand one particular key to the program for good, bind it to `noop` in the `terminal` context with the [Keybinding Editor](./keybinding-editor.md). In a terminal, a `noop` binding passes the key through rather than swallowing it.

## Scrollback Navigation

In scrollback mode, you can use standard editor navigation:

*   **Arrow keys / Page Up / Page Down**: Scroll through output
*   **`Ctrl+Home`**: Jump to the beginning of scrollback history
*   **`Ctrl+End`**: Jump to the end
*   **`Ctrl+F`**: Search through terminal output

## Shell Override

By default the integrated terminal runs `$SHELL` (or the platform default if `$SHELL` is empty). The Settings UI doesn't offer this one yet; override it with `terminal.shell` in `config.json` without changing `$SHELL` for the whole process — handy when you want a wrapper that forces an interactive shell, or a different shell inside a container:

```json
{
  "terminal": {
    "shell": { "command": "/usr/bin/bash", "args": ["--login", "-i"] }
  }
}
```

The override applies to host-shell terminals; wrappers that re-parent the shell keep their own spawn contract and ignore `terminal.shell`. This includes `docker exec` when attached to a devcontainer and the `ssh -t` wrapper used when [editing a remote over SSH](./ssh.md) — in those cases the terminal opens the shell *inside the container / on the remote host*, rooted at the workspace.

## Images

Programs in the terminal can show pictures with the [kitty graphics protocol](https://sw.kovidgoyal.net/kitty/graphics-protocol/) — `kitten icat`, `yazi` previews, `timg`, `chafa -f kitty`, `viu`, Neovim image plugins and anything else that asks the terminal whether it supports it. Images scroll with the text around them, stay inside their pane, and are hidden under popups and menus.

How they reach your screen depends on the terminal Fresh runs in (**Settings → Terminal → Graphics**, `terminal.graphics`):

| `terminal.graphics` | Drawn as | Picked by `auto` for |
|---|---|---|
| `kitty` | the outer terminal's own kitty graphics | kitty, Ghostty, WezTerm |
| `sixel` | sixel images | foot, Windows Terminal, iTerm2, Konsole, mlterm, contour |
| `half_blocks` | colored `▀` characters, two pixels per cell | everything else, inside tmux/screen/Zellij, the GUI and the browser |

`auto` knows the terminals in the table by their environment variables. Any other terminal is asked at start-up: a kitty graphics query, then the primary device attributes (`CSI c`), whose answer lists `4` when the terminal draws sixel. So xterm started as a VT340 (`xterm -ti vt340`), a terminal reached over ssh, or one Fresh has no name for gets kitty graphics or sixel when it draws them, and half blocks when it answers neither. Inside tmux, screen or Zellij the multiplexer would answer for itself, so its answer is not used there.

The environment variable `FRESH_TERMINAL_GRAPHICS` (same values, or `off`) overrides the automatic choice.

Two more settings sit beside it:

*   **Kitty Graphics** (`terminal.kitty_graphics`, default on): turn it off and programs' image commands are ignored and unanswered, so they fall back to text.
*   **Advertise Image Support** (`terminal.advertise_image_support`): whether a program that asks if the terminal can show images is told it can. `auto` (default) says yes only when images are drawn as real images (kitty graphics or sixel). Where Fresh could only draw half blocks, programs keep their own text rendering, which is usually as good. `always` and `never` do what they say. Images a program sends without asking are shown either way.

Programs size images in pixels, so the terminal reports its size in pixels (`TIOCGWINSZ`, `CSI 14 t`, `CSI 16 t`) using the cell size your terminal reports. When it reports none, neither does Fresh, and images are laid out assuming 10×20 pixel cells.

Limitations:

*   Animation (`a=f`, `a=a`, `a=c`) is not supported.
*   Images show in scrollback mode too, where their lines are, for as long as the program's image is still in the terminal's history. They are not restored with a session.
*   An image goes away once every cell it covers has been overwritten or erased (writing over part of it doesn't remove it). kitty keeps an image through line and character erases until the screen is cleared.
*   When the program runs on another machine (an SSH or container terminal), images must be sent inline: file and shared-memory transfers are refused, since they would name this machine's files.

Programs that ask the terminal for its colors (`OSC 10`/`11`/`4` with `?`, how many pick a light or dark look) get the colors the pane is drawn in: the theme's terminal foreground, background and [16 ANSI colors](./themes.md#terminal-colors), or, for those the theme leaves unset, the ones of the terminal Fresh runs in.

## Tips and Quirks

*   **Workspace Persistence:** Terminal scrollback and tab names are preserved across editor restarts, but running processes are terminated. A restored terminal starts in the directory its shell was last in.
*   **Daemon Mode:** A bare `fresh` runs in the background daemon by default (Auto Attach), so you can **Detach** (File menu or command palette) and your terminal processes keep running. Run `fresh` again to reattach. With Auto Attach turned off, `fresh -a` does the same. See [Daemon Mode](./session-persistence.md) for details.
*   **Automatic Scroll:** When new output arrives while the focused split's scrollback view is at its end (as it is right after `Ctrl+Space`), it returns to terminal mode to show the latest output. A view you've scrolled up into history — wheel, scrollbar, `PageUp`, `Shift+PageUp` — keeps its place until you scroll back to the end or press `Ctrl+Space`. Disable this with **Jump To End On Output** under **Settings → Terminal** (`terminal.jump_to_end_on_output`) to hold a split in scrollback even at its end — handy when you want to read scrollback in one split while another split (or the same one) keeps streaming. The jump always yields while a text selection is active, so new output can't destroy a selection you're about to copy.
*   **Mouse Selection:** Dragging on a live terminal selects text — the split drops into read-only scrollback (`Ctrl+Space` resumes) with a real selection that `Ctrl+C` copies; a bare click still just focuses the terminal, and double-click selects a word and triple-click a line, on the live terminal as well as in scrollback. Turn off **Mouse Drag Selects** under **Settings → Terminal** (`terminal.mouse_drag_selects`) to make drags on the live grid inert again.
*   **Mouse Forwarding:** Mouse events reach the program inside the terminal only when it enabled mouse reporting (DECSET 1000/1002/1003), and `Shift`+drag bypasses it so you can always select. Set `terminal.mouse_forwarding = "alt_screen"` to restore the legacy rule (forward everything to any alternate-screen program, no `Shift` bypass).
*   **Clipboard from programs:** When a program in the terminal copies text with OSC 52 (tmux, Neovim, a remote shell), it lands on your system clipboard. Programs can write to the clipboard but not read it.
*   **Resizing:** The terminal automatically resizes when you resize the editor or split panes.
*   **Suspend (Unix):** Run **Suspend Process** from the palette to send the foreground Fresh process to the background (like Ctrl+Z in a shell). In daemon mode the suspend is routed through the client so the daemon stays up.

## Windows Support

Fresh supports full terminal emulation on Windows 10 (1809+) via ConPTY. PowerShell is preferred over cmd.exe. Stdin piping works with `type file | fresh`.
