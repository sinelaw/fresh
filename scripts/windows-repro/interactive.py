#!/usr/bin/env python3
"""Drive the real `fresh` binary in a pseudo-terminal, as a user at a
keyboard does, and check what the screen shows: tmux + send-keys, for a
machine with no tmux. On Windows the terminal is a ConPTY (pywinpty), on
Unix a pty (ptyprocess); the screen is a VT emulator (pyte).

Dev-container flows run against the fake CLI
(`crates/fresh-editor/src/bin/fake_devcontainer.rs`), installed as `docker`
and `devcontainer`. Scenarios (sinelaw/fresh#3963):

  lsp-subfolder   A `workspaceMount` of a subfolder: the language server is
                  told the container's path (`/app/main.py`, not
                  `/app/app/main.py`), and Go to Definition's container path
                  opens the host file.
  build-log       The build log follows its newest line while `up` prints.
  follow-file     A file growing on disk: the view follows the end with the
                  cursor there, stops when it moves off, resumes at the end.
  terminal-tab    A terminal opened in the container: its tab is named for
                  the dev container (its `name`), not for the host's
                  `docker` client.

Usage:
  interactive.py --fresh PATH --fake PATH --lsp-bin DIR [SCENARIO...]

Exits non-zero when a scenario fails; each failure prints the screen.
"""

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

import pyte

WINDOWS = os.name == "nt"
COLS, ROWS = 160, 45

KEYS = {
    "Enter": "\r",
    "Esc": "\x1b",
    "Backspace": "\x7f",
    "Up": "\x1b[A",
    "Home": "\x1b[H",
    "Ctrl+End": "\x1b[1;5F",
    "Ctrl+P": "\x10",
    "F12": "\x1b[24~",
    # The wheel turned up over the text (SGR mouse report, column 40, row 10).
    "WheelUp": "\x1b[<64;40;10M",
}


class Failed(Exception):
    pass


class Term:
    """`fresh` in a pseudo-terminal, its output read into a VT screen."""

    def __init__(self, argv, cwd, env):
        self.screen = pyte.Screen(COLS, ROWS)
        self.stream = pyte.Stream(self.screen)
        self.lock = threading.Lock()
        if WINDOWS:
            from winpty import PtyProcess

            self.proc = PtyProcess.spawn(argv, cwd=str(cwd), env=env, dimensions=(ROWS, COLS))
        else:
            from ptyprocess import PtyProcessUnicode

            self.proc = PtyProcessUnicode.spawn(argv, cwd=str(cwd), env=env, dimensions=(ROWS, COLS))
        # Answers to what the program asks the terminal (device attributes,
        # cursor position), as a terminal gives them.
        self.screen.write_process_input = lambda data: self.proc.write(data)
        self.reader = threading.Thread(target=self._read, daemon=True)
        self.reader.start()

    def _read(self):
        while True:
            try:
                data = self.proc.read(65536)
            except (EOFError, OSError):
                return
            if not data:
                if not self.proc.isalive():
                    return
                time.sleep(0.01)
                continue
            with self.lock:
                self.stream.feed(data)

    def text(self):
        with self.lock:
            return "\n".join(self.screen.display)

    def status(self):
        with self.lock:
            return self.screen.display[ROWS - 1]

    def send(self, *keys):
        for k in keys:
            self.proc.write(KEYS.get(k, k))
            time.sleep(0.15)

    def wait(self, what, cond, timeout=60.0, each=None):
        """Until `cond(screen text)` holds; `each` runs on every look (to
        answer a dialog that may come up meanwhile)."""
        end = time.monotonic() + timeout
        while time.monotonic() < end:
            t = self.text()
            if each is not None:
                each(t)
            if cond(t):
                return t
            time.sleep(0.2)
        raise Failed(f"timed out after {timeout}s waiting for: {what}")

    def close(self):
        try:
            self.proc.terminate(force=True)
        except Exception:
            pass


def trust_if_asked(term):
    """Answer the workspace-trust dialog with Trust when it comes up."""
    state = {"done": False}

    def each(text):
        if not state["done"] and "Trust this project?" in text:
            state["done"] = True
            term.send("Up")
            term.send("Enter")

    return each


def ln(status):
    i = status.find("Ln ")
    if i < 0:
        return None
    digits = ""
    for ch in status[i + 3 :]:
        if not ch.isdigit():
            break
        digits += ch
    return int(digits) if digits else None


class Setup:
    def __init__(self, args, root):
        self.args = args
        self.root = root
        self.home = root / "home"
        self.state = root / "state"
        self.bin = root / "bin"
        for d in (self.home, self.state, self.bin):
            d.mkdir(parents=True)
        exe = ".exe" if WINDOWS else ""
        for name in ("docker", "devcontainer"):
            shutil.copy(args.fake, self.bin / f"{name}{exe}")
        lsp_bin = Path(args.lsp_bin).resolve()
        (self.state / "probe_response").write_text(
            # Spelled as the e2e tests do (`devcontainer_lsp_definition.rs`).
            f"PATH=/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin:{lsp_bin}\n"
            "HOME=/home/vscode\nLANG=C.UTF-8\n"
        )
        config = '{ "lsp": { "python": [ { "command": "fake-pylsp", "args": [], "enabled": true, "auto_start": true } ] } }\n'
        # Named with `--config`: on Windows the config folder is the known
        # folder, whatever `%APPDATA%` says.
        self.config = root / "config.json"
        self.config.write_text(config)
        env = dict(os.environ)
        env["PATH"] = os.pathsep.join([str(self.bin), str(lsp_bin), env.get("PATH", "")])
        env["FAKE_DEVCONTAINER_STATE"] = str(self.state)
        env["TERM"] = "xterm-256color"
        if WINDOWS:
            git = shutil.which("git")
            if git is None:
                raise Failed("Git for Windows must be on PATH (the fake's POSIX userland)")
            env["FAKE_DC_POSIX_BIN"] = str(Path(git).resolve().parent.parent / "usr" / "bin")
        else:
            env["HOME"] = str(self.home)
            env["XDG_CONFIG_HOME"] = str(self.home / ".config")
            env["XDG_DATA_HOME"] = str(self.home / ".local" / "share")
            env["XDG_CACHE_HOME"] = str(self.home / ".cache")
            env["XDG_STATE_HOME"] = str(self.home / ".local" / "state")
        self.env = env

    def workspace(self, name, devcontainer_json, files):
        ws = self.root / name
        if devcontainer_json is not None:
            (ws / ".devcontainer").mkdir(parents=True)
            (ws / ".devcontainer" / "devcontainer.json").write_text(devcontainer_json)
        for rel, text in files.items():
            p = ws / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(text)
        ws.mkdir(parents=True, exist_ok=True)
        return ws

    def launch(self, ws, extra_env=None, argv_tail=(".",)):
        env = dict(self.env)
        env.update(extra_env or {})
        argv = [str(Path(self.args.fresh).resolve()), "--config", str(self.config), *argv_tail]
        return Term(argv, ws, env)


def reopen_in_container(term):
    term.wait("the Reopen in Container popup", lambda t: "Reopen in Container" in t)
    term.send("Enter")


def scenario_lsp_subfolder(s):
    ws = s.workspace(
        "ws-lsp",
        """{
  "name": "manual-subfolder",
  "image": "mcr.microsoft.com/devcontainers/base:ubuntu",
  "remoteUser": "vscode",
  "workspaceMount": "source=${localWorkspaceFolder}/app,target=/app,type=bind",
  "workspaceFolder": "/app"
}
""",
        {"app/main.py": "def helper():\n    return 1\n\nhelper()\n"},
    )
    term = s.launch(ws, {"FAKE_DC_REMOTE_WORKSPACE": "/app"})
    try:
        reopen_in_container(term)
        trust = trust_if_asked(term)
        term.wait("the container authority", lambda t: "Container:" in t.splitlines()[-1], each=trust)
        # Give a trust dialog shown after the attach its chance.
        time.sleep(2)
        trust(term.text())
        term.send("Esc", "Ctrl+P", "Backspace", "main.py")
        term.wait("app/main.py in Quick Open", lambda t: "app/main.py" in t)
        term.send("Enter")
        uris = s.state / "fake_lsp_uris"
        end = time.monotonic() + 60
        while time.monotonic() < end:
            # Trust is asked when something needs it: the language server
            # for the file just opened.
            trust(term.text())
            log = uris.read_text() if uris.exists() else ""
            if any(l.startswith("didOpen ") and "main.py" in l for l in log.splitlines()):
                break
            time.sleep(0.3)
        else:
            raise Failed(f"the language server never got didOpen for main.py; log:\n{log}")
        did_open = next(l for l in log.splitlines() if l.startswith("didOpen ") and "main.py" in l)
        print(f"  language server got: {did_open}")
        if "file:///app/main.py" not in did_open or "/app/app/" in did_open:
            raise Failed(f"didOpen should name file:///app/main.py; got {did_open!r}")

        # Go to Definition answered with a container path: the host file.
        (s.state / "fake_lsp_definition_uri").write_text("file:///app/main.py\n")
        (s.state / "fake_lsp_definition_line").write_text("0\n")
        (s.state / "fake_lsp_definition_character").write_text("4\n")
        term.wait("the language server ready", lambda t: "LSP" in t.splitlines()[-1], timeout=30)
        term.send("Ctrl+End", "Up", "Home")
        term.wait("the cursor on line 4", lambda t: ln(t.splitlines()[-1]) == 4)
        term.send("F12")
        t = term.wait("the jump to the definition", lambda t: "Ln 1, Col 5" in t.splitlines()[-1])
        print(f"  after Go to Definition: {t.splitlines()[-1].strip()}")
        if "def helper" not in t:
            raise Failed("the definition's file is not on screen")
    except Failed:
        print(term.text())
        raise
    finally:
        term.close()


def scenario_build_log(s):
    ws = s.workspace(
        "ws-log",
        '{ "name": "build-log", "image": "mcr.microsoft.com/devcontainers/base:ubuntu" }\n',
        {},
    )
    env = {
        "FAKE_DC_UP_LINES": "60",
        "FAKE_DC_UP_DELAY_MS": "150",
        # The build stays up after its last line, its log on screen.
        "FAKE_DC_UP_HANG": "1",
        "FAKE_DC_UP_HANG_AFTER_LINES": "1",
    }
    term = s.launch(ws, env)
    try:
        reopen_in_container(term)
        trust = trust_if_asked(term)
        lns = []

        def watch(t):
            trust(t)
            n = ln(t.splitlines()[-1])
            if n is not None and (not lns or lns[-1] != n):
                lns.append(n)

        t = term.wait(
            "the build log's last line on screen",
            lambda t: "Hanging on purpose" in t,
            timeout=90,
            each=watch,
        )
        print(f"  cursor lines seen while up printed: {lns}")
        if "pulling layers (60/60)" not in t:
            raise Failed("the newest layer line is not on screen")
        if "pulling layers (1/60)" in t:
            raise Failed("the view still shows the first lines: it did not scroll")
        if len(lns) < 3 or lns[-1] < 60:
            raise Failed(f"the cursor did not follow the end: {lns}")
    except Failed:
        print(term.text())
        raise
    finally:
        term.close()
        pid = s.state / "up_pid"
        if pid.exists():
            if WINDOWS:
                subprocess.run(["taskkill", "/T", "/F", "/PID", pid.read_text().strip()], capture_output=True)
            else:
                subprocess.run(["kill", "-9", pid.read_text().strip()], capture_output=True)


def scenario_follow_file(s):
    ws = s.workspace("ws-file", None, {"grow.log": "".join(f"line {i}\n" for i in range(1, 6))})
    path = ws / "grow.log"

    def grow(lo, hi, tag):
        with path.open("a", newline="\n") as f:
            for i in range(lo, hi + 1):
                f.write(f"{tag} {i}\n")

    term = s.launch(ws, argv_tail=("grow.log",))
    try:
        term.wait("grow.log on screen", lambda t: "line 5" in t)
        term.send("Ctrl+End")
        term.wait("the cursor at the end", lambda t: ln(t.splitlines()[-1]) == 6)
        grow(6, 200, "line")
        t = term.wait("the newest line on screen", lambda t: "line 200" in t, timeout=30)
        print(f"  following: {t.splitlines()[-1].strip()[:40]}")
        # (pyte pads every row to the screen's width.)
        if any(r.rstrip().endswith(" line 1") for r in t.splitlines()) or ln(t.splitlines()[-1]) != 201:
            raise Failed("the view did not follow the end")
        term.send("Up")
        term.wait("the cursor off the end", lambda t: ln(t.splitlines()[-1]) == 200)
        grow(201, 400, "more")
        time.sleep(5)
        t = term.text()
        print(f"  off the end:  {t.splitlines()[-1].strip()[:40]}")
        if "more 400" in t or ln(t.splitlines()[-1]) != 200:
            raise Failed("the view moved with the cursor off the end")
        term.send("Ctrl+End")
        grow(401, 600, "again")
        t = term.wait("following again", lambda t: "again 600" in t, timeout=30)
        print(f"  back at the end: {t.splitlines()[-1].strip()[:40]}")
        # Scrolled up with the wheel to read what came earlier: the view
        # stays there as the file grows.
        term.send(*["WheelUp"] * 5)
        term.wait("the view scrolled up", lambda t: "again 600" not in t)
        grow(601, 800, "last")
        time.sleep(5)
        t = term.text()
        print(f"  scrolled up:  {t.splitlines()[1].strip()[:40]}")
        if "last 800" in t:
            raise Failed("the view scrolled away from the end was pulled back to it")
    except Failed:
        print(term.text())
        raise
    finally:
        term.close()


def scenario_terminal_tab(s):
    ws = s.workspace(
        "ws-term",
        '{ "name": "terminal-tab", "image": "mcr.microsoft.com/devcontainers/base:ubuntu" }\n',
        {},
    )
    term = s.launch(ws)
    try:
        reopen_in_container(term)
        trust = trust_if_asked(term)
        # Attached: the authority's label on the status bar (not the
        # `Dev Container: <name>` shown before the attach).
        label = re.compile(r"Container:[0-9a-f]{12}")
        term.wait("the container authority", lambda t: label.search(t.splitlines()[-1]), each=trust)
        # The tab is named for the config's `name`, in brackets.
        place = "[terminal-tab]"
        time.sleep(2)
        trust(term.text())
        term.send("Esc", "Ctrl+P", "Open Terminal")
        term.wait("Open Terminal in the palette", lambda t: "Open Terminal" in t)
        term.send("Enter")
        # The tab bar is the screen's second row (the menu bar is the first;
        # the shell's prompt, below, holds the workspace's path).
        def tab_bar(t):
            return t.splitlines()[1]

        t = term.wait(
            f"a tab named for the container ({place})",
            lambda t: place in tab_bar(t) and "docker" not in tab_bar(t).lower(),
            timeout=60,
        )
        print(f"  tab bar: {tab_bar(t).strip()[:120]}")
    except Failed:
        print(term.text())
        raise
    finally:
        term.close()


SCENARIOS = {
    "lsp-subfolder": scenario_lsp_subfolder,
    "build-log": scenario_build_log,
    "follow-file": scenario_follow_file,
    "terminal-tab": scenario_terminal_tab,
}


def main():
    # The screens printed on failure hold box drawing; a Windows console's
    # code page has none.
    sys.stdout.reconfigure(encoding="utf-8", errors="replace")
    ap = argparse.ArgumentParser()
    ap.add_argument("--fresh", required=True)
    ap.add_argument("--fake", required=True)
    ap.add_argument("--lsp-bin", required=True)
    ap.add_argument("scenarios", nargs="*", default=list(SCENARIOS))
    args = ap.parse_args()
    failed = []
    for name in args.scenarios:
        print(f"=== {name}")
        root = Path(tempfile.mkdtemp(prefix=f"fresh-interactive-{name}-"))
        try:
            SCENARIOS[name](Setup(args, root))
            print(f"PASS {name}")
        except Failed as e:
            print(f"FAIL {name}: {e}")
            failed.append(name)
        finally:
            shutil.rmtree(root, ignore_errors=True)
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
