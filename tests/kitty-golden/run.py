#!/usr/bin/env python3
"""Golden comparisons of Fresh's terminal graphics against kitty itself.

Each scene in `cases/` draws with the kitty graphics protocol. It is shown
twice, in the same kitty: once directly, and once in a terminal inside
Fresh with its menu, tab and status bars off, so the terminal fills the
window. Kitty's own rendering is the golden output: the two screenshots must
match pixel for pixel (within a small color tolerance).

Usage (needs an X display, e.g. under `xvfb-run`, and kitty, ImageMagick and
python3 on PATH):

    tests/kitty-golden/run.py --fresh target/debug/fresh [--out DIR] [SCENE...]

Writes each scene's screenshots to DIR (`native.png`, `fresh.png`, and
`diff.png` when they differ) and exits non-zero if any scene differs.
"""

import argparse
import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
CASES = HERE / "cases"
KITTY_CONF = HERE / "kitty.conf"
KITTY = "kitty"

# Per-channel tolerance for the comparison: kitty draws both sides, so the
# only differences expected are none at all.
FUZZ = "2%"
# How long a scene may take to draw, and how long the screen must hold still
# before it is captured.
DRAW_TIMEOUT = 60.0
SETTLE_FRAMES = 3
SETTLE_INTERVAL = 0.4
SETTLE_TIMEOUT = 20.0


def scene_command(path, done):
    if path.suffix == ".py":
        return ["python3", str(path), str(done)]
    return ["sh", str(path), str(done)]


def screenshot(path):
    subprocess.run(
        ["import", "-window", "root", str(path)], check=True, capture_output=True
    )


def same_image(a, b):
    result = subprocess.run(
        ["compare", "-metric", "AE", str(a), str(b), "null:"],
        capture_output=True,
        text=True,
    )
    return result.stderr.strip().split()[0] in ("0", "0.0")


def shoot(command, home, workdir, done, out, env_extra=None):
    """Run kitty with `command`, wait for the scene to say it is drawn and
    for the screen to hold still, then capture it to `out`."""
    env = dict(os.environ)
    env.update(
        HOME=str(home),
        # Fresh reads its config from $XDG_CONFIG_HOME when that is set (CI
        # runners set it), so every XDG directory goes under the home too.
        XDG_CONFIG_HOME=str(home / ".config"),
        XDG_DATA_HOME=str(home / ".local" / "share"),
        XDG_STATE_HOME=str(home / ".local" / "state"),
        XDG_CACHE_HOME=str(home / ".cache"),
        LIBGL_ALWAYS_SOFTWARE="1",
        KITTY_DISABLE_WAYLAND="1",
        SHELL="/bin/sh",
    )
    env.update(env_extra or {})
    log = open(out.with_suffix(".log"), "wb")
    kitty = subprocess.Popen(
        [KITTY, "--config", str(KITTY_CONF), *command],
        cwd=workdir,
        env=env,
        stdout=log,
        stderr=subprocess.STDOUT,
        start_new_session=True,
    )
    try:
        deadline = time.monotonic() + DRAW_TIMEOUT
        while not done.exists():
            if kitty.poll() is not None:
                raise RuntimeError(f"kitty exited ({kitty.returncode}) before the scene was drawn")
            if time.monotonic() > deadline:
                raise RuntimeError("the scene was not drawn in time")
            time.sleep(0.1)
        # Wait for the screen to stop changing.
        previous = out.with_suffix(".prev.png")
        still = 0
        deadline = time.monotonic() + SETTLE_TIMEOUT
        screenshot(previous)
        while still < SETTLE_FRAMES:
            if time.monotonic() > deadline:
                raise RuntimeError("the screen never held still")
            time.sleep(SETTLE_INTERVAL)
            screenshot(out)
            if same_image(previous, out):
                still += 1
            else:
                still = 0
                shutil.copy(out, previous)
        previous.unlink()
    except Exception:
        # What the screen showed when it went wrong, for the uploaded report.
        try:
            screenshot(out.with_suffix(".error.png"))
        except subprocess.CalledProcessError:
            pass
        raise
    finally:
        try:
            os.killpg(kitty.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        kitty.wait()
        log.close()


def fresh_home(home, command):
    """A home for Fresh: no menu, tab, status bar or prompt line, and a terminal running
    the scene opened in the one pane at startup."""
    config = home / ".config" / "fresh"
    config.mkdir(parents=True, exist_ok=True)
    (config / "config.json").write_text(
        json.dumps(
            {
                "editor": {
                    "show_menu_bar": False,
                    "show_tab_bar": False,
                    "show_status_bar": False,
                    "show_prompt_line": False,
                },
                "terminal": {
                    "shell": {"command": command[0], "args": command[1:]},
                    "graphics": "kitty",
                },
            }
        )
    )
    (config / "init.ts").write_text(
        'const editor = getEditor();\neditor.executeAction("open_terminal");\n'
    )


def compare(native, fresh, diff):
    """The number of pixels that differ (beyond FUZZ)."""
    result = subprocess.run(
        ["compare", "-metric", "AE", "-fuzz", FUZZ, str(native), str(fresh), str(diff)],
        capture_output=True,
        text=True,
    )
    return int(float(result.stderr.strip().split()[0]))


def run_scene(scene, fresh, out_dir):
    out = out_dir / scene.stem
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=f"kitty-golden-{scene.stem}-") as tmp:
        tmp = Path(tmp)
        work = tmp / "work"
        work.mkdir()

        native_home = tmp / "native-home"
        native_home.mkdir()
        done = tmp / "native.done"
        try:
            shoot(scene_command(scene, done), native_home, work, done, out / "native.png")
        except RuntimeError as e:
            raise RuntimeError(f"kitty alone: {e}") from e

        home = tmp / "fresh-home"
        done = tmp / "fresh.done"
        fresh_home(home, scene_command(scene, done))
        try:
            shoot([str(fresh), "--no-session"], home, work, done, out / "fresh.png")
        except RuntimeError as e:
            raise RuntimeError(f"in Fresh: {e}") from e
        # Fresh's own log, for a scene that went wrong.
        for log in (home / ".local" / "state" / "fresh").glob("**/*.log"):
            shutil.copy(log, out / f"fresh-{log.name}")

    differing = compare(out / "native.png", out / "fresh.png", out / "diff.png")
    if differing == 0:
        (out / "diff.png").unlink(missing_ok=True)
    return differing


def main():
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--fresh", default="target/debug/fresh", type=Path)
    parser.add_argument("--out", default=Path("target/kitty-golden"), type=Path)
    parser.add_argument("--kitty", default="kitty", help="the kitty to run in")
    parser.add_argument("scenes", nargs="*", help="scene names (default: all)")
    args = parser.parse_args()
    global KITTY
    KITTY = args.kitty
    # Scenes run `kitten` (icat): use the one next to this kitty.
    kitty_dir = Path(shutil.which(KITTY) or KITTY).resolve().parent
    os.environ["PATH"] = f"{kitty_dir}{os.pathsep}{os.environ.get('PATH', '')}"

    fresh = args.fresh.resolve()
    if not fresh.exists():
        sys.exit(f"no Fresh binary at {fresh}")
    scenes = sorted(
        p for p in CASES.iterdir() if p.suffix in (".py", ".sh") and p.stem != "kgp"
    )
    if args.scenes:
        scenes = [p for p in scenes if p.stem in args.scenes]
    args.out.mkdir(parents=True, exist_ok=True)

    failures = []
    for scene in scenes:
        try:
            differing = run_scene(scene, fresh, args.out)
        except Exception as e:  # report every scene, not just the first
            print(f"ERROR {scene.stem}: {e}")
            failures.append(scene.stem)
            continue
        if differing:
            print(f"FAIL  {scene.stem}: {differing} pixels differ (see {args.out / scene.stem})")
            failures.append(scene.stem)
        else:
            print(f"ok    {scene.stem}")

    if failures:
        print(f"\n{len(failures)} of {len(scenes)} scenes differ from kitty: {', '.join(failures)}")
        sys.exit(1)
    print(f"\nall {len(scenes)} scenes match kitty")


if __name__ == "__main__":
    main()
