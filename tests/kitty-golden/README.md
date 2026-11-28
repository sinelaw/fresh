# Kitty golden comparisons

Fresh's embedded terminal supports the [kitty graphics protocol]. These tests
hold it to kitty itself: each scene in `cases/` draws with the protocol and is
shown twice in the same kitty, once directly and once in a terminal inside
Fresh. Fresh runs with its menu, tab and status bars and its prompt line off,
so its terminal fills the window. The two screenshots must match pixel for
pixel (within a small color tolerance). Kitty's own rendering is the golden
output, so there are no stored images to update.

[kitty graphics protocol]: https://sw.kovidgoyal.net/kitty/graphics-protocol/

## Running

You need an X display (`xvfb-run` works), kitty, ImageMagick (`import`,
`compare`) and python3. CI uses kitty 0.51.1. The 0.32 in Ubuntu 24.04 sizes
images differently when only one of `c`/`r` is given.

```sh
cargo build --bin fresh
xvfb-run -a -s "-screen 0 760x460x24" tests/kitty-golden/run.py --fresh target/debug/fresh
```

Pass `--kitty /path/to/kitty` to use another kitty, and scene names to run
only those (`run.py basic scroll`). Screenshots go to `target/kitty-golden/<scene>/`:
`native.png`, `fresh.png`, and `diff.png` (differing pixels in red) for a scene
that fails.

## Writing a scene

A scene is `cases/<name>.py` (or `.sh`), run as `python3 <name>.py DONE_FILE`.
It draws, writes `DONE_FILE`, and sleeps until it is killed. `cases/kgp.py` has
the helpers: `start()` clears the screen and hides the cursor, `gr(control,
payload)` sends a graphics command (chunked as real clients do), `png()` /
`rgba()` make images, and `done()` signals the runner. The runner waits for
`DONE_FILE`, then for the screen to hold still, before it takes the screenshot.

Draw only in the default colors. Fresh draws a terminal's 16 named colors from
its own palette, which differs from kitty's.
