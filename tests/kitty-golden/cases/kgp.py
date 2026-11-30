"""Helpers for the scenes: make images, send kitty graphics commands, and
signal the runner that the scene is drawn.

Each scene is run as `python3 -I scene.py DONE_FILE`, once directly in kitty
and once in a terminal inside Fresh inside kitty. It draws, hides the cursor,
writes DONE_FILE and waits to be killed; the runner then compares the two
screens.
"""

import base64
import os
import struct
import sys
import time
import zlib

out = sys.stdout.buffer


def png(w, h, pixel):
    """A PNG of `w` x `h` RGB pixels; `pixel(x, y)` gives each (r, g, b)."""
    raw = b"".join(
        b"\x00" + b"".join(bytes(pixel(x, y)) for x in range(w)) for y in range(h)
    )

    def chunk(kind, data):
        crc = zlib.crc32(kind + data) & 0xFFFFFFFF
        return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", crc)

    header = struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0)
    return (
        b"\x89PNG\r\n\x1a\n"
        + chunk(b"IHDR", header)
        + chunk(b"IDAT", zlib.compress(raw))
        + chunk(b"IEND", b"")
    )


def rgba(w, h, pixel):
    """Raw RGBA bytes; `pixel(x, y)` gives each (r, g, b, a)."""
    return b"".join(bytes(pixel(x, y)) for y in range(h) for x in range(w))


def gradient(x, y):
    return ((x * 7) % 256, (y * 11) % 256, 160)


def write(data):
    out.write(data.encode() if isinstance(data, str) else data)


def gr(control, payload=b""):
    """One graphics command, chunked at 4096 base64 bytes like real clients."""
    data = base64.b64encode(payload)
    if len(data) <= 4096:
        write(b"\x1b_G" + control.encode() + (b";" + data if data else b"") + b"\x1b\\")
        return
    chunks = [data[i : i + 4096] for i in range(0, len(data), 4096)]
    for n, part in enumerate(chunks):
        more = 1 if n + 1 < len(chunks) else 0
        head = (control + f",m={more}") if n == 0 else f"m={more}"
        write(b"\x1b_G" + head.encode() + b";" + part + b"\x1b\\")


def start():
    """Clear the screen, home the cursor and hide it (kitty and Fresh both
    honor `?25l`, so no cursor is part of the comparison)."""
    write("\x1b[?25l\x1b[2J\x1b[H")


def done():
    out.flush()
    with open(sys.argv[1], "w") as f:
        f.write("done")
    time.sleep(3600)
