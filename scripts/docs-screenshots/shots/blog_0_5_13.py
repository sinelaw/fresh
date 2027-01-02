"""Images for docs/blog/fresh-0.5.13, written next to the post."""

import pathlib
import sys

sys.path.insert(0, str(pathlib.Path(__file__).parent))
from _common import *  # noqa: E402,F403

# Relative to shoot.py's default --out, docs/public/images.
OUT = "../../blog/fresh-0.5.13/"
SIZE = {"cols": 96, "rows": 30, "project": "writing", "dir": "writing"}


def card(title, labels="", moves=0):
    """Add a card, then move it `moves` columns right.

    A card is added to the column of the card the cursor is on.
    """
    steps = [("key", "alt+a"), ("settle",), ("text", title), ("key", "Tab"), ("settle",)]
    if labels:
        steps += [("text", labels), ("settle",)]
    steps += [("key", "ctrl+s"), ("settle",)]
    for _ in range(moves):
        steps += [("key", "shift+Right"), ("settle",)]
    return steps


TRUST = palette("Workspace Trust", wait="[ Trust ]") + [("click_text", "[ Trust ]"), ("settle",)]


SHOTS = [
    {"id": "blog-0.5.13-rtl", **SIZE, "rows": 24, "args": ["letter.md"],
     "steps": [("wait", "README.md")] + TRUST + [("shot", OUT + "rtl-text")]},
    {"id": "blog-0.5.13-rtl-ui", **SIZE, "rows": 24, "args": ["--locale", "he", "letter.md"],
     "steps": [("wait", "README.md"), ("settle",), ("shot", OUT + "rtl-ui")]},
    {"id": "blog-0.5.13-pictures", **SIZE, "rows": 28, "args": ["lesson.md"],
     "steps": [("wait", "Music Lesson")] + TRUST + palette("Markdown: Rendered View")
     + [("sleep", 8), ("key", *["Down"] * 6), ("sleep", 2), ("shot", OUT + "pictures")]},
    {"id": "blog-0.5.13-export", **SIZE, "cols": 120, "rows": 36, "args": ["garden.md"],
     "steps": [("wait", "Garden")] + TRUST + palette("Export…")
     + [("sleep", 5), ("settle",), ("shot", OUT + "export")]},
    {"id": "blog-0.5.13-workboard", **SIZE, "cols": 110, "rows": 22, "args": ["garden.md"],
     "steps": [("wait", "Garden")] + palette("Workboard: Open")
     + [("key", "alt+Right"), ("settle",)]
     + card("Write a letter to grandma", "writing") + card("Order seeds for spring", "garden")
     + card("Fix the bicycle", "home")
     + card("Learn the second verse", "music", moves=1) + card("Finish the short story", "writing")
     + card("Print the garden notes", "garden", moves=1)
     + [("shot", OUT + "workboard")]},
    {"id": "blog-0.5.13-packages", **SIZE, "cols": 120, "rows": 34, "args": ["garden.md"],
     "steps": [("wait", "Garden")] + palette("Package: Packages")
     + [("wait", "Registry synced", 90), ("settle",), ("shot", OUT + "packages")]},
]
