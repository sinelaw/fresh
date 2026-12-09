#!/usr/bin/env python3
# The System Manual skin's fonts (app/skins/70-manual/fonts/), from GNU
# Unifont's OpenType release (unifont-15.1.01.otf; Debian and Ubuntu ship it
# in fonts-unifont as /usr/share/fonts/opentype/unifont/unifont.otf):
#
#   unifont.woff2       the subset the skin draws with (weight 400)
#   unifont-bold.woff2  its bold, made as the period made bold: each glyph's
#                       pixels with themselves one pixel to the right (700)
#   unifont-dim.woff2   its dimmed text, as the period dimmed a disabled item:
#                       each glyph's pixels on a checkerboard, every other
#                       one dropped (300)
#
# Unifont draws every glyph as square outlines, 4 units to a pixel (64 to
# the em, so a pixel at 16px); the derived faces are drawn back on that
# grid, a rectangle per run of pixels in a row, so they stay 1-bit. Every
# advance is 8 or 16 pixels (even), so the checkerboard of one glyph meets
# the next one's.
#
# Needs fontTools and brotli (pip install fonttools brotli).
# Run: python3 tools/manual-fonts.py UNIFONT.otf app/skins/70-manual/fonts
import sys
from pathlib import Path

from fontTools import subset
from fontTools.pens.pointInsidePen import PointInsidePen
from fontTools.pens.t2CharStringPen import T2CharStringPen
from fontTools.ttLib import TTFont

# What the skin's pages show: Latin, Greek, Cyrillic, punctuation, arrows,
# maths, box drawing, shapes and symbols (the skin's @font-face lists the
# same ranges as its unicode-range).
RANGES = ("U+0000-036F,U+0370-03FF,U+0400-04FF,U+1E00-1EFF,U+2000-206F,U+2070-209F,U+20A0-20CF,"
          "U+2100-214F,U+2150-218F,U+2190-21FF,U+2200-22FF,U+2300-23FF,U+2400-243F,U+2460-24FF,"
          "U+2500-257F,U+2580-259F,U+25A0-25FF,U+2600-26FF,U+2700-27BF,U+27C0-27FF,U+2900-297F,"
          "U+2B00-2BFF,U+FFFD")
P = 4  # font units to a pixel
ROWS = range(-2, 14)  # the em's 16 rows of pixels, from the descent's (-8 units) up


def pixels(glyphs, name, advance):
    """The glyph's pixels, as (column, row)."""
    g = glyphs[name]
    on = set()
    for row in ROWS:
        for col in range(advance // P):
            pen = PointInsidePen(glyphs, (col * P + P / 2, row * P + P / 2))
            g.draw(pen)
            if pen.getResult():
                on.add((col, row))
    return on


def outline(on, advance, glyphs, old):
    """Pixels as a CFF charstring: a rectangle per run of pixels in a row."""
    pen = T2CharStringPen(advance, glyphs)
    for row in sorted({r for _, r in on}):
        cols = sorted(c for c, r in on if r == row)
        start = cols[0]
        for i, c in enumerate(cols):
            if i + 1 < len(cols) and cols[i + 1] == c + 1:
                continue
            x0, x1, y0, y1 = start * P, (c + 1) * P, row * P, (row + 1) * P
            pen.moveTo((x0, y0)); pen.lineTo((x0, y1)); pen.lineTo((x1, y1)); pen.lineTo((x1, y0)); pen.closePath()
            if i + 1 < len(cols):
                start = cols[i + 1]
    return pen.getCharString(private=old.private, globalSubrs=old.globalSubrs)


def derive(src, out, weight, style, change):
    """A face of `src` whose every glyph's pixels are `change(pixels)`."""
    f = TTFont(src)
    top = f["CFF "].cff.topDictIndex[0]
    charstrings = top.CharStrings
    glyphs = f.getGlyphSet()
    for name in f.getGlyphOrder():
        advance = f["hmtx"][name][0]
        on = pixels(glyphs, name, advance)
        if on:
            charstrings[name] = outline(change(on), advance, glyphs, charstrings[name])
    os2 = f["OS/2"]
    os2.usWeightClass = weight
    os2.fsSelection &= ~0x61  # not regular, bold or italic
    os2.fsSelection |= 0x20 if weight == 700 else 0
    f["head"].macStyle = 1 if weight == 700 else 0
    for rec in f["name"].names:
        if rec.nameID in (2, 17):
            rec.string = style
        elif rec.nameID == 4:
            rec.string = f"Unifont {style}"
        elif rec.nameID == 6:
            rec.string = f"Unifont-{style}"
    top.Weight = style
    f.flavor = "woff2"
    f.save(out)


def main(otf, out_dir):
    out = Path(out_dir)
    regular = out / "unifont.woff2"
    opts = subset.Options()
    opts.flavor = "woff2"
    opts.layout_features = []
    opts.name_IDs = ["*"]
    opts.notdef_outline = True
    font = subset.load_font(otf, opts)
    sub = subset.Subsetter(opts)
    sub.populate(unicodes=subset.parse_unicodes(RANGES))
    sub.subset(font)
    subset.save_font(font, str(regular), opts)
    derive(regular, out / "unifont-bold.woff2", 700, "Bold", lambda on: on | {(c + 1, r) for c, r in on})
    derive(regular, out / "unifont-dim.woff2", 300, "Dim", lambda on: {(c, r) for c, r in on if (c + r) % 2 == 0})


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit("usage: manual-fonts.py UNIFONT.otf OUT_DIR")
    main(sys.argv[1], sys.argv[2])
