"""Make FreeMonoFallback.ttf: GNU FreeFont's FreeMono cut down to the
characters the main font (JetBrains Mono NL Nerd Font Mono) lacks, so the GUI
draws those instead of a box (U+23F5 ⏵, U+273B ✻, U+23BF ⎿, ★, ✔, ...).
Run it after fit_main.py: it takes the main font's line height.

  python3 subset_fallback.py FreeMono.ttf

FreeMono.ttf is GNU FreeFont svn r4273 (2021), as Debian packages it:
fonts-freefont-ttf_20211204+svn4273-2_all.deb,
/usr/share/fonts/truetype/freefont/FreeMono.ttf (sha256
442e54fab239e446832900393a88ce2fc4ca1ea1d7932c16f06f472b43991cc7; the .deb
from deb.debian.org is 50a67936694189a3609080f81afc14d49642dab37c1999328383fc7797174fdf). The last release
(freefont-ttf-20120503.zip) lacks most of the symbols wanted here.
Needs fontTools (pip install fonttools)."""
import sys
from pathlib import Path
from fontTools import subset
from fontTools.pens.transformPen import TransformPen
from fontTools.pens.ttGlyphPen import TTGlyphPen
from fontTools.ttLib import TTFont

here = Path(__file__).parent
main_font = TTFont(here.parent / "jetbrains-mono" / "JetBrainsMonoNLNerdFontMono-Regular.ttf")
main = main_font.getBestCmap()
source = TTFont(sys.argv[1])
wanted = sorted(set(source.getBestCmap()) - set(main))

options = subset.Options()
options.layout_features = []  # symbols only: they need no layout features
options.name_IDs = ["*"]  # keep the copyright and license records
options.notdef_outline = True
subsetter = subset.Subsetter(options)
subsetter.populate(unicodes=wanted)
subsetter.subset(source)
# Every glyph is one advance wide, but for the zero-width combining marks
# (as in any monospaced font); FreeMono leaves the flag unset, and
# the renderer warns at each start about a font it takes for proportional.
source["post"].isFixedPitch = 1

# The main font's line height and baseline. ratatui-wgpu, the renderer
# before, scaled each font so its ascent + descent filled the row; with
# FreeMono's (800 + 200 against the main font's 1012 + 297) its glyphs came
# out wider than the cell, and it shrank them and pushed them left, cutting
# off their left side. The renderer now draws fallback fonts at the main
# font's size per em, on its baseline, so this changes nothing there, but
# keeps the font's own metrics in step with what it is drawn as.
assert main_font["head"].unitsPerEm == source["head"].unitsPerEm
for table, fields in (("hhea", ("ascent", "descent", "lineGap")),
                      ("OS/2", ("sTypoAscender", "sTypoDescender", "sTypoLineGap",
                                "usWinAscent", "usWinDescent"))):
    for field in fields:
        setattr(source[table], field, getattr(main_font[table], field))

# The ballot boxes the menus show checked items with (☐ ☑ ☒) sit on the
# baseline at x-height, under the capitals beside them. Center them where the
# main font centers its □ (U+25A1), a tenth larger.
glyf, hmtx = source["glyf"], source["hmtx"]
square = main_font["glyf"][main[0x25A1]]
cmap = source.getBestCmap()
for code in (0x2610, 0x2611, 0x2612):
    name = cmap[code]
    glyph = glyf[name]
    glyph.recalcBounds(glyf)
    scale = 1.1
    dx = (square.xMin + square.xMax) / 2 - (glyph.xMin + glyph.xMax) / 2 * scale
    dy = (square.yMin + square.yMax) / 2 - (glyph.yMin + glyph.yMax) / 2 * scale
    pen = TTGlyphPen(glyf)
    glyph.draw(TransformPen(pen, (scale, 0, 0, scale, dx, dy)), glyf)
    glyf[name] = moved = pen.glyph()
    moved.recalcBounds(glyf)
    hmtx[name] = (hmtx[name][0], moved.xMin)
source.save(here / "FreeMonoFallback.ttf")
print(f"{len(wanted)} characters kept")
