"""Make JetBrainsMonoNLNerdFontMono-Regular.ttf from the Nerd Fonts 3.4.0
release's file of that name, by changing its line height only:

  python3 fit_main.py path/to/JetBrainsMonoNLNerdFontMono-Regular.ttf

The renderer (../../src/renderer) scales a font so ascent + descent fill the row (FONT_SIZE_PX
in ../../src/fonts.rs), and makes the cell its advance at that scale, rounded
down. With the font's own lines (1020 + 300 for a 600 advance) a 24 px row
gave a 10.9 px advance in a 10 px cell: a glyph as wide as its advance (the
icons, box drawing, the blocks) lost its right edge. Here ascent + descent
shrink by under 1 %, in proportion, so the advance comes out at a whole
11 px. Needs fontTools (pip install fonttools)."""
import math
import sys
from pathlib import Path
from fontTools.ttLib import TTFont

ROW_PX = 24  # FONT_SIZE_PX in ../../src/fonts.rs

font = TTFont(sys.argv[1])
hhea, os2 = font["hhea"], font["OS/2"]
# Every glyph is one advance wide (a monospaced font): reading it here leaves
# hmtx, and the tables it would pull in, as they are.
advance = hhea.advanceWidthMax
height = hhea.ascent - hhea.descent + hhea.lineGap
cell_px = round(advance * ROW_PX / height)
# The largest height whose advance is still cell_px (the cell is rounded down).
fitted = math.floor(advance * ROW_PX / cell_px)
ascent = round(hhea.ascent * fitted / height)
descent = ascent - fitted
for table, a, d, g in ((hhea, "ascent", "descent", "lineGap"),
                       (os2, "sTypoAscender", "sTypoDescender", "sTypoLineGap")):
    setattr(table, a, ascent)
    setattr(table, d, descent)
    setattr(table, g, 0)
os2.usWinAscent, os2.usWinDescent = ascent, -descent
font.save(Path(__file__).parent / "JetBrainsMonoNLNerdFontMono-Regular.ttf")
print(f"ascent {ascent}, descent {descent}: a {cell_px} px cell in a {ROW_PX} px row")
