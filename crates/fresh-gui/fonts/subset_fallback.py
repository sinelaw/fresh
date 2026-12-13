"""Make FreeMonoFallback.ttf: GNU FreeFont's FreeMono cut down to the
characters the main font (JetBrains Mono NL Nerd Font Mono) lacks, so the GUI
draws those instead of a box (U+23F5 ⏵, U+273B ✻, U+23BF ⎿, ★, ✔, ...).

  python3 subset_fallback.py FreeMono.ttf

FreeMono.ttf is GNU FreeFont svn r4273 (2021), as Debian packages it:
fonts-freefont-ttf_20211204+svn4273-2_all.deb (sha256
c8283ec9ca390e6ad8d2114cb0942182db62bb97f5142c2f955218fc5f2027b4),
/usr/share/fonts/truetype/freefont/FreeMono.ttf. The last release
(freefont-ttf-20120503.zip) lacks most of the symbols wanted here.
Needs fontTools (pip install fonttools)."""
import sys
from pathlib import Path
from fontTools import subset
from fontTools.ttLib import TTFont

here = Path(__file__).parent
main = TTFont(here / "JetBrainsMonoNLNerdFontMono-Regular.ttf").getBestCmap()
source = TTFont(sys.argv[1])
wanted = sorted(set(source.getBestCmap()) - set(main))

options = subset.Options()
options.layout_features = []  # glyphs only: the GUI shapes no features
options.name_IDs = ["*"]  # keep the copyright and license records
options.notdef_outline = True
subsetter = subset.Subsetter(options)
subsetter.populate(unicodes=wanted)
subsetter.subset(source)
# Every glyph is one advance wide, but for the zero-width combining marks
# (as in any monospaced font); FreeMono leaves the flag unset, and
# ratatui-wgpu warns at each start about a font it takes for proportional.
source["post"].isFixedPitch = 1
source.save(here / "FreeMonoFallback.ttf")
print(f"{len(wanted)} characters kept")
