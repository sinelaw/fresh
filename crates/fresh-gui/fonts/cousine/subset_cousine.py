"""Make CousineHebrew-Fresh.ttf: the Hebrew of Cousine, a monospaced font
whose advance is 0.6 em like the main font's, so each Hebrew letter fills
exactly one cell:

  python3 subset_cousine.py Cousine-Regular.ttf

Cousine-Regular.ttf is Cousine 1.241 from Google Fonts,
https://cdn.jsdelivr.net/gh/google/fonts@main/ofl/cousine/Cousine-Regular.ttf
(sha256 1da22250675fc4c42fcf3a9736c44bc0570516105331443b663fd5cfbd1412fe).
Kept: the Hebrew block's letters and points, with their mark positioning.
Needs fontTools (pip install fonttools)."""
import hashlib
import sys
from pathlib import Path

from fontTools import subset
from fontTools.ttLib import TTFont

SHA256 = "1da22250675fc4c42fcf3a9736c44bc0570516105331443b663fd5cfbd1412fe"
src = Path(sys.argv[1])
assert hashlib.sha256(src.read_bytes()).hexdigest() == SHA256, "not the expected Cousine-Regular.ttf"
options = subset.Options()
options.layout_features = ["ccmp", "locl", "mark", "mkmk"]
options.name_IDs = ["*"]
options.notdef_outline = True
options.hinting = False
font = TTFont(src)
subsetter = subset.Subsetter(options)
subsetter.populate(unicodes=range(0x0590, 0x0600))
subsetter.subset(font)
font.save(Path(__file__).parent / "CousineHebrew-Fresh.ttf")
