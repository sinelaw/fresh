"""Make FreshArabicMono.ttf: the Arabic of Cascadia Mono, which was
designed for terminals. Every letter is 0.6 em wide, like the main font's
cell, and its joining forms reach the cell's edges, so joined letters meet:

  python3 subset_cascadia.py CascadiaMono.ttf

CascadiaMono.ttf is ttf/CascadiaMono.ttf of the Cascadia Code 2407.24 release,
https://github.com/microsoft/cascadia-code/releases/download/v2407.24/CascadiaCode-2407.24.zip
(the file's sha256 08026f617eea315caca59898784e999f6cdb2d0c34d2040deeb042bcdc359fa2).

What is done to it:
- The Regular instance of its weight axis.
- The Arabic presentation forms (U+FB50-FDFF, FE70-FEFF), which it lacks, are
  mapped to the glyphs its own shaping gives each letter in that position
  (and its lam-alef ligatures): what a visual-order application sends then
  draws as the font draws the letters.
- Cut down to Arabic, with its joining forms and mark positioning, but no
  ligatures: lam-alef and the rest would cover two cells.
- Renamed "Fresh Arabic Mono": the license reserves the name "Cascadia Code"
  for the original.

Needs fontTools and uharfbuzz (pip install fonttools uharfbuzz)."""
import hashlib
import io
import sys
import unicodedata
from pathlib import Path

import uharfbuzz as hb
from fontTools import subset
from fontTools.ttLib import TTFont
from fontTools.ttLib.tables._c_m_a_p import CmapSubtable
from fontTools.varLib import instancer

SHA256 = "08026f617eea315caca59898784e999f6cdb2d0c34d2040deeb042bcdc359fa2"
ARABIC = [(0x0600, 0x06FF), (0x0750, 0x077F), (0x08A0, 0x08FF)]
FORMS = [(0xFB50, 0xFDFF), (0xFE70, 0xFEFF)]

src = Path(sys.argv[1])
assert hashlib.sha256(src.read_bytes()).hexdigest() == SHA256, "not the expected CascadiaMono.ttf"
font = instancer.instantiateVariableFont(TTFont(src), {"wght": 400})
data = io.BytesIO()
font.save(data)
blob = hb.Blob(data.getvalue())
hb_font = hb.Font(hb.Face(blob))
order = font.getGlyphOrder()

TATWEEL = "ـ"


def shaped(text):
    """The glyphs the font's shaping gives `text` (logical order)."""
    buf = hb.Buffer()
    buf.add_str(text)
    buf.guess_segment_properties()
    hb.shape(hb_font, buf, {"rlig": True, "liga": False, "calt": False})
    return [(order[i.codepoint], i.cluster) for i in buf.glyph_infos]


def form_glyph(code):
    """The glyph the font draws presentation form `code` with, or None."""
    decomposition = unicodedata.decomposition(chr(code)).split()
    if not decomposition or not decomposition[0].startswith("<"):
        return None
    tag, letters = decomposition[0], "".join(chr(int(c, 16)) for c in decomposition[1:])
    before, after = {"<isolated>": ("", ""), "<final>": (TATWEEL, ""),
                     "<initial>": ("", TATWEEL), "<medial>": (TATWEEL, TATWEEL)}.get(tag, (None, None))
    if before is None:
        return None
    glyphs = [g for g, cluster in shaped(before + letters + after)
              if len(before) <= cluster < len(before) + len(letters)]
    if len(glyphs) != 1 or glyphs[0] == ".notdef":
        return None  # not one glyph of the font's (a mark, or missing)
    return glyphs[0]


forms = {}
for lo, hi in FORMS:
    for code in range(lo, hi + 1):
        glyph = form_glyph(code)
        if glyph is not None:
            forms[code] = glyph
cmap = font["cmap"]
for table in cmap.tables:
    if table.isUnicode():
        table.cmap.update(forms)

options = subset.Options()
options.layout_features = ["ccmp", "locl", "isol", "init", "medi", "fina", "rclt", "mark", "mkmk"]
options.name_IDs = ["*"]
options.notdef_outline = True
options.hinting = False
unicodes = [c for lo, hi in ARABIC + FORMS for c in range(lo, hi + 1)]
subsetter = subset.Subsetter(options)
subsetter.populate(unicodes=unicodes)
subsetter.subset(font)

# A format 12 cmap beside the format 4 one, as the Noto subsets have.
full = CmapSubtable.newSubtable(12)
full.platformID, full.platEncID, full.language = 3, 10, 0
full.cmap = dict(font.getBestCmap())
font["cmap"].tables.insert(0, full)

name = font["name"]
for record in list(name.names):
    if record.nameID in (1, 2, 3, 4, 6, 16, 17, 21, 22, 25):
        name.removeNames(nameID=record.nameID)
for name_id, value in ((1, "Fresh Arabic Mono"), (2, "Regular"),
                       (3, "Fresh Arabic Mono Regular: Arabic of Cascadia Mono 2407.24"),
                       (4, "Fresh Arabic Mono Regular"), (6, "FreshArabicMono-Regular")):
    name.setName(value, name_id, 3, 1, 0x409)
font.save(Path(__file__).parent / "FreshArabicMono.ttf")
print(f"{len(forms)} presentation forms mapped")
