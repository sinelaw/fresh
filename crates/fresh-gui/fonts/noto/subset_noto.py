"""Make the GUI's Noto fallback fonts from their upstream files:

  python3 subset_noto.py SRC_DIR

SRC_DIR holds the upstream files (sha256 checked):

  NotoSansHebrew-Regular.ttf  Noto Sans Hebrew 3.001, unhinted, from
    https://cdn.jsdelivr.net/gh/notofonts/notofonts.github.io/fonts/NotoSansHebrew/unhinted/ttf/NotoSansHebrew-Regular.ttf
  NotoSansArabic-Regular.ttf  Noto Sans Arabic 2.013, unhinted, from
    https://cdn.jsdelivr.net/gh/notofonts/notofonts.github.io/fonts/NotoSansArabic/unhinted/ttf/NotoSansArabic-Regular.ttf
  NotoSansThai-Regular.ttf  Noto Sans Thai 2.002, unhinted, from
    https://cdn.jsdelivr.net/gh/notofonts/notofonts.github.io/fonts/NotoSansThai/unhinted/ttf/NotoSansThai-Regular.ttf
  NotoSansMonoCJKsc-Regular.otf  Noto Sans Mono CJK SC 2.004, from
    https://cdn.jsdelivr.net/gh/notofonts/noto-cjk@main/Sans/Mono/NotoSansMonoCJKsc-Regular.otf

and writes, next to this script:

  NotoSansHebrew-Fresh.ttf    the Hebrew block; marks positioned (GPOS mark).
  NotoSansArabic-Fresh.ttf    the Arabic blocks and presentation forms;
                              joining forms and marks, but no ligatures
                              (lam-alef and the rest would cover two cells).
  NotoSansThai-Fresh.ttf      the Thai block; marks positioned, no
                              ligatures.
  NotoSansMonoCJKsc-Fresh.otf Chinese, Japanese and Korean: every unified
                              ideograph (U+4E00-9FFF), every Hangul syllable
                              and jamo, kana, CJK punctuation, full-width and
                              small forms, and whatever else GB 2312, Big5,
                              JIS X 0208 and KS X 1001 have; no layout
                              features. Stored as it is: zlib takes only
                              15 % off it.

check_coverage.py checks the result against every UI locale's full CLDR
character set.

The renderer draws a fallback font at the main font's size per em and on its
baseline, so their line heights are left as they are. Needs fontTools
(pip install fonttools)."""
import hashlib
import sys
from pathlib import Path

from fontTools import subset
from fontTools.ttLib import TTFont
from fontTools.ttLib.tables._c_m_a_p import CmapSubtable

here = Path(__file__).parent
src = Path(sys.argv[1])

SHA256 = {
    "NotoSansHebrew-Regular.ttf": "04272f5600d0ec816d31d0df73b23aa8d3501ea359ebe820da31c11ffcf00853",
    "NotoSansArabic-Regular.ttf": "bd86ca02f087d7f3c3788ba458fb6b73744c7639ed276b8d870dba6def6c40d0",
    "NotoSansThai-Regular.ttf": "d4303fe9c63ebb72759ca8b6d2040c8ae81689f7d08d7b91c656154382b49313",
    "NotoSansMonoCJKsc-Regular.otf": "ec04cc376b34887cedbdf84074e2e226ed2761eeabdcb9173fc1dd7bfd153ef7",
}
for name, digest in SHA256.items():
    actual = hashlib.sha256((src / name).read_bytes()).hexdigest()
    assert actual == digest, f"{name}: sha256 {actual}, expected {digest}"


def ranges(*spans):
    return [c for lo, hi in spans for c in range(lo, hi + 1)]


def charset(codec, leads, trails):
    """The characters a double-byte encoding maps."""
    out = set()
    for lead in leads:
        for trail in trails:
            try:
                out.update(bytes([lead, trail]).decode(codec))
            except UnicodeDecodeError:
                pass
    return {ord(c) for c in out if ord(c) > 0x7F}


def make(name, out, unicodes, features):
    options = subset.Options()
    options.layout_features = features
    options.name_IDs = ["*"]  # keep the copyright and license records
    options.notdef_outline = True
    options.hinting = False
    font = TTFont(src / name)
    subsetter = subset.Subsetter(options)
    subsetter.populate(unicodes=unicodes)
    subsetter.subset(font)
    # A format 12 cmap beside the format 4 one: ttf-parser (which the GUI
    # reads fonts with) misses some characters in a large format 4 table
    # (U+FF1A and the rest of the CJK subset's last segments).
    full = CmapSubtable.newSubtable(12)
    full.platformID, full.platEncID, full.language = 3, 10, 0
    full.cmap = dict(font.getBestCmap())
    font["cmap"].tables.insert(0, full)
    font.save(out)
    return out


make("NotoSansHebrew-Regular.ttf", here / "NotoSansHebrew-Fresh.ttf",
     ranges((0x0590, 0x05FF), (0xFB1D, 0xFB4F)),
     ["ccmp", "locl", "mark", "mkmk"])

make("NotoSansArabic-Regular.ttf", here / "NotoSansArabic-Fresh.ttf",
     ranges((0x0600, 0x06FF), (0x0750, 0x077F), (0x08A0, 0x08FF),
            (0xFB50, 0xFDFF), (0xFE70, 0xFEFF)),
     ["ccmp", "locl", "isol", "init", "medi", "fina", "mark", "mkmk"])

make("NotoSansThai-Regular.ttf", here / "NotoSansThai-Fresh.ttf",
     ranges((0x0E00, 0x0E7F)),
     ["ccmp", "locl", "mark", "mkmk"])

cjk = set()
cjk |= charset("gb2312", range(0xA1, 0xF8), range(0xA1, 0xFF))
cjk |= charset("big5", range(0xA1, 0xFA), list(range(0x40, 0x7F)) + list(range(0xA1, 0xFF)))
cjk |= charset("euc_jp", range(0xA1, 0xF5), range(0xA1, 0xFF))
cjk |= charset("euc_kr", range(0xA1, 0xFE), range(0xA1, 0xFF))
cjk |= set(ranges(
    (0x1100, 0x11FF),  # Hangul jamo
    (0x2E80, 0x2FDF),  # CJK and Kangxi radicals
    (0x3000, 0x30FF),  # CJK punctuation, hiragana, katakana
    (0x3100, 0x312F),  # bopomofo
    (0x3130, 0x318F),  # Hangul compatibility jamo
    (0x31F0, 0x31FF),  # katakana phonetic extensions
    (0x3200, 0x33FF),  # enclosed CJK letters, CJK compatibility
    (0x4E00, 0x9FFF),  # CJK unified ideographs
    (0xA960, 0xA97F),  # Hangul jamo extended-A
    (0xAC00, 0xD7AF),  # Hangul syllables
    (0xD7B0, 0xD7FF),  # Hangul jamo extended-B
    (0xF900, 0xFAFF),  # CJK compatibility ideographs
    (0xFE30, 0xFE4F),  # CJK compatibility forms
    (0xFE50, 0xFE6F),  # small form variants
    (0xFF00, 0xFFEF),  # half-width and full-width forms
))
otf = make("NotoSansMonoCJKsc-Regular.otf", here / "NotoSansMonoCJKsc-Fresh.otf",
           sorted(cjk), [])

print(f"CJK: {len(cjk)} characters, {otf.stat().st_size} bytes")
