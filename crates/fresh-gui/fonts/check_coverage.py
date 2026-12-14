"""Check that the GUI's fonts draw every character of every UI locale's
language: the CLDR exemplar sets (main, auxiliary, index, numbers and
punctuation) of each locale in crates/fresh-editor-core/locales, and of
Hebrew and Arabic. Downloads the CLDR data (cldr-misc-full, pinned):

  python3 check_coverage.py

Exits non-zero when a character is missing. Needs fontTools."""
import json
import sys
import unicodedata
import urllib.request
from pathlib import Path

from fontTools.ttLib import TTFont

CLDR = "46.0.0"
# The UI locales (pt-BR and zh-CN as CLDR names them), Traditional Chinese,
# and the right-to-left scripts the editor supports.
LOCALES = ["bg", "cs", "de", "en", "es", "fr", "it", "ja", "ko", "pt", "ru",
           "th", "uk", "vi", "zh", "zh-Hant", "he", "ar"]
# The fonts in the order src/fonts.rs gives them.
FONTS = [
    "jetbrains-mono/JetBrainsMonoNLNerdFontMono-Regular.ttf",
    "cousine/CousineHebrew-Fresh.ttf",
    "cascadia/FreshArabicMono.ttf",
    "freemono/FreeMonoFallback.ttf",
    "noto/NotoSansHebrew-Fresh.ttf",
    "noto/NotoSansArabic-Fresh.ttf",
    "noto/NotoSansThai-Fresh.ttf",
    "noto/NotoSansMonoCJKsc-Fresh.otf",
    "twemoji/TwemojiMozilla.ttf",
]
here = Path(__file__).parent
chain = [TTFont(here / p).getBestCmap() for p in FONTS]


def parse(us):
    """CLDR UnicodeSet ('[a b-d {ch} \\u0301]') to code points."""
    s = us.strip()[1:-1]
    out = set(); i = 0
    def char_at(i):
        if s[i] == '\\':
            if s[i+1] == 'u' and s[i+2] == '{':
                j = s.index('}', i); return chr(int(s[i+3:j], 16)), j + 1
            if s[i+1] == 'u':
                return chr(int(s[i+2:i+6], 16)), i + 6
            if s[i+1] == 'U':
                return chr(int(s[i+2:i+10], 16)), i + 10
            return s[i+1], i + 2
        return s[i], i + 1
    while i < len(s):
        c = s[i]
        if c == ' ': i += 1; continue
        if c == '{':
            j = s.index('}', i); out.update(s[i+1:j].replace('\\', '')); i = j + 1; continue
        a, i = char_at(i)
        if i < len(s) and s[i] == '-' and i + 1 < len(s):
            b, i = char_at(i + 1)
            out.update(chr(x) for x in range(ord(a), ord(b) + 1))
        else:
            out.add(a)
    return out

total_missing = 0
for loc in LOCALES:
    url = f"https://cdn.jsdelivr.net/npm/cldr-misc-full@{CLDR}/main/{loc}/characters.json"
    with urllib.request.urlopen(url) as response:
        chars = json.load(response)["main"][loc]["characters"]
    need = set()
    for k in ('exemplarCharacters', 'auxiliary', 'index', 'numbers', 'punctuation'):
        if k in chars: need |= parse(chars[k])
    need = {c for c in need if unicodedata.category(c) not in ('Cc', 'Cf', 'Zs')}
    miss = sorted(c for c in need if not any(ord(c) in m for m in chain))
    total_missing += len(miss)
    print(f"{loc:3} {len(need):6} chars, missing {len(miss):5}: {''.join(miss[:40])} {[hex(ord(c)) for c in miss[:8]]}")
print("total missing", total_missing)
sys.exit(1 if total_missing else 0)
