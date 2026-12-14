# The GUI's fonts

The GUI embeds these fonts (`src/fonts.rs`). Its renderer (`src/renderer`)
tries them in this order, a cell at a time; what none of them has comes from
the fonts installed on the system. Together they draw every character of every
UI locale's language (CLDR's exemplar sets for bg, cs, de, en, es, fr, it, ja,
ko, pt, ru, th, uk, vi, zh, zh-Hant, and Hebrew and Arabic). `check_coverage.py`
checks that, and the tests in `src/fonts.rs` check every translated string.

## How they are drawn

- **The main font defines the grid.** The cell's width is its advance and
  the row's height is its line height; its ascent is the baseline. No other
  font changes the grid.
- **Every other font is drawn at the main font's size** (the same pixels per
  em) on its baseline. A character takes the columns Unicode gives it (two
  for CJK, one for a Hebrew or Arabic letter), whichever font draws it.
- **Text is never resized.** Glyphs keep the font's own size and shaping
  (marks positioned by the font), centered in their cells.
- **Fonts designed for a grid come first:** monospaced fonts whose letters
  are exactly one cell (0.6 em) wide (Cousine for Hebrew, Cascadia Mono's
  Arabic), and Noto Sans Mono CJK for ideographs two cells wide. Arabic's
  joining strokes meet at the cells' edges because the font draws them there.
- **Color emoji** are scaled to fill their two cells and centered, as
  Ghostty and kitty draw them. Other symbols and icons too wide for their
  cells are shrunk to fit.

| Order | Folder | Font | For | Size | License |
|---|---|---|---|---|---|
| main | `jetbrains-mono/` | JetBrains Mono NL Nerd Font Mono | Latin, Greek, Cyrillic, Vietnamese, box drawing, Nerd Font icons | 2.4 MB | OFL 1.1; Nerd Fonts: MIT |
| 1 | `cousine/` | Cousine (Hebrew subset) | Hebrew letters and niqqud, monospaced | 15 KB | OFL 1.1 |
| 2 | `cascadia/` | Fresh Arabic Mono: Cascadia Mono's Arabic | Arabic letters, joining forms, harakat, presentation forms, monospaced | 80 KB | OFL 1.1 (Reserved Font Name "Cascadia Code") |
| 3 | `freemono/` | GNU FreeMono (subset) | symbols terminal programs print, more Hebrew and Arabic | 0.8 MB | GPL 3+ with font exception |
| 4 | `noto/` | Noto Sans Hebrew, Noto Sans Arabic (subsets) | what the monospaced ones lack: cantillation, other languages' Arabic letters | 120 KB | OFL 1.1 |
| 5 | `noto/` | Noto Sans Thai (subset) | Thai, centered in its cells (no monospaced Thai font has OpenType mark positioning) | 17 KB | OFL 1.1 |
| 6 | `noto/` | Noto Sans Mono CJK SC (subset) | Chinese, Japanese, Korean | 6.4 MB | OFL 1.1 |
| 7 | `twemoji/` | Twemoji Mozilla | color emoji (COLR) | 1.5 MB | art CC BY 4.0, code Apache 2.0 |

The fonts are in the GUI build only (`fresh-editor`'s `gui` feature). Each
subset is made by the script in its folder from the upstream file it names,
whose sha256 the script checks.

## jetbrains-mono/

`JetBrainsMonoNLNerdFontMono-Regular.ttf` is JetBrains Mono NL 2.304 (the
upstream build without programming ligatures) as patched by Nerd Fonts 3.4.0
("Nerd Font Mono": the icons are one cell wide). It comes from the
`JetBrainsMono` archive of the Nerd Fonts 3.4.0 release
(<https://github.com/ryanoasis/nerd-fonts/releases/tag/v3.4.0>).

`fit_main.py` changes its line height: ascent and descent are 1012 and 297
instead of 1020 and 300, so that in the GUI's 24 px row its advance is a whole
11 px. The cell is the advance rounded down. It was 10 px for a 10.9 px
advance, and glyphs as wide as the advance (the icons, box drawing, blocks)
lost their right edge.

No ligatures: the renderer draws each cell's glyphs in that cell. A ligature's
glyph reaches back over the cell before it, which cost `::`, `//` and `#[`
their first character.

- The font is under the SIL Open Font License 1.1: `LICENSE-OFL.txt`.
- Nerd Fonts (the patcher) is under the MIT license: `LICENSE-NerdFonts-MIT.txt`.
  The icon sets it adds carry their own licenses, listed at
  <https://github.com/ryanoasis/nerd-fonts/blob/v3.4.0/license-audit.md>.

## cousine/

`CousineHebrew-Fresh.ttf` is the Hebrew block of Cousine 1.241 (Google
Fonts), made by `subset_cousine.py`. Cousine is a monospaced font whose
advance is 0.6 em, like the main font's, so each Hebrew letter fills one cell.
Its points (niqqud) are placed by its own mark positioning.

- Under the SIL Open Font License 1.1: `OFL.txt`.

## cascadia/

`FreshArabicMono.ttf` is the Arabic of Cascadia Mono 2407.24, made by
`subset_cascadia.py`. Cascadia's Arabic was designed for terminals: every
letter is 0.6 em wide and its joining forms reach the cell's edges. The script:

- takes the Regular instance of the font's weight axis;
- maps the Arabic presentation forms, which a visual-order application sends,
  to the glyphs the font's own shaping gives each letter in that position;
- keeps the joining forms and mark positioning but no ligatures, which would
  cover two cells;
- renames the font, because the license reserves the name "Cascadia Code".

- Copyright Microsoft Corporation, under the SIL Open Font License 1.1 with
  the Reserved Font Name "Cascadia Code": `OFL.txt`.

## freemono/

`FreeMonoFallback.ttf` is GNU FreeFont's FreeMono (svn r4273, 2021, from
Debian's `fonts-freefont-ttf_20211204+svn4273-2`), cut down by
`subset_fallback.py` to the 5,559 characters the main font lacks. Most are
symbols terminal programs print (U+23F5 ⏵, U+273B ✻, U+23BF ⎿, ★, ✔, ⏸ …),
which were drawn as a box.

The script also gives it the main font's line height. With FreeMono's own,
`ratatui-wgpu`, the renderer before, drew its glyphs wider than the cell, then
shrank them and cut off their left side. And it centers the ballot boxes the
menus use (☐ ☑ ☒) where the main font centers its □, a tenth larger.

- GNU FreeFont is under the GNU GPL version 3 or later, with the font
  exception: `LICENSE-FreeFont.txt`. Its sources (FontForge `.sfd`) are in
  Debian's `fonts-freefont` source package and GNU's repository
  (<https://savannah.gnu.org/projects/freefont/>); `subset_fallback.py` is
  the change made here.

## noto/

These files are made by `subset_noto.py`:

| Font | Version | What the subset keeps |
|---|---|---|
| Noto Sans Hebrew | 3.001, unhinted | letters, marks and their mark positioning |
| Noto Sans Arabic | 2.013, unhinted | letters, marks and their mark positioning; joining forms; no ligatures |
| Noto Sans Thai | 2.002, unhinted | letters, marks and their mark positioning; no ligatures |
| Noto Sans Mono CJK SC | 2.004 | every unified ideograph (U+4E00–9FFF), every Hangul syllable and jamo, kana, bopomofo, CJK punctuation, radicals, and full-width and small forms; no layout features |

The CJK subset is 35,236 characters, with ideographs two cells wide. It uses
Simplified Chinese glyph forms: one font draws all of Han.

Each subset gets a format 12 cmap beside its format 4 one. ttf-parser, which
the renderer reads fonts with, misses some characters of a large format 4
table.

- Under the SIL Open Font License 1.1: `LICENSE-OFL.txt`. The subsets keep
  the fonts' names; none is a Reserved Font Name.

## twemoji/

`TwemojiMozilla.ttf` is Twemoji Mozilla 0.7.0, unchanged, from
<https://github.com/mozilla/twemoji-colr/releases/download/v0.7.0/Twemoji.Mozilla.ttf>
(sha256 `6d90152ee0d29e82fe2a87793af5aa4b7ad13e6538360889e141e81ed299ee8e`). It
is Twitter's Twemoji art as a COLR color font. Emoji shown as emoji are drawn
from it even where a font before it has a plain glyph.

- The emoji art is Copyright Twitter, Inc and other contributors, under
  CC BY 4.0 (<https://creativecommons.org/licenses/by/4.0/>).
- The font's build code is Copyright Mozilla Foundation, under Apache 2.0.
- Both are in `LICENSE.md`.
