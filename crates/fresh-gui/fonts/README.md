# The GUI's fonts

The GUI embeds these fonts (`src/fonts.rs`) and its renderer
(`src/renderer`) tries them in this order, a cell at a time; what none of
them has comes from the fonts installed on the system. Together they draw
every character of every UI locale's language (CLDR's exemplar sets for
bg, cs, de, en, es, fr, it, ja, ko, pt, ru, th, uk, vi, zh, zh-Hant, and
Hebrew and Arabic): `check_coverage.py` checks it, and a test in
`src/fonts.rs` checks every translated string.

| Order | Folder | Font | For | Size | License |
|---|---|---|---|---|---|
| 1 | `jetbrains-mono/` | JetBrains Mono NL Nerd Font Mono | Latin, Greek, Cyrillic, Vietnamese, box drawing, Nerd Font icons | 2.4 MB | OFL 1.1; Nerd Fonts: MIT |
| 2 | `noto/` | Noto Sans Hebrew (subset) | Hebrew, niqqud | 14 KB | OFL 1.1 |
| 3 | `noto/` | Noto Sans Arabic (subset) | Arabic, harakat, joining forms, presentation forms | 104 KB | OFL 1.1 |
| 4 | `noto/` | Noto Sans Thai (subset) | Thai | 17 KB | OFL 1.1 |
| 5 | `freemono/` | GNU FreeMono (subset) | symbols terminal programs print | 0.8 MB | GPL 3+ with font exception |
| 6 | `noto/` | Noto Sans Mono CJK SC (subset) | Chinese, Japanese, Korean | 6.4 MB | OFL 1.1 |
| 7 | `twemoji/` | Twemoji Mozilla | color emoji (COLR) | 1.5 MB | art CC BY 4.0, code Apache 2.0 |

The renderer draws the main font so its line height fills the row and every
fallback at the main font's size per em, on its baseline. The fonts are in
the GUI build only (`fresh-editor`'s `gui` feature).

## jetbrains-mono/

`JetBrainsMonoNLNerdFontMono-Regular.ttf` is JetBrains Mono NL 2.304 (the
upstream build without programming ligatures) as patched by Nerd Fonts 3.4.0
("Nerd Font Mono": the icons are one cell wide), from the `JetBrainsMono`
archive of the Nerd Fonts 3.4.0 release
(<https://github.com/ryanoasis/nerd-fonts/releases/tag/v3.4.0>), with its
line height changed by `fit_main.py`: ascent and descent 1012 and 297 in
place of 1020 and 300, so that in the GUI's 24 px row its advance is a whole
11 px. The renderer makes the cell the advance rounded down, so it was 10 px
for a 10.9 px advance, and glyphs as wide as the advance (the icons, box
drawing, blocks) lost their right edge.

No ligatures, because the renderer draws each glyph clipped to its own cell:
a ligature's glyph reaches back over the cell before it, and that half was
lost (`::`, `//`, `#[` lost their first character).

- The font is under the SIL Open Font License 1.1: `LICENSE-OFL.txt`.
- Nerd Fonts (the patcher) is under the MIT license: `LICENSE-NerdFonts-MIT.txt`.
  The icon sets it adds carry their own licenses, listed at
  <https://github.com/ryanoasis/nerd-fonts/blob/v3.4.0/license-audit.md>.

## noto/

Made by `subset_noto.py` from the upstream files it names (sha256 checked):
Noto Sans Hebrew 3.001, Noto Sans Arabic 2.013 and Noto Sans Thai 2.002
(unhinted, from the Noto project's builds), and Noto Sans Mono CJK SC 2.004.

- Hebrew, Arabic and Thai keep their mark positioning, and Arabic its joining
  forms, but no ligatures: one would cover two cells. Arabic letters are
  widened to fill their cell so joined letters meet at its edges.
- The CJK subset has every unified ideograph (U+4E00–9FFF), every Hangul
  syllable and jamo, kana, bopomofo, CJK punctuation, radicals, and
  full-width and small forms: 35,236 characters, with no layout features.
  Ideographs are two cells wide; Simplified Chinese glyph forms (one font
  draws all of Han).
- Each gets a format 12 cmap beside its format 4 one: ttf-parser, which the
  renderer reads fonts with, misses some characters of a large format 4 table.
- Under the SIL Open Font License 1.1: `LICENSE-OFL.txt`. The subsets keep
  the fonts' names, none of which is a Reserved Font Name.

## freemono/

`FreeMonoFallback.ttf` is GNU FreeFont's FreeMono (svn r4273, 2021, from
Debian's `fonts-freefont-ttf_20211204+svn4273-2`), cut down by
`subset_fallback.py` to the 5,559 characters the main font lacks: symbols
terminal programs print (U+23F5 ⏵, U+273B ✻, U+23BF ⎿, ★, ✔, ⏸ …), which
were drawn as a box. Its Hebrew and Arabic are there too, but the Noto fonts
come first. The script also gives it the main font's line height, so its
metrics match what the renderer draws it as (with FreeMono's own,
`ratatui-wgpu`, the renderer before, drew them wider than the cell, then
shrank them and cut off their left side), and centers the ballot boxes the
menus use (☐ ☑ ☒) where the main font centers its □, a tenth larger.

- GNU FreeFont is under the GNU GPL version 3 or later, with the font
  exception: `LICENSE-FreeFont.txt`. Its sources (FontForge `.sfd`) are in
  Debian's `fonts-freefont` source package and GNU's repository
  (<https://savannah.gnu.org/projects/freefont/>); `subset_fallback.py` is
  the change made here.

## twemoji/

`TwemojiMozilla.ttf` is Twemoji Mozilla 0.7.0, unchanged, from
<https://github.com/mozilla/twemoji-colr/releases/download/v0.7.0/Twemoji.Mozilla.ttf>
(sha256 `6d90152ee0d29e82fe2a87793af5aa4b7ad13e6538360889e141e81ed299ee8e`):
Twitter's Twemoji art as a COLR color font. Emoji shown as emoji by default
are drawn from it even where a font before it has a plain glyph.

- The emoji art is Copyright Twitter, Inc and other contributors, under
  CC BY 4.0 (<https://creativecommons.org/licenses/by/4.0/>); the font's
  build code is Copyright Mozilla Foundation, under Apache 2.0. Both in
  `LICENSE.md`.
