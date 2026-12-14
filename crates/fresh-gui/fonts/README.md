# Embedded font

`JetBrainsMonoNLNerdFontMono-Regular.ttf` is JetBrains Mono NL 2.304 (the
upstream build without programming ligatures) as patched by Nerd Fonts 3.4.0
("Nerd Font Mono": the icons are one cell wide), from the `JetBrainsMono`
archive of the Nerd Fonts 3.4.0 release
(<https://github.com/ryanoasis/nerd-fonts/releases/tag/v3.4.0>), with its
line height changed by `fit_main.py`: ascent and descent 1012 and 297 in
place of 1020 and 300, so that in the GUI's 24 px row its advance is a whole
11 px. The GUI's renderer (`src/renderer`) makes the cell the advance rounded down, so it was
10 px for a 10.9 px advance, and glyphs as wide as the advance (the icons,
box drawing, blocks) lost their right edge.

- The font is under the SIL Open Font License 1.1: `LICENSE-OFL.txt`.
- Nerd Fonts (the patcher) is under the MIT license: `LICENSE-NerdFonts-MIT.txt`.
  The icon sets it adds carry their own licenses, listed at
  <https://github.com/ryanoasis/nerd-fonts/blob/v3.4.0/license-audit.md>.

No ligatures, because the renderer draws each glyph clipped to its own cell:
a ligature's glyph reaches back over the cell before it, and that half was
lost (`::`, `//`, `#[` lost their first character).

# Fallback font

`FreeMonoFallback.ttf` is GNU FreeFont's FreeMono (svn r4273, 2021, from
Debian's `fonts-freefont-ttf_20211204+svn4273-2`), cut down by
`subset_fallback.py` to the 5,559 characters the main font lacks: symbols
terminal programs print (U+23F5 ⏵, U+273B ✻, U+23BF ⎿, ★, ✔, ⏸ …), which
were drawn as a box. The script also gives it the main font's line height,
so its metrics match what the renderer draws it as, the main font's size and
baseline (with FreeMono's own, `ratatui-wgpu`, the renderer before, drew them wider than
the cell, then shrank them and cut off their left side), and centers the ballot boxes the menus
use (☐ ☑ ☒) where the main font centers its □, a tenth larger.

- GNU FreeFont is under the GNU GPL version 3 or later, with the font
  exception: `LICENSE-FreeFont.txt`. Its sources (FontForge `.sfd`) are in
  Debian's `fonts-freefont` source package and GNU's repository
  (<https://savannah.gnu.org/projects/freefont/>); `subset_fallback.py` is
  the change made here.
