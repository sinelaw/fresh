# Markdown

Fresh edits Markdown as source, and can also show it as a rendered page — with Mermaid diagrams and math drawn in place — or both side by side. Smart editing is built into Markdown's language settings; the views come from built-in plugins that are on by default.

- **[Smart editing](#smart-editing)**: lists continue and indent as you type.
- **[Compose mode](#compose-mode)**: a distraction-free, rendered view of the file, still editable.
- **[Dual mode](#source-compose-and-dual-mode)**: source and rendered view side by side in one tab, scrolling together.
- **[Diagrams and math](#diagrams-and-math)**: Mermaid, LaTeX and any other code-block language drawn by an external command you choose.
- **[Contents panel](#contents-panel)**: a heading outline in the sidebar.
- **[Typst](#typst)**: compose mode, its drawings and the contents panel work for Typst (`.typ`) documents too.

## Smart Editing

Smart editing for Markdown files, on by default:

- Enter continues list items: the same bullet, the next number (`9.` → `10.`), or a new unchecked checkbox, at the same indentation
- Enter on an empty list marker removes it
- Enter on any other indented line keeps its indentation
- Tab on an empty bullet or checkbox item indents it one level (your `tab_size` / `use_tabs`) and cycles the bullet `*` → `-` → `+`; Shift+Tab takes the level back off and cycles the other way. Elsewhere Tab and Shift+Tab work as usual, and Tab with a selection indents the selected lines
- Auto-closing of quotes and brackets is off (`auto_close: false`), so apostrophes and prose parentheses don't interfere; turn it back on with `languages.markdown.auto_close`
- Inside a fenced code block none of this applies: the lines are code in the block's language, so Enter, Tab and Shift+Tab follow that language's settings — its edit rules and auto-indent (in a ` ```python ` block, Enter after `def f():` indents the next line) — and a `}` or a keyword such as `else:` typed on an indented line re-indents by that language's rules too. A block whose language Fresh doesn't recognize, or that names none, gets no list editing, and Enter indents as it does in a plain text file

It applies at every cursor, keeps up with typing however fast (or a paste of keystrokes), and each Enter or Tab is one undo step. It works the same in vi mode's insert mode and in compose mode; vi's `o` continues the list below the current item, and on an empty item opens a new one rather than clearing it. It applies to buffers whose language is Markdown (`.md`, `.markdown`, `README`); an `.mdx` file is plain text unless you add `mdx` to `languages.markdown.extensions` (or define an `mdx` language with these rules).

The list editing is Markdown's built-in `edit_rules` setting (see [Edit rules](../configuration/index.md#edit-rules)). To turn it off, set it to an empty list in your config.json:

```json
{ "languages": { "markdown": { "edit_rules": [] } } }
```

That also turns off keeping an indented line's indentation on Enter, which is one of the rules (Markdown's `auto_indent` is off). Setting your own `languages.markdown.edit_rules` replaces the built-in rules as a whole; the Settings UI lists them under **Syntax & Languages → Languages → markdown → Edit Rules**.

If you had turned off the old `markdown_source` plugin (`"plugins": {"markdown_source": {"enabled": false}}`), Fresh reads that as `"edit_rules": []` and writes it that way the next time it saves your config.

## Compose Mode

**View ▸ Markdown ▸ Rendered View** (or "Markdown: Rendered View" in the palette) turns the current file into a distraction-free, preview-style page: markup is hidden and headings, lists, quotes, code blocks (highlighted in their own language) and tables are styled (a table's columns aligned as its delimiter row sets them: `:--`, `--:`, `:-:`), in a centered column; adjust its width with "Markdown: Set Compose Width" (or **Page Width** in Settings, 80 columns by default). Headings are also marked on the scrollbar. "Markdown: Rendered View for Every File" does the same for every open and future Markdown file.

Compose mode reads the document the way markdown defines it, so a paragraph, list item or quote written across several source lines is re-flowed into one block at the page width — a hard-wrapped file reads as prose rather than as its source layout. The things markdown treats as their own block still are: a blank line, a heading, a thematic break, a table row, a fenced code block, a new list marker, and a hard break (two trailing spaces or a trailing backslash).

## Source, Rendered and Side by Side

Three commands switch the pane in focus between views of a Markdown file. They are in the **View** menu, the view the file is in checked, and in the command palette:

| Command | View |
|---------|------|
| Markdown: Source View | The raw Markdown |
| Markdown: Rendered View | The composed document |
| Markdown: Source and Rendered Side by Side | The source and the composed document side by side (dual mode), in the file's tab; the two scroll together |

Choosing the view the file is in again goes back to the source, and "Markdown: Next View" steps through the three. Dual mode shows in the file's own tab, so the file still has one tab, and you can edit it in either side. Leaving dual mode brings the tab back to the plain file; closing the tab closes the file, as usual. Other panes you have open on the file are left alone.

## Diagrams and Math

Compose mode can show a code block as a drawing instead of its source. It doesn't draw anything itself; it runs a program on the block and shows what that program draws, framed, in place of the block:
- **text**, such as a Mermaid diagram laid out by `termaid`;
- **a picture**, such as a formula typeset by TeX.

A program can also *check* a block instead: Lean checks a proof, and its verdict shows under the block (see [Checks](#checks)).

These programs run only in a folder you have trusted (see [Trusted folders only](#trusted-folders-only)).

The frame's title names the language and the program, such as `mermaid · termaid`.

![A Markdown file in compose mode: inline math, a formula drawn by utftex, and a Mermaid flowchart drawn by termaid](/images/markdown-preview-rendered.png)

Fresh comes set up for these languages. Install the programs for what you want drawn; Fresh finds them on your `PATH`:

| Language | Drawn by, in order of preference | Install |
|---|---|---|
| `mermaid` | `termaid` | [`termaid`](https://github.com/fasouto/termaid): `pip install termaid` |
| `math` | `utftex` | [`utftex`](https://github.com/bartp5/libtexprintf) |
| `latex`, `katex` | TeX (`tex-math`), then `utftex` | TeX Live or MiKTeX (`pdflatex`), and Poppler (`pdftocairo`) |
| `tikz` | TeX (`tex-tikz`) | as above |
| `typst` | `typst` | [Typst](https://github.com/typst/typst) 0.13 or later |
| `typst-math` | `typst-math` (requires `pixels`) | as above; a Typst document's own formulas (see [Typst](#typst)) |
| `lean` | `lean`, which checks the block | [Lean 4](https://lean-lang.org/install) |
| `lilypond` | `lilypond`, which engraves the block's music | [LilyPond](https://lilypond.org/download.html) 2.24 or later |
| `abc` | `abc`, which engraves ABC notation with LilyPond | [LilyPond](https://lilypond.org/download.html) 2.24 or later |
| `image` | `kitten icat` (`kitten-icat`) | [kitty](https://sw.kovidgoyal.net/kitty/) (see [Images](#images)) |

A block is drawn by the first program on its language's list that can draw it here. That means the program is installed, the terminal can show what it draws, and the program doesn't fail on the block. So a ` ```latex ` formula is:
- typeset by TeX as a picture where TeX is installed and the terminal draws pictures in pixels;
- laid out as text by `utftex` where not;
- shown as written when neither works.

### Installing the programs

When a language's blocks aren't drawn because none of its programs is installed, a popup in the bottom right corner says so, wherever the document is scrolled to. It names the programs, such as `termaid, typst`, and the languages waiting for them: `Not installed, so these blocks aren't drawn: mermaid, typst.` Until then a diagram shows as written, and a formula as text.
- Fresh checks for the programs the built-in tools run as soon as a document uses them, so the notice names one before you scroll to its block. A program of your own tool is noticed missing the first time it runs on a block.
- Click **Install help…** in the notice, or run **Markdown: Install Help for Renderers** from the command palette, to see the official site of each missing program, which says how to install it. Choosing **Copy URL** copies its link to the clipboard. A program of your own tool is to be put on your `PATH`, or given by its full path.
- Under a program's site, a **Maybe:** row shows the command that probably installs it on this computer, such as `sudo pacman -S lilypond` on Arch Linux or `brew install lilypond` on macOS. It is a guess, from the operating system and, on Linux, the distribution in `/etc/os-release` (Debian, Ubuntu and their derivatives, Arch and its derivatives, Fedora, openSUSE, Alpine and NixOS have their own commands). Choosing it opens a terminal below the document with the command typed in, but not run: read it, then press Enter there to run it (or edit it, or close the terminal). A program with no single-command install on your system (such as `utftex` on Debian) has no such row, and neither does any program when Fresh can't tell what system it is on. The programs run on the computer Fresh runs on, even in a dev container or SSH window, so the command is for that computer, and so is the terminal: in such a window it opens on this computer, not in the container or on the remote host.
- Once a program is installed, switch back to the document (or turn compose off and on) and its blocks are drawn.
- **Dismiss** (or Esc) closes the notice until what it names changes. **Don't show again** stops it naming those programs, for every document (as **Don't show the notice for …** in the help does). Run **Markdown: Install Help for Renderers** to show it again. To stop drawing a language altogether, empty its list in **Renderer Languages** (see [Configuring the renderers](#configuring-the-renderers)).
- In a folder you haven't trusted, nothing runs, so nothing is known missing: the notice is the [trust notice](#trusted-folders-only), and the help lists every program the document's blocks would use.

The `math` entry also draws math written in the delimiters MathJax, KaTeX, GitHub and GitLab use:
- inline: `$x^2$`, `\(x^2\)`, or GitLab's ``$`x^2`$``;
- display: `$$ … $$`, or `\[ … \]` (on one line, or with `\[` and `\]` on lines of their own).

Inline math is replaced only when the program draws it on one row, since a stacked fraction can't sit inside a sentence. A formula the program can't draw on one row, or that no program draws, is still written on one row when it is only letters, digits and signs with superscripts and subscripts that Unicode has characters for: `$V^4_3$` shows as V⁴₃, `$x^{n+1}$` as xⁿ⁺¹ and `$a_i$` as aᵢ. So in prose or in a table, type `^` and `_` between dollars to get them. Prices such as "$10 and $20" are not taken for math. This math is drawn as text only, by the first text program on the `math` list. With no program, a formula is still written as text: Greek letters, operators and symbols (`\alpha`, `\leq`, `\sum`), fractions on one line (`\frac{a}{b}` as a/b), roots and accents (`\sqrt{x}`, `\bar{x}`), and its scripts in Unicode's script characters where it has them. A formula with something else, such as an environment (`\begin{aligned}`), is shown as written.

Put the cursor in a drawn block to edit its source: Down from the line above it or Up from the line below steps onto its fence, which shows the source, and on through it line by line. A block drawn as text is drawn again when the cursor leaves. A block drawn as a picture keeps its picture under the source while you edit, and the picture follows what you type. In Source/Compose dual mode, the source side shows the Markdown and the compose side the drawings.

![Source/Compose dual mode: the Markdown source on the left, the drawn formula and diagram on the right](/images/markdown-preview-dual.png)

### Trusted folders only

A block's text belongs to the document, and a program run on it can do whatever that text asks: Lean's `#eval` runs programs, and TeX reads files. So no program runs on a document's blocks, images or math until you trust its project **yourself**:
- Run **Workspace Trust…** from the command palette (or click the `{trust}` element in the status bar), choose **Trust**, and confirm. The blocks are drawn at once.
- Until then a block shows as code (a Typst figure or formula, as its source), and a popup in the bottom right corner names the programs that would run: `Not run until you trust this folder.` Choose **Workspace Trust…** in it to decide, or **Dismiss** (or Esc) to put the notice away until you open the document again. Image lines name the image, and math is written as text (below).

See [Workspace Trust](./workspace-trust.md).

### Checks

A tool whose `output` is `check` doesn't draw the block; it checks it, the way a compiler or a proof checker does. The block stays code, highlighted as its language, and under it, in its frame below a divider naming the program (`├─ lean ──┤`), go:
- what the program printed. A message about the block's file names the line of the document instead: `line 23: error: unsolved goals`. The lines after it (the terms and types it is about, Lean's goals and hypotheses) follow it. Errors show in red and warnings in yellow. Past 10 rows the rest is counted (`… 7 more lines`), not shown.
- the verdict, from the program's exit status: `✓ lean: no problems`; `⚠ lean: passed, with warnings` when it passed but printed a warning; `✗ lean found problems` when it failed.

The built-in `lean` tool runs Lean's language server (`lean --server`), started the first time a block needs it and kept running, so a ` ```lean ` block shows what each `#eval` prints, and which line of a proof fails. It checks the block on its own, with Lean's core library: an `import` of Mathlib or of your project's modules isn't found. The report stays up while you edit the block, and the block is checked again once you stop typing for a moment (or when the cursor leaves it). While a check runs, a spinner turns by the program's name in the divider.

### Pictures

TeX, TikZ, Typst, LilyPond and ABC blocks are drawn as pictures: the program writes a PNG, which takes the block's place.
- **Size.** It appears at its own size when it fits the page, scaled down when it doesn't, and at most 24 rows tall.
- **Display.** Fresh reads the file itself, so no image program is involved (**External Image Programs** can stay off). The picture shows as kitty graphics, sixel, or colored half blocks, whichever your terminal can display. The web client shows it in pixels.
- **Colors.** The built-in TeX, Typst, LilyPond and ABC tools draw in your theme's text color.
- **Redrawing.** When a block changes it is drawn again, one run at a time per block with the latest source next, so typing doesn't start a run per key. The previous picture stays up until the new one is drawn. It also stays if the program fails on the new source, as it will on a half-typed line in dual mode's source pane.
- **Not drawn yet.** A block no program has drawn yet is shown as code.

How each built-in picture tool reads its block:
- A ` ```latex ` block holds a formula, in math mode. Lines split with `\\` stack left-aligned.
- A ` ```tikz ` block holds one or more `tikzpicture` environments, written in full, drawn side by side.
- A ` ```typst ` block is Typst markup; `fg` and `bg` name the theme's colors there.
- A ` ```lilypond ` block is a LilyPond file's music: a `{ … }` expression, a `\new Staff`, a `\score`. The score is cropped to the music.
- A ` ```abc ` block is a tune in [ABC notation](https://abcnotation.com/wiki/abc:standard:v2.1), which writes notes as letters: `C D E F | G2 G2 |`. Fresh translates it to LilyPond, which engraves it. See [ABC](#abc).

#### ABC

ABC is easier to read and write than LilyPond. A note is its letter: `C` is middle C, `c` the octave above, `C,` and `c'` an octave further down and up. A number after it is its length, in units that `L:` sets (`L:1/8` makes `C2` a quarter). `^C` is C sharp, `_B` B flat, `=F` F natural. Notes written with no space between them are beamed together.

```abc
M:9/16
L:1/16
%%score {(RH1 RH2) | LH}
V:LH clef=bass octave=-1
K:C
[V:RH1] (c2G) | G6 (d2G) | G6 G3 |
[V:RH2] !p!E3 | (E3F3D3) | (D3E3F3) |
[V:LH]  [C,G,]3 | [C,G,]3[D,G,]3[B,,G,]3 | [B,,G,]3[C,G,]3[D,G,]3 |
```

The translation understands:
- the `K:` (key, with `clef=` and `octave=`), `M:`, `L:`, `Q:` and `V:` (voice) fields, also inline as `[K:G]`;
- notes, rests (`z`, `x`, `Z`), chords (`[CEG]`), ties (`-`), slurs, tuplets (`(3abc`), broken rhythm (`a>b`), bar lines and repeat signs;
- dynamics, hairpins and the common decorations (`!p!`, `!<(!`, `!fermata!`, `.`, `~`, `T`), annotations and chord symbols (`"^dolce"`, `"Am"`);
- lyrics, a `w:` line under the line of music they are sung to: `w: Le-be-wohl` puts a syllable under each note, `-` joining them into a word, `_` holding one over the next note and `*` leaving a note without one;
- `%%score`: `{…}` joins staves into a piano staff, `[…]` brackets them, and `(…)` puts voices on one staff.

The translation skips grace notes and volta numbers. The upbeat is taken from the first bar when that bar is short.

#### LilyPond and ABC, and what the cursor is on

LilyPond takes a couple of seconds to start and a fraction of a second to engrave a block. So the built-in `lilypond` tool starts it once, the first time a block needs it, and keeps it running (`server: "lilypond"`). Each drawing of a block is compiled in that session.

The score follows what you do in the block, whether you edit it in the compose view (the score sits under the block's source while the cursor is in it) or in dual mode's source pane:
- **Placing the cursor** in a ` ```lilypond ` block highlights, in the score, what the word it is in writes. The word is the text between spaces: `c''8([` is a note, with the slur and beam it starts. In an ` ```abc ` block, the cursor highlights the note, chord or lyric syllable it is on, since ABC writes a beam of notes as one word.
- **Selecting** highlights everything written in the selection: a bar, a voice, a whole passage. Each cursor and selection counts.
- **Highlighted parts** are drawn in your theme's keyword color. A note's head is highlighted with the stem, flag and dots that go with it; a slur or a beam by the `(` or `[` that starts it.

The highlight is exact. LilyPond records where in the block each part of the score is written (for ABC, the translation records which ABC each note came from), and colors the parts written in the text the cursors are on. The picture is drawn again as the cursors move, and the previous one stays up until the new one is ready.

In a terminal that shows neither kitty graphics nor sixel, a picture is drawn in colored half blocks, two pixels to a cell. A plot or a diagram still reads, its lines kept in their own color, but a formula is too fine for that. So the TeX formula tool requires `pixels`, and there `utftex` draws ` ```latex ` blocks as text instead.

### Images

An image on a line of its own, `![alt](path)`, is shown in compose mode as its picture, in the line's place, as a rendered document shows it.
- **Size.** The picture appears at its natural size, shrunk to fit the page and at most 20 rows tall.
- **Editing.** Put the cursor on the line to edit its markup; the picture comes back when the cursor leaves.
- **HTML images.** An `<img src="path" alt="text">` alone in its HTML block is shown the same way, bare or inside `<div>`, `<p>`, `<a>`, `<picture>`, `<figure>` or `<center>`. Its `width` and `height` make it smaller: a `%` width is of the text's, and pixels are counted as 10 to a column and 20 to a row. While the cursor is on any of the block's lines they all show, and the picture of a block of several lines stays under them. Several such images right after one another are each drawn. Other HTML shows as written, and so does an `<img>` with text around it, in a paragraph or in a comment.
- **Formats.** Fresh reads PNG, JPEG, GIF (its first frame), WebP and BMP itself; no program runs.
- **Display.** The picture is shown as kitty graphics, sixel or colored half blocks, whichever the terminal Fresh runs in can display (see [terminal images](./terminal.md#images)), or as pixels in the GUI.

More details:
- Only local image files are drawn: a path relative to the document, or an absolute one, ending in `.png`, `.jpg`, `.jpeg`, `.gif`, `.webp`, `.bmp`, `.tif` or `.tiff`. Other files, URLs, and documents in a window on another machine are shown as a line naming the image (`Image: alt — url`), as is an image that can't be drawn.
- The picture moves with its line as you edit, and goes away in source mode.
- TIFF, and a file Fresh can't read itself, need a program that shows pictures in kitty: the `image` language's tool (see [below](#configuring-the-renderers)), by default [`kitten icat`](https://sw.kovidgoyal.net/kitty/kittens/icat/), which comes with kitty. It runs in a terminal no pane shows, and only with **External Image Programs** on in Settings, under **Editor → Display** (off by default, because it runs a program on files a document points to). `chafa -f kitty` or `timg -pk` work in its place; its arguments take `{file}` (the image), `{width}` and `{height}` (the columns and rows the picture may fill).
- Without the program (kitty not installed, or an untrusted [workspace](./workspace-trust.md)), the line naming the image is shown, and the status bar says the program isn't installed.

### Turning pictures off

Pictures in a composed document are its images and the blocks drawn as pictures (TeX, TikZ, Typst, LilyPond, ABC). In a terminal that can only draw colored half blocks they are coarse, so they can be turned off:
- **Pictures**, in Settings under *Plugins → markdown_compose* (`pictures`): `always` (the default), `pixels` (only where the terminal draws pixels, with kitty graphics or sixel, not half blocks), or `never`.
- **Markdown: Toggle Pictures**, from the command palette, turns them off in the current document, or on again, until it is closed. Where the setting keeps pictures off, it says so.

Without pictures an image's line names it (`Image: alt — url`), and a block is drawn by its language's next tool that prints text (`latex` by `utftex`) or shown as code. No program runs to draw a picture that wouldn't be shown. Where the setting keeps pictures off, the [notice](#installing-the-programs) doesn't name programs that only draw pictures.

### Configuring the renderers

Two settings, in Settings under *Plugins → markdown_compose*, say what draws what:
- **Renderer Languages**: for each code-block language, the tools to try, in order.
- **Renderer Tools**: the tools themselves, by name. Each row shows the tool's command.

![The markdown_compose settings: Renderer Languages, a row per language listing its tools; Renderer Tools, a row per tool showing its command](/images/markdown-preview-settings.png)

A tool's row opens to edit its fields. The help under each field says what it takes:

![Editing the tex-math tool: its command and arguments, the command run after it, its output, what it requires, and its template, a line per row](/images/markdown-preview-settings-entry.png)

| Field | What it is |
|---|---|
| `command`, `args` | The program and its arguments. An empty command turns the tool off. |
| `then` | A second command and its arguments, run once the first succeeds: TeX writes a PDF, then `pdftocairo` turns it into a PNG. |
| `output` | `text` (or empty): the tool prints the drawing. `png`: it writes the drawing to `{out}`, shown as a picture. `kitty`: it prints kitty graphics (for images). `check`: it checks the block, which stays code, with what it printed and a verdict under it (see [Checks](#checks)). |
| `server` | For a `check` tool: the command is a language server (LSP on stdin and stdout), started once and kept running. Each block is a document sent to it as it changes, and the problems and messages it reports are what shows under the block. `"lsp"`: a server that gives a document's diagnostics on request (LSP pull diagnostics); one that doesn't offer them can't be used. `"lean"`: Lean's server, asked with its `textDocument/waitForDiagnostics`. A check ends when the server says the document's diagnostics are complete. For a `png` tool, `"lilypond"`: the command is LilyPond's Scheme sandbox (`lilypond … scheme-sandbox`), started once and kept running, the options before `scheme-sandbox` giving the output its form (`--png -dcrop`). Each drawing compiles `{file}` in it, and the cropped PNG it writes is the picture. A drawing ends when the session says it has. |
| `translate` | `"abc"`: the block is ABC notation, and the tool is given it translated to LilyPond. `{selection}` still marks what the cursors are on. |
| `requires` | What the terminal must do for the tool to be used. `pixels`: pictures are drawn in pixels (kitty graphics or sixel), not half blocks. Where a requirement isn't met, the language's next tool is used. |
| `template` | The text the tool is given, a line per row, with `{source}` standing for the block's text. A TeX preamble around a formula, say. |

The arguments, `then` and the template can use these placeholders:

| Placeholder | Replaced with |
|---|---|
| `{file}` | a file holding the block's text (its template filled in), named with the language as its extension, in a directory of the run's own |
| `{source}` | in a template, the block's text; in an argument, what `{file}` holds (the template filled in, where there is one) |
| `{width}` | the number of columns available |
| `{lang}` | the block's language, as written after the fence |
| `{out}`, `{dir}`, `{name}` | for a `png` tool: the PNG to write, the directory the tool runs in, and the run's own name, after which `{file}` and `{out}` are named (`{out}` is `{name}.png`). `{file}` and `{out}` are names in `{dir}`. Each run has a new directory and name, removed when it is done, so a tool that writes other files, as TeX does, can name them with `{name}` (TeX's `-jobname={name}`, then `{name}.pdf`). |
| `{height}` | for an `image` tool: the rows the picture may take (`{file}` is then the image itself) |
| `{theme_fg}`, `{theme_bg}` | the theme's text and background colors, as six hex digits (`F8F8F2`) |
| `{prelude}` | in a Typst document, its own definitions (see [Typst](#typst)); empty elsewhere |
| `{theme_mark}` | the theme's keyword color, which stands out from its text in every built-in theme, as six hex digits |
| `{selection}` | in a template, what the cursors of the pane with the keyboard are on in the block: each selection, or the word a cursor is in. Each is `line char line char`, where it starts and where it ends (left out), in the text the tool is given: lines from 1, characters from 0. Empty when none is. A picture whose template uses it is drawn again as those cursors move. Put it on a line before `{source}`. |

Changing these settings:
- **Add a language:** use **[+] Add new** under Renderer Languages, give it the language name as written after the fence (for example `dot`), and list its tools.
- **Show a language as code:** empty its list.
- **Prefer text over a picture:** put the text tool first, such as `utftex, tex-math` for `latex`.
- **Go back to a built-in entry:** open it and press **[ Reset ]**, which a built-in entry shows in place of Delete once it differs from the built-in, then **Save**. A single field has its own **[Reset]** beside it. To drop all your entries of a setting at once, remove `renderer_tools` or `renderer_languages` from your `config.json`.
- **What you change applies over the built-in entries, by name.** An edited `tex-math` replaces that tool, and the other built-in tools stay listed. New built-in tools and languages reach you even after you have changed others.

::: details Show JSON
In `config.json` the settings are `plugins.markdown_compose.settings.renderer_languages` and `renderer_tools`. Entries there are read over the built-in ones, so set only what you change.

Draw Graphviz ` ```dot ` blocks too, as text with [`graph-easy`](https://metacpan.org/pod/Graph::Easy), or as a picture with Graphviz where the terminal draws pixels:

```json
{
  "plugins": {
    "markdown_compose": {
      "settings": {
        "renderer_tools": {
          "graphviz":   { "command": "dot", "args": ["-Tpng", "-Gdpi=150", "-o", "{out}", "{file}"], "output": "png", "requires": ["pixels"] },
          "graph-easy": { "command": "graph-easy", "args": ["--as=boxart", "{file}"] }
        },
        "renderer_languages": {
          "dot": { "tools": ["graphviz", "graph-easy"] }
        }
      }
    }
  }
}
```

Use [`mmaid`](https://github.com/aaronsb/mmaid-go) for Mermaid instead, and stop drawing math:

```json
"renderer_tools":     { "mmaid": { "command": "mmaid", "args": ["{file}"] } },
"renderer_languages": { "mermaid": { "tools": ["mmaid"] }, "math": { "tools": [] } }
```

The setting older versions used, `renderers` (a command per language), is still read as it was:
- An entry there is its language's only tool, unless `renderer_languages` lists other tools for the language.
- A language it drew by default (`mermaid`, `math`, `latex`, `katex`, `image`) that your map leaves out stays off, as it did when that map replaced the defaults.
- A `png` entry is given `{file}` and `{out}` as whole paths and runs where Fresh runs, as before, rather than in `{dir}`.
:::

A command not on your `PATH` can be given by its full path, e.g. `"command": "/opt/tools/bin/utftex"`. Put `--` before `{source}` when the tool takes options, as the built-in ones do, so a formula starting with `-` is not read as one.

Any program that prints its drawing as text works, in colour too. The colours a command prints with ANSI escape codes (`delta`, `bat --color=always`, `chafa`) are drawn, and its other escape codes are dropped. A row of a drawing that falls on a blank line inside the block is drawn in the frame's colour. `mmaid` covers 31 Mermaid diagram types, but has no width option, so a pie chart can run wider than the page.

A picture's pixels are drawn one for one at your terminal's cell size, so a drawing made for a larger font looks larger. Size a tool's output (a TeX `-r` resolution, Typst `--ppi`, Graphviz `-Gdpi`) to the text around it.

## Words and Spelling

The status bar counts the words of a Markdown, plain text, LaTeX or Typst file as you write: `Words: 900`, or `Words: 120 of 900` while text is selected. The count leaves out the markup — front matter, link addresses, HTML tags — and counts each Chinese or Japanese character as a word. It is the `{word_count:words}` element of `editor.status_bar.left`; take it out of that list to hide it.

**Edit → Check Spelling** (also in the command palette) underlines misspelled words and repeated words in Markdown, plain text and Typst files as you type. The checking is done by [Harper](https://writewithharper.com), a grammar checker that runs on your computer; if it is not installed, Fresh offers its site and the command that probably installs it on your system, which it types into a new terminal for you to run. Right-click an underlined word, or press **Alt+.** (Code Actions) on it, for the corrections, and to ignore it or add it to your dictionary.

Check Spelling adds Harper to the language servers of those languages in your settings, beside the ones a language already has, and starts it for the open files; turned off, it takes Harper out and stops it. The setting is kept, so spelling is checked in later sessions too. Harper's entry can be edited like any other server in `lsp.markdown` — its `initialization_options` take [Harper's settings](https://writewithharper.com/docs/integrations/language-server), such as the dialect.

## Exporting

**Export…** (command palette, or **File → Export...**) writes the document as an HTML page or a PDF. The dialog has the options on the left and, on the right, a picture of the page as it will come out. The picture is drawn with kitty graphics, sixel or half blocks, whichever your terminal shows, and is drawn again as you change the options.

| Option | What it does |
|---|---|
| Format | **HTML** writes one page, its styles and pictures inside it. **PDF** writes the document typeset for printed pages (see below). |
| Save to | The file to write, in the document's folder unless the path leads elsewhere (the dialog then names the folder). It starts as the name the document was last exported under, else the document's own name, with the format's extension (a name typed without one gets it). When a file is there already the dialog says so and its button reads **Replace**; when the folder isn't there yet, the dialog says the export makes it. |
| Style | Four typeset designs, or the terminal's layout (see [Export styles](#export-styles)). |
| Text font, Code font (Font) | A font family installed on this computer or downloaded for the styles (suggested as you type; Enter or ↓ in an empty box lists them all), or the style's own when left empty. The Terminal style uses one font. |
| Size (px) | The text's size. A size typed in takes effect as it is shown: Alt+Enter exports at it without leaving the box. |
| Colors | **Light page**: dark ink on white. **Editor theme**: the theme's text and background colours, and its heading colours. |
| Draw diagrams, formulas and music | Draws each block a [renderer](#diagrams-and-math) draws, and the document's formulas (`$…$`, `$$…$$`), with its program, as a picture on the page. Off, or in a folder that isn't [trusted](#trusted-folders-only), every block is exported as written. A block whose program is missing or fails is exported as written too, except a formula, which is set as text: its letters in italic, its scripts raised and lowered (as in the compose view, below). |
| Put images in the file | The document's images (`![…](…)`, and `<img>` in raw HTML) are put in the page, so the one file is the whole export. Off: an HTML page links to them. A PDF always has its images in it. |
| Title block from the front matter | Shown for a document whose front matter has a `title`. Draws the title, and the subtitle, author and date it has, over the text (below). Off: the front matter is the file's metadata only, and the text's `#` headings are its titles. |
| Open the file when done | Opens the export in the program your system opens it with. |
| Open the folder when done | Opens the folder the export went to, in your system's file manager. Off by default. |

When the export is written, the status bar says so, the file's name first, and what to know about it: how many pages a PDF has, that it replaced a file, that its folder was made, that a style's font isn't installed so the PDF is set in one this computer has, or that blocks are shown as written. A file or folder that can't be opened says why there.

The page has what a paper needs beyond the text:

- **Footnotes.** A mark in the text, `[^label]`, and the note's text on a line of its own, `[^label]: …` (a second paragraph of it indented four spaces). The notes are numbered in the order the text cites them, the marks raised, and set after the text under a short rule; on an HTML page each mark links to its note and back. A note never cited is left out.
- **Figures.** An image alone in its paragraph is a figure, captioned by its title, `![A cat](cat.png "Figure 1. The cat, asleep.")`, or else by its alt text.
- **HTML images.** An `<img>` in raw HTML is in the page, the preview and the PDF, at its `width` and `height` if it has them, without a caption. In the preview and the PDF, other raw HTML is its text. An image that can't be read there (a web address, a missing file, an SVG) is shown as its alt text, `[like this]`, as a Markdown one is.
- **Raised and lowered text.** `<sup>…</sup>` and `<sub>…</sub>`, `s<sup>-1</sup>` or `H<sub>2</sub>O`, in the PDF as on the HTML page.

The compose view shows marks and raised text in Unicode's script characters where there are some (`s⁻¹`, `H₂O`, `[^1]` as `¹`), and each note's text on a line of its own.

Your choices are kept for the next export, whether you exported or cancelled. Alt+Enter exports from any field, in every terminal; so does Ctrl+Enter where the terminal sends it (tmux and many others send it as a plain Enter).

Any other buffer is exported too, as a listing under its name, in the chosen style and with the same preview:

| Buffer | Listing |
|---|---|
| A program's source | Line numbers, and the syntax colours the editor shows. On a light page a dark theme's colours are darkened until they read. |
| Plain text, a log | The text as written, in one monospace font. |
| A terminal | Its scrollback and screen in the colours the programs printed, made to read on the page. Saved in the working folder. |

In every listing, indentation is kept and a line too long for the page wraps under its own start. The export is named after the whole file name (`main.py.pdf`), so exporting `index.html` as HTML never writes over it.

### Export styles

| Style | The page |
|---|---|
| **Book** | An old-style serif (EB Garamond, else Palatino or a font like it), justified and hyphenated, with paragraphs indented rather than spaced. Headings are in small capitals, a drop capital opens the first paragraph after each chapter heading (not one shorter than the capital, such as a byline), quotations are in italic, and the title is at the top of each printed page after the first. |
| **Article** | The look of a LaTeX article: Latin Modern (Computer Modern), justified, with bold headings and tables ruled at the top and bottom only. |
| **Modern** | A sans serif (Inter, else the system's), ragged right, with bold, tight headings marked by an accent bar, and shaded code blocks labelled with their language. |
| **Magazine** | Two justified columns under a thin rule, a heavy grotesque for the headline and for each top-level section's head across both columns, a lead paragraph opened by a drop capital, and quotations set as pull quotes. |
| **Terminal** | The page as compose mode shows it: one monospace font at one size, at the compose width, with code blocks and tables framed in box-drawing lines. A page too wide for the printed page is printed smaller, to fit. |

The typeset styles share one stylesheet for the page's structure: spacing, lists, tables, pictures, page breaks and page numbers. Each adds only its type. A style uses the first of its fonts that is installed. A text font you choose replaces the style's text font. Headings in a face of the style's own (Modern's and Magazine's sans) keep it, with the chosen font behind it for any letter it lacks; the others are in the chosen font.

A document can start with YAML front matter:

```yaml
---
title: Field Notes
subtitle: On drawing music and mathematics in plain text
author: A. Writer        # or a list: [A. Writer, B. Writer]
date: December 2026
lang: en
dir: ltr                 # or rtl; usually left out
---
```

In an export the front matter is the file's metadata: `title` names the page (the HTML page's title, the PDF's, and the head of each printed page) and `author` is the PDF's and the HTML page's author. It isn't drawn on the page. Every `#` heading is drawn as a heading, the first one too, so a post written for a site that shows its own `# Title` (VitePress, Docusaurus, GitHub) comes out as the site shows it. With **Title block from the front matter** in the export dialog, the title, subtitle, author and date are drawn as a title block over the text, as Pandoc and most Jekyll and Hugo themes do; the `#` headings are still all drawn, so a document that has both shows both.

In the rendered view the front matter reads as a title block: the title in the first heading's style, the subtitle, author and date under it, their keys and quotes hidden. With the cursor in it, it is the YAML as written. `title` names the page; without it, the document's first top-level heading does, or else its file name. `lang` is the language words are hyphenated by, and whose quotation marks straight quotes become; it is the editor's language when not given.

A document in Hebrew, Arabic or another language written right to left is exported as a right-to-left page. The page's direction comes from `dir` in the front matter, or else from the direction the file is set to in the editor (View ▸ Bidirectional Text ▸ Document Direction) when that isn't Automatic, or else from `lang`, or else from the way most of its words read; code, links' addresses and formulas are not counted. On a right-to-left page:
- **Layout:** the page is mirrored. Lists, quotations, drop capitals, columns and page numbers move to the other side.
- **Mixed text:** a paragraph, heading, list item or table cell written the other way, such as an English paragraph on a Hebrew page, reads its own way: the way most of its words read, code and formulas aside. So a Hebrew greeting to an English name, `שלום רב לצוות של Northwind Readers,`, reads right to left. A list item stays beside its bullet or number, on the page's side.
- **Code:** it still reads left to right.
- **Arabic script:** drop capitals and letter spacing are left out, because they would break the joined letters apart.
- **Language:** without a `lang`, the page is in Hebrew or Arabic, as its letters say. It is in the editor's language instead when that language uses the same script, such as Persian for an Arabic-script page.
- **Fonts:** each style lists Hebrew and Arabic fonts after its own, such as Noto Serif Hebrew or Frank Ruehl for the serifs, and Noto Sans Hebrew or Rubik for the sans. The first installed one is used.

To change the style of an HTML page, give a CSS file as the `export_css` setting (in Settings under *Plugins → markdown_compose*). A path that isn't absolute is read from the document's folder. The file is added after the style's own rules, so it needs to hold only what it changes:

```css
body.book h1 { color: #5a1a1a; }   /* or body.article, body.modern, body.terminal */
main { max-width: 30em; }
```

A PDF keeps the style's own design.

A block is drawn for the page by its language's first tool that writes a picture or prints text, whatever your terminal can show: a tool that requires `pixels` is used too. A formula is drawn by the `latex` language's picture tools (TeX, by default), and failing those by the `math` language's tools. Display math (`$$ … $$`, `\[ … \]`) must close on its first line, or on a later line before a blank line. An opener that never closes is text, such as `\[TODO\]` at the start of a line or `$$100 a month`. Pictures are drawn in ink on paper, or in the theme's colours with **Editor theme**.

A PDF is typeset by the editor itself, with no other program: the same five styles, laid out for the printed page. Paragraphs are broken into lines the way TeX breaks them, justified and hyphenated in the styles that are: a word is hyphenated only when the spacing would suffer without it, and not so that its tail is the paragraph's last line. A page never starts with a paragraph's last line or ends with its first. Headings stay with what follows them, and a picture with the line of text that introduces it; a picture that doesn't fit after a table, a code block or another picture goes over to the next page alone, leaving what is before it where it fits. Magazine's columns are balanced, and right-to-left pages are mirrored. Fonts come from the ones installed on this computer and those downloaded for the styles (below), with a fallback for any letter the font lacks. They are embedded in the PDF, which has the headings as bookmarks, its links, and the title and author from the front matter.

The dialog's preview is drawn the same way, for either format: an HTML page is shown as its first printed page. For a PDF, the preview's heading counts the pages (**Preview: page 1 of 3**), and counts them again as the choices change: make the size smaller, or try another style, until the document fits the pages you want. The page is as wide as the preview's column; what doesn't fit below scrolls into view with the mouse wheel, or with the keyboard: Tab to the page (a bar beside it shows it has focus), then the arrow keys, Page Up/Down, Home and End.

In the web client (`fresh --web`) the dialog is the same, drawn as the page's own controls, and the preview is a picture of the page. The page and its preview are made on the computer the server runs on, in its fonts, and the export is written into the workspace (on its machine, for an SSH workspace) as in the terminal. **Open the file when done** hands the file to your browser: a PDF opens in a new tab, and an HTML page is downloaded (a page opened from the editor's own address could run as the editor). **Download fonts** installs them on the server's computer, where the typesetter finds them.

The typesetter is the `pdf-export` build feature, on in Fresh's own builds. A build without it, such as Debian's package (some of the typesetter's libraries aren't packaged there), exports HTML only: the dialog says so when PDF is chosen and there is no preview. Its HTML pages link to their fonts as any build's do.

### Fonts for the styles

Each style names its fonts best first, and the page is set in the first one installed. When a style's own font is missing, the dialog names it under the Page options, with a **Download fonts** button:

| Style | Its fonts |
|---|---|
| Book | EB Garamond |
| Article | CMU Serif, and CMU Typewriter Text for code (Latin Modern, when installed, comes first) |
| Modern | Inter |
| Magazine | Source Serif 4, and Inter for headings |
| Terminal | none: it uses your monospace font |

A Hebrew or Arabic document is also offered the style's font for its script: Noto Serif Hebrew or Noto Naskh Arabic with the serif styles, and Noto Sans Hebrew or Noto Sans Arabic with the sans. A text or code font you typed that isn't installed is looked up on Fontsource first, and offered when it is there under an open license; one that isn't, or that Fontsource has under another name, is named as not installed, with no button to press. Typing a font's name is the one time the dialog asks Fontsource anything (a few kilobytes: whether it has the family); font files are downloaded only when you press the button.

The fonts come from [Fontsource](https://fontsource.org), which serves the Google Fonts and other open-licensed families through the jsDelivr CDN. Only a family under the SIL Open Font License or the Apache License is taken, because both allow a font to be embedded in a PDF and shared with it. Each family is downloaded with its license and kept in Fresh's config folder, in `fonts/packages/<family>/` (`~/.config/fresh` on Linux). The preview is drawn again in the new font straight away. Fonts you copy into the `fonts/` folder yourself are used too.

An HTML page links to its fonts rather than carrying them: for each of the style's fonts, the script fonts a Hebrew or Arabic document needs, and a font you typed, the page links to [Fontsource](https://fontsource.org)'s stylesheet for it on jsDelivr, at each weight and slant the style uses. A stylesheet gives each script's font file with the characters it covers, so a reader's browser fetches only the files for the characters on the page. So the page stays small, and reads in the same fonts on any computer that is online. Offline, or for a font Fontsource doesn't have (one of your computer's own), the page's style names the font and its fallbacks, and the reader sees their own. Exporting fetches nothing: the links are worked out from the style. A reader's browser fetches the stylesheets and fonts from jsDelivr, which then sees that the page was opened.

## Typst

Compose mode, dual mode and the contents panel read Typst documents (`.typ`) too, with the same commands and settings as Markdown. Compose lays out what Typst writes as markup:
- `=` headings; `-`, `+` and `1.` items, and `/ Term: description` terms;
- `*strong*`, `_emphasis_`, `` `raw` ``, `#strong[…]`, `#emph[…]` and `#strike[…]`;
- `#link("url")[text]` shows its text; labels (`<intro>`) are hidden, and references (`@intro`) read as links;
- `--`, `---`, `...` and `~` are shown as the dashes, ellipsis and space they make; a `//` comment ending a line is hidden (a comment on lines of its own is shown as written);
- a `\` ending a line is a hard break; `#line(length: 100%)` on its own line is a rule; `#image("path")` on its own line is an [image](#images);
- ```` ```lang ```` raw blocks are framed and highlighted in their language, like Markdown's fenced code.

Typst's code is shown as written: statements such as `#set text(…)` and `#let x = …`, a call alone on its line (with a label after it, `#figure(…) <fig:a>`, or the content of a call that draws, `#rect(…)[…]`), comments on lines of their own, and every line of a call or formula that runs over several lines. A `+` item keeps its sign, since Typst numbers it when it typesets the document.

With [Typst](https://github.com/typst/typst) installed, the `typst` program draws two kinds of block in their place, as [pictures](#pictures):
- a call that makes a picture: `#figure(…)`, `#table(…)`, `#grid(…)` or a shape (`#rect`, `#circle`, …) on a line of its own, or any call whose arguments run over several lines, except those that lay out the page (`#outline`, `#pagebreak`, `#place`, …). The `typst` language's tools draw these. Nothing in a comment is drawn.
- a formula on lines of its own, `$ … $`. The `typst-math` language's tools draw these. The built-in `typst-math` tool requires `pixels`, since a formula can't be read in half blocks, so in a terminal without kitty graphics or sixel formulas are shown as written. Inline formulas are shown as written, without their `$`.

A block is drawn alone, so the tool is given the document's own definitions as `{prelude}`: its `#let`, `#set` and `#show` statements, those that start a line (not indented, not in a raw block or a comment). A prelude that doesn't compile would stop every block from being drawn, so left out are:
- imports, so drawing a block never fetches a package. After a wildcard import (`#import "x.typ": *`), which can bind any name, only `#set` rules written with Typst's own names are kept;
- statements that read a file (`read`, `json`, `image`, …), since the tool runs in a directory of its own;
- `#set page(…)` (the tool sizes the page to the drawing) and `#show: …` templates, which would put a title page around a formula;
- a statement whose brackets are still open at the next blank line or statement, such as one being typed;
- every statement that uses a name one left out binds (an imported name, or an indented `#let`'s), and every one that uses a name *those* bind, and so on.

The prelude also numbers the block as the document does: it sets Typst's counters to what comes before the block and is numbered there. That covers figures of each kind (`image`, `table`, `raw`, or a `kind:` given as a string), and the display equations and headings that come after a `#set` numbering them. The third figure is drawn as Figure 3, not Figure 1. Counting is read from the text, so it does not see figures that a function of the document's own makes, figures made in a loop, or a numbering that a template sets. Figures whose `kind:` is a name the document defines get no counter.

The prelude is gathered when the document is first shown and again once typing pauses; its blocks are drawn once it is known.

A block that doesn't compile alone, such as one using a package, is shown as written.

## Contents Panel

The `markdown_toc` plugin adds a **Contents** section to the sidebar (**View ▸ Markdown ▸ Contents**, or the "Markdown: Contents" command, shows or hides it), under the file explorer, listing the headings of the active Markdown or Typst file as a tree — one row per heading, indented by level, with the `#` markers (Typst's `=`) stripped. Headings inside fenced code blocks are not listed, nor, in Typst, inside raw blocks, comments or formulas. The section belongs to the file it lists: it shows while that file is the active one in its window, waits out of sight while another file or workspace is active, and goes away when the file closes — another workspace's outline never appears in yours. "Markdown: Toggle Table of Contents" opens or closes it by hand, showing the sidebar if it was hidden; "Markdown: Focus Contents" shows it and moves the keyboard into it, and `Alt+Shift+N` / `Alt+Shift+P` cycle the keyboard through the sidebar's sections from anywhere.

- The highlighted row is the heading whose section contains the cursor. When the pane showing the file does not have the keyboard (you are in the file explorer or a sidebar section, or reading the file in another split), the row follows the top of the viewport instead. "Markdown: Contents — Follow Cursor/Scroll" pins one or the other for the session.
- Click a row to put the cursor on that heading and centre it in the pane; focus stays in the sidebar. Press Enter on a row to jump and move focus to the pane. Up/Down browse the rows, Left/Right fold and unfold them.
- The disclosure glyphs collapse and expand the outline. With `fold_buffer` on, collapsing a heading also folds its section in the buffer.

The panel works the same way in source and compose mode: compose conceals the markers and re-flows the text but does not move it, so the rows, the highlight and the jump target are identical in both.

Settings live under *Plugins → markdown_toc* (`plugins.markdown_toc.settings` in `config.json`):

| Setting | Default | Meaning |
|---------|---------|---------|
| `follow` | `"cursor"` | `"cursor"` highlights the heading containing the cursor; `"scroll"` the one at the top of the viewport |
| `fold_buffer` | `false` | Collapsing a heading in the panel also folds its section in the buffer |
| `auto_open` | `true` | Open the panel for Markdown files and close it for other files automatically (it appears while the sidebar is shown) |
| `rows` | `10` | Rows the section asks for; dragging the section divider overrides it |

Files above the `editor.large_file_threshold_bytes` limit keep the headings last scanned and the section title reads "Contents (stale)".
