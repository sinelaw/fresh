# Web Client Skins

The web client (`fresh --web` and the desktop app) can be dressed in a **skin**.

A theme colours the page; a **skin** dresses it: the frame around the
editor, where the chrome goes and how it looks, its type and density, and the
editor theme that paints the buffers. Built in: **Default** (the page's own
look), **Compact** (a dense frame mixed from any editor theme),
**Winamp Classic** (a brushed-metal player window with LCD content),
**Bridge** (a starship console, with its own editor theme and font), and
**Slate** with **Slate Light** (calm neutrals, Inter and one indigo accent,
the work in an inset card, each with its own editor theme). Pick one
with **Select Skin…** in the palette or the skin button at the end of the top
bar (moving through the list tries each on; Escape puts the last one back),
or cycle with **Ctrl+Alt+T**. The choice is per browser; `?skin=default` in
the URL overrides it, to get back from a skin that hides the way.

A skin is a folder of plain web files and runs no code:

```
my-skin/
  skin.css         the skin (required), starting with its header
  furniture.html   decorative markup for a bezel frame (optional)
  theme.json       an editor theme that comes with the skin (optional)
  img/, fonts/     anything the CSS refers to (optional)
```

Built-in skins are `crates/fresh-editor/web-client/app/skins/NN-<id>/` (embedded with the client; the number
orders the list). Your own go in `~/.config/fresh/web-skins/<id>/` on the
workspace's host — read through the workspace's authority, like any other
file, so over SSH that is the remote home — and appear in the picker on its
next opening. A user skin cannot reuse a built-in id. The server serves a
skin's files at `skins/<id>/`, so the stylesheet's relative `url()`s work.

## The header

```css
/* ==FreshSkin==
@id           neon-night
@name         Neon Night
@description  Dark glass with a magenta accent
@extends      compact
@frame        bezel
@scale        1
@furniture    furniture.html
@editor-theme theme.json
==/FreshSkin== */
```

| Key | Meaning |
|---|---|
| `@name` | Shown in the picker (default: the id) |
| `@id` | `a-z`, `0-9`, `-`, up to 48 characters; default: the folder's name without its `NN-` |
| `@description`, `@author` | Shown in the picker |
| `@extends` | Another skin's id: its stylesheet, frame, scale, furniture and theme come first, and this one layers on top |
| `@frame` | `full` (the client fills the window, the default) or `bezel` (the client sits inset in `#device`, with the page's background around it) |
| `@scale` | Density, `0.5`–`1.5`: the chrome's text and the editor's font (the editor's cell is measured again, terminals refit) |
| `@furniture` | An HTML file built inside `#device` |
| `@editor-theme` | A `.json` theme file in the folder (a `theme.json` is found without this line), or an editor theme's key (`nord`, `builtin://nord`) |

Picking a skin with an editor theme switches the editor theme too (it is an
ordinary choice after that: Select Theme… changes it). A skin's own theme is
a theme like the editor's: `skin/<id>` in `theme.list`, resolved by the
editor's loader (so `"extends": "builtin://dark"` works), and listed in
Select Theme… as "<name> (skin)".

## The skinning surface

A skin is CSS against the client's stable structure. `<html>` carries
`skin-<id>` for the skin and every skin it extends, and `frame-full` or
`frame-bezel`. The parts:

| Selector | What it is |
|---|---|
| `#device` | the frame a bezel skin's furniture is built in; `#app` is inset in it by `--shell-pad` and `--bezel-top`/`-side`/`-bot` (set them on `:root.skin-<id>`); `.dv-screen` is a dark well around the client |
| `#app` | the window: `#topbar`, `#main`, `#status`, top to bottom |
| `#topbar` | `.brand`, `#menubar` (the menu bar: `.mtop` titles, `.mtop.open`; a column when a skin lays it out as one, and its menus open beside it), `#ws-name` (the workspace), `.hint`, `#skin-btn` |
| `#main` | `#left-dock` (the orchestrator's dock), `#sidebar` (`#side-panels`: plugin panels, the explorer first), its `.sash`, and `#work` |
| `#work` | `#bar` (a plugin bar), `#center` (`#editor-area`, `.sash`, `#right-dock`), `.sash`, `#dock` (`.dock-tabs`, `.dock-body`) |
| `.sash` | a drag handle between two parts (`.sash.x` moves sideways, `.sash.y` up and down; `.dragging` while dragged): no size in the layout, its grip reaches 3px either side; a split's sash is its dividing line (its border) |
| `#editor-area` | `.split.h` / `.split.v` of `.pane`s with a `.sash` between them; a pane is `.tabs` (`.tab`, `.tab.active`, `.x`) over `.surface`, or over `.term-box` (the terminal's screen) for a terminal's tab (`.pane.terminal`); the focused pane is `.pane.active`; while a tab is dragged, `<html>` has `.tab-dragging` and its landing place is `.tab.drop-before` / `.tab.drop-after`, `.pane.drop-into`, or the half of a pane a new split would take, `.pane.drop-left` / `.drop-right` / `.drop-top` / `.drop-bottom` |
| `.surface` | a buffer: `.gutter`, `.text` (`.row`, `.row.current`), `.carets`, `.scrollbar` / `.thumb` and `.marks` (`.mark.lane0` git, `.lane1` search, `.lane2` diagnostics, `.mark.cursor`); in compose mode `.surface.compose` holds `.doc` / `.doc-content` / `.doc-body` (headings, `.doc-li`, `.doc-code`, `.doc-table`) |
| `#status` | `#status-left` (the message), `#status-right > span` (the facts; `.click` when clickable) |
| `#prompt` | the palette and prompts: `.bar` (`.label`, `input`), `.list` (`.item`, `.item.sel`, `.d` its detail), `.hint` |
| `#popup`, `.ctxmenu` | hover and other pop-ups; every menu — the menu bar's, their submenus and the context menus: `.menu-item` rows (`.check`, `.label`, `.keys`; `.hi` highlighted, `.sub`, `.disabled`), `hr` separators, `.checks` on a menu with a check column |
| `.panel` | a plugin panel: `.panel-head` (`.t`, `.panel-actions` > `.panel-action` buttons, `.x`), `.panel-body`; placed as `.panel-sidebar`, `.panel-right`, `.panel-bar`, `.panel-dialog` (over a `.backdrop`) |
| `.ui-*` | the panel kit: `.ui-list` / `.ui-list-row` (`.sel`, `.header`; a tree's pinned ancestor rows `.sticky`, the innermost `.last`; while a row is dragged the list is `.dragging` and its landing row (or the list) `.drop-target`), `.ui-tree-row`, `.ui-input`, `.ui-button` (`.primary`), `.ui-toggle` (`.on`), `.ui-select`, `.ui-markdown` |

**Colours.** The theme sets its variables (the table above) on `<html>`. A
skin overrides any of them on `body` or on a part — the parts below inherit
from there — and leaves the buffers' ink to the theme by scoping the chrome's:

```css
.skin-neon-night :is(#topbar, #sidebar, #status, .tabs, #prompt, #popup, .ctxmenu) {
  --fg: #e6e1f0; --muted: #9a93ad; --panel: #16131f; --accent: #ff2fa0;
}
```

The explorer names the active buffer's file in `--explorer-current-fg` (the
theme's `ui.file_explorer_current_fg`); Winamp sets it white on its LCD.

To follow any editor theme, mix from its ground and ink, as Compact does:
`--shell: color-mix(in srgb, var(--bg), var(--fg) 4%)`.

**Type.** On `body`: `--ui-font` (the chrome's face), `--ui-font-size` (and
the scale derived from it, in whole pixels: `--ui-font-lg` for titles,
`--ui-font-sm`, `--ui-font-xs`, never under 11px), `--editor-font-size` (the
buffers and terminals; keep `--mono` monospace). All follow `@scale` unless
the skin sets them. Use the scale rather than sizes of your own (`.9em`,
`13px`): a part sized off it adds a size that sits a pixel from its
neighbours.

**Plugin panels** (`.wpanel`, `#popup`) take theirs from a few tokens a skin
may set: `--w-font` / `--w-font-size` (everything in the panel),
`--w-small` (one step down: headings, keys), `--w-mono` / `--w-mono-size`
(what is typed or may be lined up with spaces), `--w-lh` (a row) and
`--w-ctl-h` (the one height of buttons, tabs, dropdowns and one-line fields;
a row in a pane, taller in a dialog). Headings (`.wdivider-title`, a
`.wsection` legend, `.wlabel.heading`, `.wtree-header`, `.wboard-head`) share
one look; restyle them together. A font can come with the skin: an `@font-face` whose
`src` is a file in its folder, as Bridge bundles Antonio.

**Layout** is plain CSS too: Bridge takes the top bar and the status bar out
of the window's flow (`position: fixed`) into its frame's bars, and Winamp
draws its title bar and foot around the client.

## Furniture and live values

`furniture.html` is decoration built inside `#device`: the client rebuilds it
from `div`, `span`, `i`, `b`, `em`, `strong`, `small` and `p` elements,
keeping only their `class`, `data-bind` / `data-bind-var` and text; anything
else is dropped, and it takes no pointer events. Furniture can show live
values: `<b data-bind="cpu">–</b>` shows one as text,
`<p data-bind-var="--v:mem">` sets it as a custom property for CSS
(`width: calc(var(--v) * 1%)`). The values: `cpu`, `mem` (percent), `memText`,
`load`, `uptime` — the workspace host's, read from its `/proc` through the
authority (`host.stats`; absent on a host without one) — and `buffers`,
`errors`, `warnings`, `time` from the client. They refresh every few
seconds while some furniture shows them.

## Writing one

Copy a built-in skin into `~/.config/fresh/web-skins/`, change `@id` and
`@name`, and pick it. While developing the built-in ones,
`FRESH_WEB_CLIENT=crates/fresh-editor/web-client/app` serves them from the source tree:
re-picking the skin (or reloading) shows a change. Check it with the
explorer, a source file with a selection, a split, the terminal, the
palette, a context menu, a plugin dialog (Keyboard Shortcuts), and a Markdown
file in compose mode, under a dark and a light editor theme.

To check a skin without driving the application, build the **skin
reference**: a static page for each part of the client in a known state
(menus, the palette, Settings, completions, panels, the Workboard…), with a
bar that puts any skin on it, reloads your skin's CSS in place and names the
part under the pointer. From `crates/fresh-editor/web-client/e2e`, after
`cargo build -p fresh-editor --features web`:

```
SKIN_REF_SKINS=~/.config/fresh/web-skins/my-skin npm run skin-reference
python3 -m http.server -d skin-reference-out
```

See "The skin reference" in the web client's README for its options.
