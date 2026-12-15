# Right-to-Left Text

Fresh lays out Hebrew, Arabic and mixed right-to-left and left-to-right text
itself, following the Unicode bidirectional algorithm, in the editor, prompts,
menus, dialogs, the integrated terminal and the web client.

- A paragraph whose first strong letter is right-to-left reads right to left
  and is aligned right. Left and Right move the way the text reads. Each file
  can change this (see [Paragraph direction](#paragraph-direction-per-file)).
- Hebrew points (niqqud) and cantillation marks stay on their letter. Arabic
  letters take their joined forms.
- `--locale he` or `--locale ar` (or `FRESH_UI_DIRECTION=rtl`) mirrors the
  whole interface: the gutter, sidebars, menus and dialogs.

## Who reorders: the `bidi_reordering` setting

**View > Bidirectional Text**, next to Select Locale, picks who puts
right-to-left text in display order. The choice is saved as
`editor.bidi_reordering` (also under Settings > Display):

| Value | Menu item | What happens |
| --- | --- | --- |
| `auto` (default) | Automatic | Fresh reorders, and turns off the terminal's own reordering where that would undo Fresh's (mlterm, Konsole). |
| `editor` | Reordered by Fresh | Fresh reorders, and only asks the terminal in the standard way to show rows as written. For a terminal Fresh mistakes for another. |
| `terminal` | Reordered by Terminal | Fresh writes text in the order it is stored, for a terminal that does its own bidi. In the GUI this turns bidi off. |

```json
{ "editor": { "bidi_reordering": "auto" } }
```

The same menu has **Right-to-Left UI**, **Show Control Characters** and the
current file's paragraph direction (below). To bind a key to a value, use the
actions `bidi_reorder_auto`, `bidi_reorder_editor` and `bidi_reorder_terminal`.

## Paragraph direction (per file)

Each file has its own paragraph direction: how its lines choose whether they
read right to left. Pick it under **View > Bidirectional Text** with the file
in front. It is kept with the file, so it comes back whenever the file is
opened again, from any project or with `fresh FILE`.

| Value | Menu item | Lines with a letter | Lines without one (empty, spaces, numbers, `- `) |
| --- | --- | --- | --- |
| `auto` (default) | File Direction: Automatic | By their first letter | Left to right |
| `auto-rtl` | File Direction: Automatic, Right-to-Left Default | By their first letter | Right to left |
| `rtl` | File Direction: Right-to-Left | Right to left | Right to left |
| `ltr` | File Direction: Left-to-Right | Left to right | Left to right |

For a Hebrew or Arabic document, `auto-rtl` keeps the cursor on the right on
an empty line, so it does not jump across the screen when you start typing,
while English and code lines still read left to right. `rtl` aligns every
line right, as a word processor's right-to-left document does.

In a side-by-side diff (such as Review Diff), the menu sets both sides at
once. Review Diff's sides are copies of the file, so they start out
automatic and the choice is not kept. The actions are
`bidi_paragraph_auto`, `bidi_paragraph_auto_rtl`, `bidi_paragraph_rtl` and
`bidi_paragraph_ltr`; **Bidi: Cycle Paragraph Direction** steps through them.

## Commands

| Command | What it does |
| --- | --- |
| **Bidi: Toggle Bidirectional Text** | Hand reordering to the terminal, or take it back, for this session only (not saved). |
| **Bidi: Cycle Paragraph Direction** | Step the current file's paragraph direction: automatic → automatic with a right-to-left default → right to left → left to right. |
| **Bidi: Toggle Right-to-Left UI** | Mirror the interface, or stop mirroring it. |
| **Bidi: Toggle Control Character Markers** | Show bidi control characters (RLO, LRI, ...) as visible markers. |

## Terminals

Fresh writes each row already in display order and asks the terminal not to
reorder it again. Most terminals show it as written. A few reorder or reshape
right-to-left text on their own; Fresh switches that off where the terminal
lets a program do so.

| Terminal | Right-to-left text in Fresh | What to do |
| --- | --- | --- |
| xterm, Alacritty, urxvt | Correct | Nothing. They do no bidi of their own. |
| xfce4-terminal and the other VTE terminals (GNOME Terminal, Tilix) | Correct | Nothing. Fresh turns their bidi off while it runs. |
| mlterm | Correct | Nothing. Fresh turns mlterm's complex text layout off while it runs (this also pauses mlterm's Indic shaping) and back on when it exits. |
| Konsole | Correct | Nothing. Fresh turns the profile's bidi rendering off while it runs and back on when it exits. |
| kitty | Letters inside each word are mirrored | Add `force_ltr yes` to `kitty.conf`. kitty shapes each word of a right-to-left script right to left, and no program can turn that off. |
| The GUI (`fresh --gui`) | Correct | Nothing. |

Fresh recognises mlterm, Konsole and kitty from the environment they set,
and by asking the terminal its name (XTVERSION) when it starts. The answer
comes back over SSH too, so a remote Fresh, or one attached to a session
(`fresh -a`), switches the terminal you are actually using. The answer wins
over the environment: a terminal started from another inherits its variables.

- **Inside tmux, screen or Zellij**, the multiplexer answers for itself and
  draws the screen, and the terminal around it still applies its own bidi to
  that. Turn the outer terminal's bidi off yourself: in mlterm,
  `use_ctl = false` in `~/.mlterm/main`; in Konsole, turn off bi-directional
  text rendering in the profile's settings; in kitty, `force_ltr yes`.
- A terminal that does not answer XTVERSION over SSH (older Konsole and mlterm
  releases) is not recognised there either: set its option as above.

Tested with xterm, Alacritty 0.13, urxvt, xfce4-terminal, mlterm 3.9,
Konsole 23.08 and kitty 0.32. If right-to-left text looks reversed in a
terminal not listed here, choose **View > Bidirectional Text > Reordered by
Terminal**: the terminal then does the layout itself. That works for
single-direction lines but can mix the gutter and panes into the line.
