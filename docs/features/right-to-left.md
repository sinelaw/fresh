# Right-to-Left Text

Fresh lays out Hebrew, Arabic and mixed right-to-left and left-to-right text
itself, following the Unicode bidirectional algorithm, in the editor, prompts,
menus, dialogs, the integrated terminal and the web client.

- A paragraph whose first strong letter is right-to-left reads right to left
  and is aligned right. Left and Right move the way the text reads.
- Hebrew points (niqqud) and cantillation marks stay on their letter. Arabic
  letters take their joined forms.
- `--locale he` or `--locale ar` (or `FRESH_UI_DIRECTION=rtl`) mirrors the
  whole interface: the gutter, sidebars, menus and dialogs.

## Commands

| Command | What it does |
| --- | --- |
| **Bidi: Toggle Bidirectional Text** | Turn Fresh's reordering off or on (off: text is shown in the order it is stored). |
| **Bidi: Cycle Paragraph Direction** | Auto (from the first strong letter) → right to left → left to right. |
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

Fresh recognises mlterm, Konsole and kitty from the environment they set. Two
cases it cannot see:

- **Over SSH**, the remote Fresh does not know which terminal you use. In
  mlterm, set `use_ctl = false` in `~/.mlterm/main`. In Konsole, turn off
  bi-directional text rendering in the profile's settings.
- **Inside tmux, screen or Zellij**, the multiplexer draws the screen, and the
  terminal around it still applies its own bidi to that. Turn the outer
  terminal's bidi off as above (kitty: `force_ltr yes`).

Tested with xterm, Alacritty 0.13, urxvt, xfce4-terminal, mlterm 3.9,
Konsole 23.08 and kitty 0.32. If right-to-left text looks reversed in a
terminal not listed here, run
**Bidi: Toggle Bidirectional Text**: the terminal then does the layout itself.
That works for single-direction lines but can mix the gutter and panes into the
line.
