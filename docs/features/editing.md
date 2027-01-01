# Editing

::: tip Platform Note
Some keybindings may not work or may differ on your system due to differences in keyboard layouts, terminal emulators, and operating systems. Terminals capture and report key events differently, and some key combinations may be intercepted by your OS or terminal before reaching Fresh. If a keybinding doesn't work, check the command palette (`Ctrl+P`) for alternative bindings, use the [keyboard configuration](../configuration/keyboard.md) to customize bindings, or browse all available shortcuts in the [Keybinding Editor](./keybinding-editor.md).
:::

## Smart Editing

- **Smart Home** — Home toggles between first non-whitespace character and column 0; Shift+Home extends the selection the same way (`select_smart_home`).
- **Smart Backspace** — Backspace in leading whitespace removes one indent level instead of a single character.
- **Auto-indent** — Enter preserves the current indentation level. After `{`, `(`, or `:`, an extra indent level is added. Controlled by `auto_indent` (default: on); a language's `languages.<lang>.auto_indent` wins over it either way. (Older versions' Settings wrote `"auto_indent": true` into every language entry they saved, where it had no effect; a config file below `"version": 4` has those `true`s dropped when it loads, and Settings writes the current version.) Markdown ships with it off, since a line ending in `:` would indent the next one (an indented code block in Markdown); its [list editing](markdown.md#smart-editing) keeps an indented line's indentation instead.
- **Auto-close** — Typing an opening bracket or quote inserts the closing pair. Controlled by `auto_close` (default: on), independent of `auto_indent`. Per-language overrides via `languages.<lang>.auto_close` apply while the global setting is on. Plain text files never auto-close quotes, only brackets.
- **Surround selection** — With text selected, typing an opening delimiter wraps the selection (e.g. select `hello`, type `(` → `(hello)`). Controlled by `auto_surround` (default: on) with per-language overrides (again, only while the global setting is on). It is independent of `auto_close`: either can be on with the other off.
- **Markdown types delimiters literally** — Markdown ships with both `languages.markdown.auto_close` and `languages.markdown.auto_surround` set to `false`, because prose types backticks, quotes and brackets as literal text far more often than as pairs. Set either to `true` to opt back in.
- **Smart quote suppression** — Quotes typed inside an existing string don't auto-close.
- **Bracket matching** — Matching brackets are highlighted, and nested brackets are colored by depth (rainbow brackets, on by default; turn it off with **Rainbow Brackets** in Settings). Use "Go to Matching Bracket" from the command palette to jump. Bracket highlighting itself is on by default (**Highlight Matching Brackets** in Settings).
- **Paragraph motion** — "Go to Next Paragraph" / "Go to Previous Paragraph" (command palette, or **Go → Next/Previous Paragraph**) move the cursor to the next or previous empty line. The default keymap gives them no key (the emacs keymap binds them to M-} / M-{); bind `move_to_paragraph_down` / `move_to_paragraph_up` in the [Keybinding Editor](./keybinding-editor.md) if you want one. Ctrl+Shift+Down/Up extend the selection the same way.

## Vertical Rulers

Add column rulers at any position via "Add Ruler" from the command palette. Useful for enforcing line length limits. Remove with "Remove Ruler". Both change the current buffer and also save the result as your `rulers` setting, so files you open later (and later sessions) get the same rulers. You can also edit the list directly under **Settings → Editor → Display → Rulers** (`rulers`, e.g. `[80, 120]`).

Ruler columns are 1-based *display* columns — screen cells, not characters: a ruler at 80 highlights the 80th display column, the last one the text may occupy. A tab advances to the next tab stop and a full-width character (CJK, most emoji) takes two cells, so on lines containing either, the ruler column is not the character count the status bar reports; for plain ASCII text the two numbers agree. Values below 1 are not valid columns and are ignored.

When a ruler column falls inside a full-width character — for example a ruler at an even column on a line of CJK text — the guide marks that character's first cell, so it stays visible and still points at the character occupying the column. On such a row the bar can therefore sit one cell to the left of where it runs on the rows above and below.

## Indentation Guides

Enable vertical indentation guides with **Indentation Guide** under **Settings → Editor → Display**. The default is `none`; choose `all` to draw every indentation level, or `active` for only the innermost guide of the cursor's current block. The glyph (default `▏`) is also configurable there.

![Settings at Editor › Display, with the Indentation Guide dropdown selected and set to none](/images/settings-indentation-guide.png)

Guides are visual-only: they replace rendered leading whitespace cells without changing buffer text, cursor positions, byte mappings, or mouse behavior. Themes can set the guide color with the `indentation_guide_fg` key; when omitted, it inherits the whitespace-indicator color.

Turn on **Rainbow Indentation** (same page) to color guide levels independently. Themes configure the six-color cycle with `indent_rainbow_1` through `indent_rainbow_6`; these colors are separate from bracket-rainbow and accent colors.

**Per-buffer override** — **Toggle Indentation Guides (Current Buffer)** in the command palette flips guides for the active buffer only, leaving the global setting and other buffers untouched. Turning them on in a buffer where the global mode is `none` draws every level; where it is `active`, that mode is kept. The choice persists across restarts.

Guides are a source-code aid, so plain-text buffers (language `text` — undetected files, `.txt`, and buffers manually set to Plain Text) never draw them, even when guides are enabled globally. Any language can opt out (or plain text back in) with its own **Indentation Guide** setting: open **Settings → Syntax & Languages → Languages**, open the language, and set **Indentation Guide** (cleared, it follows the editor-wide setting):

![The yaml entry under Languages in Settings, scrolled to its Indentation Guide setting, which is inherited](/images/settings-language-indentation-guide.png)

::: details Show JSON
```jsonc
{
  "languages": {
    "text": { "indentation_guide": true },  // bring guides back for plain text
    "yaml": { "indentation_guide": false }  // suppress guides for a language
  }
}
```
:::

## Current-Line Highlight

The row the cursor is on is highlighted for quick visual tracking. Enabled by default; toggle via the command palette ("Toggle Current Line Highlight") or in the Settings UI. The Settings UI also has **Highlight Current Column**, which highlights the cursor's column too — useful for visually aligning code with rulers — and an option to drop the line highlight while text is selected.

## Occurrence Highlighting

Every occurrence of the word under the cursor is highlighted in the viewport. While text is selected the selection takes over: the word highlight is dropped and every other instance of the *selected* text in the viewport is highlighted instead. Only single-line selections of at least `min_word_length` characters are matched - a one-character selection would mark most of the screen. The highlight uses the `ui.semantic_highlight_bg` theme key, which every builtin keeps clearly separated from both `editor.bg` and `editor.selection_bg` - in truecolor and after 256-colour quantisation. Because a background that visible necessarily overlaps the range where syntax colours live, a foreground that would become unreadable on it is nudged to the nearest legible shade for as long as the highlight is painted. Enabled by default; toggle with **Toggle Occurrence Highlight** from the command palette or in the Settings UI.

## Post-EOF Background

Rows past the end of the buffer keep the theme's editor background, so the empty space below a short file reads as the same surface as the text above it; the end of the buffer is marked by the `~` tildes (`show_tilde`, on by default). A theme that wants that space called out with a shade of its own sets the `editor.after_eof_bg` key - in a custom theme JSON, or in the graphical theme editor under **Editor -> After End-of-File Background** - and those rows use it instead.

## Saving

**Save All** (in the **File** menu and the command palette) saves every modified file at once. If a file changed on disk since Fresh last read it, Save All, auto-save and save-on-quit skip it rather than overwrite someone else's change, and the status bar names the files that weren't saved and why.

## Auto-Save

Enable `auto_save_enabled` in settings to automatically save modified buffers to disk at a configurable interval (default 30 seconds). This is separate from the crash-recovery auto-save, which runs independently every 2 seconds to a recovery directory.

## Interrupted Saves

A file that can't be replaced by a new one without losing something (it belongs to another user, has other hard links, or carries attributes that can't be copied) is overwritten in place. Before truncating it, Fresh keeps a complete copy of the new content in its recovery directory. If the write fails part-way, or Fresh dies during it, the file may be left damaged; the next session then opens an **Interrupted Save** dialog for it: **Restore** writes the kept copy into the file (and reloads any open buffer of it that has no unsaved changes), **Show Diff** closes the dialog and opens the file on disk beside the kept copy (keeping the copy, so the diff can be read at leisure), **Discard** deletes the copy, and **Later** keeps it and shows where it is. A copy that is still waiting is asked about again at the next start, or any time with **Review Interrupted Saves** from the command palette, including one kept by a save earlier in the same session. While such a copy is kept, or after a save of it failed part-way in this session, a large file (opened without loading it whole) can't be saved again, not even under another name, since its unchanged parts would be read back from the damaged file.

## Code Folding

Fold and unfold code blocks via gutter indicators or "Toggle Fold" from the command palette. Up/Down navigation skips folded regions. Each split view maintains its own fold state. Folding works in two modes:

- **LSP folding** — uses `foldingRange` from the language server when available.
- **Indent-based folding** — fallback for files without LSP support and large file mode. Fold from any line within an indented block.

**Fold All** collapses every foldable block in the buffer, nested ones included, and **Unfold All** expands them all; both are in the command palette and can be bound as `fold_all` and `unfold_all`. They act on the current split only. After Fold All, opening a block shows its inner blocks still folded. A cursor inside a folded block moves to the outermost visible header. Fold All isn't available in large file mode unless the language server provides folding ranges.

**Per-buffer override** — **Toggle Folding Indicators (Current Buffer)** in the command palette hides the ▾/▸ gutter arrows for the active buffer only. Existing folds are untouched — collapsed regions stay collapsed and keep their placeholder, and "Toggle Fold" still works — but a gutter click no longer creates a fold, since there is no arrow to aim at. The choice persists across restarts.

## Read-Only Mode

Files without write permission and known library paths (rustup toolchains, `/usr/include`, `/nix/store`, Homebrew Cellar, `.nuget`, Xcode SDKs) open as read-only automatically. The status bar shows `[RO]`. Use "Toggle Read-Only Mode (Current Buffer)" from the command palette to override for a single buffer, or turn off **Auto Read Only** under **Settings → Editor → Editing** (`auto_read_only`) to disable automatic read-only entirely (binary files still open read-only).

## Whitespace Indicators

Control visibility of space (`·`) and tab (`→`) characters. Configure independently for leading, inner, and trailing positions under **Settings → Editor → Whitespace** (the `whitespace_*` settings), with **Whitespace Show** as the master toggle. A language can hide tab arrows with its **Show Whitespace Tabs** setting under **Syntax & Languages → Languages**. Theme color: `whitespace_indicator_fg`.

**Toggle Whitespace Indicators (Current Buffer)** in the command palette flips the master toggle for the active buffer. Switching it on marks every space, whatever the configured per-position settings say. With the default settings (spaces off, tabs on) the indicators count as on, so the first use hides them and the second shows every space. Tab and line-ending indicators follow the configuration, so a language that hides tab arrows keeps hiding them. "Reset Buffer Settings" drops the per-buffer choice.

Line endings can be shown too: `whitespace_newlines` renders `↵` at the end of every line, and `whitespace_carriage_returns` renders `␍` for the CR half of CRLF (and Classic-Mac CR) line endings — so a CRLF file shows `␍↵` where an LF file shows `↵`. Both are off by default and follow the same master toggle. New files use LF line endings unless you pick another in Settings (**Default Line Ending**: LF, CRLF or CR); opened files keep their own.

Inside a selection the indicators appear regardless of the settings above, so selected runs of spaces and tabs stay legible without turning indicators on for the whole buffer. Set `whitespace_in_selection` to `false` to switch that off; it is independent of the master toggle and of the per-buffer whitespace overrides. Selected indicators are drawn in `whitespace_indicator_selected_fg`, a subdued color that a theme may set explicitly and that is otherwise derived from `selection_bg` — without it they would take the selected text's own foreground and read as content rather than as marks.

## Inline Diagnostics

Diagnostic messages can be displayed at the end of each line, right-aligned, with version-aware staleness dimming. Disabled by default — turn on **Diagnostics Inline Text** under **Settings → Editor → Diagnostics** (`diagnostics_inline_text`).

## Line Wrap

When line wrap is enabled (`line_wrap` in settings), wrapped continuation lines preserve the indentation of their parent line (hanging indent).

Lines wrap at the window edge, or at `wrap_column` when it is set and the window is wider. `wrap_column` counts text columns, not the line-number gutter: `"wrap_column": 80` fits 80 characters on a row with or without line numbers. It can be set per language, e.g. to wrap Markdown at 80 while code wraps at the window edge.

**Per-buffer overrides** — **Toggle Line Wrap (Current Buffer)** and **Toggle Line Numbers (Current Buffer)** flip these for the active buffer only, leaving the global default and other buffers untouched. The override persists across restarts; the editor-wide **Toggle Line Wrap** / **Toggle Line Numbers** commands still change the default for everything else and save it to your config. See [Per-Buffer Overrides](../configuration/index.md#per-buffer-overrides) for the naming convention every settings toggle follows.

## Virtual Space

Virtual space lets the cursor move past the end of a line, as in Visual Studio or Vim's `virtualedit`; typing there fills the gap with spaces. Choose it in Settings under **Virtual Space**: off (the default), only for block selections, or everywhere. **Toggle Virtual Space (Current Buffer)** in the command palette flips it for the active buffer only.

## Multiple Cursors

Edit multiple locations simultaneously:

| Shortcut | Action |
|----------|--------|
| `Ctrl+D` | Add cursor at next occurrence of selection |
| `Ctrl+Alt+↑` | Add cursor above |
| `Ctrl+Alt+↓` | Add cursor below |
| `Alt+Click` | Add a cursor at the click, or remove the cursor there |
| `Esc` | Remove secondary cursors |

`Alt+Click` keeps the cursors you already have; `Alt`+drag selects with the new cursor, and `Alt+Click` inside a cursor's selection removes that cursor. The new cursor goes exactly where a plain click would put the caret, including past the end of a line when virtual space is on. A plain click returns to a single cursor. (Some terminals and window managers reserve `Alt+Click` for themselves — if so, it never reaches Fresh.)

![Four cursors, one on each client.currency, added with Ctrl+D; the status bar shows the cursor count](/images/editing-multiple-cursors.png)

## Selection

| Shortcut | Action |
|----------|--------|
| `Ctrl+W` | Select word under cursor |
| `Ctrl+L` | Select current line; press again to extend by another line |
| `Ctrl+A` | Select all |
| `Shift+Arrow` | Extend selection in direction |
| `Ctrl+Shift+←/→` | Select word left/right |
| `Shift+Home/End` | Select to line start (smart, like Home) / line end |
| `Ctrl+Shift+Home/End` | Select to document start/end |
| `Shift+PgUp/PgDn` | Select page up/down |
| Double-click, then drag | Extend the selection a whole word at a time (a plain click-drag extends it by single characters) |

Dragging a selection past the top or bottom of the pane scrolls the view so you can keep selecting.

Selected line breaks are drawn too: every line break inside the selection highlights the single column it occupies — column 0 on an empty line, just past the text otherwise — so a selection that spans blank lines is visible instead of leaving them looking untouched. Whitespace inside the selection also gets its `·` / `→` indicators (see [Whitespace Indicators](#whitespace-indicators)).

### Block Selection

| Shortcut | Action |
|----------|--------|
| `Alt+Shift+↑/↓` | Block select up/down |
| `Alt+Shift+←/→` | Block select left/right |

### Mark Mode

Drop a selection anchor and extend the selection as you move, without holding `Shift`:

- **Set Mark** — set the anchor at the cursor; subsequent movement (including bracket jumps and Home) extends the selection.
- **Cancel Mark** — drop the anchor but keep the cursor (soft exit).
- **Clear Mark** — clear the anchor and selection (hard exit).

## Basic Editing

| Shortcut | Action |
|----------|--------|
| `Ctrl+C` | Copy |
| `Ctrl+X` | Cut |
| `Ctrl+V` | Paste |
| `Ctrl+Z` | Undo (typing is undone a word at a time) |
| `Ctrl+Y` | Redo |
| `Tab` | Indent |
| `Shift+Tab` | Dedent |
| `Ctrl+/` | Toggle comment |
| `Ctrl+T` | Transpose characters |

**Duplicate Line** and **Duplicate Line Above** (command palette) copy the current line, or every selected line, below or above it.

### Deletion

| Shortcut | Action |
|----------|--------|
| `Backspace` | Delete backward |
| `Del` | Delete forward |
| `Ctrl+Backspace` | Delete word backward |
| `Ctrl+Del` | Delete word forward |
| `Ctrl+K` | Delete to end of line |

Most terminals send `Ctrl+Backspace` as `Ctrl+H` (PuTTY sends it for `Backspace`), and the editor can't tell the two apart, so `Ctrl+H` deletes the word before the cursor too, not Replace as in some editors; Replace is `Ctrl+R`. The first time `Ctrl+H` deletes text in a session, a notice says so, with **Undo** and **Replace** in it. To give `Ctrl+H` to Replace in a terminal that tells the keys apart, bind it in the [keybinding editor](./keybinding-editor.md).

### Sort and Transform

Available from the command palette:

- **Sort Lines** — sort selected lines alphabetically
- **Trim Trailing Whitespace** — remove trailing whitespace from all lines

Configure `trim_trailing_whitespace_on_save` and `ensure_final_newline_on_save` in settings to run these automatically on save.

### Case Conversion

| Shortcut | Action |
|----------|--------|
| `Alt+U` | Convert to uppercase |
| `Alt+L` | Convert to lowercase |

## Search and Replace

| Shortcut | Action |
|----------|--------|
| `Ctrl+F` | Search in buffer |
| `Ctrl+R` | Replace in buffer |
| `Ctrl+Alt+R` | Interactive replace (`y`/`n`/`a`/`c` for each match: yes, no, all, cancel) |
| `F3` | Find next match (works with the search bar open, which stays open) |
| `Shift+F3` | Find previous match (likewise) |
| `Alt+N` / `Ctrl+F3` | Find next occurrence of selection |
| `Alt+P` / `Ctrl+Shift+F3` | Find previous occurrence of selection |

See [Search and Replace](./search-replace.md) for more details.

## Macros

Record and replay sequences of keystrokes:

| Shortcut | Action |
|----------|--------|
| `F5` | Stop macro recording |
| `F4` | Play last recorded macro |

Use the command palette (`Ctrl+P`) to access **Record Macro**, **Play Macro**, **Play Last Macro**, and **List Macros** commands. Macros are recorded into registers `0`–`9`.

### Saving and Promoting Macros

A recorded macro lives only in its register until you persist it:

- **Macro: Save to init.ts** writes the macro to your [`init.ts`](../configuration/init.md) as an editable `editor.defineMacro("0", [...])` block. Saved macros are seeded back into their registers at startup.
- **Macro: Promote to command** turns the macro into a `registerCommand` handler in `init.ts`, seeded with the recorded steps — a starting point you can extend with loops, conditionals, or any plugin API.

Both write one sentinel-delimited block per register and reload `init.ts` immediately, so promoting a saved macro replaces its saved form (the register is then no longer seeded at startup). Each step is `{ action, args?, count? }`; the [Actions reference](../configuration/actions.md) lists every action name and the args it takes.

To bind a key that asks which macro to play, bind **Play macro (prompts for register)** (`prompt_play_macro`) in the [Keybinding Editor](./keybinding-editor.md). A key that plays one particular register needs the register as an argument, which the Keybinding Editor can't set, so add it to the `keybindings` section of your `config.json` — this example binds `alt+shift+!` to play macro 1 and `alt+shift+@` to play macro 2:

```json
{
  "keybindings": [
    {
      "key": "!",
      "modifiers": ["alt"],
      "action": "play_macro",
      "args": {"char": "1"},
      "when": "normal"
    },
    {
      "key": "@",
      "modifiers": ["alt"],
      "action": "play_macro",
      "args": {"char": "2"},
      "when": "normal"
    }
  ]
}
```

## Bookmarks

Jump quickly between locations in your code:

| Shortcut | Action |
|----------|--------|
| `Ctrl+Shift+0-9` | Set bookmark 0-9 |
| `Alt+0-9` | Jump to bookmark 0-9 |

## Markdown Editing

Markdown files get list-aware editing, a rendered compose view, a source/compose dual view, diagram and math previews, and a Contents outline. See [Markdown](./markdown.md).

## Shell Integration

Run shell commands on your buffer or selection:

| Shortcut | Action |
|----------|--------|
| `Alt+\|` | Run shell command on buffer/selection (output shown) |
| `Alt+Shift+\|` | Run shell command and replace selection with output |

## Navigation

| Shortcut | Action |
|----------|--------|
| `Ctrl+Home` | Move to document start |
| `Ctrl+End` | Move to document end |
| `Ctrl+G` | Go to line number |
| `F8` | Jump to next error/diagnostic |
| `Shift+F8` | Jump to previous error/diagnostic |
| `Alt+←` | Navigate back in history |
| `Alt+→` | Navigate forward in history |

See [Navigation](./navigation.md) for more details.

## Basic Completions

Fresh offers buffer-word completions without needing a language server — candidates are pulled from the words already present in your open buffers. These appear in the completion popup below any LSP results, so you still get both when an LSP is running.

- Open the popup explicitly with **Show Completions** from the command palette (check the Keybinding Editor for the current key — by default `Ctrl+Space`).
- A setting controls whether the popup also appears automatically as you type (default: explicit only).
- **Tab** accepts the highlighted completion; **Enter** dismisses the popup and inserts a newline.

See [LSP Integration](./lsp.md) for richer completions when a language server is available.

## Vi Mode

Fresh has a vi mode with Normal, Insert, Visual and command-line modes, operators, text objects, counts and `.` repeat. Turn it on with **Toggle Vi mode** from the command palette. See [Vi Mode](./vi-mode.md) for what it supports.

## Image Files

An image file opens as its picture, under a line naming the file, instead of as its bytes. The picture is fitted to the pane and shown as kitty graphics, sixel or colored half blocks, whichever the terminal Fresh runs in can display (see [terminal images](./terminal.md#images)), or as pixels in the GUI.

- Fresh reads PNG, JPEG, GIF (its first frame), WebP and BMP itself; no program runs. Turn **built_in** off under **Settings → Plugins → image_viewer** to stop it: those files then open as bytes, or are drawn by the program below when that is on.
- Other formats, such as TIFF, need a program that shows pictures in kitty, by default [`kitten icat`](https://sw.kovidgoyal.net/kitty/kittens/icat/), which comes with kitty. It runs in a terminal no pane shows, and only with **External Image Programs** on in Settings, under **Editor → Display** (off by default, because it runs a program on the files you open). With it on, the program also draws a file Fresh can't read itself.
- The extensions opened this way are `png`, `jpg`, `jpeg`, `gif`, `webp`, `bmp`, `tif` and `tiff`. Change them, or the program and its arguments (`{file}`, `{width}`, `{height}`), under **Settings → Plugins → image_viewer**. Take an extension out of the list to open those files as bytes again.
- When the file can't be drawn (not the image its name says, kitty not installed, an untrusted [workspace](./workspace-trust.md)), it opens as bytes and the status bar says why.
- Files in a window on another machine (SSH, Kubernetes) open as bytes: they are read on this computer.
