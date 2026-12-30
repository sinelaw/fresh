# Configuration

- [Overview](./) - Layered configuration system
- [Startup Script (init.ts)](./init.md) - Run TypeScript at startup for environment-dependent setup
- [Keyboard](./keyboard.md) - Keyboard shortcuts and keybinding configuration
- [Actions](./actions.md) - Every built-in action name and the args it takes

---

Fresh uses layered configuration.

## Config File Format

Config files are **JSONC** — standard JSON plus two conveniences:

- **Comments** — `// line` and `/* block */`
- **Trailing commas** — a comma after the last entry in an object or array is fine

```jsonc
{
  "theme": "builtin://dracula",
  "editor": {
    // tweak as needed
    "tab_size": 2,
    "line_wrap": true, // trailing comma below is OK
  },
}
```

The parser is also lenient about small slips — a missing comma between entries
or an unquoted key is tolerated — so a stray mistake won't silently reset you to
defaults. Don't rely on that as a style; keep your config valid JSONC. An empty
or comment-only file is treated as "no overrides".

A genuinely broken file (e.g. an unterminated object) does fail to parse. On
**save**, Fresh refuses to overwrite an unparseable file and surfaces the error
rather than clobbering your settings.

## Configuration Layers

Settings are loaded from multiple layers, with higher layers overriding lower ones:

| Layer | Location | Scope | Use Case |
|-------|----------|-------|----------|
| **System** | Built-in defaults | Global | Factory defaults (read-only) |
| **User** | `~/.config/fresh/config.json`, or `$XDG_CONFIG_HOME/fresh/config.json` when that variable is an absolute path | All projects | Personal preferences |
| **Project** | `.fresh/config.json` in project root | Single project | Project-specific settings |
| **Session** | `.fresh/session.json` (temporary) | Current run | Temporary overrides |

> **Note:** settings in the **Project** and **Session** layers that decide
> which programs run (formatters, language servers, the terminal's shell,
> key bindings, plugin settings) apply once you trust the project. See
> [Project Settings](../features/workspace-trust.md#project-settings).

> **Note:** the **Session** layer here is a *config scope* — temporary
> overrides for the current run, stored in `.fresh/session.json`. It is
> unrelated to the [daemon](../features/session-persistence.md) you
> attach/detach from, or to a [workspace](../features/session-persistence.md).
> The name is kept for now to match the Settings UI; see
> `docs/internal/TERMINOLOGY.md`.

**Path Notes:**
- On Windows, User config is at `%APPDATA%\fresh\config.json`
- On macOS, an existing `~/.config/fresh` keeps being used until your files are in `$XDG_CONFIG_HOME/fresh`: move them there (`mv ~/.config/fresh/* "$XDG_CONFIG_HOME/fresh/"`) to switch. Creating the directory on its own changes nothing, so there is no window in which Fresh reads neither. The same applies to `XDG_DATA_HOME` and `~/Library/Application Support/fresh`, where sessions and recovery files live. A new install with no files in either place follows `$XDG_CONFIG_HOME` straight away
- Project config is found by searching up from the current directory for `.fresh/config.json`

### Per-Buffer Overrides

Below the config layers sits one more scope: an individual buffer. Command-palette toggles say which scope they act on, so you never have to guess:

| Command form | Scope | Where it is saved |
|---|---|---|
| **Toggle X** | Editor-wide default | User config layer (`config.json`) |
| **Toggle X (Current Buffer)** | The active buffer only | Per-file workspace state |

An unsuffixed toggle changes the default and writes it to your user config immediately, the same as changing it in the Settings UI. It applies to every buffer that hasn't been pinned; the buffer you run it in adopts the new default (its own pin is cleared — you just expressed a global intent on it), while every *other* pinned buffer keeps its choice. A `(Current Buffer)` toggle pins just that file and leaves the default and every other buffer alone. Pins live in your session: they survive a restart for files the session restores, but closing a file's tab drops its pins.

The write lands in the most specific config layer that already defines the setting: if a project config (`.fresh/config.json`) sets the key, the toggle updates the project file — so the change stays in effect in that project — and otherwise it updates your user config. If a write fails, the toggle still applies for the session and the status-bar warning indicator lights up with the reason in the warning log.

Commands with the `(Current Buffer)` suffix: Line Numbers, Line Wrap, Virtual Space, Indentation Guides, Folding Indicators, Whitespace Indicators, Tab Indicators, Indentation (Spaces ↔ Tabs), Current Line Highlight, Occurrence Highlight, Read-Only Mode, and Auto-Revert. **Toggle LSP for Current Buffer** says it in prose instead, so that it stays easy to find in the palette for languages with no server configured. Auto-Revert and LSP apply for the current session only — they control file watching and language-server lifecycle rather than display.

Some settings also have a per-language layer in the config file (`languages.<id>.<setting>`), which sits between the editor-wide default and a per-buffer pin.

## How Layers Are Merged

Fresh merges all layers. Merge behavior depends on the setting type:

### Simple Values (strings, numbers, booleans)

Higher layers override lower layers. If a setting is not specified in a higher layer, it falls through to the next lower layer.

```
System:  theme = "high-contrast"  ← Base default
User:    theme = "dark"           ← Overrides system
Project: (not set)                ← Falls through
Session: theme = "light"          ← Final value: "light"
```

### Nested Objects (editor, terminal, file_explorer)

Nested objects are **deep-merged** field by field. Each field follows the same "higher wins" rule independently.

**Example:** If User sets `editor.tab_size = 4` and Project sets `editor.line_wrap = true`:
```json
// User config
{ "editor": { "tab_size": 4, "line_numbers": true } }

// Project config
{ "editor": { "line_wrap": true } }

// Result: All fields merged
{ "editor": { "tab_size": 4, "line_numbers": true, "line_wrap": true } }
```

### Languages Map (deep merge)

The `languages` map uses **deep merging with field-level override**:
- Entries from all layers are combined (you can add new languages at any layer)
- For the same language key, individual fields are merged (not replaced entirely)
- Editor settings including `line_wrap`, `wrap_column`, `page_view`, and `page_width` can be set per-language — e.g. wrap Markdown at 80 columns while leaving code unwrapped

**Example:** Extending built-in Rust settings in your project:
```json
// System (built-in): rust has extensions, grammar, etc.
// Project config - only need to specify what you're changing:
{
  "languages": {
    "rust": {
      "tab_size": 2,
      "format_on_save": true
    }
  }
}
// Result: Rust keeps all system defaults, with tab_size and format_on_save overridden
```

### LSP Map (deep merge)

> For the LSP feature itself (multi-server config, root markers, formatters, `only_features` / `except_features`, etc.), see [LSP Integration](../features/lsp.md). This section only covers how the `lsp` map is merged across config layers.

The `lsp` map uses **deep merging with field-level override**:
- Entries from all layers are combined
- For the same language key, individual fields are merged (not replaced entirely)
- Unspecified fields inherit from lower layers (you only need to specify what you're changing)

**Example:** To disable an LSP while preserving its default command:
```json
{
  "lsp": {
    "rust": {
      "enabled": false
    }
  }
}
// Result: rust-analyzer command preserved from defaults, just disabled
```

**Example:** To disable LSP for *all* languages at once, use the top-level
`lsp_enabled` master switch instead of disabling each server:
```json
{
  "lsp_enabled": false
}
// Result: no language server auto-starts for any language (universal servers
// included). Manual starts via the command palette still work.
```

**Example:** To add initialization options without repeating the command:
```json
{
  "lsp": {
    "rust": {
      "initialization_options": { "checkOnSave": { "command": "clippy" } }
    }
  }
}
// Result: command="rust-analyzer" (from defaults) + your initialization_options
```

### Lists (keybindings, on_save actions, edit_rules)

Lists are **replaced entirely** by higher layers - they are not merged or appended.

**Example:** If you define `keybindings` in your Project config, it completely replaces User keybindings (not extends them).

### Removing/Unsetting Values

You cannot remove or unset a value from a lower layer — only override it. For boolean settings, you can set them to `false` to disable a feature enabled in a lower layer.

## Using the Settings UI

To configure Fresh through the Settings UI:

1. **Open Settings**: Use **Edit → Settings...** or Command Palette (`Ctrl+P`) → "Open Settings"
2. **Find a setting**: Press `/` and type part of its name — `/tab size`, `/locale` — then `Enter` to jump to it. Or browse the categories with the arrow keys or the mouse
3. **Change Values**: Toggle booleans, adjust numbers, select from dropdowns; lists and maps (languages, language servers, renderers) open a dialog per entry
4. **Go back to a default**: A setting the selected layer sets shows `[Reset]` at the right of its row; click it, or press `Delete` on the row, to take that value out of the layer so the default applies again. A setting that can inherit shows `[Inherit]` instead. Inside a list or map entry's dialog, each field has its own `[Reset]`
5. **Choose Target Layer**: Click the layer button (e.g., `[ User ]`) to switch between User/Project/Session
6. **Save**: Press Enter on the Save button or use `Ctrl+S`. To throw away everything you changed, press **Cancel** (or `Esc`) and choose Discard

![The Settings UI open on Editor › Display: categories on the left, each setting with its description and current value on the right](/images/settings-editor.png)

**Advanced: Edit Config File Directly**

For complex configurations (like LSP args or custom keybindings), click the `[ Edit ]` button in the Settings footer to open the raw JSON config file for the selected layer.

## Settings for One Project

Everything you change in the Settings UI is saved to the layer shown on the layer button — `[ User ]` by default, which is your own `config.json`. To make a change for the current project only, click the button until it reads `[ Project ]` before you change anything: the title switches to **Settings [Project]** and **Save** writes `.fresh/config.json` in the project root, which you can commit for everyone working on it.

![The Settings UI with the layer button switched to Project: the title reads Settings [Project]](/images/settings-layer-project.png)

::: details Show JSON
**User config** (`~/.config/fresh/config.json`) - your personal defaults:
```json
{
  "version": 1,
  "theme": "dark",
  "editor": {
    "tab_size": 4,
    "line_numbers": true
  }
}
```

**Project config** (`.fresh/config.json`) - project-specific overrides:
```json
{
  "version": 1,
  "editor": {
    "tab_size": 2
  },
  "languages": {
    "javascript": {
      "format_on_save": true
    }
  }
}
```
:::

## Common Configuration Tasks

### Add a Custom Language

To add syntax highlighting and LSP support for a new language, open **Settings → Syntax & Languages**:

1. Under **Languages**, choose **[+] Add new**, give it a key (say `mylang`), and fill in its **Extensions**, **Grammar** and **Comment Prefix**.
2. Under **Language Servers**, choose **[+] Add new** with the same key and set the server's **Command** and **Args**.

![The python entry under Languages in Settings: Auto Close, Auto Indent, Auto Surround, Comment Prefix, Extensions, Filenames, Format On Save and Formatter](/images/settings-language-entry.png)

::: details Show JSON
```json
{
  "languages": {
    "mylang": {
      "extensions": ["ml", "myl"],
      "grammar": "mylang",
      "comment_prefix": "#"
    }
  },
  "lsp": {
    "mylang": {
      "command": "mylang-lsp",
      "args": ["--stdio"],
      "enabled": true
    }
  }
}
```
:::

`comment_prefix` is the line comment Toggle Comment (Ctrl+/) puts a line
behind. A language whose comments only come in pairs — CSS, HTML — sets
`block_comment_start` and `block_comment_end` instead, and Toggle Comment
wraps each line in them. A prefix wins where a language has both, and both
markers of a pair are needed for either to be used.

A marker of nothing but whitespace is no marker, so setting
`"comment_prefix": ""` on a language that has a pair says "no line comment
here" and leaves the pair in use. A line already wrapped in the pair is left
as it is when its neighbours are being wrapped, since `/* */` and `<!-- -->`
do not nest; the next toggle takes the pair off all of them.

```json
{
  "languages": {
    "mylang": {
      "block_comment_start": "/*",
      "block_comment_end": "*/"
    }
  }
}
```

The `grammar` field accepts a short name like `"bash"` or `"rust"` as well as the full display name. To see every grammar available in your environment — including built-in grammars, user-installed grammars, language packs, bundles, and plugin-registered grammars — run:

```
fresh --cmd grammar list
```

### Use Your Own Grammar File

You can give a language its own syntax highlighting by pointing its **Textmate Grammar** setting (in the language's entry under **Settings → Syntax & Languages → Languages**) at a grammar file:

::: details Show JSON
```json
{
  "languages": {
    "widget": {
      "extensions": ["widget"],
      "textmate_grammar": "/home/me/.config/fresh/grammars/Widget.sublime-syntax"
    }
  }
}
```
:::

The file must be a `.sublime-syntax` file; `.tmLanguage` is not supported. It
highlights files with the language's `extensions`. Use `grammar` instead when
you just want to reuse a grammar Fresh already knows (see `fresh --cmd grammar list`).

### Customize Auto-Indentation

Fresh auto-indents new lines when you press Enter. Most languages work out of
the box, but you can tune the rules — or add them for a language Fresh doesn't
recognize — with the **Indent** setting on a language's entry under **Settings →
Syntax & Languages → Languages**, which holds the patterns below. No tree-sitter
grammar is required.

::: details Show JSON
```json
{
  "languages": {
    "kotlin": {
      "extensions": ["kt", "kts"],
      "indent": {
        "increase_indent_pattern": "[\\{\\[\\(]\\s*$",
        "decrease_indent_pattern": "^\\s*[\\}\\]\\)]"
      }
    }
  }
}
```
:::

#### How it works

When you press Enter, Fresh looks at the line you're splitting (the **reference
line**) and the text that moves down to the new line, then applies your
patterns to choose the new line's indent.

Each pattern is a regular expression
([regex crate syntax](https://docs.rs/regex/latest/regex/#syntax) — linear, with
no look-around or back-references). Before matching, Fresh blanks out comment
and string spans on the line (replacing them with spaces), so a bracket or
keyword **inside a string or comment never triggers indentation**.

Every pattern is optional. Any pattern you omit keeps the language's built-in
behavior, so you can override just one thing.

| Field | When it matches | Effect |
|-------|-----------------|--------|
| `increase_indent_pattern` | the reference line | the new line is **one level deeper** |
| `decrease_indent_pattern` | the new line's leading text | that line is **one level shallower** (also fires live while typing — see below) |
| `indent_next_line_pattern` | the reference line | the **next line only** is one level deeper (one-shot; doesn't persist) |
| `dedent_next_line_pattern` | the reference line | the **following line** is one level shallower (one-shot) |
| `self_close_pattern` | the reference line | cancels `increase_indent_pattern` for that line (stops one-liners like `def f; end` from over-indenting) |

The indent step is one unit of the language's `tab_size` (tabs or spaces per
your `use_tabs` setting).

#### Dedent while typing

`decrease_indent_pattern` also fires **as you type**, not just on Enter — the
keyword analogue of the electric `}`. On each keystroke the pattern is matched
against the whole line: at the keystroke where it first matches the entire line
content (leading whitespace included, trailing whitespace tolerated), the line
is re-indented one level shallower.

Because the check runs on every keystroke, include the statement's terminator
in the pattern when the language has one — exactly as VS Code's
`decreaseIndentPattern` does. For example, `^\s*end$` fires only once `end` is
the whole line, while `^\s*end\b` behaves the same while typing but also
matches when text follows the keyword. Fresh's built-in Python rule requires
the statement-final colon (mirroring ms-python):

```text
^\s*(elif\s.*|else\s*|except.*|finally\s*|case\s.*):\s*
```

so `else:` dedents at the `:` keystroke, a bare `else` does not move, and an
identifier such as `elsewhere` can never trigger a dedent.

#### Examples

Brace-delimited language (indent after a line ending in an open bracket; outdent
a line that starts with a close bracket):

```json
"indent": {
  "increase_indent_pattern": "[\\{\\[\\(]\\s*$",
  "decrease_indent_pattern": "^\\s*[\\}\\]\\)]"
}
```

Python-like, layout-defined language (indent after a `:`; dedent the line after
a flow-exit statement):

```json
"indent": {
  "increase_indent_pattern": ":\\s*$",
  "dedent_next_line_pattern": "^\\s*(return|pass|raise|break|continue)\\b"
}
```

`begin`/`end`-style language, using `self_close_pattern` so `begin … end` on one
line doesn't indent the next line:

```json
"indent": {
  "increase_indent_pattern": "^\\s*begin\\b",
  "decrease_indent_pattern": "^\\s*end\\b",
  "self_close_pattern": "\\bend\\b"
}
```

> Note: patterns are written in a JSON string, so backslashes must be escaped
> (`\\s`, `\\{`).

These patterns are the same mechanism Fresh's built-in languages use, grouped
into **families** (curly-brace, Python, Ruby-like, …). To add a language to
Fresh's source tree — or to understand which family yours resembles — see
[Adding a Built-in Language](/development/adding-languages).

### Edit Rules

A language's `edit_rules` change what Enter, Tab and Shift+Tab do on lines that
match — continue a comment or a list, indent a blank item. Markdown's
[list editing](../features/markdown.md#smart-editing) is its built-in
`edit_rules`; other languages have none until you add them. Each rule names its
key (`on`: `"newline"`, `"indent"` or `"dedent"`), optional regular expressions
for the line's text `before` and `after` the cursor, and templates: `insert`
(text at the cursor), `replace_before` / `replace_after` (rewrite either side).
Templates take `$1` / `${name}` captures, `${inc:1}` (a number plus one),
`${cycle:1:a|b|c}` (the next value in a list), `${indent}` / `${dedent:1}` (one
indentation level added or taken off), `$$` for a `$`, and `\n` for a line
break (also `\t`, `\r` and `\\`, the escapes search & replace takes; as there,
`$12` is group 12, so write `${1}2` for group 1 then `2`). Rules are tried in
order; the first that matches replaces the key's normal edit. The keys are
snake_case, like the rest of config.json.

This continues `#` comments on Enter in Python:

```json
{
  "languages": {
    "python": {
      "edit_rules": [
        { "on": "newline", "before": "^(\\s*# ?)\\S", "insert": "\n$1" }
      ]
    }
  }
}
```

In config.json a line break can be written either way: `"\n$1"` (a JSON line
break) or `"\\n$1"` (the escape). The Settings UI (**Syntax & Languages**, a
language's **Edit Rules**) shows each rule as `on: before` and its templates on
one line, with `\n` for each line break, and takes `\n` typed there the same
way.

Your list replaces the language's built-in one as a whole (like other lists),
and `"edit_rules": []` turns a language's rules off. A rule that doesn't compile
(a bad pattern, an unknown template, a misspelled field) is skipped with a
warning naming the language and the rule's index; the others still apply.
Rules that plugins register (`registerEditRules`) are tried after the
configured ones. Rules answer the keys you press (and a plugin's
`executeAction` of them); the `insert_line_below` action (vi's `o`: line end,
then Enter) takes only rules that add text at the cursor, so `o` on an empty
list item continues the list rather than clearing the item. See `EditRule` in the
[plugin type reference](../plugins/api/types.md) for the full format.

Rules follow the language at the cursor, not just the file's. Inside a code
block written in another language — a fenced block in Markdown, a `<script>`
or `<style>` block in Vue — the block's language applies: its `edit_rules`
(and the rules plugins registered for it) and its `auto_indent`, so Python's
rules work in a ` ```python ` block and Markdown's list rules don't. A block
whose language Fresh doesn't know gets no rules at all. The opening and
closing lines of a block belong to the file's language.

### Set a Default Language for Unrecognized Files

When Fresh opens a file whose type it cannot detect (no matching extension, filename, or glob pattern), it shows it as "Plain Text" with no syntax highlighting. Set **Default Language** (under **Settings → Syntax & Languages**) to any entry in the Languages list and unrecognized files will use that language's full configuration — useful for `.conf`, `.rc`, `.rules`, and other config files that Fresh doesn't recognize.

![Settings at Syntax & Languages, with the Default Language dropdown selected and set to none](/images/settings-default-language.png)

::: details Show JSON
```json
{ "default_language": "bash" }
```
:::

This tells Fresh: "When you don't know what language a file is, treat it as bash." The file picks up bash syntax highlighting, `#` comments, indent rules, and anything else defined for bash in `languages`.

Any language name works — try `yaml`, `json`, `toml`, or a custom entry of your own. To disable (the default), leave `default_language` unset.

### Customize LSP Settings

Configure initialization options for a language server in its entry under **Settings → Syntax & Languages → Language Servers** (**Initialization Options**, under **Advanced**). See [LSP Integration](../features/lsp.md) for the rest of a server's settings.

![The Language Servers entry for python opened in Settings: the server's Command, Enabled, Name, Args, Auto Start and Root Markers, with Env and Language Id Overrides under Advanced](/images/settings-lsp-entry.png)

::: details Show JSON
```json
{
  "lsp": {
    "rust": {
      "command": "rust-analyzer",
      "enabled": true,
      "initialization_options": {
        "checkOnSave": { "command": "clippy" }
      }
    }
  }
}
```
:::

### Tabs vs Spaces

Two settings, both under **Settings → Editor → Editing**, decide how Fresh indents:

- **Use Tabs** — when on, the Tab key and auto-indent insert tab
  characters; when off (the default), they insert spaces.
- **Tab Size** — the width of one indent level (default `4`). With spaces
  it is how many spaces one level inserts; with tabs it is how wide a tab
  character is displayed.

![Settings at Editor › Editing, with Tab Size selected and set to 4](/images/settings-tab-size.png)

Each language can override both: open its entry under **Settings → Syntax &
Languages → Languages** and set **Tab Size** and **Use Tabs** there. A value left
unset (shown as *Inherited*) falls back to the editor-wide one. Go and Makefile
ship with tabs on already.

![The python entry under Languages, scrolled to its Tab Size, which is inherited from the editor-wide setting](/images/settings-language-tab-size.png)

To change only one project, switch the Settings layer button to `[ Project ]`
first (see [Settings for One Project](#settings-for-one-project)).

::: details Show JSON
Editor-wide:
```json
{
  "editor": {
    "use_tabs": true,
    "tab_size": 4
  }
}
```

Per language:
```json
{
  "languages": {
    "python": { "use_tabs": false, "tab_size": 4 },
    "c": { "use_tabs": true, "tab_size": 8 }
  }
}
```

One project only, in `.fresh/config.json` at the project root:
```json
{
  "version": 1,
  "editor": {
    "tab_size": 2
  }
}
```
:::

A `.editorconfig` file next to (or above) the file you open takes precedence
over these: `indent_style` sets tabs or spaces and `indent_size` / `tab_width`
set the width.

For a single buffer, run **Toggle Indentation: Spaces ↔ Tabs (Current Buffer)**
(action `toggle_indentation_style`) or **Set Tab Size** from the command
palette. These change only the current buffer, are remembered for that file
across sessions, and do not convert indentation that is already in the file.

## Layer Source Indicators

In the Settings UI, each setting shows where its current value comes from:
- **(user)** - Set in your User config
- **(project)** - Set in the Project config
- **(session)** - Temporary session override
- *(no indicator)* - Using system default

## Status Bar

The left and right sides of the status bar are configurable in the Settings UI. Each side is a picker with an **Available** column and an **Included** column: move elements across to show or hide them, and reorder the Included list with its arrow buttons or the keyboard (the picker shows the keys). A separator drawn between elements can also be set there.

![The status bar picker for the left side: Git: branch has just been moved from Available into Included, with the picker's keys shown below](/images/settings-status-bar.png)

Elements you can place:

- **Workspace Trust** — whether this workspace is trusted; click to change it (see [Workspace Trust](../features/workspace-trust.md)). Leads the left side by default.
- **Remote Indicator** — lights up when you're attached to an SSH remote or a devcontainer; click for connection actions.
- **Filename** and **Read-Only** — the file's path (not shown by default, since the tab already names the file), and an `[RO]` badge while the buffer is read-only.
- **Cursor** (or the shorter **Cursor (compact)**), **Cursor Count** and **Search Navigation** — the cursor position, the number of cursors when there's more than one, and clickable `↓` / `↑` arrows while a search is active (like F3 / Shift+F3).
- **Diagnostics** and **Warnings** — error and warning counts.
- **Line Ending**, **Encoding** and **Language** — click to change each one.
- **LSP** — language server status; click for the server popup (see [LSP](../features/lsp.md)).
- **Messages** and **Chord** — status messages, and a key chord in progress.
- **Terminal Restart** — appears when a terminal's process has quit; click to restart it (see [Integrated Terminal](../features/terminal.md#restarting-an-exited-terminal)).
- **Update** — appears when a newer Fresh is available; click for the update menu.
- **Palette** — the command palette hint; click to open the palette.
- **Clock** — the time, with a blinking colon.

Plugins can add their own elements too, such as **Git: branch**.

The `{remote}` indicator is clickable — activate it to open a context-aware menu for the current authority (detach, show container logs, retry attach, etc.). It also reflects connection state: `Connecting`, `Connected`, or `FailedAttach`.

## Screensaver

Fresh can run a decorative wave screensaver after a period of inactivity. Enable it and set the idle delay in the Settings UI. You can also trigger the effect on demand with **Wave Animation** from the command palette. Switching themes plays a brief color-transition animation.

## Save Behavior

If the target directory doesn't exist when you save a file, Fresh prompts to create it for you instead of failing. This applies to both brand-new files and to saving an existing buffer under a new path.

## Editor Settings Reference

All settings can be changed via the Settings UI (run **Open Settings** from the palette).

### Display

| Setting | Description | Default |
|---------|-------------|---------|
| Line numbers | Show line numbers in gutter | on |
| Line wrap | Soft-wrap long lines | on |
| Rulers | Column positions for vertical ruler lines | none |
| Indentation guides | Draw all guides, the active guide, or none | none |
| Rainbow indentation | Color indentation-guide levels using theme `indent_rainbow_*` colors | off |
| Vertical scrollbar | Show vertical scrollbar | on |
| Horizontal scrollbar | Show horizontal scrollbar | off |
| Viewport edge fade | Fade the top and bottom rows of a pane when there is more text beyond that edge | on |
| Terminal background | Let terminal background show through | off |
| Bracket matching | Highlight matching bracket pairs | on |
| Status bar | Show/hide the status bar | on |
| Auto-hide tab bar | Hide the tab bar while the window shows a single file in a single pane | off |
| Nerd Font icons | Use Nerd Font icons in the UI. Turn on only if your terminal uses a Nerd Font | off |
| Whitespace indicators | Show markers for tabs, spaces and line endings (leading, inner, trailing) | tabs on; spaces and line endings off |
| Whitespace in selection | Show whitespace markers inside a selection, even where they are hidden elsewhere | on |
| Diagnostics inline text | Show diagnostics at end of line | off |
| Show tilde | Show `~` markers after end of file | on |
| Menu bar mnemonics | Enable Alt+key shortcuts for menu bar | on |

### Editing

| Setting | Description | Default |
|---------|-------------|---------|
| Auto-close | Auto-close brackets and quotes | on |
| Auto-surround | Wrap selection when typing a delimiter | on |
| Trim trailing whitespace on save | Remove trailing whitespace when saving | off |
| Ensure final newline on save | Add trailing newline when saving | off |
| Virtual space | Let the cursor go past the end of a line: never, only in block selections, or always | off |
| Large file threshold | Files over this size load lazily and skip language servers | 10 MB |

### Mouse

| Setting | Description | Default |
|---------|-------------|---------|
| Smooth scroll | Scroll a wheel notch one line at a time instead of jumping (needs animations on) | on |
| Mouse wheel scroll lines | Lines scrolled per wheel notch | 3 |
| Mouse hover | Show documentation when hovering the mouse over code | on (off on Windows) |

Shift+wheel scrolls sideways.

### Auto-Save

| Setting | Description | Default |
|---------|-------------|---------|
| Auto-save | Save modified buffers to disk automatically | off |
| Auto-save interval | Seconds between auto-saves (when enabled) | 30 |
| Recovery save interval | Seconds between crash-recovery saves | 2 |
| Hot exit | Persist all buffers (including scratch) across sessions | on |

### Indentation

| Setting | Description | Default |
|---------|-------------|---------|
| Tab size | Spaces per indent level | 4 |
| Use tabs | Indent with tabs instead of spaces | off |

### Search

The state a search starts on. These are defaults, not a lock: the toggles
stay live in every search UI, and whatever you flip last holds for the rest
of the session. The Find prompt saves a choice with the workspace, per
option and only where it differs from the setting here — so changing one of
these later still reaches every workspace that never had an opinion about
that particular option.

| Setting | Description | Default | Applies to |
|---------|-------------|---------|------------|
| Case sensitive | Match upper and lower case exactly. When off, `todo` finds `TODO` | off | every search UI |
| Whole word | Match whole words only | off | Find/Replace prompt, Search & Replace panel |
| Regex | Read the query as a regular expression | off | Find/Replace prompt, Search & Replace panel |
| Confirm each | Ask before each replacement | off | Replace prompts |

Universal Search keeps its own Word and Regex defaults (regex **on**, matching
what `rg` and `git grep` do); Git Grep has no word or regex toggle. Case
sensitivity is the one option all four surfaces take from here.

::: details Show JSON
```json
{
  "editor": {
    "search": {
      "case_sensitive": true
    }
  }
}
```
:::

`Alt+C` toggles case sensitivity in the Find/Replace prompt, in Universal
Search and in the Search & Replace panel. Git Grep shows a **Case** checkbox on
its prompt toolbar (click it, or Tab to it and press Space); bind
`git_grep_toggle_case` if you want a chord for it.

### UI

| Setting | Description | Default |
|---------|-------------|---------|
| Show prompt line | Always show the prompt line at the bottom; otherwise it appears only while a prompt is open | off |
| Empty tab on last close | Open an empty `[No Name]` tab when the last tab is closed | on |
| Explorer on last close | Focus the file explorer when the last tab is closed | on |

### Clipboard

| Setting | Description | Default |
|---------|-------------|---------|
| OSC 52 | Use OSC 52 escape sequence for clipboard | on |
| System clipboard | Use system clipboard | on |

If copy/paste hangs (common with PuTTY), try disabling one or both of these.

## Process Resource Limits

To prevent LSP servers from consuming too many resources, Fresh can limit their memory and CPU usage: set **Process Limits** (under **Advanced**) in the server's entry under **Settings → Syntax & Languages → Language Servers**.

::: details Show JSON
```json
{
  "lsp": {
    "rust": {
      "command": "rust-analyzer",
      "enabled": true,
      "process_limits": {
        "max_memory_percent": 25,
        "max_cpu_percent": 200
      }
    }
  }
}
```
:::

`max_memory_percent` is a share of total system memory. `max_cpu_percent` is relative to one core (e.g. 200 = two full cores).
