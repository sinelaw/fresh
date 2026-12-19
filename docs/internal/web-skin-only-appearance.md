# Web client: the skin is the only appearance choice

Status: implemented on `claude/web-skin-only` (stages 1–3 below, and the
parts of stage 4 that need no waiting). What is left is listed under
"Still to do".
Scope: the web client (`crates/fresh-editor/web-client/`, `fresh --web`, and
Fresh Desktop, which shows the same page). The terminal editor does not
change.

## The problem

The web client's look comes from two independent choices today:

- **The skin** (`app/skins/NN-<id>/`, user skins in
  `~/.config/fresh/web-skins/`): frame, layout, density, fonts, and an
  optional `theme.json`. Kept per browser (`localStorage`
  `fresh-web:skin2`), overridable with `?skin=`.
- **The editor theme** (`crates/fresh-editor-core/themes/*.json`, plus the
  skins' own `skin/<id>`). `app/plugins/themes.js` copies ~49 theme keys one
  to one onto CSS variables. The choice is the config's `theme`; picking a
  skin with a theme switches it, and a skin's own theme (unknown to the
  terminal) is kept in the browser instead (`fresh-web:local-settings`
  `skin_theme`).

That gives:

1. **A terminal look in a browser.** Fresh's default theme is
   `high-contrast`, whose `ui.popup_border_fg` is pure cyan. The Default
   skin applies it raw, so every dialog, menu and the palette get a square
   1px cyan frame on black (screenshots below).
2. **Broken pairs.** Any skin with any of a dozen themes: Slate's indigo on
   gruvbox, Bridge's console with solarized, System Manual's 1-bit art with
   a colour theme. Nobody designed or tests those pairs.
3. **Colours decided in two places and stored in three** (the config's
   `theme`, the browser's `skin_theme`, the browser's skin). Picking a skin
   in the browser also changes the theme of a terminal attached to the
   same session (`fresh -a`), because both read `theme`.

## The decision

For the web client only:

- **The skin is the only appearance choice.** A skin brings its editor
  theme; its layout, shapes, fonts and colours are designed together.
- **There is no Select Theme… in the web client.**
- **One exception, Classic:** the plain look painted in whatever theme the
  editor config names. Anyone who wants nord, gruvbox or their own theme in
  the browser picks Classic, or writes a two-line user skin
  (`@extends default` + `@editor-theme <key-or-file>`).
- **The terminal editor doesn't change.** Its `theme` stays its own; the web
  client reads it (for Classic) and never writes it.

## Storage

**`web.skin` in the editor config** (`~/.config/fresh/config.json`):

```json
{ "theme": "high-contrast", "web": { "skin": "default" } }
```

- A new `WebConfig { skin: Option<String> }` section on `Config` (and
  `PartialWebConfig` for layering), documented as read by the web client
  only. Unset means `default`. It is a free string, not an enum, because
  user skins are found at run time on the workspace's host.
- `settings.get` names it (`skin` → `/web/skin`), so the client reads it with
  the other settings and writes it with `config.save`, like the keymap. Every
  client hears `settings.changed`; a page that sees a different `web.skin`
  puts that skin on (`Skins.follow`). So the choice follows the user to every
  browser and to Fresh Desktop, and a change in one window shows in the
  others.
- **`?skin=<id>` stays an escape hatch**: it overrides the config for that
  page only and is not written, so a skin that hides its own way back cannot
  lock anyone out. Picking a skin on such a page clears the override and
  writes the config as usual.
- **Project layer.** `config.save` writes to the layer that defines the
  setting, else the user's. A project could pin a skin in its
  `.fresh/config.json`; that's allowed but not advertised.
- **Settings dialog.** The schema gives it a "Web" page. `web.skin` carries
  `x-enum-from: "$skins"` (like `theme`'s `$themes`): in the web client's
  Settings the server fills it with the skins it lists (the user's own
  included), a dropdown with `default` chosen while unset; in the terminal
  editor, which lists no skins, it stays a text field.

**Migration of per-browser choices.** On load, if the config has no
`web.skin` and this browser has `fresh-web:skin2`, the client writes that
skin into the config once and uses it. With several browsers, the first one
opened after the upgrade wins, which is the best guess available.
`skin_theme` in `fresh-web:local-settings` is dropped: under this model the
skin implies its theme. A browser that had **Default** (or nothing) and a
config `theme` other than the shipped default (`high-contrast`) clearly
chose a theme, so it gets **`classic`**, keeping the colours that user
picked (`firstSkin` in `js/settings.js`, unit-tested). `slate-light`, in
the config, the browser or `?skin=`, is read as `slate` (`skinId`).

## Light and dark

**Recommendation: a pair in the header, following `prefers-color-scheme`.**

```css
@editor-theme-light light.json
@editor-theme-dark  dark.json
```

- Each value is a `.json` file in the skin's folder (theme keys
  `skin/<id>/light`, `skin/<id>/dark`) or an installed theme's key
  (`nord`, `builtin://light`, or another skin's `skin/default/light`).
  `@editor-theme` (one theme for both) still works.
- `skin.list` reports `themes: {light, dark}` (or null) beside `theme`.
  `theme` is the single theme, or the dark one of a pair, for old clients.
- The client paints the light or dark one by
  `matchMedia("(prefers-color-scheme: dark)")` and repaints when the system
  switches. `<html>` gets `ground-light` / `ground-dark` from the theme's
  background, so a skin's stylesheet can soften shadows and scrims on a
  light ground without knowing which theme it has.

Why not list each skin twice ("Slate", "Slate Light"):

- The list doubles, and half of it is wrong at any moment.
- The OS setting is the user's real light/dark preference, and Fresh
  Desktop and browsers already follow it. Following it is what modern
  editors do, and it costs the user nothing.
- One skin, one stylesheet, two themes: the light/dark differences belong in
  CSS keyed on `ground-light`, not in a second skin that `@extends` the
  first.

A user who wants light at night can still write a two-line user skin with
`@editor-theme builtin://light`. If people ask for it, a later
`web.appearance: "system" | "light" | "dark"` setting is a small addition
(one more pair lookup); it's left out until someone needs it.

Slate and Slate Light are one **Slate** skin with a pair (`dark.json`,
`light.json`; Slate Light's softer shadows are `.skin-slate.ground-light`
rules in Slate's stylesheet). The `slate-light` id is an alias the client
resolves to `slate`, so a stored `web.skin: "slate-light"` keeps working.

## What plugins see

The editor's plugins run in the web client against the same API as in the
terminal. In a browser they should see the theme the page is painted in:

- **`getConfig().theme`** in the web client is the key of the theme on
  screen (`app.themeKey`, e.g. `skin/default/dark`; `editor_plugins.js`), so
  a plugin that picks colours by theme name or passes it to `getThemeData`
  gets the page's. `setSetting("theme", …)` / `saveSetting` still write the
  terminal's theme. (The plugins' port gains `themeKey`, the same name and
  shape #4021 adds, so the two merge trivially.)
- **`getThemeData`** returns `null` on master. PR #4021 (open, branch
  `claude/export-web-client`) makes it answer from `theme.get` for
  `app.themeKey`, cached, and re-asks on `theme.changed`. That's exactly
  the skin's theme under this model, with no further change, as long as
  `app.themeKey` is the skin's theme key, which it is (it's set by
  `applyTheme`). Skin theme keys (`skin/<id>/light`) resolve through
  `theme.get` like any other.
- **Syntax colours / `getHighlights`** (#4021) resolve runs in
  `themeData(ed.themeKey())`, which is again the skin's theme. Nothing to
  change. Export (#4021) therefore renders a document in the colours the
  user sees.
- **`theme.changed`** fires on every skin change that changes the theme, and
  on a system light/dark switch.
- **The `theme_editor` plugin** ("Edit Theme") stays available. It edits
  editor themes, which still matter in the browser for Classic and for user
  skins that name one. Its "current theme" is the config's `theme`
  (`config.theme`), which is right: it edits what the terminal and Classic
  paint in. Saving a theme and making it current changes the web page only
  under Classic. A later "Make a skin from this theme" action could write the
  two-line user skin for you.
- **Select Theme… in the web client** is removed: the command
  (`theme.select`) is not registered, the View menu doesn't list it, and the
  editor's `select_theme` key opens **Select Skin…** instead, so muscle
  memory lands on the one appearance choice. The theme can still be changed
  from the Settings dialog (it's an ordinary editor setting) and by
  `fresh --cmd`; under Classic the page follows it live.

## Built-in skins and their themes

| Skin | id | Theme(s) | Notes |
|---|---|---|---|
| **Default** (new) | `default` | `skin/default/light` + `skin/default/dark` | The page's own layout, finished for a browser: hairlines mixed from the theme's ink (`color-mix`), rounded palette, menus and dialogs, soft shadows, quiet pill rows, system UI font. Its two themes are designed for it (blue accent, calm syntax). Every shade is mixed from `--bg`/`--fg`/`--accent`, so `@extends default` + another `@editor-theme` keeps the finish. |
| **Classic** (new) | `classic` | the config's `theme` | Today's Default: `style.css` with nothing on top. The only skin painted in the config's theme, and what a skin that names no theme falls back to. |
| **Compact** | `compact` | Default's pair (`skin/default/light`, `skin/default/dark`) | Dense frame; it already mixes everything from the theme, so it reuses Default's themes instead of following the config. |
| **Winamp Classic** | `winamp` | its new `theme.json` | Had none, so it fell back to the config's theme, which is how it looked broken on light themes. Now LCD green on black, amber keywords. Dark only. |
| **Bridge** | `bridge` | its `theme.json` | Unchanged. Dark only (a console). |
| **Slate** | `slate` | `skin/slate/dark` + `skin/slate/light` | Slate Light merged in; `slate-light` is an alias. |
| **System Manual** | `manual` | its `theme.json` | Unchanged. Light only (1-bit paper). |

A skin that ships only one theme is fine (Bridge, Manual): it looks the same
whatever the OS prefers. Light *and* dark are required only for the general
skins (Default, Compact, Slate).

## What "Classic" is

- Folder `app/skins/15-classic/`, header only (`@id classic`, no
  `@editor-theme*`), no rules: the page as `style.css` draws it.
- **Rule:** a skin whose resolved chain names no theme (no `@editor-theme`,
  no pair) is painted in the config's `theme`. Classic is the built-in one;
  a user skin that only restyles the frame and names no theme gets the
  same behaviour, which is the least surprising choice for it.
- It reads the theme from `settings.get` (the `theme` setting, which the
  client already has) and repaints on `settings.changed`, so changing the
  theme in the terminal (`Select Theme` there) or in Settings repaints a
  Classic page live.
- It's the only skin where Settings' **Theme** field changes the page.

## Effects

**Server**

- `skin.list`: adds `themes: {light, dark} | null`; `theme` is the single
  theme or the pair's dark one. Accepts `@editor-theme-light` /
  `@editor-theme-dark`, values as for `@editor-theme`.
- `theme.list`: lists `skin/<id>`, `skin/<id>/light`, `skin/<id>/dark` as
  "<Skin> (skin)", "<Skin> Light (skin)", "<Skin> Dark (skin)". The web client
  no longer shows this list; it stays for the Settings dialog's Theme
  dropdown and for plugins. Stage 4 could leave skin themes out of what the
  terminal is offered (they are browser-designed), which needs a flag on the
  entries.
- `theme.get`: resolves `skin/<id>/<light|dark>`; anything else after the id
  is "no theme".
- `settings.get` / `config.save`: one more setting, `skin` → `web.skin`.
  `config.save` validates it by round-tripping through `PartialConfig`, as for
  every setting.
- Config schema (`plugins/config-schema.json`, `scripts/gen_schema.sh`):
  the new `web` section; `fresh.d.ts` picks it up on regeneration.

**Web client**

- `js/skins.js`: the choice is the config's; `?skin=` override; one-time
  migration; `theme()` (pair by `prefers-color-scheme`, single theme, or the
  config's for Classic); every `apply` paints the skin's theme;
  `follow()` on `settings.changed`.
- `plugins/themes.js`: no `theme.select`, never writes `theme`;
  `theme.use` only paints. On `app.ready` it paints `fresh.skinTheme(app)`.
- `js/settings.js`: `skin_theme` gone from the browser's settings; `skin`
  added; `editorOf` never writes `theme`.
- `js/app.js`: `ground-light` / `ground-dark` on `<html>`; `reloadSettings`
  calls `skins.follow()`.
- `js/menubar.js`, `js/keymap.js`: Select Theme… gone; `select_theme` →
  `skin.select`.
- `js/editor_plugins.js`: `getConfig().theme` → `app.themeKey`.
- `js/settings.js`: `firstSkin` (the first `web.skin`) and `skinId`
  (aliases).

**Fresh Desktop** (`desktop/`)

- `src/preload.js` seeded `localStorage['fresh.webtheme'] = 'compact'`, a
  key the client stopped reading long ago (the dead "Cosmos" skin), so it
  did nothing. Removed: the new Default is right for a desktop window, and
  the choice comes from the config.
- `src/main.js` opened windows with `backgroundColor: '#1e1e1e'`; it now
  takes Default's dark or light ground by `nativeTheme.shouldUseDarkColors`,
  so the window doesn't flash dark grey before a light page.
- `backend.js`'s comment about keeping a stable origin for `localStorage`
  still holds for zoom and layout, but no longer for the skin.

**Terminal editor**: no change. `fresh -a` on the same session keeps its
`theme`; nothing in the web client writes it.

**Docs**

- `web-client/README.md`, "Themes and colours", "Skins" and "The skin
  reference": the skin is the choice, stored in `web.skin`; the light/dark
  pair; `ground-*` classes; Classic; no Select Theme…; looks in the
  reference.
- `docs/features/web-ui-skins.md` (the user docs): the same, with the
  built-in list, the config snippet and the two-line user skin.
- The config schema (`plugins/config-schema.json`), `fresh.d.ts` and
  `docs/plugins/api/types.md`: regenerated with the `web` section.

**Tests**

- New `e2e/skin-config.spec.mjs`: Default paints its own dark/light theme
  whatever the config's `theme`, repaints when the system switches; no
  Select Theme… in the View menu; a pick writes `web.skin` and leaves
  `theme`; Classic paints in the config's theme; another browser gets the
  same skin; `?skin=` overrides without writing; a browser's old choice
  migrates.
- `e2e/settings.spec.mjs`: the skin survives clearing `localStorage` (it's
  the config's now); the shared config is reset to Default for later tests.
- `e2e/skin-manual.spec.mjs`: unchanged and passing (picking a skin still
  brings its theme).
- `skins.rs` unit test: `classic` listed; Default's pair listed and
  resolvable; unknown variants refused.
- `app/test/keymap.test.mjs` (settings): `skin` round trip, `theme` never
  written.
- More in `skin-config.spec.mjs`: a config with no skin and its own theme
  starts on Classic; `?skin=slate-light` is Slate; Settings' Web page picks
  the skin from a dropdown and saves it.
- `view/settings/items.rs`: `$skins` is a dropdown of the given skins
  (`default` while unset), a text field without them. `skins.rs`: Slate's
  pair, Compact on Default's, Winamp's theme, `options`.
- `app/test/keymap.test.mjs`: `firstSkin` and `skinId`.
- **Skin reference** (`e2e/skin-reference*`): every skin is recorded in each
  of its looks as entries of the bar's list — a pair's both halves (`slate`,
  `slate:light`, by emulating `prefers-color-scheme`), a single theme's one,
  and Classic under the config theme `high-contrast` and `light`. `ground-*`
  classes are recorded and put on with the rest. `SKIN_REF_LIVE=slate`
  takes both halves (`live/slate/`, `live/slate-light/`).

## Migration plan

1. **Storage and Classic** — done. `web.skin` in the config, read/written by
   the client, `?skin=` override, one-time migration of `fresh-web:skin2`.
   Classic (today's Default). Select Theme… gone from the web client;
   `select_theme` opens Select Skin…. The client never writes `theme`.
   Header pairs and `ground-*` classes.
2. **The new Default** — done. Default with its own light/dark themes;
   Compact on Default's pair. Old Default (or none) + a theme of the user's
   own → `classic`. `getConfig().theme` = the page's theme. Fresh Desktop:
   the dead preload seed removed, the window ground matched. README and user
   docs.
3. **Every built-in skin owns its colours** — done. Winamp has a theme;
   Slate and Slate Light are one paired skin (`slate-light` alias). The skin
   reference covers pairs and Classic. `$skins` dropdown in Settings.
4. **Clean-up, after a release or two** — still to do: drop the reading of
   `fresh-web:skin2` and the `firstSkin` migration, and the `slate-light`
   alias. Optional `web.appearance: "system" | "light" | "dark"` if anyone
   asks.

## Still to do

- Stage 4's removals (they have to wait for users to have migrated).
- #4021 (`getThemeData`, `getHighlights`) is not merged; when it is, the
  plugins see the skin's theme everywhere, with no further change here.
- The Desktop app's own test (`desktop/test/e2e.mjs`, Electron) was not run
  in this environment; the change there is two lines.

## Screenshots

Taken in Chromium (1200×760, scale 1), config as shipped
(`theme: high-contrast`), from a scratch project. "Before" is master's
client. They're not committed: they live in the session's scratch folder.

| | Before (master, Default + high-contrast) | After, dark system | After, light system |
|---|---|---|---|
| Dialog (Settings) | `before-default-dialog.png` | `after-default-dark-dialog.png` | `after-default-light-dialog.png` |
| Command palette | `before-default-palette.png` | `after-default-dark-palette.png` | `after-default-light-palette.png` |
| Menu (View) | `before-default-menu.png` | `after-default-dark-menu.png` | `after-default-light-menu.png` |
| Palette, "theme" typed | `before-default-palette-theme.png` (Select Theme… listed) | `after-default-dark-palette-theme.png` (nothing) | |
| Classic + `theme: nord` | | `after-classic-nord-*.png` | |
