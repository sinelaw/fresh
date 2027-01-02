//! Pure theme types without I/O operations.
//!
//! This module contains all theme-related data structures that can be used
//! without filesystem access. This enables WASM compatibility and easier testing.

use ratatui::style::{Color, Modifier};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};

pub const THEME_DARK: &str = "dark";
pub const THEME_LIGHT: &str = "light";
pub const THEME_HIGH_CONTRAST: &str = "high-contrast";
pub const THEME_NOSTALGIA: &str = "nostalgia";
pub const THEME_DRACULA: &str = "dracula";
pub const THEME_NORD: &str = "nord";
pub const THEME_SOLARIZED_DARK: &str = "solarized-dark";
/// Theme that defers to the host terminal's palette and background
/// (uses `Default` and named ANSI colors for everything visual), so
/// fresh inherits whatever colorscheme the terminal already has.
pub const THEME_TERMINAL: &str = "terminal";

/// A builtin theme with its name, pack, and embedded JSON content.
pub struct BuiltinTheme {
    pub name: &'static str,
    /// Pack name (subdirectory path, empty for root themes)
    pub pack: &'static str,
    pub json: &'static str,
}

// Include the auto-generated BUILTIN_THEMES array from build.rs
include!(concat!(env!("OUT_DIR"), "/builtin_themes.rs"));

/// Information about an available theme.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ThemeInfo {
    /// Theme display name (e.g., "dark", "adwaita-dark")
    pub name: String,
    /// Pack name (subdirectory path, empty for root themes)
    pub pack: String,
    /// Unique key used as the registry identifier.
    ///
    /// Derivation priority:
    /// 1. Package themes: `{repository_url}#{theme_name}`
    /// 2. User-saved themes (theme editor): `file://{absolute_path}`
    /// 3. Loose user themes: `{pack}/{name}` or just `{name}` if pack is empty
    /// 4. Builtins: just the name
    pub key: String,
}

impl ThemeInfo {
    /// Create a new ThemeInfo. The key defaults to `pack/name` (or just `name`
    /// when pack is empty).
    pub fn new(name: impl Into<String>, pack: impl Into<String>) -> Self {
        let name = name.into();
        let pack = pack.into();
        let key = if pack.is_empty() {
            name.clone()
        } else {
            format!("{}/{}", pack, name)
        };
        Self { name, pack, key }
    }

    /// Create a ThemeInfo with an explicit key (e.g. a repository URL).
    pub fn with_key(
        name: impl Into<String>,
        pack: impl Into<String>,
        key: impl Into<String>,
    ) -> Self {
        Self {
            name: name.into(),
            pack: pack.into(),
            key: key.into(),
        }
    }

    /// Get display name showing pack if present
    pub fn display_name(&self) -> String {
        if self.pack.is_empty() {
            self.name.clone()
        } else {
            format!("{} ({})", self.name, self.pack)
        }
    }
}

/// Convert a ratatui Color to RGB values.
/// Returns None for Reset or Indexed colors.
pub fn color_to_rgb(color: Color) -> Option<(u8, u8, u8)> {
    match color {
        Color::Rgb(r, g, b) => Some((r, g, b)),
        Color::White => Some((255, 255, 255)),
        Color::Black => Some((0, 0, 0)),
        Color::Red => Some((205, 0, 0)),
        Color::Green => Some((0, 205, 0)),
        Color::Blue => Some((0, 0, 238)),
        Color::Yellow => Some((205, 205, 0)),
        Color::Magenta => Some((205, 0, 205)),
        Color::Cyan => Some((0, 205, 205)),
        Color::Gray => Some((229, 229, 229)),
        Color::DarkGray => Some((127, 127, 127)),
        Color::LightRed => Some((255, 0, 0)),
        Color::LightGreen => Some((0, 255, 0)),
        Color::LightBlue => Some((92, 92, 255)),
        Color::LightYellow => Some((255, 255, 0)),
        Color::LightMagenta => Some((255, 0, 255)),
        Color::LightCyan => Some((0, 255, 255)),
        Color::Reset | Color::Indexed(_) => None,
    }
}

/// Serializable color representation
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum ColorDef {
    /// RGB color as [r, g, b]
    Rgb(u8, u8, u8),
    /// Named color (e.g. `"Blue"`, any letter case) or hex (`"#rrggbb"`,
    /// `"#rgb"`)
    Named(String),
}

impl ColorDef {
    /// The color a name (any letter case) or a `#rrggbb` / `#rgb` hex string
    /// stands for, or `None` for one Fresh does not know.
    pub fn named_color(name: &str) -> Option<Color> {
        if let Some(hex) = name.strip_prefix('#') {
            return hex_color(hex);
        }
        Some(match name.to_ascii_lowercase().as_str() {
            "black" => Color::Black,
            "red" => Color::Red,
            "green" => Color::Green,
            "yellow" => Color::Yellow,
            "blue" => Color::Blue,
            "magenta" => Color::Magenta,
            "cyan" => Color::Cyan,
            "gray" => Color::Gray,
            "darkgray" => Color::DarkGray,
            "lightred" => Color::LightRed,
            "lightgreen" => Color::LightGreen,
            "lightyellow" => Color::LightYellow,
            "lightblue" => Color::LightBlue,
            "lightmagenta" => Color::LightMagenta,
            "lightcyan" => Color::LightCyan,
            "white" => Color::White,
            // Default/Reset uses the terminal's default color (preserves transparency)
            "default" | "reset" => Color::Reset,
            _ => return None,
        })
    }
}

/// The color of a hex string without its `#`: `rrggbb` or `rgb`.
fn hex_color(hex: &str) -> Option<Color> {
    if !hex.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    let digit = |i: usize| u8::from_str_radix(&hex[i..i + 1], 16).ok();
    let pair = |i: usize| u8::from_str_radix(&hex[i..i + 2], 16).ok();
    match hex.len() {
        6 => Some(Color::Rgb(pair(0)?, pair(2)?, pair(4)?)),
        3 => Some(Color::Rgb(digit(0)? * 17, digit(1)? * 17, digit(2)? * 17)),
        _ => None,
    }
}

impl From<ColorDef> for Color {
    fn from(def: ColorDef) -> Self {
        match def {
            ColorDef::Rgb(r, g, b) => Color::Rgb(r, g, b),
            // A theme file's unknown colors are dropped (with a warning) when
            // it is loaded (`Theme::from_json`); White only covers a
            // `ColorDef` built some other way.
            ColorDef::Named(name) => ColorDef::named_color(&name).unwrap_or(Color::White),
        }
    }
}

/// Serializable text-attribute modifier list.
///
/// Lets a theme specify SGR text attributes (reverse video, bold,
/// italic, underline, dim) on top of fg/bg colors. Designed for
/// terminal-adaptive themes that want to use `["reversed"]` on the
/// visual selection — the canonical pattern documented for native-
/// palette themes (vim/neovim Visual mode, helix term16, htop, less)
/// because reverse video automatically inverts the terminal's
/// current fg/bg and so adapts to both light and dark backgrounds
/// without a separate variant.
///
/// JSON form: `["reversed"]` or `["bold", "underlined"]`. Unknown
/// strings are silently dropped so a typo can't crash a render.
#[derive(Debug, Clone, Default, Serialize, Deserialize, JsonSchema)]
#[serde(transparent)]
pub struct ModifierDef(pub Vec<String>);

impl From<&ModifierDef> for Modifier {
    fn from(def: &ModifierDef) -> Self {
        let mut m = Modifier::empty();
        for s in &def.0 {
            match s.as_str() {
                "reversed" | "reverse" => m |= Modifier::REVERSED,
                "bold" => m |= Modifier::BOLD,
                "italic" => m |= Modifier::ITALIC,
                "underlined" | "underline" => m |= Modifier::UNDERLINED,
                "dim" => m |= Modifier::DIM,
                _ => {}
            }
        }
        m
    }
}

impl From<ModifierDef> for Modifier {
    fn from(def: ModifierDef) -> Self {
        Modifier::from(&def)
    }
}

impl From<Modifier> for ModifierDef {
    fn from(m: Modifier) -> Self {
        // Order matches the canonical order in the parser, so a
        // round-trip Theme -> ThemeFile -> Theme yields the same set.
        let mut out = Vec::new();
        if m.contains(Modifier::REVERSED) {
            out.push("reversed".to_string());
        }
        if m.contains(Modifier::BOLD) {
            out.push("bold".to_string());
        }
        if m.contains(Modifier::ITALIC) {
            out.push("italic".to_string());
        }
        if m.contains(Modifier::UNDERLINED) {
            out.push("underlined".to_string());
        }
        if m.contains(Modifier::DIM) {
            out.push("dim".to_string());
        }
        ModifierDef(out)
    }
}

/// A syntax color that may carry text attributes.
///
/// A theme key is either a bare color (`[156, 220, 254]` or `"Blue"`) or an
/// object bundling that color with a modifier list
/// (`{"color": [156, 220, 254], "modifier": ["bold"]}`). Bundling keeps the
/// color and its attributes in one value, so nothing has to declare a separate
/// `*_modifier` sibling key or map one to the other. A bare color carries no
/// attributes.
///
/// `Plain` must precede `Styled`: untagged deserialization tries variants in
/// order, and only an object can match `Styled`, so an array/string settles on
/// `Plain` and an object falls through to `Styled`.
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(untagged)]
pub enum StyledColorDef {
    /// A color with no text attributes.
    Plain(ColorDef),
    /// A color bundled with the text attributes to render it with.
    Styled {
        color: ColorDef,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        modifier: Option<ModifierDef>,
    },
}

impl StyledColorDef {
    /// The color component, regardless of whether attributes are present.
    pub fn color(&self) -> &ColorDef {
        match self {
            StyledColorDef::Plain(color) => color,
            StyledColorDef::Styled { color, .. } => color,
        }
    }

    /// The text attributes, or `Modifier::empty()` for a bare color.
    pub fn modifier(&self) -> Modifier {
        match self {
            StyledColorDef::Plain(_) => Modifier::empty(),
            StyledColorDef::Styled { modifier, .. } => {
                modifier.as_ref().map(Modifier::from).unwrap_or_default()
            }
        }
    }

    /// Build the serialized form from a resolved color + modifier pair,
    /// collapsing to a bare color when there are no attributes so unchanged
    /// themes round-trip to their original compact JSON.
    pub fn from_parts(color: Color, modifier: Modifier) -> Self {
        if modifier.is_empty() {
            StyledColorDef::Plain(color.into())
        } else {
            StyledColorDef::Styled {
                color: color.into(),
                modifier: Some(modifier.into()),
            }
        }
    }
}

/// Convert a named color string (e.g. "Yellow", "Red") to a ratatui Color.
/// Returns None if the string is not a recognized named color.
pub fn named_color_from_str(name: &str) -> Option<Color> {
    match name {
        "Black" => Some(Color::Black),
        "Red" => Some(Color::Red),
        "Green" => Some(Color::Green),
        "Yellow" => Some(Color::Yellow),
        "Blue" => Some(Color::Blue),
        "Magenta" => Some(Color::Magenta),
        "Cyan" => Some(Color::Cyan),
        "Gray" => Some(Color::Gray),
        "DarkGray" => Some(Color::DarkGray),
        "LightRed" => Some(Color::LightRed),
        "LightGreen" => Some(Color::LightGreen),
        "LightYellow" => Some(Color::LightYellow),
        "LightBlue" => Some(Color::LightBlue),
        "LightMagenta" => Some(Color::LightMagenta),
        "LightCyan" => Some(Color::LightCyan),
        "White" => Some(Color::White),
        "Default" | "Reset" => Some(Color::Reset),
        _ => None,
    }
}

/// Convert a ratatui `Color` into the lossless `TokenColor::Named`
/// string form used by `ViewTokenStyle` (for everything except
/// `Color::Rgb`, which uses the array variant). The corresponding
/// inverse lives on [`TokenColorExt::to_ratatui`].
pub fn token_color_named_from_ratatui(color: Color) -> &'static str {
    match color {
        Color::Black => "Black",
        Color::Red => "Red",
        Color::Green => "Green",
        Color::Yellow => "Yellow",
        Color::Blue => "Blue",
        Color::Magenta => "Magenta",
        Color::Cyan => "Cyan",
        Color::Gray => "Gray",
        Color::DarkGray => "DarkGray",
        Color::LightRed => "LightRed",
        Color::LightGreen => "LightGreen",
        Color::LightYellow => "LightYellow",
        Color::LightBlue => "LightBlue",
        Color::LightMagenta => "LightMagenta",
        Color::LightCyan => "LightCyan",
        Color::White => "White",
        Color::Reset => "Default",
        // Rgb and Indexed are handled by callers; this fn is for the
        // named-only set above.
        _ => "Default",
    }
}

/// Resolve a `TokenColor` (the lossless RGB-or-named color carried by
/// `ViewTokenStyle`) and produce a ratatui `Color` ready for the
/// renderer. Named strings try (in order) an ANSI name, then
/// `"Indexed:N"` for 256-color values, then a theme-key lookup
/// against `theme`. Unknown strings fall through to `Color::Reset`
/// so a typo in a plugin can't make text disappear.
pub trait TokenColorExt {
    fn to_ratatui(&self, theme: &Theme) -> Color;
    fn from_ratatui(color: Color) -> Option<fresh_core::api::TokenColor>;
}

impl TokenColorExt for fresh_core::api::TokenColor {
    fn to_ratatui(&self, theme: &Theme) -> Color {
        use fresh_core::api::TokenColor;
        match self {
            TokenColor::Rgb(r, g, b) => Color::Rgb(*r, *g, *b),
            TokenColor::Named(name) => {
                if let Some(c) = named_color_from_str(name) {
                    return c;
                }
                if let Some(rest) = name.strip_prefix("Indexed:") {
                    if let Ok(n) = rest.parse::<u8>() {
                        return Color::Indexed(n);
                    }
                }
                theme.resolve_theme_key(name).unwrap_or(Color::Reset)
            }
        }
    }

    fn from_ratatui(color: Color) -> Option<fresh_core::api::TokenColor> {
        use fresh_core::api::TokenColor;
        match color {
            Color::Rgb(r, g, b) => Some(TokenColor::Rgb(r, g, b)),
            Color::Indexed(n) => Some(TokenColor::Named(format!("Indexed:{n}"))),
            other => Some(TokenColor::Named(
                token_color_named_from_ratatui(other).to_string(),
            )),
        }
    }
}

impl From<Color> for ColorDef {
    fn from(color: Color) -> Self {
        match color {
            Color::Rgb(r, g, b) => ColorDef::Rgb(r, g, b),
            Color::White => ColorDef::Named("White".to_string()),
            Color::Black => ColorDef::Named("Black".to_string()),
            Color::Red => ColorDef::Named("Red".to_string()),
            Color::Green => ColorDef::Named("Green".to_string()),
            Color::Blue => ColorDef::Named("Blue".to_string()),
            Color::Yellow => ColorDef::Named("Yellow".to_string()),
            Color::Magenta => ColorDef::Named("Magenta".to_string()),
            Color::Cyan => ColorDef::Named("Cyan".to_string()),
            Color::Gray => ColorDef::Named("Gray".to_string()),
            Color::DarkGray => ColorDef::Named("DarkGray".to_string()),
            Color::LightRed => ColorDef::Named("LightRed".to_string()),
            Color::LightGreen => ColorDef::Named("LightGreen".to_string()),
            Color::LightBlue => ColorDef::Named("LightBlue".to_string()),
            Color::LightYellow => ColorDef::Named("LightYellow".to_string()),
            Color::LightMagenta => ColorDef::Named("LightMagenta".to_string()),
            Color::LightCyan => ColorDef::Named("LightCyan".to_string()),
            Color::Reset => ColorDef::Named("Default".to_string()),
            Color::Indexed(_) => {
                // Fallback for indexed colors
                if let Some((r, g, b)) = color_to_rgb(color) {
                    ColorDef::Rgb(r, g, b)
                } else {
                    ColorDef::Named("Default".to_string())
                }
            }
        }
    }
}

/// Serializable theme definition (matches JSON structure)
///
/// Every color key is optional in the file; a key the file leaves out is
/// resolved from other keys, never from a color written into the code:
///
/// 1. **`extends`**: with a base theme (`"builtin://light"`, `"dark"`, …),
///    every key the theme leaves out is the base's.
/// 2. **Standalone**: a theme without `extends` that names every *required*
///    key (see [`Theme::is_required_key`], the keys theme files have had since
///    the first theme format) stands on its own. Every other key it leaves out
///    takes the style of its fallback key ([`Theme::fallback_key`]), following
///    the chain to the first key the theme names.
/// 3. **Partial**: a theme without `extends` that leaves out a required key
///    gets an implicit base, as if it extended one: the relative luminance of
///    its `editor.bg` picks `builtin://light` or `builtin://dark`, and with no
///    `editor.bg` it extends `builtin://dark`. This keeps minimal themes that
///    override just `editor`/`syntax` working (issue #1281).
///
/// Only built-in themes are valid `extends` targets in this version. Chained
/// inheritance across user themes is intentionally out of scope here.
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct ThemeFile {
    /// Theme name
    pub name: String,
    /// Optional base theme to inherit from. Accepts `"builtin://NAME"` or a
    /// bare built-in name (e.g. `"dark"`, `"light"`, `"high-contrast"`).
    /// When set, every field this theme does not specify is taken from the
    /// base; explicit fields override the base. See [`ThemeFile`] for the
    /// full inheritance resolution order.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub extends: Option<String>,
    /// Editor area colors
    #[serde(default = "default_editor_colors")]
    pub editor: EditorColors,
    /// UI element colors (tabs, menus, status bar, etc.)
    #[serde(default = "default_ui_colors")]
    pub ui: UiColors,
    /// Search result highlighting colors
    #[serde(default = "default_search_colors")]
    pub search: SearchColors,
    /// LSP diagnostic colors (errors, warnings, etc.)
    #[serde(default = "default_diagnostic_colors")]
    pub diagnostic: DiagnosticColors,
    /// Syntax highlighting colors
    #[serde(default = "default_syntax_colors")]
    pub syntax: SyntaxColors,
    /// Which pieces of chrome are drawn at all
    #[serde(default, skip_serializing_if = "ChromeOptions::is_empty")]
    pub chrome: ChromeOptions,
    /// File-type icons: replace or recolor the built-in ones
    #[serde(default, skip_serializing_if = "FileIconsFile::is_empty")]
    pub file_icons: FileIconsFile,
}

/// One file-type icon a theme sets: its glyph, its color, or both. What an
/// entry leaves out comes from the built-in icon it replaces, so
/// `{"color": [255, 0, 0]}` recolors an icon and keeps its glyph.
#[derive(Debug, Clone, Default, Serialize, Deserialize, JsonSchema)]
pub struct FileIconDef {
    /// The glyph, usually a Nerd Font code point (`"\ue7a8"`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub glyph: Option<String>,
    /// The glyph's color.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub color: Option<ColorDef>,
}

/// File-type icons, drawn in the file explorer and on tabs while the user's
/// `editor.nerd_font_icons` is on.
///
/// Fresh has a built-in icon for common files; a theme replaces or recolors
/// any of them, and adds its own. The most specific match wins: a whole file
/// name over an extension over `default`, and at each of those the theme's
/// entry over the built-in one. A theme that `extends` another inherits the
/// entries it does not name.
#[derive(Debug, Clone, Default, Serialize, Deserialize, JsonSchema)]
pub struct FileIconsFile {
    /// By whole file name, case-insensitive: `"Cargo.toml"`, `"Dockerfile"`.
    #[serde(default, skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    // How [`FileIcons::overridden_by`] reads the keys, published so an editor
    // writes them the way they are read.
    #[schemars(extend("x-key-normalize" = "lowercase"))]
    pub by_name: std::collections::BTreeMap<String, FileIconDef>,
    /// By extension, case-insensitive, without the dot: `"rs"`, `"md"`.
    #[serde(default, skip_serializing_if = "std::collections::BTreeMap::is_empty")]
    #[schemars(extend("x-key-normalize" = "extension"))]
    pub by_extension: std::collections::BTreeMap<String, FileIconDef>,
    /// Any file nothing else matches.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub default: Option<FileIconDef>,
    /// A closed folder. Its color defaults to `ui.file_explorer_directory_fg`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub folder: Option<FileIconDef>,
    /// An open folder.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub folder_open: Option<FileIconDef>,
}

impl FileIconsFile {
    /// Whether the file names no icon.
    pub fn is_empty(&self) -> bool {
        self.by_name.is_empty()
            && self.by_extension.is_empty()
            && self.default.is_none()
            && self.folder.is_none()
            && self.folder_open.is_none()
    }
}

/// A theme's replacement for one icon, resolved: either half may be left to
/// the built-in icon.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct IconOverride {
    pub glyph: Option<String>,
    pub color: Option<Color>,
}

impl IconOverride {
    /// This with `file`'s halves over it.
    fn overridden_by(mut self, file: &FileIconDef) -> Self {
        if let Some(g) = &file.glyph {
            self.glyph = Some(g.clone());
        }
        if let Some(c) = &file.color {
            self.color = Some(c.clone().into());
        }
        self
    }

    fn to_file(&self) -> FileIconDef {
        FileIconDef {
            glyph: self.glyph.clone(),
            color: self.color.map(ColorDef::from),
        }
    }
}

/// The resolved [`FileIconsFile`]: the theme's icon overrides, keys
/// normalized (lower case; extensions without a dot). Looked up by
/// `view::file_icons`, which holds the built-in table they override.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct FileIcons {
    pub by_name: std::collections::BTreeMap<String, IconOverride>,
    pub by_extension: std::collections::BTreeMap<String, IconOverride>,
    pub default: Option<IconOverride>,
    pub folder: Option<IconOverride>,
    pub folder_open: Option<IconOverride>,
}

impl FileIcons {
    /// These overrides with the ones `file` names merged over them, entry by
    /// entry and half by half.
    pub fn overridden_by(mut self, file: &FileIconsFile) -> Self {
        fn merge(
            into: &mut std::collections::BTreeMap<String, IconOverride>,
            from: &std::collections::BTreeMap<String, FileIconDef>,
            normalize: fn(&str) -> String,
        ) {
            for (k, def) in from {
                let slot = into.entry(normalize(k)).or_default();
                *slot = std::mem::take(slot).overridden_by(def);
            }
        }
        fn one(slot: &mut Option<IconOverride>, def: &Option<FileIconDef>) {
            if let Some(def) = def {
                *slot = Some(slot.take().unwrap_or_default().overridden_by(def));
            }
        }
        merge(&mut self.by_name, &file.by_name, |k| k.to_ascii_lowercase());
        merge(&mut self.by_extension, &file.by_extension, |k| {
            k.trim_start_matches('.').to_ascii_lowercase()
        });
        one(&mut self.default, &file.default);
        one(&mut self.folder, &file.folder);
        one(&mut self.folder_open, &file.folder_open);
        self
    }

    /// The overrides, as a theme file names them.
    pub fn to_file(&self) -> FileIconsFile {
        let map = |m: &std::collections::BTreeMap<String, IconOverride>| {
            m.iter().map(|(k, v)| (k.clone(), v.to_file())).collect()
        };
        FileIconsFile {
            by_name: map(&self.by_name),
            by_extension: map(&self.by_extension),
            default: self.default.as_ref().map(IconOverride::to_file),
            folder: self.folder.as_ref().map(IconOverride::to_file),
            folder_open: self.folder_open.as_ref().map(IconOverride::to_file),
        }
    }
}

/// Generate the theme's chrome glyphs from one table: the file form (every
/// glyph optional, so a theme inherits what it leaves out), the resolved form
/// (every glyph decided) and its defaults, and the merge between them.
///
/// Each row is `name: "default", "doc"`. The defaults are the glyphs Fresh
/// has always drawn, so a theme that names none looks as it always did.
macro_rules! chrome_glyphs {
    ($( $name:ident : $default:literal, $doc:literal; )*) => {
        /// Chrome glyphs a theme file names; see [`ChromeOptions`].
        #[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
        pub struct GlyphOptions {
            $(
                #[doc = $doc]
                #[serde(default, skip_serializing_if = "Option::is_none")]
                // The default in the schema too, so an editor can show what
                // an unset glyph draws.
                #[schemars(extend("default" = $default))]
                pub $name: Option<String>,
            )*
        }

        /// Every chrome glyph, decided.
        #[derive(Debug, Clone, PartialEq, Eq)]
        pub struct Glyphs {
            $( #[doc = $doc] pub $name: String, )*
        }

        impl Default for Glyphs {
            fn default() -> Self {
                Self { $( $name: $default.to_string(), )* }
            }
        }

        impl Glyphs {
            /// These glyphs with the ones `file` names put over them.
            pub fn overridden_by(mut self, file: &GlyphOptions) -> Self {
                $( if let Some(v) = &file.$name { self.$name = v.clone(); } )*
                self
            }

            /// Every glyph, as a file names it.
            pub fn to_options(&self) -> GlyphOptions {
                GlyphOptions { $( $name: Some(self.$name.clone()), )* }
            }

            /// The glyphs that differ from `base`, as a file names them.
            pub fn diff_from(&self, base: &Glyphs) -> GlyphOptions {
                GlyphOptions {
                    $( $name: (self.$name != base.$name).then(|| self.$name.clone()), )*
                }
            }

            /// These glyphs as a right-to-left UI draws them: every one that
            /// points turned the other way (see
            /// [`fresh_core::bidi::mirror_glyph`]).
            pub fn mirrored(&self) -> Self {
                Self { $( $name: fresh_core::bidi::mirror_glyphs(&self.$name), )* }
            }
        }

        impl GlyphOptions {
            /// The glyph names a theme file may use.
            pub const KEYS: &'static [&'static str] = &[ $( stringify!($name), )* ];

            /// Whether the file names no glyph.
            pub fn is_empty(&self) -> bool {
                self == &Self::default()
            }
        }
    };
}

chrome_glyphs! {
    tab_separator: " ",
        "Between two tabs, in `ui.tab_separator_fg` on `ui.tab_separator_bg`. \
         Empty puts the tabs side by side. Default: one space";
    tab_cap_left: "",
        "Before each tab, in the tab's background color on the strip's \
         (`ui.tab_separator_bg`): with `tab_cap_right`, gives tabs a shape — \
         rounded `\u{e0b6}` `\u{e0b4}` or slanted `\u{e0ba}` `\u{e0bc}` with a \
         Nerd Font. Default: none";
    tab_cap_right: "",
        "After each tab; see `tab_cap_left`. Default: none";
    tab_close: "×",
        "A tab's close button. One cell. Default: `×`";
    tab_modified: "*",
        "After the name of a tab with unsaved changes. Default: `*`";
    split_maximize: "□",
        "A pane's maximize button, at the right end of its tab strip while \
         the window holds more than one pane. One cell. Default: `□`";
    split_restore: "⧉",
        "The same button on a maximized pane, which restores it. One cell. \
         Default: `⧉`";
    split_close: "×",
        "A pane's close button, after the maximize button with a cell of \
         air between them. One cell. Default: `×`";
    status_bar_separator: "",
        "Between two status bar items on the same background, in \
         `ui.status_separator_fg`. A `status_bar.separator` in the user's \
         config wins. Default: none";
    status_bar_section_left: "",
        "Between two left-side status bar items on different backgrounds, \
         drawn in the left one's background over the right one's — the \
         transition `\u{e0b0}` or `\u{e0b4}` make with a Nerd Font. \
         Default: none";
    status_bar_section_right: "",
        "The right side's transition, drawn in the right item's background \
         over the left one's: `\u{e0b2}` or `\u{e0b6}`. Default: none";
    status_bar_cap_left: "",
        "Before the first left item when it has a background of its own, in \
         that background over the bar's: `\u{e0b6}` rounds it. Default: none";
    status_bar_cap_right: "",
        "After the last right item when it has a background of its own: \
         `\u{e0b4}`. Default: none";
    fold_collapsed: "▸",
        "The gutter's marker on a folded block. One cell. Default: `▸`";
    fold_expanded: "▾",
        "The gutter's marker on a block that can fold. One cell. Default: `▾`";
    diagnostic_marker: "●",
        "The gutter's marker on a line with a diagnostic. One cell. \
         Default: `●`";
    folder_collapsed: ">",
        "Before a closed folder in the file explorer, while the user's \
         `file_explorer.tree_indicator_collapsed` is at its default. \
         Default: `>`";
    folder_expanded: "▼",
        "Before an open folder in the file explorer, while the user's \
         `file_explorer.tree_indicator_expanded` is at its default. \
         Default: `▼`";
    section_collapsed: "▶",
        "A collapsed sidebar section's header marker (shown while the \
         sidebar has more than one section). Default: `▶`";
    section_expanded: "▼",
        "An open sidebar section's header marker. Default: `▼`";
    panel_close: "×",
        "The close button on a sidebar section's header. One cell. \
         Default: `×`";
    panel_refresh: "⟳",
        "The file explorer header's refresh button. One cell. Default: `⟳`";
}

/// Structural options: which pieces of the editor's chrome exist, and the
/// glyphs it is drawn with.
///
/// The other sections are colors, and a color cannot give a cell back: a
/// border painted in its background's color still takes its column. These
/// say whether a piece is drawn *at all*, so a piece that is off takes no
/// cells and the content moves into the space. Pair them with the colors
/// that mark the boundary another way — `editor.line_number_bg` for the
/// gutter, `ui.file_explorer_bg` for the explorer.
///
/// Every option defaults to the look Fresh has always had. A theme that
/// `extends` another inherits the options it does not name.
///
/// **Glyphs that need a Nerd Font go in `nerd_font`.** They are used only
/// while the user's `editor.nerd_font_icons` is on, so a theme can carry
/// Powerline caps and icons and still look right on a terminal without the
/// font: there, the plain glyphs beside them are drawn.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize, JsonSchema)]
pub struct ChromeOptions {
    /// Draw the `│` column between the line numbers and the text. When
    /// false, the gutter ends in a one-cell pad instead of ` │ `, two columns
    /// narrower. Default: true
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(extend("default" = true))]
    pub gutter_separator: Option<bool>,
    /// Draw the box around the file explorer. When false, the explorer keeps
    /// its title row (title, refresh and close buttons) but loses its side
    /// walls and bottom border, and its rows use the full panel width.
    /// Default: true
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(extend("default" = true))]
    pub file_explorer_border: Option<bool>,
    /// Hide a pane's scrollbar while there is nothing to scroll: when the
    /// whole buffer fits the pane (and it is not scrolled), the bar is
    /// painted in the pane's background (`editor.bg`, or the terminal's under
    /// `editor.use_terminal_bg`) — it keeps its column, so the text does not
    /// shift when the bar appears. Default: false
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(extend("default" = false))]
    pub scrollbar_auto_hide: Option<bool>,
    /// Hide the line between two splits until the pointer is on it: at rest
    /// its cells are blank on `editor.bg`, and it shows in
    /// `ui.split_separator_hover_fg` under the pointer. It keeps its column
    /// either way, so it can still be grabbed and dragged. Default: false
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(extend("default" = false))]
    pub split_separator_auto_hide: Option<bool>,
    /// Draw vim-style `~` markers on the rows past the end of the buffer.
    /// They show only when the user's `editor.show_tilde` is also on, so a
    /// theme can turn them off but not force them on. Default: true
    #[serde(default, skip_serializing_if = "Option::is_none")]
    #[schemars(extend("default" = true))]
    pub show_tilde: Option<bool>,
    /// The glyphs (see [`GlyphOptions`]).
    #[serde(flatten)]
    pub glyphs: GlyphOptions,
    /// Glyphs used instead of the ones above while `editor.nerd_font_icons`
    /// is on. Any glyph left out here falls back to the plain one.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub nerd_font: Option<GlyphOptions>,
}

impl ChromeOptions {
    /// Whether the file names no option.
    pub fn is_empty(&self) -> bool {
        self == &Self::default()
    }

    /// The option names a theme file may use directly under `chrome`, for
    /// unknown-key warnings.
    pub fn is_key(name: &str) -> bool {
        matches!(
            name,
            "gutter_separator"
                | "file_explorer_border"
                | "scrollbar_auto_hide"
                | "split_separator_auto_hide"
                | "show_tilde"
                | "nerd_font"
        ) || GlyphOptions::KEYS.contains(&name)
    }
}

/// The resolved [`ChromeOptions`]: every option decided.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Chrome {
    pub gutter_separator: bool,
    pub file_explorer_border: bool,
    pub scrollbar_auto_hide: bool,
    pub split_separator_auto_hide: bool,
    pub show_tilde: bool,
    /// The glyphs without a Nerd Font.
    pub plain: Glyphs,
    /// The glyphs with one: `plain` with the theme's `nerd_font` over them.
    pub nerd: Glyphs,
    /// Which of the two is drawn: the user's `editor.nerd_font_icons`,
    /// settled before each frame (see [`Chrome::use_nerd_font`]).
    pub nerd_font: bool,
    /// `plain` and `nerd` mirrored, for a right-to-left UI: kept beside them
    /// so `glyphs` can hand out a reference whichever way the UI runs.
    rtl: Box<(Glyphs, Glyphs)>,
}

impl Default for Chrome {
    fn default() -> Self {
        Self {
            gutter_separator: true,
            file_explorer_border: true,
            scrollbar_auto_hide: false,
            split_separator_auto_hide: false,
            show_tilde: true,
            plain: Glyphs::default(),
            nerd: Glyphs::default(),
            nerd_font: false,
            rtl: Box::new((Glyphs::default().mirrored(), Glyphs::default().mirrored())),
        }
    }
}

impl Chrome {
    /// These options with the ones `file` names applied over them. A plain
    /// glyph the file names replaces the inherited Nerd Font one too — the
    /// file chose it — unless the file also names a Nerd Font one.
    pub fn overridden_by(self, file: &ChromeOptions) -> Self {
        let nerd = self.nerd.overridden_by(&file.glyphs);
        Self {
            gutter_separator: file.gutter_separator.unwrap_or(self.gutter_separator),
            file_explorer_border: file
                .file_explorer_border
                .unwrap_or(self.file_explorer_border),
            scrollbar_auto_hide: file.scrollbar_auto_hide.unwrap_or(self.scrollbar_auto_hide),
            split_separator_auto_hide: file
                .split_separator_auto_hide
                .unwrap_or(self.split_separator_auto_hide),
            show_tilde: file.show_tilde.unwrap_or(self.show_tilde),
            plain: self.plain.overridden_by(&file.glyphs),
            nerd: match &file.nerd_font {
                Some(n) => nerd.overridden_by(n),
                None => nerd,
            },
            nerd_font: self.nerd_font,
            rtl: self.rtl,
        }
        .with_mirrors()
    }

    /// The mirrored sets brought up to date with `plain` and `nerd`.
    fn with_mirrors(mut self) -> Self {
        self.rtl = Box::new((self.plain.mirrored(), self.nerd.mirrored()));
        self
    }

    /// The glyphs to draw.
    ///
    /// In a right-to-left UI, the pointing ones point the other way: the
    /// layout has mirrored where a cap or a section transition sits, so a
    /// rounded end or an arrow drawn as the theme wrote it would face into
    /// its own segment.
    pub fn glyphs(&self) -> &Glyphs {
        match (fresh_core::bidi::ui_rtl(), self.nerd_font) {
            (false, true) => &self.nerd,
            (false, false) => &self.plain,
            (true, true) => &self.rtl.1,
            (true, false) => &self.rtl.0,
        }
    }

    /// Draw the Nerd Font glyphs or the plain ones. Returns whether that
    /// changed anything.
    pub fn use_nerd_font(&mut self, on: bool) -> bool {
        std::mem::replace(&mut self.nerd_font, on) != on
    }
}

impl From<Chrome> for ChromeOptions {
    fn from(c: Chrome) -> Self {
        let nerd = c.nerd.diff_from(&c.plain);
        Self {
            gutter_separator: Some(c.gutter_separator),
            file_explorer_border: Some(c.file_explorer_border),
            scrollbar_auto_hide: Some(c.scrollbar_auto_hide),
            split_separator_auto_hide: Some(c.split_separator_auto_hide),
            show_tilde: Some(c.show_tilde),
            glyphs: c.plain.to_options(),
            nerd_font: (!nerd.is_empty()).then_some(nerd),
        }
    }
}

// Per-section defaults piggyback on the field-level `#[serde(default = "…")]`
// already declared on every leaf — deserializing an empty object materializes
// an all-defaults section without us having to restate every field here, and
// keeps the section default in lock-step with its field defaults.
fn default_section<T: serde::de::DeserializeOwned>(section: &'static str) -> T {
    serde_json::from_str("{}").unwrap_or_else(|e| {
        panic!(
            "theme section `{}` must be default-constructible from `{{}}` \
             (every field needs `#[serde(default = ...)]`): {}",
            section, e
        )
    })
}

fn default_editor_colors() -> EditorColors {
    default_section("editor")
}

fn default_ui_colors() -> UiColors {
    default_section("ui")
}

fn default_search_colors() -> SearchColors {
    default_section("search")
}

fn default_diagnostic_colors() -> DiagnosticColors {
    default_section("diagnostic")
}

fn default_syntax_colors() -> SyntaxColors {
    default_section("syntax")
}

/// Editor area colors
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct EditorColors {
    /// Editor background color
    #[serde(default)]
    pub bg: Option<StyledColorDef>,
    /// Default text color
    #[serde(default)]
    pub fg: Option<StyledColorDef>,
    /// Cursor color
    #[serde(default)]
    pub cursor: Option<StyledColorDef>,
    /// Cursor color in unfocused splits
    #[serde(default)]
    pub inactive_cursor: Option<StyledColorDef>,
    /// Selected text background
    #[serde(default)]
    pub selection_bg: Option<StyledColorDef>,
    /// Optional text-attribute modifiers (e.g. `["reversed"]`) layered
    /// on top of `selection_bg`. Themes that want a terminal-adaptive
    /// visual selection (the canonical pattern for native-palette
    /// themes — vim/neovim Visual, helix term16, htop, less) set
    /// `["reversed"]` here; the renderer ORs `Modifier::REVERSED` into
    /// the selected cells, which works on any terminal because it
    /// inverts whatever fg/bg the terminal already uses.
    ///
    /// The same as bundling the attributes with `selection_bg`
    /// (`{"color": …, "modifier": […]}`), the form every other key uses;
    /// when a theme gives both, this key wins.
    #[serde(default)]
    pub selection_modifier: Option<ModifierDef>,
    /// Background of the line containing cursor
    #[serde(default)]
    pub current_line_bg: Option<StyledColorDef>,
    /// Line number text color
    #[serde(default)]
    pub line_number_fg: Option<StyledColorDef>,
    /// Line number gutter background. Falls back to `bg`, so the gutter
    /// reads as part of the editor surface unless a theme names a shade.
    #[serde(default)]
    pub line_number_bg: Option<StyledColorDef>,
    /// Line number of the line holding the cursor. Bundle attributes to
    /// style it (`{"color": [255, 200, 0], "modifier": ["bold"]}`). When
    /// omitted, the cursor's line number keeps the default look: dim like
    /// the others with absolute numbers, `fg` with relative numbers.
    #[serde(default)]
    pub current_line_number_fg: Option<StyledColorDef>,
    /// The vertical line between the gutter and the text. Falls back to
    /// `line_number_fg`. To remove the line (and its column), set
    /// `chrome.gutter_separator` to false.
    #[serde(default)]
    pub gutter_separator_fg: Option<StyledColorDef>,
    /// Diff added line background
    #[serde(default)]
    pub diff_add_bg: Option<StyledColorDef>,
    /// Diff removed line background
    #[serde(default)]
    pub diff_remove_bg: Option<StyledColorDef>,
    /// Diff added word-level highlight background (optional override)
    /// When not set, computed by brightening diff_add_bg
    #[serde(default)]
    pub diff_add_highlight_bg: Option<StyledColorDef>,
    /// Diff removed word-level highlight background (optional override)
    /// When not set, computed by brightening diff_remove_bg
    #[serde(default)]
    pub diff_remove_highlight_bg: Option<StyledColorDef>,
    /// Diff modified line background
    #[serde(default)]
    pub diff_modify_bg: Option<StyledColorDef>,
    /// Background of our side of a version-control conflict (between
    /// `<<<<<<<` and the next marker). Neutral rather than a diff's green or
    /// red: neither side is the right one. Falls back to
    /// `diagnostic.info_bg`.
    #[serde(default)]
    pub conflict_ours_bg: Option<StyledColorDef>,
    /// Background of the common ancestor's side of a conflict (between
    /// `|||||||` and `=======`). Falls back to `editor.current_line_bg`.
    #[serde(default)]
    pub conflict_base_bg: Option<StyledColorDef>,
    /// Background of their side of a conflict (between `=======` and
    /// `>>>>>>>`). Falls back to `diagnostic.hint_bg`.
    #[serde(default)]
    pub conflict_theirs_bg: Option<StyledColorDef>,
    /// Fallback fg for cells whose existing fg matches `diff_add_bg`
    /// (e.g. ANSI Green-on-Green). Only applied on collision; other
    /// tokens keep their syntax colour.
    #[serde(default)]
    pub diff_add_collision_fg: Option<StyledColorDef>,
    /// Collision-only fallback fg for `diff_remove_bg`.
    #[serde(default)]
    pub diff_remove_collision_fg: Option<StyledColorDef>,
    /// Collision-only fallback fg for `diff_modify_bg`.
    #[serde(default)]
    pub diff_modify_collision_fg: Option<StyledColorDef>,
    /// Vertical ruler background color
    #[serde(default)]
    pub ruler_bg: Option<StyledColorDef>,
    /// Indentation guide foreground color. When omitted, inherits
    /// `whitespace_indicator_fg` so guides remain subtle in both dark and
    /// light themes while still allowing a dedicated override.
    #[serde(default)]
    pub indentation_guide_fg: Option<StyledColorDef>,
    /// Rainbow indentation-guide color (nesting level 1)
    #[serde(default)]
    pub indent_rainbow_1: Option<StyledColorDef>,
    /// Rainbow indentation-guide color (nesting level 2)
    #[serde(default)]
    pub indent_rainbow_2: Option<StyledColorDef>,
    /// Rainbow indentation-guide color (nesting level 3)
    #[serde(default)]
    pub indent_rainbow_3: Option<StyledColorDef>,
    /// Rainbow indentation-guide color (nesting level 4)
    #[serde(default)]
    pub indent_rainbow_4: Option<StyledColorDef>,
    /// Rainbow indentation-guide color (nesting level 5)
    #[serde(default)]
    pub indent_rainbow_5: Option<StyledColorDef>,
    /// Rainbow indentation-guide color (nesting level 6)
    #[serde(default)]
    pub indent_rainbow_6: Option<StyledColorDef>,
    /// Whitespace indicator foreground color (for tab arrows and space dots)
    #[serde(default)]
    pub whitespace_indicator_fg: Option<StyledColorDef>,
    /// Whitespace indicator foreground color *inside a selection*. Selected
    /// cells keep their own foreground, so the plain
    /// `whitespace_indicator_fg` — picked to sit on the editor background —
    /// is often invisible on `selection_bg` (several themes use the very
    /// same color for both). When omitted, this is derived from
    /// `selection_bg` by shifting it toward contrast: legible against the
    /// selection, still clearly dimmer than the selected text.
    #[serde(default)]
    pub whitespace_indicator_selected_fg: Option<StyledColorDef>,
    /// Bracket match highlight color (used when rainbow is disabled)
    #[serde(default)]
    pub bracket_match_fg: Option<StyledColorDef>,
    /// Text attributes that mark the matched bracket pair when rainbow
    /// brackets are on. The pair keeps its depth color there, so the match
    /// is shown by these attributes instead. Default `["bold", "underlined"]`.
    #[serde(default = "default_bracket_rainbow_match_modifier")]
    pub bracket_rainbow_match_modifier: ModifierDef,
    /// Rainbow bracket color (nesting level 1)
    #[serde(default)]
    pub bracket_rainbow_1: Option<StyledColorDef>,
    /// Rainbow bracket color (nesting level 2)
    #[serde(default)]
    pub bracket_rainbow_2: Option<StyledColorDef>,
    /// Rainbow bracket color (nesting level 3)
    #[serde(default)]
    pub bracket_rainbow_3: Option<StyledColorDef>,
    /// Rainbow bracket color (nesting level 4)
    #[serde(default)]
    pub bracket_rainbow_4: Option<StyledColorDef>,
    /// Rainbow bracket color (nesting level 5)
    #[serde(default)]
    pub bracket_rainbow_5: Option<StyledColorDef>,
    /// Rainbow bracket color (nesting level 6)
    #[serde(default)]
    pub bracket_rainbow_6: Option<StyledColorDef>,
    /// Background color for lines after end-of-file (optional override).
    /// When not set, post-EOF rows keep the theme's editor `bg`, so the
    /// space below a short buffer reads as part of the same surface as the
    /// text. Themes that want the post-EOF area called out (issue #779) can
    /// name a shade here; `~` markers (`editor.show_tilde`) mark the end of
    /// the buffer either way.
    #[serde(default)]
    pub after_eof_bg: Option<StyledColorDef>,
}

fn default_bracket_rainbow_match_modifier() -> ModifierDef {
    ModifierDef::from(Modifier::BOLD | Modifier::UNDERLINED)
}

/// UI element colors (tabs, menus, status bar, etc.)
///
/// Naming convention: every `*_bg` key that has text drawn on top of
/// it MUST have a matching `*_fg` key, and renderers must pair them
/// (never borrow a foreground from an unrelated surface — doing so is
/// how text ends up invisible when a theme's borrowed fg matches the
/// real bg). `popup_text_fg` is the foreground for `popup_bg` (kept
/// under its historical name with a `popup_fg` serde alias).
///
/// `*_bg` keys WITHOUT a matching `*_fg` are intentional — they don't
/// draw their own text and inherit the surrounding foreground:
///   - lines / borders / separators: `tab_separator_bg`,
///     `popup_border_fg`, `menu_border_fg`, `menu_separator_fg`,
///     `split_separator_fg`, `scrollbar_*`, `tab_drop_zone_border`
///   - selection / hover / highlight tints layered over a surface that
///     keeps its base fg: `*_selection_bg`, `*_hover_bg`,
///     `suggestion_selected_bg`, `text_input_selection_bg`,
///     `semantic_highlight_bg`, `compose_margin_bg`, `inline_code_bg`
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct UiColors {
    /// Active tab text color
    #[serde(default)]
    pub tab_active_fg: Option<StyledColorDef>,
    /// Active tab background color
    #[serde(default)]
    pub tab_active_bg: Option<StyledColorDef>,
    /// Inactive tab text color
    #[serde(default)]
    pub tab_inactive_fg: Option<StyledColorDef>,
    /// Inactive tab background color
    #[serde(default)]
    pub tab_inactive_bg: Option<StyledColorDef>,
    /// Tab bar separator color
    #[serde(default)]
    pub tab_separator_bg: Option<StyledColorDef>,
    /// Color of the `chrome.tab_separator` text between tabs. Falls back to
    /// `tab_inactive_fg`.
    #[serde(default)]
    pub tab_separator_fg: Option<StyledColorDef>,
    /// Tab close button hover color
    #[serde(default)]
    pub tab_close_hover_fg: Option<StyledColorDef>,
    /// Tab hover background color
    #[serde(default)]
    pub tab_hover_bg: Option<StyledColorDef>,
    /// Menu bar background
    #[serde(default)]
    pub menu_bg: Option<StyledColorDef>,
    /// Menu bar text color
    #[serde(default)]
    pub menu_fg: Option<StyledColorDef>,
    /// Active menu item background
    #[serde(default)]
    pub menu_active_bg: Option<StyledColorDef>,
    /// Active menu item text color
    #[serde(default)]
    pub menu_active_fg: Option<StyledColorDef>,
    /// Dropdown menu background
    #[serde(default)]
    pub menu_dropdown_bg: Option<StyledColorDef>,
    /// Dropdown menu text color
    #[serde(default)]
    pub menu_dropdown_fg: Option<StyledColorDef>,
    /// Highlighted menu item background
    #[serde(default)]
    pub menu_highlight_bg: Option<StyledColorDef>,
    /// Highlighted menu item text color
    #[serde(default)]
    pub menu_highlight_fg: Option<StyledColorDef>,
    /// Menu border color
    #[serde(default)]
    pub menu_border_fg: Option<StyledColorDef>,
    /// Menu separator line color
    #[serde(default)]
    pub menu_separator_fg: Option<StyledColorDef>,
    /// Menu item hover background
    #[serde(default)]
    pub menu_hover_bg: Option<StyledColorDef>,
    /// Menu item hover text color
    #[serde(default)]
    pub menu_hover_fg: Option<StyledColorDef>,
    /// Disabled menu item text color
    #[serde(default)]
    pub menu_disabled_fg: Option<StyledColorDef>,
    /// Disabled menu item background
    #[serde(default)]
    pub menu_disabled_bg: Option<StyledColorDef>,
    /// Status bar text color
    #[serde(default)]
    pub status_bar_fg: Option<StyledColorDef>,
    /// Status bar background color
    #[serde(default)]
    pub status_bar_bg: Option<StyledColorDef>,
    /// Command palette shortcut hint text color in status bar (falls back to status_bar_fg)
    #[serde(default)]
    pub status_palette_fg: Option<StyledColorDef>,
    /// Command palette shortcut hint background in status bar (falls back to status_bar_bg)
    #[serde(default)]
    pub status_palette_bg: Option<StyledColorDef>,
    /// The outermost status bar item on each side (lualine's sections a and
    /// z): its text. Falls back to `status_bar_fg`.
    #[serde(default)]
    pub status_outer_fg: Option<StyledColorDef>,
    /// The outermost item's background. Falls back to `status_bar_bg`.
    /// Items with colors of their own (warnings, LSP, the palette hint) keep
    /// them.
    #[serde(default)]
    pub status_outer_bg: Option<StyledColorDef>,
    /// The next item in on each side (lualine's b and y): its text. Falls
    /// back to `status_bar_fg`.
    #[serde(default)]
    pub status_inner_fg: Option<StyledColorDef>,
    /// The next item in: its background. Falls back to `status_bar_bg`.
    #[serde(default)]
    pub status_inner_bg: Option<StyledColorDef>,
    /// Status bar separator glyph text color (falls back to status_bar_fg)
    #[serde(default)]
    pub status_separator_fg: Option<StyledColorDef>,
    /// Status bar separator glyph background (falls back to status_bar_bg)
    #[serde(default)]
    pub status_separator_bg: Option<StyledColorDef>,
    /// Status bar LSP indicator text color when LSP is running (falls back to status_bar_fg)
    #[serde(default)]
    pub status_lsp_on_fg: Option<StyledColorDef>,
    /// Status bar LSP indicator background when LSP is running (falls back to status_bar_bg)
    #[serde(default)]
    pub status_lsp_on_bg: Option<StyledColorDef>,
    /// Status bar LSP indicator text color when LSP options are available
    /// to act on (configured-but-not-running). Drawn prominently to signal
    /// "click here to enable". Falls back to `status_warning_indicator_fg`.
    #[serde(default)]
    pub status_lsp_actionable_fg: Option<StyledColorDef>,
    /// Status bar LSP indicator background when LSP options are available
    /// to act on. Falls back to `status_warning_indicator_bg`.
    #[serde(default)]
    pub status_lsp_actionable_bg: Option<StyledColorDef>,
    /// Command prompt text color
    #[serde(default)]
    pub prompt_fg: Option<StyledColorDef>,
    /// Command prompt background
    #[serde(default)]
    pub prompt_bg: Option<StyledColorDef>,
    /// Prompt selected text color
    #[serde(default)]
    pub prompt_selection_fg: Option<StyledColorDef>,
    /// Prompt selection background
    #[serde(default)]
    pub prompt_selection_bg: Option<StyledColorDef>,
    /// Popup window border color
    #[serde(default)]
    pub popup_border_fg: Option<StyledColorDef>,
    /// Popup window background
    #[serde(default)]
    pub popup_bg: Option<StyledColorDef>,
    /// Popup selected item background
    #[serde(default)]
    pub popup_selection_bg: Option<StyledColorDef>,
    /// Selection background inside a widget Text input. Reads
    /// against `prompt_bg`, so it needs higher contrast against
    /// that tint than `editor.selection_bg` (which targets the
    /// editor surface). Defaults to the same `popup_selection_bg`
    /// blue used everywhere "selected item inside a chrome
    /// surface" is shown — same key the prompt selection uses, so
    /// the cue reads consistently across selection UIs.
    #[serde(default)]
    pub text_input_selection_bg: Option<StyledColorDef>,
    /// Popup selected item text color
    #[serde(default)]
    pub popup_selection_fg: Option<StyledColorDef>,
    /// Popup window text color. Per the `*_bg`/`*_fg` convention this
    /// is the foreground for `popup_bg`; `popup_fg` is accepted as an
    /// alias so theme JSON can use the convention-consistent name.
    #[serde(default, alias = "popup_fg")]
    pub popup_text_fg: Option<StyledColorDef>,
    /// Autocomplete suggestion background
    #[serde(default)]
    pub suggestion_bg: Option<StyledColorDef>,
    /// Text color for content drawn on `suggestion_bg` (autocomplete
    /// items, the overlay-prompt title/input field). Falls back to
    /// `popup_text_fg` so existing themes need no change.
    #[serde(default)]
    pub suggestion_fg: Option<StyledColorDef>,
    /// Selected suggestion background
    #[serde(default)]
    pub suggestion_selected_bg: Option<StyledColorDef>,
    /// Help panel background
    #[serde(default)]
    pub help_bg: Option<StyledColorDef>,
    /// Help panel text color
    #[serde(default)]
    pub help_fg: Option<StyledColorDef>,
    /// Help keybinding text color
    #[serde(default)]
    pub help_key_fg: Option<StyledColorDef>,
    /// Help panel separator color
    #[serde(default)]
    pub help_separator_fg: Option<StyledColorDef>,
    /// Help indicator text color
    #[serde(default)]
    pub help_indicator_fg: Option<StyledColorDef>,
    /// Help indicator background
    #[serde(default)]
    pub help_indicator_bg: Option<StyledColorDef>,
    /// Inline code block background
    #[serde(default)]
    pub inline_code_bg: Option<StyledColorDef>,
    /// Split pane separator color
    #[serde(default)]
    pub split_separator_fg: Option<StyledColorDef>,
    /// Split separator hover color
    #[serde(default)]
    pub split_separator_hover_fg: Option<StyledColorDef>,
    /// Scrollbar track color
    #[serde(default)]
    pub scrollbar_track_fg: Option<StyledColorDef>,
    /// Scrollbar thumb color
    #[serde(default)]
    pub scrollbar_thumb_fg: Option<StyledColorDef>,
    /// Scrollbar track hover color
    #[serde(default)]
    pub scrollbar_track_hover_fg: Option<StyledColorDef>,
    /// Scrollbar thumb hover color
    #[serde(default)]
    pub scrollbar_thumb_hover_fg: Option<StyledColorDef>,
    /// Compose mode margin background
    #[serde(default)]
    pub compose_margin_bg: Option<StyledColorDef>,
    /// Text color of a git-blame block header band. Falls back to
    /// `ui.menu_fg` — see `blame_header_bg` for why that pair.
    #[serde(default)]
    pub blame_header_fg: Option<StyledColorDef>,
    /// Background of a git-blame block header band. Falls back to
    /// `ui.menu_bg` (and the text to its `ui.menu_fg`): a menu is the
    /// closest thing a theme already names to what a blame header is — a
    /// chrome band carrying its own text over the editor — so an
    /// unspecified header borrows a surface a theme has already made
    /// legible rather than a color computed from another one.
    ///
    /// Every shipped theme names both keys explicitly (a test enforces it),
    /// so this fallback only ever serves user themes. It is exact, not
    /// derived: a theme whose menu shares the editor background hands the
    /// header that background too, and the fix is for it to name the keys.
    ///
    /// The band used to borrow `ui.status_bar_bg`, which several themes set
    /// to their editor background (`dark` sets exactly it; `high-contrast`
    /// pairs `[20, 20, 20]` with a black editor) — so the header that is
    /// meant to separate one commit's block from the next drew on an
    /// effectively invisible background.
    #[serde(default)]
    pub blame_header_bg: Option<StyledColorDef>,
    /// Occurrence highlight (word under cursor, or the selected text)
    #[serde(default)]
    pub semantic_highlight_bg: Option<StyledColorDef>,
    /// Optional text-attribute modifiers (e.g. `["bold"]` or
    /// `["reversed"]`) layered on top of `semantic_highlight_bg`.
    /// Per the canonical native-palette pattern, current-word
    /// highlights are often shown via `Bold` (so the word stands
    /// out against other variables without altering its color slot)
    /// or `Reversed`. See `EditorColors::selection_modifier`.
    ///
    /// The same as bundling the attributes with `semantic_highlight_bg`
    /// (`{"color": …, "modifier": […]}`), the form every other key uses;
    /// when a theme gives both, this key wins.
    #[serde(default)]
    pub semantic_highlight_modifier: Option<ModifierDef>,
    /// Code tour step band background
    #[serde(default)]
    pub tour_step_bg: Option<StyledColorDef>,
    /// Embedded terminal background (use Default for transparency)
    #[serde(default)]
    pub terminal_bg: Option<StyledColorDef>,
    /// Embedded terminal default text color
    #[serde(default)]
    pub terminal_fg: Option<StyledColorDef>,
    /// The embedded terminal's black: ANSI color 0 of the 16 its programs
    /// print (`ls --color`, git, prompts). Each of the 16 left unset is the
    /// one of the terminal Fresh runs in.
    #[serde(default)]
    pub terminal_ansi_black: Option<StyledColorDef>,
    /// The embedded terminal's red (ANSI color 1)
    #[serde(default)]
    pub terminal_ansi_red: Option<StyledColorDef>,
    /// The embedded terminal's green (ANSI color 2)
    #[serde(default)]
    pub terminal_ansi_green: Option<StyledColorDef>,
    /// The embedded terminal's yellow (ANSI color 3)
    #[serde(default)]
    pub terminal_ansi_yellow: Option<StyledColorDef>,
    /// The embedded terminal's blue (ANSI color 4)
    #[serde(default)]
    pub terminal_ansi_blue: Option<StyledColorDef>,
    /// The embedded terminal's magenta (ANSI color 5)
    #[serde(default)]
    pub terminal_ansi_magenta: Option<StyledColorDef>,
    /// The embedded terminal's cyan (ANSI color 6)
    #[serde(default)]
    pub terminal_ansi_cyan: Option<StyledColorDef>,
    /// The embedded terminal's white (ANSI color 7)
    #[serde(default)]
    pub terminal_ansi_white: Option<StyledColorDef>,
    /// The embedded terminal's bright black (ANSI color 8)
    #[serde(default)]
    pub terminal_ansi_bright_black: Option<StyledColorDef>,
    /// The embedded terminal's bright red (ANSI color 9)
    #[serde(default)]
    pub terminal_ansi_bright_red: Option<StyledColorDef>,
    /// The embedded terminal's bright green (ANSI color 10)
    #[serde(default)]
    pub terminal_ansi_bright_green: Option<StyledColorDef>,
    /// The embedded terminal's bright yellow (ANSI color 11)
    #[serde(default)]
    pub terminal_ansi_bright_yellow: Option<StyledColorDef>,
    /// The embedded terminal's bright blue (ANSI color 12)
    #[serde(default)]
    pub terminal_ansi_bright_blue: Option<StyledColorDef>,
    /// The embedded terminal's bright magenta (ANSI color 13)
    #[serde(default)]
    pub terminal_ansi_bright_magenta: Option<StyledColorDef>,
    /// The embedded terminal's bright cyan (ANSI color 14)
    #[serde(default)]
    pub terminal_ansi_bright_cyan: Option<StyledColorDef>,
    /// The embedded terminal's bright white (ANSI color 15)
    #[serde(default)]
    pub terminal_ansi_bright_white: Option<StyledColorDef>,
    /// Warning indicator background in status bar
    #[serde(default)]
    pub status_warning_indicator_bg: Option<StyledColorDef>,
    /// Warning indicator text color in status bar
    #[serde(default)]
    pub status_warning_indicator_fg: Option<StyledColorDef>,
    /// Error indicator background in status bar
    #[serde(default)]
    pub status_error_indicator_bg: Option<StyledColorDef>,
    /// Error indicator text color in status bar
    #[serde(default)]
    pub status_error_indicator_fg: Option<StyledColorDef>,
    /// Warning indicator hover background
    #[serde(default)]
    pub status_warning_indicator_hover_bg: Option<StyledColorDef>,
    /// Warning indicator hover text color
    #[serde(default)]
    pub status_warning_indicator_hover_fg: Option<StyledColorDef>,
    /// Error indicator hover background
    #[serde(default)]
    pub status_error_indicator_hover_bg: Option<StyledColorDef>,
    /// Error indicator hover text color
    #[serde(default)]
    pub status_error_indicator_hover_fg: Option<StyledColorDef>,
    /// Tab drop zone background during drag
    #[serde(default)]
    pub tab_drop_zone_bg: Option<StyledColorDef>,
    /// Tab drop zone border during drag
    #[serde(default)]
    pub tab_drop_zone_border: Option<StyledColorDef>,
    /// A list row a drag would drop into (the Orchestrator dock's target
    /// folder). Must read apart from the selection and hover bands, which
    /// are on screen at the same time.
    #[serde(default)]
    pub list_drop_target_bg: Option<StyledColorDef>,
    /// Settings UI selected item background
    #[serde(default)]
    pub settings_selected_bg: Option<StyledColorDef>,
    /// Settings UI selected item foreground (text on selected background)
    #[serde(default)]
    pub settings_selected_fg: Option<StyledColorDef>,
    /// File status: added file color in file explorer (falls back to diagnostic.info_fg)
    #[serde(default)]
    pub file_status_added_fg: Option<StyledColorDef>,
    /// File status: modified file color in file explorer (falls back to diagnostic.warning_fg)
    #[serde(default)]
    pub file_status_modified_fg: Option<StyledColorDef>,
    /// File status: deleted file color in file explorer (falls back to diagnostic.error_fg)
    #[serde(default)]
    pub file_status_deleted_fg: Option<StyledColorDef>,
    /// File status: renamed file color in file explorer (falls back to diagnostic.info_fg)
    #[serde(default)]
    pub file_status_renamed_fg: Option<StyledColorDef>,
    /// File status: untracked file color in file explorer (falls back to diagnostic.hint_fg)
    #[serde(default)]
    pub file_status_untracked_fg: Option<StyledColorDef>,
    /// File status: conflicted file color in file explorer (falls back to diagnostic.error_fg)
    #[serde(default)]
    pub file_status_conflicted_fg: Option<StyledColorDef>,
    /// The ground of the file explorer's sticky-parent band: the expanded
    /// ancestors the list holds above the run. Falls back to
    /// `editor.current_line_bg`, but built-in themes set it apart from both
    /// the panel and the unfocused cursor, so a pinned row and a cursor on a
    /// pinned row do not read as the same thing.
    #[serde(default)]
    pub file_explorer_pinned_bg: Option<StyledColorDef>,
    /// Name color of an ordinary directory in the file explorer. Falls back
    /// to `syntax.keyword`, so a theme can give folders a neutral color
    /// without also recoloring code keywords.
    #[serde(default)]
    pub file_explorer_directory_fg: Option<StyledColorDef>,
    /// Heading text in the Orchestrator dock: Pinned, the By date headings
    /// and folder names. Falls back to `editor.line_number_fg`, so headings
    /// sit back as the gutter does and leave the workspace names to carry
    /// the eye.
    #[serde(default)]
    pub dock_heading_fg: Option<StyledColorDef>,
    /// Background of the file explorer panel: its rows, title row and
    /// border. Falls back to `editor.bg`.
    #[serde(default)]
    pub file_explorer_bg: Option<StyledColorDef>,
    /// Default text color in the file explorer (file names). Falls back to
    /// `editor.fg`.
    #[serde(default)]
    pub file_explorer_fg: Option<StyledColorDef>,
    /// The file explorer's border while the explorer is not focused. Falls
    /// back to `ui.split_separator_fg`. To remove the border (and the cells
    /// it takes), set `chrome.file_explorer_border` to false.
    #[serde(default)]
    pub file_explorer_border_fg: Option<StyledColorDef>,
    /// The file explorer's border while the explorer has focus. Falls back
    /// to `editor.cursor`.
    #[serde(default)]
    pub file_explorer_border_focused_fg: Option<StyledColorDef>,
    /// Expand/collapse arrows (`>` / `▼`) in front of folders in the file
    /// explorer. Falls back to `diagnostic.warning_fg`.
    #[serde(default)]
    pub file_explorer_indicator_fg: Option<StyledColorDef>,
    /// Name of the file the active tab shows, where the file explorer marks
    /// it (the web client's explorer). Falls back to `editor.cursor`, which
    /// every theme makes stand out on the editor's ground.
    #[serde(default)]
    pub file_explorer_current_fg: Option<StyledColorDef>,
    /// One color for every file-type icon (drawn while `editor.nerd_font_icons`
    /// is on). Unset, each kind of file keeps its own color.
    #[serde(default)]
    pub file_icon_fg: Option<StyledColorDef>,
}

/// Search result highlighting colors
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct SearchColors {
    /// Search match background color
    #[serde(default)]
    pub match_bg: Option<StyledColorDef>,
    /// Search match text color
    #[serde(default)]
    pub match_fg: Option<StyledColorDef>,
    /// Background of the *current* search match: the one Find Next / Find
    /// Previous just landed on, or the one Query Replace is asking about.
    /// Should stand out from `match_bg` so the current match is obvious
    /// among the other highlighted matches.
    #[serde(default)]
    pub current_match_bg: Option<StyledColorDef>,
    /// Text color of the current search match, optionally bundled with text
    /// attributes (`{"color": [255, 255, 255], "modifier": ["bold"]}`).
    #[serde(default)]
    pub current_match_fg: Option<StyledColorDef>,
    /// Background color for jump labels (e.g. flash plugin labels).
    /// Should be visually distinct from `match_bg` so labels stand
    /// out against highlighted matches.  Default: bright magenta.
    #[serde(default)]
    pub label_bg: Option<StyledColorDef>,
    /// Foreground color for jump labels.  Should be high contrast
    /// against `label_bg` so the single label letter is unambiguous
    /// even on small terminal cells.  Default: white.
    #[serde(default)]
    pub label_fg: Option<StyledColorDef>,
}

// Mirrors flash.nvim's default FlashLabel (links to Substitute, which
// is a magenta-family colour in most colorschemes).  The pairing is
// chosen so labels pop visually distinct from `search.match_bg`
// (typically yellow / orange).

/// LSP diagnostic colors (errors, warnings, etc.)
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct DiagnosticColors {
    /// Error message text color
    #[serde(default)]
    pub error_fg: Option<StyledColorDef>,
    /// Error highlight background
    #[serde(default)]
    pub error_bg: Option<StyledColorDef>,
    /// Warning message text color
    #[serde(default)]
    pub warning_fg: Option<StyledColorDef>,
    /// Warning highlight background
    #[serde(default)]
    pub warning_bg: Option<StyledColorDef>,
    /// Info message text color
    #[serde(default)]
    pub info_fg: Option<StyledColorDef>,
    /// Info highlight background
    #[serde(default)]
    pub info_bg: Option<StyledColorDef>,
    /// Hint message text color
    #[serde(default)]
    pub hint_fg: Option<StyledColorDef>,
    /// Hint highlight background
    #[serde(default)]
    pub hint_bg: Option<StyledColorDef>,
}

/// Syntax highlighting colors.
///
/// Each field is a [`StyledColorDef`]: a bare color, or a color bundled with
/// the text attributes to render it with. The bundle keeps a category's color
/// and its attributes in one value — no parallel `*_modifier` keys.
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
pub struct SyntaxColors {
    /// Language keywords (if, for, fn, etc.)
    #[serde(default)]
    pub keyword: Option<StyledColorDef>,
    /// String literals
    #[serde(default)]
    pub string: Option<StyledColorDef>,
    /// Code comments
    #[serde(default)]
    pub comment: Option<StyledColorDef>,
    /// Function names
    #[serde(default)]
    pub function: Option<StyledColorDef>,
    /// Type names
    #[serde(rename = "type", default)]
    pub type_: Option<StyledColorDef>,
    /// Variable names
    #[serde(default)]
    pub variable: Option<StyledColorDef>,
    /// Built-in language variables (self, this, super, etc.)
    #[serde(default)]
    pub variable_builtin: Option<StyledColorDef>,
    /// Constants and literals
    #[serde(default)]
    pub constant: Option<StyledColorDef>,
    /// Operators (+, -, =, etc.)
    #[serde(default)]
    pub operator: Option<StyledColorDef>,
    /// Punctuation brackets ({, }, (, ), [, ])
    #[serde(default)]
    pub punctuation_bracket: Option<StyledColorDef>,
    /// Punctuation delimiters (;, ,, .)
    #[serde(default)]
    pub punctuation_delimiter: Option<StyledColorDef>,
    /// Numeric and boolean literals (`42`, `0xff`, `true`). Falls back to
    /// `constant`.
    #[serde(default)]
    pub number: Option<StyledColorDef>,
    /// Object properties, fields and keys (`obj.prop`, `{ key: … }`, JSON
    /// keys, HTML tags). Falls back to `variable`.
    #[serde(default)]
    pub property: Option<StyledColorDef>,
    /// Attributes, decorators and annotations (`#[derive]`, `@Component`,
    /// HTML attributes). Falls back to `constant`.
    #[serde(default)]
    pub attribute: Option<StyledColorDef>,
}

/// Comprehensive theme structure with all UI colors
#[derive(Debug, Clone)]
pub struct Theme {
    /// Theme name (e.g., "dark", "light", "high-contrast")
    pub name: String,

    // Editor colors
    pub editor_bg: Color,
    pub editor_fg: Color,
    pub cursor: Color,
    pub inactive_cursor: Color,
    pub selection_bg: Color,
    /// SGR text attributes layered onto selected cells. Empty for the
    /// built-in themes. A user theme may set `Modifier::REVERSED` so the
    /// selection inverts the terminal's current fg/bg (vim/neovim Visual,
    /// less); the built-in `terminal` theme no longer does, because a
    /// terminal's inverting block cursor cancels it on the selected cell
    /// under the cursor.
    pub selection_modifier: Modifier,
    pub current_line_bg: Color,
    pub line_number_fg: Color,
    pub line_number_bg: Color,
    /// Line number on the cursor's line; `None` keeps the default look.
    pub current_line_number_fg: Option<Color>,
    /// The line between the gutter and the text.
    pub gutter_separator_fg: Color,

    /// Background color for rows past end-of-file
    pub after_eof_bg: Color,

    // Vertical ruler color
    pub ruler_bg: Color,

    // Indentation guide color
    pub indentation_guide_fg: Color,
    pub indent_rainbow_1: Color,
    pub indent_rainbow_2: Color,
    pub indent_rainbow_3: Color,
    pub indent_rainbow_4: Color,
    pub indent_rainbow_5: Color,
    pub indent_rainbow_6: Color,

    // Whitespace indicator color (tab arrows, space dots)
    pub whitespace_indicator_fg: Color,
    /// Whitespace indicator color for cells inside a selection.
    pub whitespace_indicator_selected_fg: Color,

    // Bracket matching colors
    pub bracket_match_fg: Color,
    /// The attributes that mark the matched pair with rainbow brackets on.
    pub bracket_rainbow_match_modifier: Modifier,
    pub bracket_rainbow_1: Color,
    pub bracket_rainbow_2: Color,
    pub bracket_rainbow_3: Color,
    pub bracket_rainbow_4: Color,
    pub bracket_rainbow_5: Color,
    pub bracket_rainbow_6: Color,

    // Diff highlighting colors
    pub diff_add_bg: Color,
    pub diff_remove_bg: Color,
    pub diff_modify_bg: Color,
    pub conflict_ours_bg: Color,
    pub conflict_base_bg: Color,
    pub conflict_theirs_bg: Color,
    /// Brighter background for inline diff highlighting on added content
    pub diff_add_highlight_bg: Color,
    /// Brighter background for inline diff highlighting on removed content
    pub diff_remove_highlight_bg: Color,
    /// Collision-only fg fallback for cells whose existing fg matches
    /// `diff_*_bg`. `None` keeps the cell's original fg; overlays opt
    /// into the override via `fg_on_collision_only`.
    pub diff_add_collision_fg: Option<Color>,
    pub diff_remove_collision_fg: Option<Color>,
    pub diff_modify_collision_fg: Option<Color>,

    // UI element colors
    pub tab_active_fg: Color,
    pub tab_active_bg: Color,
    pub tab_inactive_fg: Color,
    pub tab_inactive_bg: Color,
    pub tab_separator_bg: Color,
    /// Ink of the `chrome.tab_separator` text.
    pub tab_separator_fg: Color,
    pub tab_close_hover_fg: Color,
    pub tab_hover_bg: Color,

    // Menu bar colors
    pub menu_bg: Color,
    pub menu_fg: Color,
    pub menu_active_bg: Color,
    pub menu_active_fg: Color,
    pub menu_dropdown_bg: Color,
    pub menu_dropdown_fg: Color,
    pub menu_highlight_bg: Color,
    pub menu_highlight_fg: Color,
    pub menu_border_fg: Color,
    pub menu_separator_fg: Color,
    pub menu_hover_bg: Color,
    pub menu_hover_fg: Color,
    pub menu_disabled_fg: Color,
    pub menu_disabled_bg: Color,

    pub status_bar_fg: Color,
    pub status_bar_bg: Color,
    /// Status bar palette shortcut hint colors (default: same as status bar)
    pub status_palette_fg: Color,
    pub status_palette_bg: Color,
    /// The status bar's outermost and next-in items (lualine's a/z, b/y).
    pub status_outer_fg: Color,
    pub status_outer_bg: Color,
    pub status_inner_fg: Color,
    pub status_inner_bg: Color,
    /// Status bar separator glyph colors (default: same as status bar)
    pub status_separator_fg: Color,
    pub status_separator_bg: Color,
    /// Status bar LSP indicator colors when running (default: same as status bar)
    pub status_lsp_on_fg: Color,
    pub status_lsp_on_bg: Color,
    /// Status bar LSP indicator colors when actionable options are available
    /// (configured-but-not-running). Default: same as status warning indicator.
    pub status_lsp_actionable_fg: Color,
    pub status_lsp_actionable_bg: Color,
    pub prompt_fg: Color,
    pub prompt_bg: Color,
    pub prompt_selection_fg: Color,
    pub prompt_selection_bg: Color,

    pub popup_border_fg: Color,
    pub popup_bg: Color,
    pub popup_selection_bg: Color,
    pub popup_selection_fg: Color,
    pub popup_text_fg: Color,
    /// Background for the selection span inside a widget Text
    /// input. See the file-format field doc for why this isn't
    /// just `editor.selection_bg`.
    pub text_input_selection_bg: Color,

    pub suggestion_bg: Color,
    pub suggestion_fg: Color,
    pub suggestion_selected_bg: Color,

    pub help_bg: Color,
    pub help_fg: Color,
    pub help_key_fg: Color,
    pub help_separator_fg: Color,

    pub help_indicator_fg: Color,
    pub help_indicator_bg: Color,

    /// Background color for inline code in help popups
    pub inline_code_bg: Color,

    pub split_separator_fg: Color,
    pub split_separator_hover_fg: Color,

    // Scrollbar colors
    pub scrollbar_track_fg: Color,
    pub scrollbar_thumb_fg: Color,
    pub scrollbar_track_hover_fg: Color,
    pub scrollbar_thumb_hover_fg: Color,

    // Compose mode colors
    pub compose_margin_bg: Color,

    /// Foreground / background of a git-blame block header band
    /// (`ui.blame_header_fg` / `ui.blame_header_bg`), falling back to the
    /// menu surface's own pair when a theme names neither.
    pub blame_header_fg: Color,
    pub blame_header_bg: Color,

    // Occurrence highlighting (word under cursor, or the selected text)
    pub semantic_highlight_bg: Color,
    /// SGR text attributes layered onto occurrence-highlight cells.
    /// Native-palette themes typically set `Modifier::BOLD` (so the
    /// word stands out without altering its color slot) or
    /// `Modifier::REVERSED`.
    pub semantic_highlight_modifier: Modifier,

    /// Background of a code tour's step band (`ui.tour_step_bg`).
    pub tour_step_bg: Color,

    // Terminal colors (for embedded terminal buffers)
    pub terminal_bg: Color,
    pub terminal_fg: Color,
    /// The embedded terminal's 16 ANSI colors ([`Theme::terminal_ansi`]).
    /// `None`: the one of the terminal the editor runs in.
    pub terminal_ansi_black: Option<Color>,
    pub terminal_ansi_red: Option<Color>,
    pub terminal_ansi_green: Option<Color>,
    pub terminal_ansi_yellow: Option<Color>,
    pub terminal_ansi_blue: Option<Color>,
    pub terminal_ansi_magenta: Option<Color>,
    pub terminal_ansi_cyan: Option<Color>,
    pub terminal_ansi_white: Option<Color>,
    pub terminal_ansi_bright_black: Option<Color>,
    pub terminal_ansi_bright_red: Option<Color>,
    pub terminal_ansi_bright_green: Option<Color>,
    pub terminal_ansi_bright_yellow: Option<Color>,
    pub terminal_ansi_bright_blue: Option<Color>,
    pub terminal_ansi_bright_magenta: Option<Color>,
    pub terminal_ansi_bright_cyan: Option<Color>,
    pub terminal_ansi_bright_white: Option<Color>,

    // Status bar warning/error indicator colors
    pub status_warning_indicator_bg: Color,
    pub status_warning_indicator_fg: Color,
    pub status_error_indicator_bg: Color,
    pub status_error_indicator_fg: Color,
    pub status_warning_indicator_hover_bg: Color,
    pub status_warning_indicator_hover_fg: Color,
    pub status_error_indicator_hover_bg: Color,
    pub status_error_indicator_hover_fg: Color,

    // Tab drag-and-drop colors
    pub tab_drop_zone_bg: Color,
    pub tab_drop_zone_border: Color,
    pub list_drop_target_bg: Color,

    // Settings UI colors
    pub settings_selected_bg: Color,
    pub settings_selected_fg: Color,

    // File status colors (git status indicators in file explorer)
    pub file_status_added_fg: Color,
    pub file_status_modified_fg: Color,
    pub file_status_deleted_fg: Color,
    pub file_status_renamed_fg: Color,
    pub file_status_untracked_fg: Color,
    pub file_status_conflicted_fg: Color,

    /// The ground of the file explorer's sticky-parent band.
    pub file_explorer_pinned_bg: Color,
    /// Name color of an ordinary directory in the file explorer.
    pub file_explorer_directory_fg: Color,
    /// Heading text in the Orchestrator dock.
    pub dock_heading_fg: Color,
    /// The file explorer panel's ground and default text color.
    pub file_explorer_bg: Color,
    pub file_explorer_fg: Color,
    /// The file explorer's border, unfocused and focused.
    pub file_explorer_border_fg: Color,
    pub file_explorer_border_focused_fg: Color,
    /// Folder expand/collapse arrows in the file explorer.
    pub file_explorer_indicator_fg: Color,
    /// The active tab's file, where the file explorer marks it.
    pub file_explorer_current_fg: Color,
    /// One color for every file-type icon; `None` keeps each kind's own.
    pub file_icon_fg: Option<Color>,

    // Search colors
    pub search_match_bg: Color,
    pub search_match_fg: Color,
    pub search_current_match_bg: Color,
    pub search_current_match_fg: Color,
    pub search_current_match_modifier: Modifier,
    pub search_label_bg: Color,
    pub search_label_fg: Color,

    // Diagnostic colors
    pub diagnostic_error_fg: Color,
    pub diagnostic_error_bg: Color,
    pub diagnostic_warning_fg: Color,
    pub diagnostic_warning_bg: Color,
    pub diagnostic_info_fg: Color,
    pub diagnostic_info_bg: Color,
    pub diagnostic_hint_fg: Color,
    pub diagnostic_hint_bg: Color,

    // Syntax highlighting colors
    pub syntax_keyword: Color,
    pub syntax_keyword_modifier: Modifier,
    pub syntax_string: Color,
    pub syntax_string_modifier: Modifier,
    pub syntax_comment: Color,
    pub syntax_comment_modifier: Modifier,
    pub syntax_function: Color,
    pub syntax_function_modifier: Modifier,
    pub syntax_type: Color,
    pub syntax_type_modifier: Modifier,
    pub syntax_variable: Color,
    pub syntax_variable_modifier: Modifier,
    pub syntax_variable_builtin: Color,
    pub syntax_variable_builtin_modifier: Modifier,
    pub syntax_constant: Color,
    pub syntax_constant_modifier: Modifier,
    pub syntax_operator: Color,
    pub syntax_operator_modifier: Modifier,
    pub syntax_punctuation_bracket: Color,
    pub syntax_punctuation_bracket_modifier: Modifier,
    pub syntax_punctuation_delimiter: Color,
    pub syntax_punctuation_delimiter_modifier: Modifier,
    pub syntax_number: Color,
    pub syntax_number_modifier: Modifier,
    pub syntax_property: Color,
    pub syntax_property_modifier: Modifier,
    pub syntax_attribute: Color,
    pub syntax_attribute_modifier: Modifier,

    /// Text attributes of the color keys that have no `*_modifier` field of
    /// their own, by `"section.field"` key. Every color key may carry
    /// attributes (`{"color": …, "modifier": […]}`); the keys whose attributes
    /// are read on hot paths keep a field, and this holds the rest. Only keys
    /// with a non-empty modifier have an entry, so a theme that styles none of
    /// them pays nothing to look one up. Read and write it through
    /// [`Theme::resolve_modifier_key`] and [`Theme::set_modifier_key`].
    pub key_modifiers: std::collections::BTreeMap<&'static str, Modifier>,

    /// Which pieces of chrome are drawn at all (see [`ChromeOptions`]).
    pub chrome: Chrome,

    /// The theme's file-type icon overrides (see [`FileIconsFile`]).
    pub file_icons: FileIcons,
}

/// The color of a key a theme file may leave out, or a placeholder when it
/// does. The placeholder never survives loading: [`Theme::fill_fallbacks`]
/// replaces every key the file leaves out with its fallback key's color.
fn placeholder(def: Option<ColorDef>) -> Color {
    def.map(Color::from).unwrap_or(Color::Reset)
}

/// The color part of a styled key a theme file may leave out (see
/// [`placeholder`]).
fn styled_color(def: &Option<StyledColorDef>) -> Color {
    placeholder(def.as_ref().map(|d| d.color().clone()))
}

/// The color of an `opt` key: `None` when the theme file leaves it out.
fn opt_color(def: &Option<StyledColorDef>) -> Option<Color> {
    def.as_ref().map(|d| d.color().clone().into())
}

/// A resolved key in its serialized form: the color, bundled with the key's
/// text attributes when it has any. `None` for an `opt` key the theme leaves
/// unset.
fn styled(theme: &Theme, key: &str) -> Option<StyledColorDef> {
    let color = theme.resolve_theme_key(key)?;
    Some(StyledColorDef::from_parts(
        color,
        theme.resolve_modifier_key(key),
    ))
}

/// Converts the keys a theme file names. Keys it leaves out hold serde
/// defaults or [`placeholder`]s until [`Theme::fill_fallbacks`] runs, which
/// every loading path does ([`Theme::from_json`], [`Theme::load_builtin`]).
impl From<ThemeFile> for Theme {
    fn from(file: ThemeFile) -> Self {
        // The keys' text attributes are read off the serialized form, one
        // generic pass over every key, rather than field by field below.
        let raw = serde_json::to_value(&file).unwrap_or_default();
        let mut theme = Self {
            name: file.name,
            editor_bg: styled_color(&file.editor.bg),
            editor_fg: styled_color(&file.editor.fg),
            cursor: styled_color(&file.editor.cursor),
            inactive_cursor: styled_color(&file.editor.inactive_cursor),
            selection_bg: styled_color(&file.editor.selection_bg),
            selection_modifier: Modifier::empty(),
            current_line_bg: styled_color(&file.editor.current_line_bg),
            line_number_fg: styled_color(&file.editor.line_number_fg),
            line_number_bg: styled_color(&file.editor.line_number_bg),
            current_line_number_fg: file
                .editor
                .current_line_number_fg
                .as_ref()
                .map(|c| c.color().clone().into()),
            gutter_separator_fg: styled_color(&file.editor.gutter_separator_fg),
            after_eof_bg: styled_color(&file.editor.after_eof_bg),
            ruler_bg: styled_color(&file.editor.ruler_bg),
            indentation_guide_fg: styled_color(&file.editor.indentation_guide_fg),
            indent_rainbow_1: styled_color(&file.editor.indent_rainbow_1),
            indent_rainbow_2: styled_color(&file.editor.indent_rainbow_2),
            indent_rainbow_3: styled_color(&file.editor.indent_rainbow_3),
            indent_rainbow_4: styled_color(&file.editor.indent_rainbow_4),
            indent_rainbow_5: styled_color(&file.editor.indent_rainbow_5),
            indent_rainbow_6: styled_color(&file.editor.indent_rainbow_6),
            whitespace_indicator_fg: styled_color(&file.editor.whitespace_indicator_fg),
            whitespace_indicator_selected_fg: styled_color(
                &file.editor.whitespace_indicator_selected_fg,
            ),
            bracket_match_fg: styled_color(&file.editor.bracket_match_fg),
            bracket_rainbow_match_modifier: Modifier::from(
                &file.editor.bracket_rainbow_match_modifier,
            ),
            bracket_rainbow_1: styled_color(&file.editor.bracket_rainbow_1),
            bracket_rainbow_2: styled_color(&file.editor.bracket_rainbow_2),
            bracket_rainbow_3: styled_color(&file.editor.bracket_rainbow_3),
            bracket_rainbow_4: styled_color(&file.editor.bracket_rainbow_4),
            bracket_rainbow_5: styled_color(&file.editor.bracket_rainbow_5),
            bracket_rainbow_6: styled_color(&file.editor.bracket_rainbow_6),
            diff_add_bg: styled_color(&file.editor.diff_add_bg),
            diff_remove_bg: styled_color(&file.editor.diff_remove_bg),
            diff_modify_bg: styled_color(&file.editor.diff_modify_bg),
            conflict_ours_bg: styled_color(&file.editor.conflict_ours_bg),
            conflict_base_bg: styled_color(&file.editor.conflict_base_bg),
            conflict_theirs_bg: styled_color(&file.editor.conflict_theirs_bg),
            diff_add_highlight_bg: styled_color(&file.editor.diff_add_highlight_bg),
            diff_remove_highlight_bg: styled_color(&file.editor.diff_remove_highlight_bg),
            diff_add_collision_fg: file
                .editor
                .diff_add_collision_fg
                .as_ref()
                .map(|c| c.color().clone().into()),
            diff_remove_collision_fg: file
                .editor
                .diff_remove_collision_fg
                .as_ref()
                .map(|c| c.color().clone().into()),
            diff_modify_collision_fg: file
                .editor
                .diff_modify_collision_fg
                .as_ref()
                .map(|c| c.color().clone().into()),
            tab_active_fg: styled_color(&file.ui.tab_active_fg),
            tab_active_bg: styled_color(&file.ui.tab_active_bg),
            tab_inactive_fg: styled_color(&file.ui.tab_inactive_fg),
            tab_inactive_bg: styled_color(&file.ui.tab_inactive_bg),
            tab_separator_bg: styled_color(&file.ui.tab_separator_bg),
            tab_separator_fg: styled_color(&file.ui.tab_separator_fg),
            tab_close_hover_fg: styled_color(&file.ui.tab_close_hover_fg),
            tab_hover_bg: styled_color(&file.ui.tab_hover_bg),
            menu_bg: styled_color(&file.ui.menu_bg),
            menu_fg: styled_color(&file.ui.menu_fg),
            menu_active_bg: styled_color(&file.ui.menu_active_bg),
            menu_active_fg: styled_color(&file.ui.menu_active_fg),
            menu_dropdown_bg: styled_color(&file.ui.menu_dropdown_bg),
            menu_dropdown_fg: styled_color(&file.ui.menu_dropdown_fg),
            menu_highlight_bg: styled_color(&file.ui.menu_highlight_bg),
            menu_highlight_fg: styled_color(&file.ui.menu_highlight_fg),
            menu_border_fg: styled_color(&file.ui.menu_border_fg),
            menu_separator_fg: styled_color(&file.ui.menu_separator_fg),
            menu_hover_bg: styled_color(&file.ui.menu_hover_bg),
            menu_hover_fg: styled_color(&file.ui.menu_hover_fg),
            menu_disabled_fg: styled_color(&file.ui.menu_disabled_fg),
            menu_disabled_bg: styled_color(&file.ui.menu_disabled_bg),
            status_bar_fg: styled_color(&file.ui.status_bar_fg),
            status_bar_bg: styled_color(&file.ui.status_bar_bg),
            status_palette_fg: styled_color(&file.ui.status_palette_fg),
            status_palette_bg: styled_color(&file.ui.status_palette_bg),
            status_outer_fg: styled_color(&file.ui.status_outer_fg),
            status_outer_bg: styled_color(&file.ui.status_outer_bg),
            status_inner_fg: styled_color(&file.ui.status_inner_fg),
            status_inner_bg: styled_color(&file.ui.status_inner_bg),
            status_separator_fg: styled_color(&file.ui.status_separator_fg),
            status_separator_bg: styled_color(&file.ui.status_separator_bg),
            status_lsp_on_fg: styled_color(&file.ui.status_lsp_on_fg),
            status_lsp_on_bg: styled_color(&file.ui.status_lsp_on_bg),
            status_lsp_actionable_fg: styled_color(&file.ui.status_lsp_actionable_fg),
            status_lsp_actionable_bg: styled_color(&file.ui.status_lsp_actionable_bg),
            prompt_fg: styled_color(&file.ui.prompt_fg),
            prompt_bg: styled_color(&file.ui.prompt_bg),
            prompt_selection_fg: styled_color(&file.ui.prompt_selection_fg),
            prompt_selection_bg: styled_color(&file.ui.prompt_selection_bg),
            popup_border_fg: styled_color(&file.ui.popup_border_fg),
            popup_bg: styled_color(&file.ui.popup_bg),
            popup_selection_bg: styled_color(&file.ui.popup_selection_bg),
            popup_selection_fg: styled_color(&file.ui.popup_selection_fg),
            popup_text_fg: styled_color(&file.ui.popup_text_fg),
            text_input_selection_bg: styled_color(&file.ui.text_input_selection_bg),
            suggestion_bg: styled_color(&file.ui.suggestion_bg),
            suggestion_fg: styled_color(&file.ui.suggestion_fg),
            suggestion_selected_bg: styled_color(&file.ui.suggestion_selected_bg),
            help_bg: styled_color(&file.ui.help_bg),
            help_fg: styled_color(&file.ui.help_fg),
            help_key_fg: styled_color(&file.ui.help_key_fg),
            help_separator_fg: styled_color(&file.ui.help_separator_fg),
            help_indicator_fg: styled_color(&file.ui.help_indicator_fg),
            help_indicator_bg: styled_color(&file.ui.help_indicator_bg),
            inline_code_bg: styled_color(&file.ui.inline_code_bg),
            split_separator_fg: styled_color(&file.ui.split_separator_fg),
            split_separator_hover_fg: styled_color(&file.ui.split_separator_hover_fg),
            scrollbar_track_fg: styled_color(&file.ui.scrollbar_track_fg),
            scrollbar_thumb_fg: styled_color(&file.ui.scrollbar_thumb_fg),
            scrollbar_track_hover_fg: styled_color(&file.ui.scrollbar_track_hover_fg),
            scrollbar_thumb_hover_fg: styled_color(&file.ui.scrollbar_thumb_hover_fg),
            compose_margin_bg: styled_color(&file.ui.compose_margin_bg),
            blame_header_fg: styled_color(&file.ui.blame_header_fg),
            blame_header_bg: styled_color(&file.ui.blame_header_bg),
            semantic_highlight_bg: styled_color(&file.ui.semantic_highlight_bg),
            semantic_highlight_modifier: Modifier::empty(),
            tour_step_bg: styled_color(&file.ui.tour_step_bg),
            terminal_bg: styled_color(&file.ui.terminal_bg),
            terminal_fg: styled_color(&file.ui.terminal_fg),
            terminal_ansi_black: opt_color(&file.ui.terminal_ansi_black),
            terminal_ansi_red: opt_color(&file.ui.terminal_ansi_red),
            terminal_ansi_green: opt_color(&file.ui.terminal_ansi_green),
            terminal_ansi_yellow: opt_color(&file.ui.terminal_ansi_yellow),
            terminal_ansi_blue: opt_color(&file.ui.terminal_ansi_blue),
            terminal_ansi_magenta: opt_color(&file.ui.terminal_ansi_magenta),
            terminal_ansi_cyan: opt_color(&file.ui.terminal_ansi_cyan),
            terminal_ansi_white: opt_color(&file.ui.terminal_ansi_white),
            terminal_ansi_bright_black: opt_color(&file.ui.terminal_ansi_bright_black),
            terminal_ansi_bright_red: opt_color(&file.ui.terminal_ansi_bright_red),
            terminal_ansi_bright_green: opt_color(&file.ui.terminal_ansi_bright_green),
            terminal_ansi_bright_yellow: opt_color(&file.ui.terminal_ansi_bright_yellow),
            terminal_ansi_bright_blue: opt_color(&file.ui.terminal_ansi_bright_blue),
            terminal_ansi_bright_magenta: opt_color(&file.ui.terminal_ansi_bright_magenta),
            terminal_ansi_bright_cyan: opt_color(&file.ui.terminal_ansi_bright_cyan),
            terminal_ansi_bright_white: opt_color(&file.ui.terminal_ansi_bright_white),
            status_warning_indicator_bg: styled_color(&file.ui.status_warning_indicator_bg),
            status_warning_indicator_fg: styled_color(&file.ui.status_warning_indicator_fg),
            status_error_indicator_bg: styled_color(&file.ui.status_error_indicator_bg),
            status_error_indicator_fg: styled_color(&file.ui.status_error_indicator_fg),
            status_warning_indicator_hover_bg: styled_color(
                &file.ui.status_warning_indicator_hover_bg,
            ),
            status_warning_indicator_hover_fg: styled_color(
                &file.ui.status_warning_indicator_hover_fg,
            ),
            status_error_indicator_hover_bg: styled_color(&file.ui.status_error_indicator_hover_bg),
            status_error_indicator_hover_fg: styled_color(&file.ui.status_error_indicator_hover_fg),
            tab_drop_zone_bg: styled_color(&file.ui.tab_drop_zone_bg),
            tab_drop_zone_border: styled_color(&file.ui.tab_drop_zone_border),
            list_drop_target_bg: styled_color(&file.ui.list_drop_target_bg),
            settings_selected_bg: styled_color(&file.ui.settings_selected_bg),
            settings_selected_fg: styled_color(&file.ui.settings_selected_fg),
            file_status_added_fg: styled_color(&file.ui.file_status_added_fg),
            file_status_modified_fg: styled_color(&file.ui.file_status_modified_fg),
            file_status_deleted_fg: styled_color(&file.ui.file_status_deleted_fg),
            file_status_renamed_fg: styled_color(&file.ui.file_status_renamed_fg),
            file_status_untracked_fg: styled_color(&file.ui.file_status_untracked_fg),
            file_status_conflicted_fg: styled_color(&file.ui.file_status_conflicted_fg),
            file_explorer_pinned_bg: styled_color(&file.ui.file_explorer_pinned_bg),
            file_explorer_directory_fg: styled_color(&file.ui.file_explorer_directory_fg),
            dock_heading_fg: styled_color(&file.ui.dock_heading_fg),
            file_explorer_bg: styled_color(&file.ui.file_explorer_bg),
            file_explorer_fg: styled_color(&file.ui.file_explorer_fg),
            file_explorer_border_fg: styled_color(&file.ui.file_explorer_border_fg),
            file_explorer_border_focused_fg: styled_color(&file.ui.file_explorer_border_focused_fg),
            file_explorer_indicator_fg: styled_color(&file.ui.file_explorer_indicator_fg),
            file_explorer_current_fg: styled_color(&file.ui.file_explorer_current_fg),
            file_icon_fg: file
                .ui
                .file_icon_fg
                .as_ref()
                .map(|c| c.color().clone().into()),
            search_match_bg: styled_color(&file.search.match_bg),
            search_match_fg: styled_color(&file.search.match_fg),
            search_current_match_bg: styled_color(&file.search.current_match_bg),
            search_current_match_fg: styled_color(&file.search.current_match_fg),
            search_current_match_modifier: Modifier::empty(),
            search_label_bg: styled_color(&file.search.label_bg),
            search_label_fg: styled_color(&file.search.label_fg),
            diagnostic_error_fg: styled_color(&file.diagnostic.error_fg),
            diagnostic_error_bg: styled_color(&file.diagnostic.error_bg),
            diagnostic_warning_fg: styled_color(&file.diagnostic.warning_fg),
            diagnostic_warning_bg: styled_color(&file.diagnostic.warning_bg),
            diagnostic_info_fg: styled_color(&file.diagnostic.info_fg),
            diagnostic_info_bg: styled_color(&file.diagnostic.info_bg),
            diagnostic_hint_fg: styled_color(&file.diagnostic.hint_fg),
            diagnostic_hint_bg: styled_color(&file.diagnostic.hint_bg),
            syntax_keyword: styled_color(&file.syntax.keyword),
            syntax_keyword_modifier: Modifier::empty(),
            syntax_string: styled_color(&file.syntax.string),
            syntax_string_modifier: Modifier::empty(),
            syntax_comment: styled_color(&file.syntax.comment),
            syntax_comment_modifier: Modifier::empty(),
            syntax_function: styled_color(&file.syntax.function),
            syntax_function_modifier: Modifier::empty(),
            syntax_type: styled_color(&file.syntax.type_),
            syntax_type_modifier: Modifier::empty(),
            syntax_variable: styled_color(&file.syntax.variable),
            syntax_variable_modifier: Modifier::empty(),
            syntax_variable_builtin: styled_color(&file.syntax.variable_builtin),
            syntax_variable_builtin_modifier: Modifier::empty(),
            syntax_constant: styled_color(&file.syntax.constant),
            syntax_constant_modifier: Modifier::empty(),
            syntax_operator: styled_color(&file.syntax.operator),
            syntax_operator_modifier: Modifier::empty(),
            syntax_punctuation_bracket: styled_color(&file.syntax.punctuation_bracket),
            syntax_punctuation_bracket_modifier: Modifier::empty(),
            syntax_punctuation_delimiter: styled_color(&file.syntax.punctuation_delimiter),
            syntax_punctuation_delimiter_modifier: Modifier::empty(),
            syntax_number: styled_color(&file.syntax.number),
            syntax_number_modifier: Modifier::empty(),
            syntax_property: styled_color(&file.syntax.property),
            syntax_property_modifier: Modifier::empty(),
            syntax_attribute: styled_color(&file.syntax.attribute),
            syntax_attribute_modifier: Modifier::empty(),
            key_modifiers: Default::default(),
            chrome: Chrome::default().overridden_by(&file.chrome),
            file_icons: FileIcons::default().overridden_by(&file.file_icons),
        };
        theme.apply_named_modifiers(&raw);
        theme
    }
}

impl From<Theme> for ThemeFile {
    fn from(theme: Theme) -> Self {
        Self {
            name: theme.name.clone(),
            // A round-tripped `Theme` is already fully resolved — no further
            // inheritance is needed when serializing back out.
            extends: None,
            editor: EditorColors {
                bg: styled(&theme, "editor.bg"),
                fg: styled(&theme, "editor.fg"),
                cursor: styled(&theme, "editor.cursor"),
                inactive_cursor: styled(&theme, "editor.inactive_cursor"),
                selection_bg: styled(&theme, "editor.selection_bg"),
                selection_modifier: None, // carried by the `{color, modifier}` bundle of its color key
                current_line_bg: styled(&theme, "editor.current_line_bg"),
                line_number_fg: styled(&theme, "editor.line_number_fg"),
                line_number_bg: styled(&theme, "editor.line_number_bg"),
                current_line_number_fg: styled(&theme, "editor.current_line_number_fg"),
                gutter_separator_fg: styled(&theme, "editor.gutter_separator_fg"),
                diff_add_bg: styled(&theme, "editor.diff_add_bg"),
                diff_remove_bg: styled(&theme, "editor.diff_remove_bg"),
                diff_add_highlight_bg: styled(&theme, "editor.diff_add_highlight_bg"),
                diff_remove_highlight_bg: styled(&theme, "editor.diff_remove_highlight_bg"),
                diff_modify_bg: styled(&theme, "editor.diff_modify_bg"),
                conflict_ours_bg: styled(&theme, "editor.conflict_ours_bg"),
                conflict_base_bg: styled(&theme, "editor.conflict_base_bg"),
                conflict_theirs_bg: styled(&theme, "editor.conflict_theirs_bg"),
                diff_add_collision_fg: styled(&theme, "editor.diff_add_collision_fg"),
                diff_remove_collision_fg: styled(&theme, "editor.diff_remove_collision_fg"),
                diff_modify_collision_fg: styled(&theme, "editor.diff_modify_collision_fg"),
                ruler_bg: styled(&theme, "editor.ruler_bg"),
                indentation_guide_fg: styled(&theme, "editor.indentation_guide_fg"),
                indent_rainbow_1: styled(&theme, "editor.indent_rainbow_1"),
                indent_rainbow_2: styled(&theme, "editor.indent_rainbow_2"),
                indent_rainbow_3: styled(&theme, "editor.indent_rainbow_3"),
                indent_rainbow_4: styled(&theme, "editor.indent_rainbow_4"),
                indent_rainbow_5: styled(&theme, "editor.indent_rainbow_5"),
                indent_rainbow_6: styled(&theme, "editor.indent_rainbow_6"),
                whitespace_indicator_fg: styled(&theme, "editor.whitespace_indicator_fg"),
                whitespace_indicator_selected_fg: styled(
                    &theme,
                    "editor.whitespace_indicator_selected_fg",
                ),
                bracket_match_fg: styled(&theme, "editor.bracket_match_fg"),
                bracket_rainbow_match_modifier: theme.bracket_rainbow_match_modifier.into(),
                bracket_rainbow_1: styled(&theme, "editor.bracket_rainbow_1"),
                bracket_rainbow_2: styled(&theme, "editor.bracket_rainbow_2"),
                bracket_rainbow_3: styled(&theme, "editor.bracket_rainbow_3"),
                bracket_rainbow_4: styled(&theme, "editor.bracket_rainbow_4"),
                bracket_rainbow_5: styled(&theme, "editor.bracket_rainbow_5"),
                bracket_rainbow_6: styled(&theme, "editor.bracket_rainbow_6"),
                after_eof_bg: styled(&theme, "editor.after_eof_bg"),
            },
            ui: UiColors {
                tab_active_fg: styled(&theme, "ui.tab_active_fg"),
                tab_active_bg: styled(&theme, "ui.tab_active_bg"),
                tab_inactive_fg: styled(&theme, "ui.tab_inactive_fg"),
                tab_inactive_bg: styled(&theme, "ui.tab_inactive_bg"),
                tab_separator_bg: styled(&theme, "ui.tab_separator_bg"),
                tab_separator_fg: styled(&theme, "ui.tab_separator_fg"),
                tab_close_hover_fg: styled(&theme, "ui.tab_close_hover_fg"),
                tab_hover_bg: styled(&theme, "ui.tab_hover_bg"),
                menu_bg: styled(&theme, "ui.menu_bg"),
                menu_fg: styled(&theme, "ui.menu_fg"),
                menu_active_bg: styled(&theme, "ui.menu_active_bg"),
                menu_active_fg: styled(&theme, "ui.menu_active_fg"),
                menu_dropdown_bg: styled(&theme, "ui.menu_dropdown_bg"),
                menu_dropdown_fg: styled(&theme, "ui.menu_dropdown_fg"),
                menu_highlight_bg: styled(&theme, "ui.menu_highlight_bg"),
                menu_highlight_fg: styled(&theme, "ui.menu_highlight_fg"),
                menu_border_fg: styled(&theme, "ui.menu_border_fg"),
                menu_separator_fg: styled(&theme, "ui.menu_separator_fg"),
                menu_hover_bg: styled(&theme, "ui.menu_hover_bg"),
                menu_hover_fg: styled(&theme, "ui.menu_hover_fg"),
                menu_disabled_fg: styled(&theme, "ui.menu_disabled_fg"),
                menu_disabled_bg: styled(&theme, "ui.menu_disabled_bg"),
                status_bar_fg: styled(&theme, "ui.status_bar_fg"),
                status_bar_bg: styled(&theme, "ui.status_bar_bg"),
                status_palette_fg: styled(&theme, "ui.status_palette_fg"),
                status_palette_bg: styled(&theme, "ui.status_palette_bg"),
                status_outer_fg: styled(&theme, "ui.status_outer_fg"),
                status_outer_bg: styled(&theme, "ui.status_outer_bg"),
                status_inner_fg: styled(&theme, "ui.status_inner_fg"),
                status_inner_bg: styled(&theme, "ui.status_inner_bg"),
                status_separator_fg: styled(&theme, "ui.status_separator_fg"),
                status_separator_bg: styled(&theme, "ui.status_separator_bg"),
                status_lsp_on_fg: styled(&theme, "ui.status_lsp_on_fg"),
                status_lsp_on_bg: styled(&theme, "ui.status_lsp_on_bg"),
                status_lsp_actionable_fg: styled(&theme, "ui.status_lsp_actionable_fg"),
                status_lsp_actionable_bg: styled(&theme, "ui.status_lsp_actionable_bg"),
                prompt_fg: styled(&theme, "ui.prompt_fg"),
                prompt_bg: styled(&theme, "ui.prompt_bg"),
                prompt_selection_fg: styled(&theme, "ui.prompt_selection_fg"),
                prompt_selection_bg: styled(&theme, "ui.prompt_selection_bg"),
                popup_border_fg: styled(&theme, "ui.popup_border_fg"),
                popup_bg: styled(&theme, "ui.popup_bg"),
                popup_selection_bg: styled(&theme, "ui.popup_selection_bg"),
                popup_selection_fg: styled(&theme, "ui.popup_selection_fg"),
                popup_text_fg: styled(&theme, "ui.popup_text_fg"),
                text_input_selection_bg: styled(&theme, "ui.text_input_selection_bg"),
                suggestion_bg: styled(&theme, "ui.suggestion_bg"),
                suggestion_fg: styled(&theme, "ui.suggestion_fg"),
                suggestion_selected_bg: styled(&theme, "ui.suggestion_selected_bg"),
                help_bg: styled(&theme, "ui.help_bg"),
                help_fg: styled(&theme, "ui.help_fg"),
                help_key_fg: styled(&theme, "ui.help_key_fg"),
                help_separator_fg: styled(&theme, "ui.help_separator_fg"),
                help_indicator_fg: styled(&theme, "ui.help_indicator_fg"),
                help_indicator_bg: styled(&theme, "ui.help_indicator_bg"),
                inline_code_bg: styled(&theme, "ui.inline_code_bg"),
                split_separator_fg: styled(&theme, "ui.split_separator_fg"),
                split_separator_hover_fg: styled(&theme, "ui.split_separator_hover_fg"),
                scrollbar_track_fg: styled(&theme, "ui.scrollbar_track_fg"),
                scrollbar_thumb_fg: styled(&theme, "ui.scrollbar_thumb_fg"),
                scrollbar_track_hover_fg: styled(&theme, "ui.scrollbar_track_hover_fg"),
                scrollbar_thumb_hover_fg: styled(&theme, "ui.scrollbar_thumb_hover_fg"),
                compose_margin_bg: styled(&theme, "ui.compose_margin_bg"),
                blame_header_fg: styled(&theme, "ui.blame_header_fg"),
                blame_header_bg: styled(&theme, "ui.blame_header_bg"),
                semantic_highlight_bg: styled(&theme, "ui.semantic_highlight_bg"),
                semantic_highlight_modifier: None, // carried by the `{color, modifier}` bundle of its color key
                tour_step_bg: styled(&theme, "ui.tour_step_bg"),
                terminal_bg: styled(&theme, "ui.terminal_bg"),
                terminal_fg: styled(&theme, "ui.terminal_fg"),
                terminal_ansi_black: styled(&theme, "ui.terminal_ansi_black"),
                terminal_ansi_red: styled(&theme, "ui.terminal_ansi_red"),
                terminal_ansi_green: styled(&theme, "ui.terminal_ansi_green"),
                terminal_ansi_yellow: styled(&theme, "ui.terminal_ansi_yellow"),
                terminal_ansi_blue: styled(&theme, "ui.terminal_ansi_blue"),
                terminal_ansi_magenta: styled(&theme, "ui.terminal_ansi_magenta"),
                terminal_ansi_cyan: styled(&theme, "ui.terminal_ansi_cyan"),
                terminal_ansi_white: styled(&theme, "ui.terminal_ansi_white"),
                terminal_ansi_bright_black: styled(&theme, "ui.terminal_ansi_bright_black"),
                terminal_ansi_bright_red: styled(&theme, "ui.terminal_ansi_bright_red"),
                terminal_ansi_bright_green: styled(&theme, "ui.terminal_ansi_bright_green"),
                terminal_ansi_bright_yellow: styled(&theme, "ui.terminal_ansi_bright_yellow"),
                terminal_ansi_bright_blue: styled(&theme, "ui.terminal_ansi_bright_blue"),
                terminal_ansi_bright_magenta: styled(&theme, "ui.terminal_ansi_bright_magenta"),
                terminal_ansi_bright_cyan: styled(&theme, "ui.terminal_ansi_bright_cyan"),
                terminal_ansi_bright_white: styled(&theme, "ui.terminal_ansi_bright_white"),
                status_warning_indicator_bg: styled(&theme, "ui.status_warning_indicator_bg"),
                status_warning_indicator_fg: styled(&theme, "ui.status_warning_indicator_fg"),
                status_error_indicator_bg: styled(&theme, "ui.status_error_indicator_bg"),
                status_error_indicator_fg: styled(&theme, "ui.status_error_indicator_fg"),
                status_warning_indicator_hover_bg: styled(
                    &theme,
                    "ui.status_warning_indicator_hover_bg",
                ),
                status_warning_indicator_hover_fg: styled(
                    &theme,
                    "ui.status_warning_indicator_hover_fg",
                ),
                status_error_indicator_hover_bg: styled(
                    &theme,
                    "ui.status_error_indicator_hover_bg",
                ),
                status_error_indicator_hover_fg: styled(
                    &theme,
                    "ui.status_error_indicator_hover_fg",
                ),
                tab_drop_zone_bg: styled(&theme, "ui.tab_drop_zone_bg"),
                tab_drop_zone_border: styled(&theme, "ui.tab_drop_zone_border"),
                list_drop_target_bg: styled(&theme, "ui.list_drop_target_bg"),
                settings_selected_bg: styled(&theme, "ui.settings_selected_bg"),
                settings_selected_fg: styled(&theme, "ui.settings_selected_fg"),
                file_status_added_fg: styled(&theme, "ui.file_status_added_fg"),
                file_status_modified_fg: styled(&theme, "ui.file_status_modified_fg"),
                file_status_deleted_fg: styled(&theme, "ui.file_status_deleted_fg"),
                file_status_renamed_fg: styled(&theme, "ui.file_status_renamed_fg"),
                file_status_untracked_fg: styled(&theme, "ui.file_status_untracked_fg"),
                file_status_conflicted_fg: styled(&theme, "ui.file_status_conflicted_fg"),
                file_explorer_pinned_bg: styled(&theme, "ui.file_explorer_pinned_bg"),
                file_explorer_directory_fg: styled(&theme, "ui.file_explorer_directory_fg"),
                dock_heading_fg: styled(&theme, "ui.dock_heading_fg"),
                file_explorer_bg: styled(&theme, "ui.file_explorer_bg"),
                file_explorer_fg: styled(&theme, "ui.file_explorer_fg"),
                file_explorer_border_fg: styled(&theme, "ui.file_explorer_border_fg"),
                file_explorer_border_focused_fg: styled(
                    &theme,
                    "ui.file_explorer_border_focused_fg",
                ),
                file_explorer_indicator_fg: styled(&theme, "ui.file_explorer_indicator_fg"),
                file_explorer_current_fg: styled(&theme, "ui.file_explorer_current_fg"),
                file_icon_fg: styled(&theme, "ui.file_icon_fg"),
            },
            search: SearchColors {
                match_bg: styled(&theme, "search.match_bg"),
                match_fg: styled(&theme, "search.match_fg"),
                current_match_bg: styled(&theme, "search.current_match_bg"),
                current_match_fg: styled(&theme, "search.current_match_fg"),
                label_bg: styled(&theme, "search.label_bg"),
                label_fg: styled(&theme, "search.label_fg"),
            },
            diagnostic: DiagnosticColors {
                error_fg: styled(&theme, "diagnostic.error_fg"),
                error_bg: styled(&theme, "diagnostic.error_bg"),
                warning_fg: styled(&theme, "diagnostic.warning_fg"),
                warning_bg: styled(&theme, "diagnostic.warning_bg"),
                info_fg: styled(&theme, "diagnostic.info_fg"),
                info_bg: styled(&theme, "diagnostic.info_bg"),
                hint_fg: styled(&theme, "diagnostic.hint_fg"),
                hint_bg: styled(&theme, "diagnostic.hint_bg"),
            },
            syntax: SyntaxColors {
                keyword: styled(&theme, "syntax.keyword"),
                string: styled(&theme, "syntax.string"),
                comment: styled(&theme, "syntax.comment"),
                function: styled(&theme, "syntax.function"),
                type_: styled(&theme, "syntax.type"),
                variable: styled(&theme, "syntax.variable"),
                variable_builtin: styled(&theme, "syntax.variable_builtin"),
                constant: styled(&theme, "syntax.constant"),
                operator: styled(&theme, "syntax.operator"),
                punctuation_bracket: styled(&theme, "syntax.punctuation_bracket"),
                punctuation_delimiter: styled(&theme, "syntax.punctuation_delimiter"),
                number: styled(&theme, "syntax.number"),
                property: styled(&theme, "syntax.property"),
                attribute: styled(&theme, "syntax.attribute"),
            },
            chrome: theme.chrome.clone().into(),
            file_icons: theme.file_icons.to_file(),
        }
    }
}

/// Whether the theme JSON `raw` names the color key `"section.field"`
/// (a JSON `null` counts as leaving it out).
fn names_key(raw: &serde_json::Value, key: &str) -> bool {
    split_theme_key(key).is_some_and(|(section, field)| {
        raw.get(section)
            .and_then(|s| s.get(field))
            .is_some_and(|v| !v.is_null())
    })
}

/// The first key in the theme JSON `raw` whose value is neither a color nor a
/// `{color, modifier}` bundle (nor, for an attribute-only key, a modifier
/// list), with the reason.
fn first_invalid_key(raw: &serde_json::Value) -> Option<(String, String)> {
    named_values(raw).into_iter().find_map(|(key, value)| {
        let err = if Theme::is_modifier_only_key(&key) {
            serde_json::from_value::<ModifierDef>(value.clone())
                .err()?
                .to_string()
        } else if Theme::static_theme_key(&key).is_some() {
            serde_json::from_value::<StyledColorDef>(value.clone()).err()?;
            format!(
                "expected a color ([r, g, b] or a name) or \
                 {{\"color\": <color>, \"modifier\": [...]}}, got {value}"
            )
        } else {
            return None;
        };
        Some((key, err))
    })
}

/// A color [`strip_unknown_color_names`] removed from a theme: the key, the
/// name it could not read, and the text attributes bundled with it
/// (`{"color": …, "modifier": […]}`), which still apply to the key.
struct StrippedColor {
    key: String,
    name: String,
    modifier: Option<Modifier>,
}

/// Remove from the theme JSON `raw` every color Fresh can't read — a theme
/// key's value, bundled or not, or a file icon's `color`. The key then takes
/// the color it would have without it (the base theme's, or its
/// fallback's), not White; a bundle's modifiers are returned with it, to be
/// applied over that.
fn strip_unknown_color_names(raw: &mut serde_json::Value) -> Vec<StrippedColor> {
    let unknown = |color: Option<&serde_json::Value>| {
        let name = color?.as_str()?;
        ColorDef::named_color(name)
            .is_none()
            .then(|| name.to_string())
    };
    let mut removed = Vec::new();
    for section in THEME_SECTIONS {
        let Some(obj) = raw.get_mut(section).and_then(|v| v.as_object_mut()) else {
            continue;
        };
        obj.retain(|field, value| {
            let key = Theme::canonical_key(&format!("{}.{}", section, field)).to_string();
            if Theme::is_modifier_only_key(&key) {
                return true;
            }
            let color = match &*value {
                serde_json::Value::Object(o) => o.get("color"),
                other => Some(other),
            };
            match unknown(color) {
                Some(name) => {
                    let modifier = value
                        .get("modifier")
                        .and_then(|m| serde_json::from_value::<ModifierDef>(m.clone()).ok())
                        .map(Modifier::from);
                    removed.push(StrippedColor {
                        key,
                        name,
                        modifier,
                    });
                    false
                }
                None => true,
            }
        });
    }
    if let Some(icons) = raw.get_mut("file_icons").and_then(|v| v.as_object_mut()) {
        for (group, value) in icons.iter_mut() {
            let entries: Vec<(String, &mut serde_json::Value)> = match group.as_str() {
                "by_name" | "by_extension" => match value.as_object_mut() {
                    Some(map) => map
                        .iter_mut()
                        .map(|(k, v)| (format!("file_icons.{group}.{k}"), v))
                        .collect(),
                    None => Vec::new(),
                },
                _ => vec![(format!("file_icons.{group}"), value)],
            };
            for (key, entry) in entries {
                let Some(entry) = entry.as_object_mut() else {
                    continue;
                };
                if let Some(name) = unknown(entry.get("color")) {
                    entry.remove("color");
                    removed.push(StrippedColor {
                        key: format!("{key}.color"),
                        name,
                        modifier: None,
                    });
                }
            }
        }
    }
    removed
}

/// The base theme a parsed `ThemeFile` is layered on, or `None` for a
/// standalone theme. See [`ThemeFile`] for the rules. Errors only when
/// `extends` names a base that does not exist.
fn resolve_base_theme(
    theme_file: &ThemeFile,
    raw: &serde_json::Value,
) -> Result<Option<Theme>, String> {
    // 1. Explicit `extends`.
    if let Some(extends) = theme_file.extends.as_deref() {
        let name = extends.strip_prefix("builtin://").unwrap_or(extends);
        return Theme::load_builtin(name).map(Some).ok_or_else(|| {
            let available: Vec<&str> = BUILTIN_THEMES.iter().map(|t| t.name).collect();
            format!(
                "theme `extends: {:?}` does not match any built-in theme. \
                 Available: {}. \
                 Inheriting from other user themes is not yet supported.",
                extends,
                available.join(", ")
            )
        });
    }

    // 2. Standalone: names every required key.
    if Theme::COLOR_KEYS
        .iter()
        .filter(|key| Theme::is_required_key(key))
        .all(|key| names_key(raw, key))
    {
        return Ok(None);
    }

    // 3. Partial: an implicit base, light or dark by `editor.bg`'s luminance.
    let bg = raw
        .get("editor")
        .and_then(|e| e.get("bg"))
        .cloned()
        .and_then(|v| serde_json::from_value::<ColorDef>(v).ok())
        .and_then(|bg| color_to_rgb(bg.into()));
    let base_name = match bg {
        Some((r, g, b)) if relative_luminance(r, g, b) > 0.5 => THEME_LIGHT,
        _ => THEME_DARK,
    };
    Ok(Theme::load_builtin(base_name))
}

/// Compute sRGB relative luminance (ITU-R BT.709) for an RGB triple in 0..=255.
/// Used for picking a light vs dark base when the user didn't ask for one.
fn relative_luminance(r: u8, g: u8, b: u8) -> f64 {
    0.2126 * (r as f64 / 255.0) + 0.7152 * (g as f64 / 255.0) + 0.0722 * (b as f64 / 255.0)
}

/// Walk the user-supplied JSON and overlay every explicitly-set leaf onto the
/// base theme. Goes through [`Theme::set_theme_key`] so the override surface
/// is exactly the surface the rest of the editor already knows how to address.
/// Unknown keys are ignored here; [`Theme::from_json`] reports them.
fn apply_theme_overrides(theme: &mut Theme, theme_file: &ThemeFile, raw: &serde_json::Value) {
    // Name always comes from the user file — that's the theme's identity.
    theme.name = theme_file.name.clone();
    theme.chrome = theme.chrome.clone().overridden_by(&theme_file.chrome);
    theme.file_icons = theme
        .file_icons
        .clone()
        .overridden_by(&theme_file.file_icons);

    // Keys added after themes could already extend one another, whose
    // fallback was the only color they had: in the base they still hold that
    // fallback's color, and must keep following it when the extending theme
    // overrides it but not them, or the theme would change look (#3697).
    let following: Vec<(&str, &str)> = KEYS_FOLLOWING_FALLBACK_ACROSS_EXTENDS
        .iter()
        .filter_map(|&key| {
            let fallback = Theme::fallback_key(key)?;
            (!names_key(raw, key)
                && theme.resolve_theme_key(key) == theme.resolve_theme_key(fallback)
                && theme.resolve_modifier_key(key) == theme.resolve_modifier_key(fallback))
            .then_some((key, fallback))
        })
        .collect();

    for (key, value) in named_values(raw) {
        // A key that is only text attributes is applied after every color
        // key (below), so it wins over its color key's bundle whatever order
        // the file lists them in.
        if Theme::is_modifier_only_key(&key) {
            continue;
        }
        // A value is a bare color or a `{color, modifier}` bundle; the
        // richer form also accepts a bare color (empty modifier). The
        // whole value defines the style, so a bare color clears any
        // modifier the base theme set for this key — except on a key whose
        // attributes an attribute-only key also sets. Those attributes were
        // never part of the color's value (a theme extending `terminal` that
        // recolors its selection keeps the reverse video), so only a bundle
        // replaces them.
        let Ok(styled) = serde_json::from_value::<StyledColorDef>(value.clone()) else {
            continue;
        };
        let bare = matches!(styled, StyledColorDef::Plain(_));
        if theme.set_theme_key(&key, styled.color().clone().into())
            && !(bare && Theme::has_modifier_only_key(&key))
        {
            theme.set_modifier_key(&key, styled.modifier());
        }
    }
    theme.apply_modifier_only_keys(raw);

    for (key, fallback) in following {
        if let Some(color) = theme.resolve_theme_key(fallback) {
            theme.set_theme_key(key, color);
            let modifier = theme.resolve_modifier_key(fallback);
            theme.set_modifier_key(key, modifier);
        }
    }
}

/// See [`apply_theme_overrides`]: keys that track their fallback key through
/// an `extends` override when the base theme gave them no color of their own.
const KEYS_FOLLOWING_FALLBACK_ACROSS_EXTENDS: &[&str] = &[
    "ui.file_explorer_directory_fg",
    "ui.dock_heading_fg",
    "editor.line_number_bg",
    "editor.gutter_separator_fg",
    "ui.file_explorer_bg",
    "ui.file_explorer_fg",
    "ui.file_explorer_border_fg",
    "ui.file_explorer_border_focused_fg",
    "ui.file_explorer_indicator_fg",
    "ui.file_explorer_current_fg",
    "syntax.number",
    "syntax.property",
    "syntax.attribute",
    "ui.tab_separator_fg",
    "ui.status_outer_fg",
    "ui.status_outer_bg",
    "ui.status_inner_fg",
    "ui.status_inner_bg",
];

/// Every non-null `"section.field"` leaf of a theme JSON, under its canonical
/// key (a serde alias such as `ui.popup_fg` is reported as the field it
/// names), with its value.
fn named_values(raw: &serde_json::Value) -> Vec<(String, &serde_json::Value)> {
    let mut out = Vec::new();
    for section in THEME_SECTIONS {
        let Some(obj) = raw.get(section).and_then(|v| v.as_object()) else {
            continue;
        };
        for (field, value) in obj {
            // Optional fields encode `null` as JSON null. Treat that as "not
            // named," not "set to default."
            if value.is_null() {
                continue;
            }
            let key = format!("{}.{}", section, field);
            out.push((Theme::canonical_key(&key).to_string(), value));
        }
    }
    out
}

/// The sections of a theme file that hold keys.
const THEME_SECTIONS: [&str; 5] = ["editor", "ui", "search", "diagnostic", "syntax"];

impl Theme {
    /// Background to paint rows past end-of-file on, given the effective
    /// editor background of the split being drawn.
    ///
    /// `effective_editor_bg` is `editor_bg` normally and `Color::Reset` when
    /// `editor.use_terminal_bg` puts the terminal's own background behind the
    /// buffer. A theme that does not name `after_eof_bg` resolves it to
    /// `editor_bg`, and those rows have to follow whatever the content rows
    /// are actually painted on — otherwise `use_terminal_bg` leaves an opaque
    /// band below the last line, which is the thing the derived shade was
    /// removed for. A theme that does name a distinct post-EOF color keeps
    /// it: an explicit color is a choice, not a fallback.
    pub fn post_eof_bg(&self, effective_editor_bg: Color) -> Color {
        if self.after_eof_bg == self.editor_bg {
            effective_editor_bg
        } else {
            self.after_eof_bg
        }
    }

    /// Returns `true` when the theme has a light background.
    ///
    /// Uses the relative luminance of `editor_bg` (perceived brightness).
    /// A threshold of 0.5 separates dark from light; for `Color::Reset` or
    /// unresolvable colors, falls back to `false` (dark).
    pub fn is_light(&self) -> bool {
        color_to_rgb(self.editor_bg)
            .map(|(r, g, b)| relative_luminance(r, g, b) > 0.5)
            .unwrap_or(false)
    }

    /// Load a builtin theme by name (no I/O, uses embedded JSON).
    pub fn load_builtin(name: &str) -> Option<Self> {
        // Built-in themes are standalone: each names every required key.
        let json = BUILTIN_THEMES.iter().find(|t| t.name == name)?.json;
        let raw: serde_json::Value = serde_json::from_str(json).ok()?;
        let theme_file: ThemeFile = serde_json::from_value(raw.clone()).ok()?;
        let mut theme: Theme = theme_file.into();
        theme.fill_fallbacks(&raw);
        Some(theme)
    }

    /// Parse theme from JSON string (no I/O).
    ///
    /// Supports the inheritance model documented on [`ThemeFile`]: an explicit
    /// `extends` chooses the base; otherwise the relative luminance of an
    /// explicit `editor.bg` picks `builtin://light` vs `builtin://dark`;
    /// otherwise the per-field hardcoded defaults apply. Every leaf the user
    /// JSON specifies overrides the corresponding field on the base — the
    /// override walk uses the same `resolve_theme_key_mut` machinery as
    /// `override_colors`, so the supported set of keys stays in lock-step.
    pub fn from_json(json: &str) -> Result<Self, String> {
        // Dual-parse: the typed `ThemeFile` validates the schema and gives us
        // `name` / `extends` cheaply; the raw `Value` tells us *which* keys
        // the theme names, including modifier-only keys and `null`s.
        // JSONC, as `config.json` is: `//` and `/* */` comments and trailing
        // commas are accepted.
        let mut raw: serde_json::Value =
            jsonc_parser::parse_to_serde_value(json, &Default::default())
                .map_err(|e| format!("Failed to parse theme JSON: {}", e))?;
        // A color name Fresh cannot read (a string, so the type check
        // accepts it) is ignored with a warning naming the key: the key keeps
        // the value it would have without it, rather than turning White, and
        // the rest of the theme still loads. A ported theme with one odd
        // color stays usable.
        let theme_name = raw
            .get("name")
            .and_then(|n| n.as_str())
            .unwrap_or("")
            .to_string();
        let stripped = strip_unknown_color_names(&mut raw);
        for StrippedColor { key, name, .. } in &stripped {
            tracing::warn!(
                "Theme '{}': `{}` has unknown color {:?} and is ignored",
                theme_name,
                key,
                name
            );
        }
        let theme_file: ThemeFile = serde_json::from_value(raw.clone()).map_err(|e| {
            // An untagged value's error does not say where it is, so name
            // the first key whose value is the problem.
            match first_invalid_key(&raw) {
                Some((key, err)) => format!("Failed to parse theme: invalid `{key}`: {err}"),
                None => format!("Failed to parse theme: {}", e),
            }
        })?;
        for key in Theme::unknown_keys(&raw) {
            tracing::warn!(
                "Theme '{}': `{}` is not a theme key and is ignored",
                theme_file.name,
                key
            );
        }

        let mut theme = match resolve_base_theme(&theme_file, &raw)? {
            Some(mut theme) => {
                apply_theme_overrides(&mut theme, &theme_file, &raw);
                theme
            }
            None => {
                let mut theme: Theme = theme_file.into();
                theme.fill_fallbacks(&raw);
                theme
            }
        };
        // Only the unreadable color was dropped: the modifiers bundled with
        // it still style the key.
        for StrippedColor { key, modifier, .. } in stripped {
            if let Some(modifier) = modifier {
                theme.set_modifier_key(&key, modifier);
            }
        }
        Ok(theme)
    }

    /// Give every color key the theme JSON `raw` leaves out the style of its
    /// fallback key: the first key along its fallback chain that `raw` names,
    /// or the chain's required key.
    fn fill_fallbacks(&mut self, raw: &serde_json::Value) {
        for &key in Self::COLOR_KEYS {
            if names_key(raw, key) {
                continue;
            }
            let mut source = key;
            while let Some(next) = Self::fallback_key(source) {
                source = next;
                if names_key(raw, source) {
                    break;
                }
            }
            if source == key {
                continue; // a required or optional key: nothing to fall back to
            }
            let modifier = self.resolve_modifier_key(source);
            if let (Some(color), Some(slot)) = (
                self.resolve_theme_key(source),
                self.resolve_theme_key_mut(key),
            ) {
                *slot = color;
            }
            self.set_modifier_key(key, modifier);
        }
        // An attribute-only key the theme names is a statement of its own:
        // a fallback filled into its color key must not overwrite it.
        self.apply_modifier_only_keys(raw);
    }

    /// Set the text attributes of every key the theme JSON `raw` names, from
    /// its `{color, modifier}` bundle (a bare color names none), and then the
    /// attribute-only keys.
    fn apply_named_modifiers(&mut self, raw: &serde_json::Value) {
        for (key, value) in named_values(raw) {
            if Self::is_modifier_only_key(&key) {
                continue;
            }
            if let Ok(styled) = serde_json::from_value::<StyledColorDef>(value.clone()) {
                self.set_modifier_key(&key, styled.modifier());
            }
        }
        self.apply_modifier_only_keys(raw);
    }

    /// Apply the attribute-only keys `raw` names (`editor.selection_modifier`,
    /// …). They predate `{color, modifier}` bundles and are still read; when a
    /// theme gives both, the attribute-only key wins.
    fn apply_modifier_only_keys(&mut self, raw: &serde_json::Value) {
        for (key, value) in named_values(raw) {
            let Some(slot) = self.resolve_modifier_only_key_mut(&key) else {
                continue;
            };
            if let Ok(def) = serde_json::from_value::<ModifierDef>(value.clone()) {
                *slot = Modifier::from(&def);
            }
        }
    }

    /// Set the text attributes of a color key. Returns `false` for a key that
    /// is not one.
    pub fn set_modifier_key(&mut self, key: &str, modifier: Modifier) -> bool {
        let Some(static_key) = Self::static_theme_key(key) else {
            return false;
        };
        if let Some(slot) = self.resolve_modifier_field_mut(static_key) {
            *slot = modifier;
        } else if modifier.is_empty() {
            self.key_modifiers.remove(static_key);
        } else {
            self.key_modifiers.insert(static_key, modifier);
        }
        true
    }

    /// The canonical spelling of a key: a serde alias of a field is reported
    /// as the field it names (`ui.popup_fg` → `ui.popup_text_fg`). Any other
    /// key is returned as is.
    pub fn canonical_key(key: &str) -> &str {
        match key {
            "ui.popup_fg" => "ui.popup_text_fg",
            other => other,
        }
    }

    /// Whether a color key's attributes can also be set by an attribute-only
    /// key (`editor.selection_bg` by `editor.selection_modifier`, …).
    pub fn has_modifier_only_key(color_key: &str) -> bool {
        matches!(
            color_key,
            "editor.selection_bg" | "ui.semantic_highlight_bg"
        )
    }

    /// Whether `key` names text attributes alone, with no color of its own.
    pub fn is_modifier_only_key(key: &str) -> bool {
        Self::MODIFIER_ONLY_KEYS.contains(&key)
    }

    /// The keys that name text attributes alone. Every other key is a color
    /// key, which carries its attributes in a `{color, modifier}` bundle.
    pub const MODIFIER_ONLY_KEYS: &'static [&'static str] = &[
        "editor.selection_modifier",
        "ui.semantic_highlight_modifier",
        "editor.bracket_rainbow_match_modifier",
    ];

    /// Every `"section.field"` key in the theme JSON `raw` that is not a key
    /// a theme can set — a typo, or a key from another editor's format. These
    /// are ignored when loading; [`Theme::from_json`] reports them.
    pub fn unknown_keys(raw: &serde_json::Value) -> Vec<String> {
        let mut unknown = Vec::new();
        // Top-level keys: the sections plus `name`, `extends`, and `$schema`
        // (which editors use for completion and serde ignores).
        if let Some(obj) = raw.as_object() {
            for key in obj.keys() {
                let known = THEME_SECTIONS.contains(&key.as_str())
                    || matches!(
                        key.as_str(),
                        "name" | "extends" | "chrome" | "file_icons" | "$schema"
                    );
                if !known {
                    unknown.push(key.clone());
                }
            }
        }
        for section in THEME_SECTIONS {
            let Some(obj) = raw.get(section).and_then(|v| v.as_object()) else {
                continue;
            };
            for field in obj.keys() {
                let key = format!("{}.{}", section, field);
                let canonical = Self::canonical_key(&key);
                if Self::static_theme_key(canonical).is_none()
                    && !Self::is_modifier_only_key(canonical)
                {
                    unknown.push(key);
                }
            }
        }
        if let Some(obj) = raw.get("chrome").and_then(|v| v.as_object()) {
            for field in obj.keys() {
                if !ChromeOptions::is_key(field) {
                    unknown.push(format!("chrome.{field}"));
                }
            }
            if let Some(nerd) = obj.get("nerd_font").and_then(|v| v.as_object()) {
                for field in nerd.keys() {
                    if !GlyphOptions::KEYS.contains(&field.as_str()) {
                        unknown.push(format!("chrome.nerd_font.{field}"));
                    }
                }
            }
        }
        if let Some(icons) = raw.get("file_icons").and_then(|v| v.as_object()) {
            for (group, value) in icons {
                let entries: Vec<(String, &serde_json::Value)> = match group.as_str() {
                    "by_name" | "by_extension" => value
                        .as_object()
                        .map(|m| m.iter().map(|(k, v)| (format!("{group}.{k}"), v)).collect())
                        .unwrap_or_default(),
                    "default" | "folder" | "folder_open" => vec![(group.clone(), value)],
                    _ => {
                        unknown.push(format!("file_icons.{group}"));
                        continue;
                    }
                };
                for (path, entry) in entries {
                    for field in entry.as_object().map(|o| o.keys()).into_iter().flatten() {
                        if field != "glyph" && field != "color" {
                            unknown.push(format!("file_icons.{path}.{field}"));
                        }
                    }
                }
            }
        }
        unknown
    }

    /// The slot for a key that names text attributes alone, with no color
    /// of its own (`editor.selection_modifier`, …). The color table cannot
    /// hold these, so an override of one in a theme with a base is applied
    /// through here.
    pub fn resolve_modifier_only_key_mut(&mut self, key: &str) -> Option<&mut Modifier> {
        match key {
            "editor.selection_modifier" => Some(&mut self.selection_modifier),
            "ui.semantic_highlight_modifier" => Some(&mut self.semantic_highlight_modifier),
            "editor.bracket_rainbow_match_modifier" => {
                Some(&mut self.bracket_rainbow_match_modifier)
            }
            _ => None,
        }
    }
}

/// Split a `"section.field"` theme key into its two components, returning
/// `None` when it is not exactly two dot-separated parts.
fn split_theme_key(key: &str) -> Option<(&str, &str)> {
    let (section, field) = key.split_once('.')?;
    if field.contains('.') {
        return None;
    }
    Some((section, field))
}

/// Generate the read and write theme-key resolvers from a single key -> field
/// table.
///
/// [`Theme::resolve_theme_key`] (by value) and [`Theme::resolve_theme_key_mut`]
/// (by `&mut`) map exactly the same `"section.field"` keys to the same `Theme`
/// fields. They used to be two hand-maintained ~150-line `match`es that had to
/// be kept "in lock-step" by eye — and had already drifted into different
/// orderings. Deriving both from one table makes divergence impossible by
/// construction. `color` entries are plain `Color` fields; `opt` entries are
/// `Option<Color>` fields, which are only writable once the theme JSON has set
/// them (so the mutable resolver yields `None` while they are unset).
macro_rules! theme_color_keys {
    (
        $(
            $section:literal => {
                $( $field_key:literal => $kind:tt $field:ident $(modifier $mod:ident)? $(fallback $fb:literal)? ),* $(,)?
            }
        ),* $(,)?
    ) => {
        impl Theme {
            /// Resolve a `"section.field"` theme key to its `Color` value.
            ///
            /// Returns `None` for an unrecognized key, or a malformed key that
            /// is not exactly two dot-separated parts.
            pub fn resolve_theme_key(&self, key: &str) -> Option<Color> {
                let (section, field) = split_theme_key(key)?;
                match section {
                    $(
                        $section => match field {
                            $( $field_key => theme_color_keys!(@get self, $kind $field), )*
                            _ => None,
                        },
                    )*
                    _ => None,
                }
            }

            /// The `'static` spelling of a theme key, if it is one.
            ///
            /// Generated from the same table as [`Theme::resolve_theme_key`],
            /// so validating a key and getting a name that outlives the caller
            /// are one step. Provenance wants both — a
            /// `ThemeRun` (in `fresh-editor`) borrows for `'static`
            /// — and a key parsed out of a run at paint time is a `&str` with
            /// a frame's lifetime until it comes through here.
            pub fn static_theme_key(key: &str) -> Option<&'static str> {
                let (section, field) = split_theme_key(key)?;
                match section {
                    $(
                        $section => match field {
                            $( $field_key => Some(concat!($section, ".", $field_key)), )*
                            _ => None,
                        },
                    )*
                    _ => None,
                }
            }

            /// Mutable companion to [`Theme::resolve_theme_key`]. Generated
            /// from the same table, so the readable and writable key sets stay
            /// identical by construction.
            pub fn resolve_theme_key_mut(&mut self, key: &str) -> Option<&mut Color> {
                let (section, field) = split_theme_key(key)?;
                match section {
                    $(
                        $section => match field {
                            $( $field_key => theme_color_keys!(@get_mut self, $kind $field), )*
                            _ => None,
                        },
                    )*
                    _ => None,
                }
            }

            /// Set a `"section.field"` key's color. Unlike
            /// [`Theme::resolve_theme_key_mut`], this also sets an `opt` key
            /// the theme has left unset. Returns `false` for an unknown key.
            pub fn set_theme_key(&mut self, key: &str, color: Color) -> bool {
                let Some((section, field)) = split_theme_key(key) else {
                    return false;
                };
                match section {
                    $(
                        $section => match field {
                            $( $field_key => { theme_color_keys!(@set self, $kind $field, color); true } )*
                            _ => false,
                        },
                    )*
                    _ => false,
                }
            }

            /// Text-attribute [`Modifier`] of a `"section.field"` color key.
            ///
            /// Every color key can carry attributes. A row that declares a
            /// `modifier <field>` keeps them in that field (the keys read on
            /// hot paths); every other key keeps them in
            /// [`Theme::key_modifiers`]. Unknown keys, and keys with no
            /// attributes, return `Modifier::empty()`.
            pub fn resolve_modifier_key(&self, key: &str) -> Modifier {
                let Some((section, field)) = split_theme_key(key) else {
                    return Modifier::empty();
                };
                match section {
                    $(
                        $section => match field {
                            $( $field_key => theme_color_keys!(@mod self, concat!($section, ".", $field_key) $(, $mod)?), )*
                            _ => Modifier::empty(),
                        },
                    )*
                    _ => Modifier::empty(),
                }
            }

            /// The dedicated `Modifier` field of a color key whose row
            /// declares one; `None` for every other key, whose attributes
            /// live in [`Theme::key_modifiers`]. Write attributes through
            /// [`Theme::set_modifier_key`], which handles both.
            fn resolve_modifier_field_mut(&mut self, key: &str) -> Option<&mut Modifier> {
                let (section, field) = split_theme_key(key)?;
                match section {
                    $(
                        $section => match field {
                            $( $field_key => theme_color_keys!(@mod_mut self $(, $mod)?), )*
                            _ => None,
                        },
                    )*
                    _ => None,
                }
            }

            /// Every color key, as `"section.field"`.
            pub const COLOR_KEYS: &'static [&'static str] = &[
                $( $( concat!($section, ".", $field_key), )* )*
            ];

            /// The key a color key takes its style from when a theme without
            /// a base leaves it out. `None` for a required key (see
            /// [`Theme::is_required_key`]) and for an optional `opt` key.
            pub fn fallback_key(key: &str) -> Option<&'static str> {
                let (section, field) = split_theme_key(key)?;
                match section {
                    $(
                        $section => match field {
                            $( $field_key => theme_color_keys!(@fallback $($fb)?), )*
                            _ => None,
                        },
                    )*
                    _ => None,
                }
            }

            /// Whether every theme without a base must name this key: a color
            /// key with no fallback.
            pub fn is_required_key(key: &str) -> bool {
                let Some((section, field)) = split_theme_key(key) else {
                    return false;
                };
                match section {
                    $(
                        $section => match field {
                            $( $field_key => theme_color_keys!(@required $kind $($fb)?), )*
                            _ => false,
                        },
                    )*
                    _ => false,
                }
            }
        }
    };

    // Per-field accessors. `color` fields are `Color`; `opt` fields are
    // `Option<Color>` and only resolve to a slot once set.
    (@get $self:ident, color $field:ident) => { Some($self.$field) };
    (@get $self:ident, opt $field:ident) => { $self.$field };
    (@get_mut $self:ident, color $field:ident) => { Some(&mut $self.$field) };
    (@get_mut $self:ident, opt $field:ident) => { $self.$field.as_mut() };
    (@set $self:ident, color $field:ident, $c:ident) => { $self.$field = $c };
    (@set $self:ident, opt $field:ident, $c:ident) => { $self.$field = Some($c) };

    // Modifier accessors. A row with `modifier <field>` resolves to that
    // `Modifier` field; any other row looks its key up in `key_modifiers`.
    (@mod $self:ident, $key:expr) => {
        if $self.key_modifiers.is_empty() {
            Modifier::empty()
        } else {
            $self.key_modifiers.get($key).copied().unwrap_or_default()
        }
    };
    (@mod $self:ident, $key:expr, $mod:ident) => { $self.$mod };
    (@mod_mut $self:ident) => { None };
    (@mod_mut $self:ident, $mod:ident) => { Some(&mut $self.$mod) };

    // Fallbacks. A `color` row without `fallback "<key>"` is required.
    (@fallback) => { None };
    (@fallback $fb:literal) => { Some($fb) };
    (@required color) => { true };
    (@required $kind:tt $($fb:literal)?) => { false };
}

theme_color_keys! {
    "editor" => {
        "after_eof_bg" => color after_eof_bg fallback "editor.bg",
        "bg" => color editor_bg,
        "conflict_base_bg" => color conflict_base_bg fallback "editor.current_line_bg",
        "conflict_ours_bg" => color conflict_ours_bg fallback "diagnostic.info_bg",
        "conflict_theirs_bg" => color conflict_theirs_bg fallback "diagnostic.hint_bg",
        "current_line_bg" => color current_line_bg,
        "cursor" => color cursor,
        "diff_add_bg" => color diff_add_bg fallback "diagnostic.info_bg",
        "diff_add_collision_fg" => opt diff_add_collision_fg,
        "diff_add_highlight_bg" => color diff_add_highlight_bg fallback "editor.diff_add_bg",
        "diff_modify_bg" => color diff_modify_bg fallback "diagnostic.warning_bg",
        "diff_modify_collision_fg" => opt diff_modify_collision_fg,
        "diff_remove_bg" => color diff_remove_bg fallback "diagnostic.error_bg",
        "diff_remove_collision_fg" => opt diff_remove_collision_fg,
        "diff_remove_highlight_bg" => color diff_remove_highlight_bg fallback "editor.diff_remove_bg",
        "fg" => color editor_fg,
        "inactive_cursor" => color inactive_cursor fallback "editor.line_number_fg",
        "indentation_guide_fg" => color indentation_guide_fg fallback "editor.whitespace_indicator_fg",
        "indent_rainbow_1" => color indent_rainbow_1 fallback "editor.indentation_guide_fg",
        "indent_rainbow_2" => color indent_rainbow_2 fallback "editor.indentation_guide_fg",
        "indent_rainbow_3" => color indent_rainbow_3 fallback "editor.indentation_guide_fg",
        "indent_rainbow_4" => color indent_rainbow_4 fallback "editor.indentation_guide_fg",
        "indent_rainbow_5" => color indent_rainbow_5 fallback "editor.indentation_guide_fg",
        "indent_rainbow_6" => color indent_rainbow_6 fallback "editor.indentation_guide_fg",
        "current_line_number_fg" => opt current_line_number_fg,
        "gutter_separator_fg" => color gutter_separator_fg fallback "editor.line_number_fg",
        "line_number_bg" => color line_number_bg fallback "editor.bg",
        "line_number_fg" => color line_number_fg,
        "ruler_bg" => color ruler_bg fallback "editor.current_line_bg",
        "selection_bg" => color selection_bg modifier selection_modifier,
        "whitespace_indicator_fg" => color whitespace_indicator_fg fallback "editor.line_number_fg",
        "whitespace_indicator_selected_fg" => color whitespace_indicator_selected_fg fallback "editor.whitespace_indicator_fg",
        "bracket_match_fg" => color bracket_match_fg fallback "editor.cursor",
        "bracket_rainbow_1" => color bracket_rainbow_1 fallback "syntax.keyword",
        "bracket_rainbow_2" => color bracket_rainbow_2 fallback "syntax.function",
        "bracket_rainbow_3" => color bracket_rainbow_3 fallback "syntax.type",
        "bracket_rainbow_4" => color bracket_rainbow_4 fallback "syntax.string",
        "bracket_rainbow_5" => color bracket_rainbow_5 fallback "syntax.constant",
        "bracket_rainbow_6" => color bracket_rainbow_6 fallback "syntax.variable",
    },
    "ui" => {
        "blame_header_bg" => color blame_header_bg fallback "ui.menu_bg",
        "blame_header_fg" => color blame_header_fg fallback "ui.menu_fg",
        "compose_margin_bg" => color compose_margin_bg fallback "editor.after_eof_bg",
        "dock_heading_fg" => color dock_heading_fg fallback "editor.line_number_fg",
        "file_explorer_bg" => color file_explorer_bg fallback "editor.bg",
        "file_explorer_border_fg" => color file_explorer_border_fg fallback "ui.split_separator_fg",
        "file_explorer_border_focused_fg" => color file_explorer_border_focused_fg fallback "editor.cursor",
        "file_explorer_directory_fg" => color file_explorer_directory_fg fallback "syntax.keyword",
        "file_explorer_fg" => color file_explorer_fg fallback "editor.fg",
        "file_explorer_indicator_fg" => color file_explorer_indicator_fg fallback "diagnostic.warning_fg",
        "file_explorer_current_fg" => color file_explorer_current_fg fallback "editor.cursor",
        "file_icon_fg" => opt file_icon_fg,
        "file_explorer_pinned_bg" => color file_explorer_pinned_bg fallback "editor.current_line_bg",
        "file_status_added_fg" => color file_status_added_fg fallback "diagnostic.info_fg",
        "file_status_conflicted_fg" => color file_status_conflicted_fg fallback "diagnostic.error_fg",
        "file_status_deleted_fg" => color file_status_deleted_fg fallback "diagnostic.error_fg",
        "file_status_modified_fg" => color file_status_modified_fg fallback "diagnostic.warning_fg",
        "file_status_renamed_fg" => color file_status_renamed_fg fallback "diagnostic.info_fg",
        "file_status_untracked_fg" => color file_status_untracked_fg fallback "diagnostic.hint_fg",
        "help_bg" => color help_bg,
        "help_fg" => color help_fg,
        "help_indicator_bg" => color help_indicator_bg,
        "help_indicator_fg" => color help_indicator_fg,
        "help_key_fg" => color help_key_fg,
        "help_separator_fg" => color help_separator_fg,
        "inline_code_bg" => color inline_code_bg fallback "editor.current_line_bg",
        "list_drop_target_bg" => color list_drop_target_bg fallback "ui.tab_drop_zone_bg",
        "menu_active_bg" => color menu_active_bg fallback "ui.popup_selection_bg",
        "menu_active_fg" => color menu_active_fg fallback "ui.popup_selection_fg",
        "menu_bg" => color menu_bg fallback "ui.tab_inactive_bg",
        "menu_border_fg" => color menu_border_fg fallback "ui.popup_border_fg",
        "menu_disabled_bg" => color menu_disabled_bg fallback "ui.menu_dropdown_bg",
        "menu_disabled_fg" => color menu_disabled_fg fallback "editor.line_number_fg",
        "menu_dropdown_bg" => color menu_dropdown_bg fallback "ui.popup_bg",
        "menu_dropdown_fg" => color menu_dropdown_fg fallback "ui.popup_text_fg",
        "menu_fg" => color menu_fg fallback "ui.tab_inactive_fg",
        "menu_highlight_bg" => color menu_highlight_bg fallback "ui.popup_selection_bg",
        "menu_highlight_fg" => color menu_highlight_fg fallback "ui.popup_selection_fg",
        "menu_hover_bg" => color menu_hover_bg fallback "ui.menu_highlight_bg",
        "menu_hover_fg" => color menu_hover_fg fallback "ui.menu_highlight_fg",
        "menu_separator_fg" => color menu_separator_fg fallback "ui.menu_border_fg",
        "popup_bg" => color popup_bg,
        "popup_border_fg" => color popup_border_fg,
        "popup_selection_bg" => color popup_selection_bg,
        "popup_selection_fg" => color popup_selection_fg fallback "ui.popup_text_fg",
        "popup_text_fg" => color popup_text_fg,
        "prompt_bg" => color prompt_bg,
        "prompt_fg" => color prompt_fg,
        "prompt_selection_bg" => color prompt_selection_bg,
        "prompt_selection_fg" => color prompt_selection_fg,
        "scrollbar_thumb_fg" => color scrollbar_thumb_fg fallback "editor.line_number_fg",
        "scrollbar_thumb_hover_fg" => color scrollbar_thumb_hover_fg fallback "ui.scrollbar_thumb_fg",
        "scrollbar_track_fg" => color scrollbar_track_fg fallback "editor.current_line_bg",
        "scrollbar_track_hover_fg" => color scrollbar_track_hover_fg fallback "ui.scrollbar_track_fg",
        "semantic_highlight_bg" => color semantic_highlight_bg modifier semantic_highlight_modifier fallback "editor.current_line_bg",
        "settings_selected_bg" => color settings_selected_bg fallback "ui.popup_selection_bg",
        "settings_selected_fg" => color settings_selected_fg fallback "ui.popup_selection_fg",
        "split_separator_fg" => color split_separator_fg,
        "split_separator_hover_fg" => color split_separator_hover_fg fallback "ui.split_separator_fg",
        "status_bar_bg" => color status_bar_bg,
        "status_bar_fg" => color status_bar_fg,
        "status_error_indicator_bg" => color status_error_indicator_bg fallback "diagnostic.error_bg",
        "status_error_indicator_fg" => color status_error_indicator_fg fallback "diagnostic.error_fg",
        "status_error_indicator_hover_bg" => color status_error_indicator_hover_bg fallback "ui.status_error_indicator_bg",
        "status_error_indicator_hover_fg" => color status_error_indicator_hover_fg fallback "ui.status_error_indicator_fg",
        "status_lsp_actionable_bg" => color status_lsp_actionable_bg fallback "ui.status_warning_indicator_bg",
        "status_lsp_actionable_fg" => color status_lsp_actionable_fg fallback "ui.status_warning_indicator_fg",
        "status_lsp_on_bg" => color status_lsp_on_bg fallback "ui.status_bar_bg",
        "status_lsp_on_fg" => color status_lsp_on_fg fallback "ui.status_bar_fg",
        "status_palette_bg" => color status_palette_bg fallback "ui.status_bar_bg",
        "status_outer_bg" => color status_outer_bg fallback "ui.status_bar_bg",
        "status_outer_fg" => color status_outer_fg fallback "ui.status_bar_fg",
        "status_inner_bg" => color status_inner_bg fallback "ui.status_bar_bg",
        "status_inner_fg" => color status_inner_fg fallback "ui.status_bar_fg",
        "status_palette_fg" => color status_palette_fg fallback "ui.status_bar_fg",
        "status_separator_bg" => color status_separator_bg fallback "ui.status_bar_bg",
        "status_separator_fg" => color status_separator_fg fallback "ui.status_bar_fg",
        "status_warning_indicator_bg" => color status_warning_indicator_bg fallback "diagnostic.warning_bg",
        "status_warning_indicator_fg" => color status_warning_indicator_fg fallback "diagnostic.warning_fg",
        "status_warning_indicator_hover_bg" => color status_warning_indicator_hover_bg fallback "ui.status_warning_indicator_bg",
        "status_warning_indicator_hover_fg" => color status_warning_indicator_hover_fg fallback "ui.status_warning_indicator_fg",
        "suggestion_bg" => color suggestion_bg,
        "suggestion_fg" => color suggestion_fg fallback "ui.popup_text_fg",
        "suggestion_selected_bg" => color suggestion_selected_bg,
        "tab_active_bg" => color tab_active_bg,
        "tab_active_fg" => color tab_active_fg,
        "tab_close_hover_fg" => color tab_close_hover_fg fallback "diagnostic.error_fg",
        "tab_drop_zone_bg" => color tab_drop_zone_bg fallback "editor.selection_bg",
        "tab_drop_zone_border" => color tab_drop_zone_border fallback "ui.tab_active_fg",
        "tab_hover_bg" => color tab_hover_bg fallback "ui.tab_inactive_bg",
        "tab_inactive_bg" => color tab_inactive_bg,
        "tab_inactive_fg" => color tab_inactive_fg,
        "tab_separator_bg" => color tab_separator_bg,
        "tab_separator_fg" => color tab_separator_fg fallback "ui.tab_inactive_fg",
        "terminal_ansi_black" => opt terminal_ansi_black,
        "terminal_ansi_red" => opt terminal_ansi_red,
        "terminal_ansi_green" => opt terminal_ansi_green,
        "terminal_ansi_yellow" => opt terminal_ansi_yellow,
        "terminal_ansi_blue" => opt terminal_ansi_blue,
        "terminal_ansi_magenta" => opt terminal_ansi_magenta,
        "terminal_ansi_cyan" => opt terminal_ansi_cyan,
        "terminal_ansi_white" => opt terminal_ansi_white,
        "terminal_ansi_bright_black" => opt terminal_ansi_bright_black,
        "terminal_ansi_bright_red" => opt terminal_ansi_bright_red,
        "terminal_ansi_bright_green" => opt terminal_ansi_bright_green,
        "terminal_ansi_bright_yellow" => opt terminal_ansi_bright_yellow,
        "terminal_ansi_bright_blue" => opt terminal_ansi_bright_blue,
        "terminal_ansi_bright_magenta" => opt terminal_ansi_bright_magenta,
        "terminal_ansi_bright_cyan" => opt terminal_ansi_bright_cyan,
        "terminal_ansi_bright_white" => opt terminal_ansi_bright_white,
        "terminal_bg" => color terminal_bg fallback "editor.bg",
        "terminal_fg" => color terminal_fg fallback "editor.fg",
        "text_input_selection_bg" => color text_input_selection_bg fallback "ui.popup_selection_bg",
        "tour_step_bg" => color tour_step_bg fallback "ui.popup_selection_bg",
    },
    "syntax" => {
        "attribute" => color syntax_attribute modifier syntax_attribute_modifier fallback "syntax.constant",
        "comment" => color syntax_comment modifier syntax_comment_modifier,
        "constant" => color syntax_constant modifier syntax_constant_modifier,
        "function" => color syntax_function modifier syntax_function_modifier,
        "keyword" => color syntax_keyword modifier syntax_keyword_modifier,
        "number" => color syntax_number modifier syntax_number_modifier fallback "syntax.constant",
        "operator" => color syntax_operator modifier syntax_operator_modifier,
        "property" => color syntax_property modifier syntax_property_modifier fallback "syntax.variable",
        "punctuation_bracket" => color syntax_punctuation_bracket modifier syntax_punctuation_bracket_modifier fallback "syntax.operator",
        "punctuation_delimiter" => color syntax_punctuation_delimiter modifier syntax_punctuation_delimiter_modifier fallback "syntax.operator",
        "string" => color syntax_string modifier syntax_string_modifier,
        "type" => color syntax_type modifier syntax_type_modifier,
        "variable" => color syntax_variable modifier syntax_variable_modifier,
        "variable_builtin" => color syntax_variable_builtin modifier syntax_variable_builtin_modifier fallback "syntax.keyword",
    },
    "diagnostic" => {
        "error_bg" => color diagnostic_error_bg,
        "error_fg" => color diagnostic_error_fg,
        "hint_bg" => color diagnostic_hint_bg,
        "hint_fg" => color diagnostic_hint_fg,
        "info_bg" => color diagnostic_info_bg,
        "info_fg" => color diagnostic_info_fg,
        "warning_bg" => color diagnostic_warning_bg,
        "warning_fg" => color diagnostic_warning_fg,
    },
    "search" => {
        "current_match_bg" => color search_current_match_bg fallback "editor.selection_bg",
        "current_match_fg" => color search_current_match_fg modifier search_current_match_modifier fallback "editor.fg",
        "label_bg" => color search_label_bg fallback "syntax.keyword",
        "label_fg" => color search_label_fg fallback "editor.bg",
        "match_bg" => color search_match_bg,
        "match_fg" => color search_match_fg,
    },
}

impl Theme {
    /// Return the independently configurable indentation-guide color for a
    /// zero-based nesting depth, cycling after the sixth level.
    pub fn indent_rainbow_color(&self, depth: usize) -> Color {
        match depth % 6 {
            0 => self.indent_rainbow_1,
            1 => self.indent_rainbow_2,
            2 => self.indent_rainbow_3,
            3 => self.indent_rainbow_4,
            4 => self.indent_rainbow_5,
            _ => self.indent_rainbow_6,
        }
    }

    /// The embedded terminal's 16 ANSI colors, by number; `None` for each
    /// the theme leaves unset.
    pub fn terminal_ansi(&self) -> [Option<Color>; 16] {
        [
            self.terminal_ansi_black,
            self.terminal_ansi_red,
            self.terminal_ansi_green,
            self.terminal_ansi_yellow,
            self.terminal_ansi_blue,
            self.terminal_ansi_magenta,
            self.terminal_ansi_cyan,
            self.terminal_ansi_white,
            self.terminal_ansi_bright_black,
            self.terminal_ansi_bright_red,
            self.terminal_ansi_bright_green,
            self.terminal_ansi_bright_yellow,
            self.terminal_ansi_bright_blue,
            self.terminal_ansi_bright_magenta,
            self.terminal_ansi_bright_cyan,
            self.terminal_ansi_bright_white,
        ]
    }

    /// The theme key of [`Theme::indent_rainbow_color`]'s nesting depth.
    pub fn indent_rainbow_key(depth: usize) -> &'static str {
        match depth % 6 {
            0 => "editor.indent_rainbow_1",
            1 => "editor.indent_rainbow_2",
            2 => "editor.indent_rainbow_3",
            3 => "editor.indent_rainbow_4",
            4 => "editor.indent_rainbow_5",
            _ => "editor.indent_rainbow_6",
        }
    }

    /// Apply a map of `"section.field" -> Color` overrides to the running
    /// theme in-place. Returns the number of keys that matched a known
    /// theme field. Unknown keys are silently dropped so a typo in a fast
    /// animation loop doesn't crash the caller.
    pub fn override_colors<I, K>(&mut self, overrides: I) -> usize
    where
        I: IntoIterator<Item = (K, Color)>,
        K: AsRef<str>,
    {
        let mut applied = 0;
        for (key, color) in overrides {
            if let Some(slot) = self.resolve_theme_key_mut(key.as_ref()) {
                *slot = color;
                applied += 1;
            }
        }
        applied
    }
}

/// Paint a [`Style`] with a theme key: the key's color **and** its text
/// attributes, together.
///
/// Every theme key may carry attributes (`{"color": …, "modifier": […]}`), so
/// a renderer that sets only a key's color drops whatever the theme asked
/// for. Going through these keeps the two from coming apart:
/// `Style::default().theme_fg(theme, "editor.line_number_fg")` rather than
/// `Style::default().fg(theme.line_number_fg)`.
///
/// Attributes add up: a cell painted with an fg key and a bg key gets both
/// keys' attributes. An optional key the theme leaves unset, or an unknown key
/// (a bug, which debug builds assert on), leaves the style as it was.
pub trait ThemeStyle: Sized {
    /// Set the foreground to `key`'s color and add `key`'s attributes.
    fn theme_fg(self, theme: &Theme, key: &str) -> Self;
    /// Set the background to `key`'s color and add `key`'s attributes.
    fn theme_bg(self, theme: &Theme, key: &str) -> Self;
}

impl ThemeStyle for ratatui::style::Style {
    fn theme_fg(self, theme: &Theme, key: &str) -> Self {
        let Some(color) = theme.resolve_theme_key(key) else {
            debug_assert!(
                Theme::static_theme_key(key).is_some(),
                "`{key}` is not a theme key"
            );
            return self; // an optional key the theme leaves unset
        };
        self.fg(color).add_modifier(theme.resolve_modifier_key(key))
    }

    fn theme_bg(self, theme: &Theme, key: &str) -> Self {
        let Some(color) = theme.resolve_theme_key(key) else {
            debug_assert!(
                Theme::static_theme_key(key).is_some(),
                "`{key}` is not a theme key"
            );
            return self; // an optional key the theme leaves unset
        };
        self.bg(color).add_modifier(theme.resolve_modifier_key(key))
    }
}

// =============================================================================
// Theme Schema Generation for Plugin API
// =============================================================================

/// Returns the raw JSON Schema for ThemeFile, generated by schemars.
/// The schema uses standard JSON Schema format with $ref for type references.
/// Plugins are responsible for parsing and resolving $ref references.
///
/// Each color field with a fallback carries it as `x-fallback` (the
/// `"section.field"` it takes its color from when a theme leaves it out),
/// from the same table the loader fills fallbacks from, so an editor can keep
/// a key that follows its fallback following it.
pub fn get_theme_schema() -> serde_json::Value {
    use schemars::schema_for;
    let schema = schema_for!(ThemeFile);
    let mut json = serde_json::to_value(&schema).unwrap_or_default();
    publish_fallbacks(&mut json);
    json
}

/// Write each color key's fallback into its field's schema (`x-fallback`).
fn publish_fallbacks(schema: &mut serde_json::Value) {
    for key in Theme::COLOR_KEYS {
        let (Some(fallback), Some((section, field))) =
            (Theme::fallback_key(key), split_theme_key(key))
        else {
            continue;
        };
        let def = schema
            .pointer(&format!("/properties/{section}/$ref"))
            .and_then(|r| r.as_str())
            .and_then(|r| r.strip_prefix("#/$defs/"))
            .map(str::to_string);
        let Some(def) = def else { continue };
        if let Some(field) = schema
            .pointer_mut(&format!("/$defs/{def}/properties/{field}"))
            .and_then(|f| f.as_object_mut())
        {
            field.insert("x-fallback".into(), fallback.into());
        }
    }
}

/// Returns a map of built-in theme names to their JSON content.
pub fn get_builtin_themes() -> serde_json::Value {
    let mut map = serde_json::Map::new();
    for theme in BUILTIN_THEMES {
        map.insert(
            theme.name.to_string(),
            serde_json::Value::String(theme.json.to_string()),
        );
    }
    serde_json::Value::Object(map)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_load_builtin_theme() {
        let dark = Theme::load_builtin(THEME_DARK).expect("Dark theme must exist");
        assert_eq!(dark.name, THEME_DARK);

        let light = Theme::load_builtin(THEME_LIGHT).expect("Light theme must exist");
        assert_eq!(light.name, THEME_LIGHT);

        let high_contrast =
            Theme::load_builtin(THEME_HIGH_CONTRAST).expect("High contrast theme must exist");
        assert_eq!(high_contrast.name, THEME_HIGH_CONTRAST);

        let terminal = Theme::load_builtin(THEME_TERMINAL).expect("Terminal theme must exist");
        assert_eq!(terminal.name, THEME_TERMINAL);
        // The terminal theme defers to the host palette: backgrounds and
        // primary text use Color::Reset so the terminal's own colors
        // (including transparency) show through.
        assert_eq!(terminal.editor_bg, Color::Reset);
        assert_eq!(terminal.editor_fg, Color::Reset);
        assert_eq!(terminal.terminal_bg, Color::Reset);
        // The selection is a colour from the terminal's own palette, not
        // reverse video: a terminal draws its block cursor by inverting the
        // cell, and on a reverse-video selection the two inversions cancel —
        // the selected character under the cursor read as unselected.
        assert_eq!(terminal.selection_bg, Color::Blue);
        assert!(!terminal.selection_modifier.contains(Modifier::REVERSED));
        // The occurrence highlight still uses SGR attributes, which emphasise
        // against whatever fg/bg the terminal already has.
        assert!(terminal
            .semantic_highlight_modifier
            .contains(Modifier::BOLD));
    }

    #[test]
    fn test_suggestion_fg_falls_back_and_contrasts() {
        // Regression: the overlay prompt (Live Grep) drew its title/input
        // on `suggestion_bg`/`editor_bg` but borrowed `prompt_fg` for the
        // text. Dracula's `prompt_fg` equals its editor background, so the
        // text was invisible. `suggestion_fg` is the dedicated foreground
        // for that surface; when a theme omits it, it falls back to
        // `popup_text_fg` (never `prompt_fg`).
        let dracula = Theme::load_builtin(THEME_DRACULA).expect("Dracula theme must exist");
        assert_eq!(
            dracula.suggestion_fg, dracula.popup_text_fg,
            "suggestion_fg should fall back to popup_text_fg when unset"
        );
        assert_ne!(
            dracula.suggestion_fg, dracula.suggestion_bg,
            "suggestion_fg must contrast with suggestion_bg, not vanish into it"
        );
    }

    /// The embedded terminal's ANSI colors are read, kept through a save, and
    /// known by key, each as itself; one a theme leaves out is unset.
    #[test]
    fn terminal_ansi_colors_are_theme_keys() {
        let names = [
            "black", "red", "green", "yellow", "blue", "magenta", "cyan", "white",
        ];
        let keys: Vec<String> = names
            .iter()
            .map(|n| format!("terminal_ansi_{n}"))
            .chain(names.iter().map(|n| format!("terminal_ansi_bright_{n}")))
            .collect();
        let ui: serde_json::Map<_, _> = keys
            .iter()
            .enumerate()
            .map(|(n, key)| (key.clone(), serde_json::json!([n, 1, 2])))
            .collect();
        let json = serde_json::json!({ "name": "ansi", "ui": ui }).to_string();
        let theme = Theme::from_json(&json).unwrap();
        let expected: [_; 16] = std::array::from_fn(|n| Some(Color::Rgb(n as u8, 1, 2)));
        assert_eq!(theme.terminal_ansi(), expected);
        for (key, color) in keys.iter().zip(expected) {
            assert_eq!(theme.resolve_theme_key(&format!("ui.{key}")), color);
        }
        let saved = serde_json::to_string(&ThemeFile::from(theme)).unwrap();
        assert_eq!(Theme::from_json(&saved).unwrap().terminal_ansi(), expected);

        let unset = Theme::load_builtin(THEME_DARK).unwrap();
        assert_eq!(unset.terminal_ansi(), [None; 16]);
    }

    #[test]
    fn test_modifier_def_round_trip() {
        let cases = [
            (vec!["reversed"], Modifier::REVERSED),
            (
                vec!["bold", "underlined"],
                Modifier::BOLD | Modifier::UNDERLINED,
            ),
            (vec!["italic", "dim"], Modifier::ITALIC | Modifier::DIM),
            (vec!["reverse"], Modifier::REVERSED),     // alias
            (vec!["underline"], Modifier::UNDERLINED), // alias
        ];
        for (strs, expected) in cases {
            let def = ModifierDef(strs.iter().map(|s| s.to_string()).collect());
            let m: Modifier = (&def).into();
            assert_eq!(m, expected, "ModifierDef({:?}) -> Modifier", strs);
        }
    }

    #[test]
    fn test_modifier_def_unknown_strings_are_dropped() {
        // A typo in a theme JSON shouldn't crash a render — unknown
        // modifier names are silently dropped.
        let def = ModifierDef(vec!["reversed".into(), "wibble".into(), "bold".into()]);
        let m: Modifier = (&def).into();
        assert_eq!(m, Modifier::REVERSED | Modifier::BOLD);
    }

    #[test]
    fn syntax_modifiers_parse_and_map_to_theme_keys() {
        // A syntax key is either a bare color or a `{color, modifier}` bundle.
        let theme = Theme::from_json(
            r#"{
                "name": "syntax-attributes",
                "syntax": {
                    "keyword": { "color": [1, 2, 3], "modifier": ["bold", "underlined"] },
                    "comment": { "color": [4, 5, 6], "modifier": ["italic", "dim"] },
                    "string": [7, 8, 9]
                }
            }"#,
        )
        .unwrap();

        // The bundle sets both the color and its attributes.
        assert_eq!(theme.syntax_keyword, Color::Rgb(1, 2, 3));
        assert_eq!(
            theme.resolve_modifier_key("syntax.keyword"),
            Modifier::BOLD | Modifier::UNDERLINED
        );
        assert_eq!(theme.syntax_comment, Color::Rgb(4, 5, 6));
        assert_eq!(
            theme.resolve_modifier_key("syntax.comment"),
            Modifier::ITALIC | Modifier::DIM
        );
        // A bare color carries no attributes.
        assert_eq!(theme.syntax_string, Color::Rgb(7, 8, 9));
        assert!(theme.resolve_modifier_key("syntax.string").is_empty());
    }

    #[test]
    fn bare_color_override_clears_base_modifier() {
        // The value fully defines the style: overriding a keyword that the
        // base theme rendered bold with a bare color drops the bold.
        let theme = Theme::from_json(
            r#"{
                "name": "clears-modifier",
                "extends": "builtin://dark",
                "syntax": {
                    "keyword": { "color": [1, 2, 3], "modifier": ["bold"] }
                }
            }"#,
        )
        .unwrap();
        assert_eq!(theme.resolve_modifier_key("syntax.keyword"), Modifier::BOLD);

        let cleared = Theme::from_json(
            r#"{
                "name": "clears-modifier",
                "extends": "builtin://dark",
                "syntax": { "keyword": [1, 2, 3] }
            }"#,
        )
        .unwrap();
        assert!(cleared.resolve_modifier_key("syntax.keyword").is_empty());
    }

    #[test]
    fn current_search_match_style_comes_from_the_theme() {
        // Bundled themes name the keys, and draw the current match bold.
        let dark = Theme::load_builtin(THEME_DARK).unwrap();
        assert_eq!(dark.search_current_match_bg, Color::Rgb(64, 170, 230));
        assert_eq!(dark.search_current_match_modifier, Modifier::BOLD);
        assert_eq!(
            dark.resolve_modifier_key("search.current_match_fg"),
            Modifier::BOLD
        );

        // A theme can pick other attributes, or none with a bare color.
        let underlined = Theme::from_json(
            r#"{
                "name": "current-match-underlined",
                "extends": "builtin://dark",
                "search": {
                    "current_match_fg": { "color": [1, 2, 3], "modifier": ["underlined"] }
                }
            }"#,
        )
        .unwrap();
        assert_eq!(underlined.search_current_match_fg, Color::Rgb(1, 2, 3));
        assert_eq!(
            underlined.search_current_match_modifier,
            Modifier::UNDERLINED
        );

        let plain = Theme::from_json(
            r#"{
                "name": "current-match-plain",
                "extends": "builtin://dark",
                "search": { "current_match_fg": [1, 2, 3] }
            }"#,
        )
        .unwrap();
        assert!(plain.search_current_match_modifier.is_empty());
    }

    #[test]
    fn current_search_match_falls_back_to_the_selection() {
        let theme = standalone(serde_json::json!({
            "editor": { "selection_bg": [40, 50, 60], "fg": [10, 20, 30] }
        }));
        assert_eq!(theme.search_current_match_bg, Color::Rgb(40, 50, 60));
        assert_eq!(theme.search_current_match_fg, Color::Rgb(10, 20, 30));
        assert!(theme.search_current_match_modifier.is_empty());
    }

    /// A standalone theme: names every required key (all `[1, 1, 1]`), plus
    /// the keys in `extra` (`{"section": {"key": value}}`).
    fn standalone(extra: serde_json::Value) -> Theme {
        let mut raw = serde_json::json!({ "name": "standalone" });
        for key in Theme::COLOR_KEYS
            .iter()
            .filter(|k| Theme::is_required_key(k))
        {
            let (section, field) = split_theme_key(key).unwrap();
            raw[section][field] = serde_json::json!([1, 1, 1]);
        }
        for (section, keys) in extra.as_object().unwrap() {
            for (field, value) in keys.as_object().unwrap() {
                raw[section][field] = value.clone();
            }
        }
        Theme::from_json(&raw.to_string()).unwrap()
    }

    /// The required keys are the keys of the first theme file format; every
    /// other color key falls back, along a chain with no cycles, to one.
    #[test]
    fn every_fallback_chain_ends_at_a_required_key() {
        let required: Vec<_> = Theme::COLOR_KEYS
            .iter()
            .filter(|k| Theme::is_required_key(k))
            .collect();
        // 48: `editor.line_number_bg` falls back to `editor.bg` now that the
        // gutter paints it.
        assert_eq!(required.len(), 48);
        for &key in Theme::COLOR_KEYS {
            let mut current = key;
            let mut steps = 0;
            while let Some(next) = Theme::fallback_key(current) {
                assert!(
                    Theme::COLOR_KEYS.contains(&next),
                    "{key}: unknown fallback {next}"
                );
                current = next;
                steps += 1;
                assert!(steps < Theme::COLOR_KEYS.len(), "{key}: fallback cycle");
            }
            let optional = Theme::fallback_key(key).is_none() && !Theme::is_required_key(key);
            assert!(
                optional || Theme::is_required_key(current),
                "{key}: chain ends at {current}, which is not required"
            );
        }
    }

    /// Built-in themes are standalone: each names every required key.
    #[test]
    fn builtin_themes_name_every_required_key() {
        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json).unwrap();
            for key in Theme::COLOR_KEYS
                .iter()
                .filter(|k| Theme::is_required_key(k))
            {
                assert!(names_key(&raw, key), "{}: missing {key}", builtin.name);
            }
        }
    }

    /// A key a standalone theme leaves out follows its chain to the first key
    /// the theme names.
    #[test]
    fn standalone_theme_follows_the_fallback_chain() {
        // menu_hover_bg -> menu_highlight_bg -> popup_selection_bg (required).
        let theme = standalone(serde_json::json!({
            "ui": { "status_bar_fg": [7, 7, 7], "popup_selection_bg": [8, 8, 8] }
        }));
        assert_eq!(theme.status_separator_fg, Color::Rgb(7, 7, 7));
        assert_eq!(theme.menu_hover_bg, Color::Rgb(8, 8, 8));

        let named_midway = standalone(serde_json::json!({
            "ui": { "popup_selection_bg": [8, 8, 8], "menu_highlight_bg": [9, 9, 9] }
        }));
        assert_eq!(named_midway.menu_hover_bg, Color::Rgb(9, 9, 9));
    }

    /// A styled key that falls back to another styled key takes its text
    /// attributes along with its color.
    #[test]
    fn fallback_carries_text_attributes() {
        let theme = standalone(serde_json::json!({
            "syntax": { "keyword": { "color": [5, 5, 5], "modifier": ["bold"] } }
        }));
        assert_eq!(theme.syntax_variable_builtin, Color::Rgb(5, 5, 5));
        assert_eq!(theme.syntax_variable_builtin_modifier, Modifier::BOLD);
    }

    #[test]
    fn syntax_modifiers_survive_theme_round_trip() {
        let mut theme = Theme::load_builtin(THEME_DARK).unwrap();
        theme.syntax_function_modifier = Modifier::BOLD | Modifier::ITALIC;

        let file: ThemeFile = theme.into();
        let round_tripped: Theme = file.into();

        assert_eq!(
            round_tripped.syntax_function_modifier,
            Modifier::BOLD | Modifier::ITALIC
        );
    }

    #[test]
    fn test_themes_without_modifier_default_to_empty() {
        // Existing themes (no `*_modifier` keys in their JSON) must
        // resolve to Modifier::empty() — i.e. the new fields are
        // backward compatible and don't change rendering for old
        // themes.
        let dark = Theme::load_builtin(THEME_DARK).expect("Dark theme must exist");
        assert!(dark.selection_modifier.is_empty());
        assert!(dark.semantic_highlight_modifier.is_empty());
        assert!(dark.syntax_keyword_modifier.is_empty());
        assert!(dark.syntax_comment_modifier.is_empty());
    }

    #[test]
    fn test_bg_key_modifier_lookup() {
        let terminal = Theme::load_builtin(THEME_TERMINAL).expect("Terminal theme must exist");
        // Overlay-driven highlights pick up the same modifier the
        // direct-paint path uses, keyed by bg theme key. The terminal theme
        // still writes its highlight with the attribute-only key; its
        // selection is a plain palette colour now.
        assert!(terminal
            .resolve_modifier_key("editor.selection_bg")
            .is_empty());
        assert!(terminal
            .resolve_modifier_key("ui.semantic_highlight_bg")
            .contains(Modifier::BOLD));
        // Keys the theme gives no attributes, and unknown keys, yield empty
        // so we don't accidentally style other UI regions.
        assert!(terminal
            .resolve_modifier_key("ui.popup_selection_bg")
            .is_empty());
        assert!(terminal.resolve_modifier_key("nonsense").is_empty());
    }

    #[test]
    fn test_modifier_round_trip_via_theme_file() {
        // Theme -> ThemeFile -> Theme preserves modifiers.
        let original = Theme::load_builtin(THEME_TERMINAL).expect("Terminal theme must exist");
        let file: ThemeFile = original.clone().into();
        let json = serde_json::to_string(&file).expect("serialize");
        let parsed: ThemeFile = serde_json::from_str(&json).expect("parse");
        let round_tripped: Theme = parsed.into();
        assert_eq!(
            round_tripped.selection_modifier,
            original.selection_modifier
        );
        assert_eq!(
            round_tripped.semantic_highlight_modifier,
            original.semantic_highlight_modifier
        );
    }

    #[test]
    fn test_builtin_themes_match_schema() {
        for theme in BUILTIN_THEMES {
            let _: ThemeFile = serde_json::from_str(theme.json)
                .unwrap_or_else(|_| panic!("Theme '{}' does not match schema", theme.name));
        }
    }

    #[test]
    fn test_from_json() {
        let json = r#"{"name":"test","editor":{},"ui":{},"search":{},"diagnostic":{},"syntax":{}}"#;
        let theme = Theme::from_json(json).expect("Should parse minimal theme");
        assert_eq!(theme.name, "test");
    }

    /// Regression test for #1281: a user theme that follows the minimal example
    /// in `docs/features/themes.md` (only `name`, `editor`, `syntax` — no `ui`,
    /// `search`, or `diagnostic` sections) must load successfully. Before the
    /// fix, `serde_json::from_str::<ThemeFile>` errored with `missing field
    /// `ui``, the loader silently dropped the theme, and the user saw
    /// "Failed to load theme" in the status bar.
    ///
    /// Beyond loading, this also pins the auto-inheritance behavior: with a
    /// cream `editor.bg`, the unspecified UI/diagnostic colors must come from
    /// `builtin://light` (so the theme reads coherently end-to-end), not from
    /// the dark-flavored hardcoded fallbacks.
    #[test]
    fn test_minimal_user_theme_from_issue_1281_loads() {
        // Verbatim from https://github.com/sinelaw/fresh/issues/1281
        let json = r#"{
  "name": "gruvbox-light-orange",
  "editor": {
    "bg": [251, 241, 199],
    "fg": [60, 56, 54],
    "cursor": [254, 128, 25],
    "selection_bg": [213, 196, 161]
  },
  "syntax": {
    "keyword": [175, 58, 3],
    "string": [152, 151, 26],
    "comment": [146, 131, 116]
  }
}"#;
        let theme = Theme::from_json(json)
            .expect("Theme from issue #1281 should parse without `ui`/`search`/`diagnostic`");
        assert_eq!(theme.name, "gruvbox-light-orange");

        // Explicit fields land where expected.
        assert_eq!(theme.editor_bg, Color::Rgb(251, 241, 199));
        assert_eq!(theme.editor_fg, Color::Rgb(60, 56, 54));
        assert_eq!(theme.cursor, Color::Rgb(254, 128, 25));
        assert_eq!(theme.selection_bg, Color::Rgb(213, 196, 161));
        assert_eq!(theme.syntax_keyword, Color::Rgb(175, 58, 3));
        assert_eq!(theme.syntax_string, Color::Rgb(152, 151, 26));
        assert_eq!(theme.syntax_comment, Color::Rgb(146, 131, 116));

        // Auto-inheritance: cream bg → `builtin://light` is the base. The
        // unspecified UI/diagnostic colors should match the light builtin's
        // values — not the dark-flavored hardcoded fallbacks.
        let light = Theme::load_builtin(THEME_LIGHT).expect("light builtin");
        assert_eq!(
            theme.status_bar_fg, light.status_bar_fg,
            "ui.status_bar_fg should inherit from builtin://light when bg is bright"
        );
        assert_eq!(
            theme.diagnostic_error_fg, light.diagnostic_error_fg,
            "diagnostic.error_fg should inherit from builtin://light when bg is bright"
        );
        assert_eq!(
            theme.menu_bg, light.menu_bg,
            "ui.menu_bg should inherit from builtin://light when bg is bright"
        );
    }

    /// A user theme with an explicit `extends` must inherit from that base —
    /// even when auto-inference would have picked something different.
    #[test]
    fn test_extends_explicit_builtin_wins_over_auto_infer() {
        // `editor.bg` is dark (would auto-infer `dark`), but `extends` asks
        // for `light`. The explicit choice must win.
        let json = r#"{
            "name": "explicit-light",
            "extends": "builtin://light",
            "editor": { "bg": [0, 0, 0] }
        }"#;
        let theme = Theme::from_json(json).expect("extends should resolve");
        let light = Theme::load_builtin(THEME_LIGHT).expect("light builtin");

        // Override applied.
        assert_eq!(theme.editor_bg, Color::Rgb(0, 0, 0));
        // Unspecified fields come from the explicit base, not from auto-infer.
        assert_eq!(theme.menu_bg, light.menu_bg);
        assert_eq!(theme.tab_active_bg, light.tab_active_bg);
        assert_eq!(theme.diagnostic_warning_fg, light.diagnostic_warning_fg);
    }

    /// Bare-name `extends` (e.g. `"dark"`) is the legacy form accepted by the
    /// rest of the registry (`ThemeRegistry::resolve_key`), so we accept it
    /// here too — being strict about a `builtin://` prefix would just be a
    /// papercut for users hand-writing a theme JSON.
    #[test]
    fn test_extends_bare_builtin_name_works() {
        let json = r#"{ "name": "x", "extends": "high-contrast" }"#;
        let theme = Theme::from_json(json).expect("bare-name extends should resolve");
        let hc = Theme::load_builtin("high-contrast").expect("hc builtin");
        assert_eq!(theme.menu_bg, hc.menu_bg);
    }

    /// An unknown `extends` target must produce a clear error that names what
    /// went wrong and lists the valid alternatives — anything less leaves the
    /// user staring at the same opaque "Failed to load theme" message that
    /// motivated #1281 in the first place.
    #[test]
    fn test_extends_unknown_builtin_errors_with_helpful_message() {
        let json = r#"{ "name": "x", "extends": "builtin://no-such-theme" }"#;
        let err = Theme::from_json(json).expect_err("unknown extends must error");
        assert!(
            err.contains("no-such-theme"),
            "error should quote the bad value, got: {}",
            err
        );
        assert!(
            err.contains("dark") && err.contains("light"),
            "error should list available builtins, got: {}",
            err
        );
    }

    /// Auto-inference picks `dark` for a clearly-dark `editor.bg`. Mirrors
    /// the light path tested in the #1281 regression so both branches stay
    /// honest.
    #[test]
    fn test_auto_infer_dark_base_from_dark_bg() {
        let json = r#"{ "name": "x", "editor": { "bg": [20, 20, 30] } }"#;
        let theme = Theme::from_json(json).expect("should parse");
        let dark = Theme::load_builtin(THEME_DARK).expect("dark builtin");
        assert_eq!(theme.menu_bg, dark.menu_bg);
        assert_eq!(theme.diagnostic_error_fg, dark.diagnostic_error_fg);
    }

    /// With neither `extends` nor the required keys, the theme extends
    /// `builtin://dark` — no color comes from the code itself.
    #[test]
    fn test_no_inheritance_signal_extends_dark() {
        let theme = Theme::from_json(r#"{ "name": "x" }"#).expect("should parse");
        let dark = Theme::load_builtin(THEME_DARK).expect("dark builtin");
        assert_eq!(theme.editor_bg, dark.editor_bg);
        assert_eq!(theme.menu_bg, dark.menu_bg);
    }

    #[test]
    fn test_indentation_guide_fg_falls_back_to_whitespace_indicator_fg() {
        let theme = standalone(serde_json::json!({
            "editor": { "whitespace_indicator_fg": [12, 34, 56] }
        }));
        assert_eq!(theme.indentation_guide_fg, Color::Rgb(12, 34, 56));
    }

    /// Every built-in theme must give in-selection whitespace indicators a
    /// color that is actually distinguishable from the selection background —
    /// otherwise the marks vanish exactly where they are needed. Several
    /// themes use one color for both `selection_bg` and
    /// `whitespace_indicator_fg` (Dracula does), so those name a
    /// `whitespace_indicator_selected_fg` of their own.
    #[test]
    fn test_builtin_themes_have_a_visible_selected_indicator_color() {
        for builtin in BUILTIN_THEMES {
            let theme = Theme::load_builtin(builtin.name).expect("builtin theme loads");
            let Some(bg) = color_to_rgb(theme.selection_bg) else {
                // Terminal-palette selections have no RGB value to contrast
                // against; those fall back to the plain indicator color.
                assert_eq!(
                    theme.whitespace_indicator_selected_fg, theme.whitespace_indicator_fg,
                    "{}: non-RGB selection background falls back to the plain indicator color",
                    builtin.name
                );
                continue;
            };
            let fg = color_to_rgb(theme.whitespace_indicator_selected_fg)
                .unwrap_or_else(|| panic!("{}: derived indicator color is RGB", builtin.name));
            assert_ne!(
                fg, bg,
                "{}: selected whitespace indicators would be invisible on the selection",
                builtin.name
            );
        }
    }

    /// `extends` takes precedence over fallbacks: a key the theme leaves out is
    /// the base's, even when the theme restyles that key's fallback.
    #[test]
    fn test_extends_takes_precedence_over_fallbacks() {
        let theme = Theme::from_json(
            r#"{
                "name": "x",
                "extends": "builtin://dark",
                "editor": { "selection_bg": [20, 20, 20] },
                "ui": { "status_bar_fg": [1, 2, 3] }
            }"#,
        )
        .expect("should parse");
        let dark = Theme::load_builtin(THEME_DARK).unwrap();

        assert_eq!(theme.selection_bg, Color::Rgb(20, 20, 20));
        assert_eq!(
            theme.whitespace_indicator_selected_fg,
            dark.whitespace_indicator_selected_fg
        );
        assert_eq!(theme.status_bar_fg, Color::Rgb(1, 2, 3));
        assert_eq!(theme.status_separator_fg, dark.status_separator_fg);
        assert_eq!(theme.search_current_match_bg, dark.search_current_match_bg);
    }

    #[test]
    fn test_selected_indicator_fg_honours_an_explicit_theme_value() {
        let json = r#"{
            "name": "x",
            "extends": "builtin://dark",
            "editor": {
                "selection_bg": [20, 20, 20],
                "whitespace_indicator_selected_fg": [9, 8, 7]
            }
        }"#;
        let theme = Theme::from_json(json).expect("should parse");

        assert_eq!(theme.whitespace_indicator_selected_fg, Color::Rgb(9, 8, 7));
    }

    #[test]
    fn test_indent_rainbow_colors_are_independent_from_bracket_colors() {
        let json = r#"{
            "name": "independent-indent-rainbow",
            "editor": {
                "indent_rainbow_1": [1, 2, 3],
                "indent_rainbow_2": [4, 5, 6],
                "bracket_rainbow_1": [200, 201, 202]
            }
        }"#;
        let theme = Theme::from_json(json).expect("theme should parse");

        assert_eq!(theme.indent_rainbow_1, Color::Rgb(1, 2, 3));
        assert_eq!(theme.indent_rainbow_2, Color::Rgb(4, 5, 6));
        assert_eq!(theme.bracket_rainbow_1, Color::Rgb(200, 201, 202));
        assert_eq!(theme.indent_rainbow_color(6), Color::Rgb(1, 2, 3));
    }

    #[test]
    fn test_explicit_indentation_guide_fg_overrides_whitespace_fallback() {
        let json = r#"{
            "name": "x",
            "editor": {
                "whitespace_indicator_fg": [12, 34, 56],
                "indentation_guide_fg": [65, 67, 69]
            }
        }"#;
        let theme = Theme::from_json(json).expect("should parse");

        assert_eq!(theme.whitespace_indicator_fg, Color::Rgb(12, 34, 56));
        assert_eq!(theme.indentation_guide_fg, Color::Rgb(65, 67, 69));
    }

    /// `name` remains the only truly required top-level field. A theme JSON
    /// missing `name` should still be rejected with a clear error so users
    /// don't end up with an unidentifiable theme in the registry.
    #[test]
    fn test_theme_without_name_still_errors() {
        let json = r#"{ "editor": {} }"#;
        let err = Theme::from_json(json).expect_err("missing `name` must be an error");
        assert!(
            err.contains("name"),
            "error should mention the missing `name` field, got: {}",
            err
        );
    }

    /// Overriding a single nested field on top of an explicit `extends` must
    /// only touch that field — every sibling stays at the base's value. This
    /// is the surgical-tweak workflow ("I love `dark` but want a different
    /// cursor color"), and the override walk must not bleed into other fields.
    #[test]
    fn test_extends_overrides_compose_field_by_field() {
        let json = r#"{
            "name": "dark-with-pink-cursor",
            "extends": "builtin://dark",
            "editor": { "cursor": [255, 105, 180] }
        }"#;
        let theme = Theme::from_json(json).expect("should parse");
        let dark = Theme::load_builtin(THEME_DARK).expect("dark builtin");

        // Cursor was overridden.
        assert_eq!(theme.cursor, Color::Rgb(255, 105, 180));
        // Every other editor field comes from the base verbatim.
        assert_eq!(theme.editor_bg, dark.editor_bg);
        assert_eq!(theme.editor_fg, dark.editor_fg);
        assert_eq!(theme.selection_bg, dark.selection_bg);
        // And so do the other sections.
        assert_eq!(theme.menu_bg, dark.menu_bg);
        assert_eq!(theme.syntax_keyword, dark.syntax_keyword);
    }

    #[test]
    fn test_default_reset_color() {
        // Test that "Default" maps to Color::Reset
        let color: Color = ColorDef::Named("Default".to_string()).into();
        assert_eq!(color, Color::Reset);

        // Test that "Reset" also maps to Color::Reset
        let color: Color = ColorDef::Named("Reset".to_string()).into();
        assert_eq!(color, Color::Reset);
    }

    #[test]
    fn test_file_status_colors_fall_back_to_diagnostic_colors() {
        // A standalone theme with no file_status_* keys takes diagnostic colors.
        let theme = standalone(serde_json::json!({
            "diagnostic": {
                "error_fg": [220, 50, 47],
                "warning_fg": [181, 137, 0],
                "info_fg": [38, 139, 210],
                "hint_fg": [101, 123, 131]
            }
        }));

        // added/renamed -> info_fg
        assert_eq!(theme.file_status_added_fg, Color::Rgb(38, 139, 210));
        assert_eq!(theme.file_status_renamed_fg, Color::Rgb(38, 139, 210));
        // modified -> warning_fg
        assert_eq!(theme.file_status_modified_fg, Color::Rgb(181, 137, 0));
        // deleted/conflicted -> error_fg
        assert_eq!(theme.file_status_deleted_fg, Color::Rgb(220, 50, 47));
        assert_eq!(theme.file_status_conflicted_fg, Color::Rgb(220, 50, 47));
        // untracked -> hint_fg
        assert_eq!(theme.file_status_untracked_fg, Color::Rgb(101, 123, 131));
    }

    #[test]
    fn test_file_status_colors_explicit_override() {
        // Explicit file_status keys win over the fallback.
        let theme = standalone(serde_json::json!({
            "ui": {
                "file_status_added_fg": [80, 250, 123],
                "file_status_modified_fg": [255, 184, 108]
            },
            "diagnostic": { "info_fg": [38, 139, 210], "warning_fg": [181, 137, 0] }
        }));

        assert_eq!(theme.file_status_added_fg, Color::Rgb(80, 250, 123));
        assert_eq!(theme.file_status_modified_fg, Color::Rgb(255, 184, 108));
        // Non-overridden still fall back
        assert_eq!(theme.file_status_renamed_fg, Color::Rgb(38, 139, 210));
    }

    #[test]
    fn test_file_status_colors_resolve_via_theme_key() {
        let theme = standalone(serde_json::json!({
            "ui": { "file_status_added_fg": [80, 250, 123] },
            "diagnostic": { "warning_fg": [181, 137, 0] }
        }));

        assert_eq!(
            theme.resolve_theme_key("ui.file_status_added_fg"),
            Some(Color::Rgb(80, 250, 123))
        );
        assert_eq!(
            theme.resolve_theme_key("ui.file_status_modified_fg"),
            Some(Color::Rgb(181, 137, 0))
        );
    }

    #[test]
    fn override_colors_writes_known_keys_and_drops_unknowns() {
        let mut theme = Theme::load_builtin(THEME_DARK).expect("dark builtin");
        let applied = theme.override_colors([
            ("editor.bg".to_string(), Color::Rgb(10, 20, 30)),
            ("ui.status_bar_fg".to_string(), Color::Rgb(1, 2, 3)),
            ("does.not_exist".to_string(), Color::Rgb(9, 9, 9)),
            ("garbage_no_dot".to_string(), Color::Rgb(9, 9, 9)),
        ]);
        assert_eq!(applied, 2, "only the two valid keys should be applied");
        assert_eq!(
            theme.resolve_theme_key("editor.bg"),
            Some(Color::Rgb(10, 20, 30))
        );
        assert_eq!(
            theme.resolve_theme_key("ui.status_bar_fg"),
            Some(Color::Rgb(1, 2, 3))
        );
    }

    #[test]
    fn resolve_theme_key_mut_matches_resolve_theme_key_domain() {
        // If a key resolves readably, it must also resolve as a mutable
        // slot — the two matches must stay in lock-step.
        let mut theme = Theme::load_builtin(THEME_DARK).expect("dark builtin");
        let probe = [
            "editor.bg",
            "editor.fg",
            "ui.status_bar_fg",
            "ui.tab_active_bg",
            "syntax.keyword",
            "diagnostic.error_fg",
            "search.match_bg",
        ];
        for key in probe {
            assert!(
                theme.resolve_theme_key(key).is_some(),
                "reader lost key {key}"
            );
            assert!(
                theme.resolve_theme_key_mut(key).is_some(),
                "mutator missing key {key}"
            );
        }
    }

    /// The set of `(section, field)` color keys that the theme's JSON
    /// surface — and therefore the plugin schema — exposes. Derived by
    /// taking a fully resolved builtin back to a `ThemeFile`, so every
    /// optional color slot is materialized as `Some`. Non-color leaves
    /// (text-attribute modifiers, `name`/`extends`) are filtered by shape.
    ///
    /// This is the single authority the resolvers/conversions are checked
    /// against: there is no hand-maintained key list to drift.
    fn schema_color_keys() -> Vec<(String, String)> {
        let theme = Theme::load_builtin(THEME_DARK).expect("dark builtin");
        let file: ThemeFile = theme.into();
        let value = serde_json::to_value(&file).expect("ThemeFile serializes");
        let obj = value.as_object().expect("ThemeFile is a JSON object");

        let mut keys = Vec::new();
        for section in ["editor", "ui", "search", "diagnostic", "syntax"] {
            let fields = obj
                .get(section)
                .and_then(|v| v.as_object())
                .unwrap_or_else(|| panic!("section `{section}` missing from serialized ThemeFile"));
            for (field, val) in fields {
                if is_color_leaf(val) {
                    keys.push((section.to_string(), field.clone()));
                }
            }
        }
        assert!(
            keys.len() >= 100,
            "expected the theme to expose at least ~100 color keys, found {} — \
             has the serialization shape changed?",
            keys.len()
        );
        keys
    }

    /// A `ColorDef` JSON leaf is either a named-color string or an
    /// `[r, g, b]` array of three numbers. Text-attribute modifiers
    /// serialize as arrays of *strings*, so this excludes them.
    fn is_color_leaf(v: &serde_json::Value) -> bool {
        v.is_string()
            || v.as_array()
                .is_some_and(|a| a.len() == 3 && a.iter().all(serde_json::Value::is_number))
    }

    /// Distinct, round-trip-stable sentinel color for index `i`. Always an
    /// RGB triple, which `ColorDef` passes through unchanged (only the named
    /// `Color` variants get folded into `ColorDef::Named`).
    fn sentinel(i: usize) -> Color {
        Color::Rgb((i >> 8) as u8, (i & 0xff) as u8, 0x5a)
    }

    #[test]
    fn every_exposed_color_key_resolves_in_both_directions() {
        // Every color the JSON/schema surface exposes must be addressable by
        // BOTH resolvers, under the SAME section it appears in. A key the
        // schema advertises but a resolver drops is silently un-overridable
        // (the drift bug behind #2079): plugin overrides and theme-JSON loads
        // both go through `resolve_theme_key_mut`, the inspector through
        // `resolve_theme_key`.
        let mut theme = Theme::load_builtin(THEME_DARK).expect("dark builtin");
        let mut missing_reader = Vec::new();
        let mut missing_mutator = Vec::new();
        for (section, field) in schema_color_keys() {
            let key = format!("{section}.{field}");
            if theme.resolve_theme_key(&key).is_none() {
                missing_reader.push(key.clone());
            }
            if theme.resolve_theme_key_mut(&key).is_none() {
                missing_mutator.push(key);
            }
        }
        assert!(
            missing_reader.is_empty() && missing_mutator.is_empty(),
            "theme color keys exposed by the JSON schema but dropped by a resolver:\n  \
             resolve_theme_key:     {missing_reader:?}\n  \
             resolve_theme_key_mut: {missing_mutator:?}"
        );
    }

    #[test]
    fn color_keys_round_trip_through_the_same_field_and_section() {
        // Assign every exposed key a distinct color, then push it all the way
        // around the loop and back, checking the value lands in the same slot
        // at every hop:
        //   write    via resolve_theme_key_mut   (string key   -> Theme field)
        //   read     via resolve_theme_key        (Theme field  -> string key)
        //   serialize via From<Theme> for ThemeFile (Theme field -> section.field)
        //   reload   via from_json                 (section.field -> Theme field)
        // If field name OR section disagree between any of these four paths, a
        // sentinel lands in the wrong field and an assert fires — this is what
        // pins names and categories together in all directions.
        let keys = schema_color_keys();
        let mut theme = Theme::load_builtin(THEME_DARK).expect("dark builtin");

        let pairs: Vec<(String, Color)> = keys
            .iter()
            .enumerate()
            .map(|(i, (s, f))| (format!("{s}.{f}"), sentinel(i)))
            .collect();
        let applied = theme.override_colors(pairs.iter().map(|(k, c)| (k.as_str(), *c)));
        assert_eq!(
            applied,
            keys.len(),
            "override_colors should write every exposed key via resolve_theme_key_mut"
        );

        // reader agrees with mutator on which field each key addresses.
        for (i, (s, f)) in keys.iter().enumerate() {
            let key = format!("{s}.{f}");
            assert_eq!(
                theme.resolve_theme_key(&key),
                Some(sentinel(i)),
                "reader and mutator disagree on the field `{key}` addresses"
            );
        }

        // reverse conversion serializes each sentinel back under the SAME
        // section.field — proves field name + category wiring in From<Theme>.
        let file: ThemeFile = theme.into();
        let value = serde_json::to_value(&file).expect("ThemeFile serializes");
        let obj = value.as_object().expect("ThemeFile is a JSON object");
        for (i, (s, f)) in keys.iter().enumerate() {
            let leaf = obj
                .get(s)
                .and_then(|sec| sec.get(f))
                .unwrap_or_else(|| panic!("`{s}.{f}` vanished from serialized ThemeFile"));
            let color: Color = serde_json::from_value::<ColorDef>(leaf.clone())
                .expect("color leaf parses as ColorDef")
                .into();
            assert_eq!(
                color,
                sentinel(i),
                "`{s}.{f}` serialized back to the wrong field or section"
            );
        }

        // forward conversion (from_json) routes each section.field leaf back to
        // the field the reader reads — proves From<ThemeFile> for Theme wiring.
        let reloaded = Theme::from_json(&value.to_string()).expect("from_json round-trips");
        for (i, (s, f)) in keys.iter().enumerate() {
            let key = format!("{s}.{f}");
            assert_eq!(
                reloaded.resolve_theme_key(&key),
                Some(sentinel(i)),
                "`{key}` did not survive ThemeFile -> JSON -> from_json"
            );
        }
    }

    #[test]
    fn test_all_builtin_themes_set_prominent_palette_indicator() {
        // Issue #1711: the Ctrl+P palette hint should be a *prominent*
        // accent drawn from each theme's own palette, not the neutral
        // status-bar colors. The fallback to status_bar_* exists for
        // user themes that don't opt in, but every shipped theme must
        // set explicit values that differ from the bar so the hint
        // pops as intended.
        for builtin in BUILTIN_THEMES {
            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));
            assert!(
                theme.status_palette_fg != theme.status_bar_fg
                    || theme.status_palette_bg != theme.status_bar_bg,
                "Theme '{}' must set status_palette_fg/bg to a prominent \
                 accent distinct from status_bar_fg/bg",
                builtin.name
            );
        }
    }

    /// Relative luminance (WCAG 2.1) of an 8-bit RGB colour.
    ///
    /// Deliberately not named `relative_luminance`: this module already has
    /// one of those via `use super::*`, a plain linear weighting that
    /// `brightness` builds on, and a same-named helper here shadows it for
    /// the whole module rather than only its own callers. This one applies
    /// the sRGB gamma decode WCAG contrast requires, which is a different
    /// quantity — shadowing silently changed what `brightness` measured and
    /// broke the occurrence-highlight test (#3011) two screens away.
    fn wcag_relative_luminance(r: u8, g: u8, b: u8) -> f64 {
        fn channel(v: u8) -> f64 {
            let v = f64::from(v) / 255.0;
            if v <= 0.03928 {
                v / 12.92
            } else {
                ((v + 0.055) / 1.055).powf(2.4)
            }
        }
        0.2126 * channel(r) + 0.7152 * channel(g) + 0.0722 * channel(b)
    }

    /// WCAG contrast ratio between two colours, or `None` when either defers
    /// to the terminal palette (`terminal` names its colours, and what the
    /// emulator paints them is not knowable here).
    fn contrast_ratio(a: Color, b: Color) -> Option<f64> {
        let (Color::Rgb(ar, ag, ab), Color::Rgb(br, bg, bb)) = (a, b) else {
            return None;
        };
        let (la, lb) = (
            wcag_relative_luminance(ar, ag, ab),
            wcag_relative_luminance(br, bg, bb),
        );
        let (hi, lo) = if la > lb { (la, lb) } else { (lb, la) };
        Some((hi + 0.05) / (lo + 0.05))
    }

    /// A git-blame header band separates one commit's block from the next,
    /// so it must not be drawn on the editor's own background. The band used
    /// to borrow `ui.status_bar_bg`, which `dark` sets to exactly `editor.bg`
    /// and `high-contrast` sets a hair off black — the header was there and
    /// invisible.
    ///
    /// "Not equal" turned out to be far too weak a bar: `light` separated by
    /// a ratio of 1.17 and `dark`, `dracula` and `nord` by 1.45–1.56, all of
    /// which read as one flat surface. So the thresholds are contrast ratios,
    /// not inequality — the band has to be a step off the body, and its text
    /// has to clear WCAG AA against the band it sits on.
    ///
    /// The fallback (`ui.menu_bg` / `ui.menu_fg`) is an exact borrow, not a
    /// computed shade, so it cannot guarantee any of this on its own. Every
    /// shipped theme therefore names both keys itself, which this also pins.
    #[test]
    fn test_all_builtin_themes_draw_blame_headers_off_the_editor_background() {
        /// A visible step between the band and the code around it.
        const MIN_BAND_VS_BODY: f64 = 2.0;
        /// WCAG AA for normal-size text.
        const MIN_TEXT_VS_BAND: f64 = 4.5;

        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' is not valid JSON: {}", builtin.name, e));
            let ui = raw.get("ui").and_then(|u| u.as_object());
            for key in ["blame_header_bg", "blame_header_fg"] {
                assert!(
                    ui.is_some_and(|u| u.contains_key(key)),
                    "Theme '{}' must name `ui.{}` explicitly instead of leaning on the \
                     `ui.menu_*` fallback, which is an exact borrow and cannot promise a \
                     band that separates from this theme's editor background",
                    builtin.name,
                    key
                );
            }

            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));

            if let Some(ratio) = contrast_ratio(theme.blame_header_bg, theme.editor_bg) {
                assert!(
                    ratio >= MIN_BAND_VS_BODY,
                    "Theme '{}': the git-blame header band contrasts with the editor \
                     background by only {:.2}, under the {:.2} needed for the band to read \
                     as separating one commit's block from the next",
                    builtin.name,
                    ratio,
                    MIN_BAND_VS_BODY
                );
            }

            if let Some(ratio) = contrast_ratio(theme.blame_header_fg, theme.blame_header_bg) {
                assert!(
                    ratio >= MIN_TEXT_VS_BAND,
                    "Theme '{}': the git-blame header text contrasts with its own band by \
                     only {:.2}, under the WCAG AA bar of {:.2}",
                    builtin.name,
                    ratio,
                    MIN_TEXT_VS_BAND
                );
            }
        }
    }

    /// Every shipped theme names the three conflict-side backgrounds itself
    /// (their fallbacks are exact borrows that cannot promise three distinct
    /// washes), each distinct from the others and from the editor
    /// background, and the editor's text stays readable on each.
    #[test]
    fn test_all_builtin_themes_wash_conflict_sides_apart() {
        /// WCAG AA for normal-size text.
        const MIN_TEXT_VS_WASH: f64 = 4.5;
        const KEYS: [&str; 3] = ["conflict_ours_bg", "conflict_base_bg", "conflict_theirs_bg"];

        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' is not valid JSON: {}", builtin.name, e));
            let editor = raw.get("editor").and_then(|e| e.as_object());
            for key in KEYS {
                assert!(
                    editor.is_some_and(|e| e.contains_key(key)),
                    "Theme '{}' must name `editor.{}` explicitly",
                    builtin.name,
                    key
                );
            }

            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));
            let washes = [
                theme.conflict_ours_bg,
                theme.conflict_base_bg,
                theme.conflict_theirs_bg,
            ];
            for (i, wash) in washes.iter().enumerate() {
                assert_ne!(
                    *wash, theme.editor_bg,
                    "Theme '{}': `editor.{}` is the editor background",
                    builtin.name, KEYS[i]
                );
                for (j, other) in washes.iter().enumerate().skip(i + 1) {
                    assert_ne!(
                        wash, other,
                        "Theme '{}': `editor.{}` and `editor.{}` are the same",
                        builtin.name, KEYS[i], KEYS[j]
                    );
                }
                if let Some(ratio) = contrast_ratio(theme.editor_fg, *wash) {
                    assert!(
                        ratio >= MIN_TEXT_VS_WASH,
                        "Theme '{}': text on `editor.{}` contrasts by only {:.2}",
                        builtin.name,
                        KEYS[i],
                        ratio
                    );
                }
            }
        }
    }

    /// A standalone theme that names neither blame-header key borrows the menu
    /// surface's colors *exactly* — the header is not tinted, shaded, or otherwise
    /// computed from another color, so what a theme author reads off
    /// `ui.menu_bg` is what the band is painted with.
    #[test]
    fn blame_header_falls_back_to_the_exact_menu_colors() {
        let theme = standalone(serde_json::json!({
            "ui": { "menu_bg": [11, 22, 33], "menu_fg": [44, 55, 66] }
        }));
        assert_eq!(theme.blame_header_bg, Color::Rgb(11, 22, 33));
        assert_eq!(theme.blame_header_fg, Color::Rgb(44, 55, 66));
    }

    #[test]
    fn test_all_builtin_themes_have_file_status_colors() {
        // Every builtin theme must produce valid file_status colors (via fallback or explicit)
        for builtin in BUILTIN_THEMES {
            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));

            // All six keys must resolve to Some via resolve_theme_key
            for key in &[
                "ui.file_status_added_fg",
                "ui.file_status_modified_fg",
                "ui.file_status_deleted_fg",
                "ui.file_status_renamed_fg",
                "ui.file_status_untracked_fg",
                "ui.file_status_conflicted_fg",
            ] {
                assert!(
                    theme.resolve_theme_key(key).is_some(),
                    "Theme '{}' missing resolution for '{}'",
                    builtin.name,
                    key
                );
            }
        }
    }

    /// Every builtin theme must give the file explorer's pinned band a ground
    /// of its own: not the panel, and not the unfocused cursor's
    /// `current_line_bg`, or a cursor on a pinned row would vanish into the
    /// band it sits in.
    /// A theme that names no `chrome` option gets the look Fresh always had,
    /// and one that `extends` another inherits the options it leaves out.
    #[test]
    fn chrome_defaults_and_inherits_through_extends() {
        // `nostalgia` names no `chrome` option.
        let plain = Theme::load_builtin("nostalgia").unwrap();
        assert_eq!(plain.chrome, Chrome::default());
        assert!(plain.chrome.gutter_separator && plain.chrome.file_explorer_border);
        assert!(plain.chrome.show_tilde);
        assert!(!plain.chrome.scrollbar_auto_hide && !plain.chrome.split_separator_auto_hide);
        assert_eq!(plain.chrome.glyphs(), &Glyphs::default());
        assert_eq!(plain.chrome.glyphs().tab_separator, " ");
        assert_eq!(plain.chrome.glyphs().status_bar_separator, "");

        // `dark` names only `show_tilde`.
        let dark = Theme::load_builtin("dark").unwrap();
        assert_eq!(
            dark.chrome,
            Chrome {
                show_tilde: false,
                ..Chrome::default()
            }
        );

        let flat = Theme::load_builtin("flat").unwrap();
        assert!(!flat.chrome.gutter_separator);
        assert!(!flat.chrome.file_explorer_border);
        assert!(flat.chrome.scrollbar_auto_hide && flat.chrome.split_separator_auto_hide);
        assert!(!flat.chrome.show_tilde);

        let child = Theme::from_json(
            r#"{"name": "child", "extends": "builtin://flat",
                "chrome": {"gutter_separator": true, "status_bar_separator": " ◆ "}}"#,
        )
        .unwrap();
        assert!(child.chrome.gutter_separator, "named: the child's");
        assert!(!child.chrome.file_explorer_border, "unnamed: the base's");
        assert_eq!(child.chrome.plain.status_bar_separator, " ◆ ");
        assert_eq!(
            child.chrome.plain.tab_separator,
            flat.chrome.plain.tab_separator
        );
    }

    /// Nerd Font glyphs are drawn only while the user says they have the
    /// font; a glyph the `nerd_font` set leaves out falls back to the plain
    /// one.
    #[test]
    fn nerd_font_glyphs_are_used_only_when_asked_for() {
        let mut theme = Theme::from_json(
            r#"{"name": "n", "extends": "builtin://dark",
                "chrome": {"tab_separator": "|",
                           "nerd_font": {"tab_cap_left": "", "diagnostic_marker": ""}}}"#,
        )
        .unwrap();
        assert_eq!(theme.chrome.glyphs().tab_cap_left, "");
        assert_eq!(theme.chrome.glyphs().diagnostic_marker, "●");
        assert!(theme.chrome.use_nerd_font(true));
        assert!(
            !theme.chrome.use_nerd_font(true),
            "no change the second time"
        );
        let g = theme.chrome.glyphs();
        assert_eq!(g.tab_cap_left, "\u{e0b6}");
        assert_eq!(g.diagnostic_marker, "\u{f057}");
        assert_eq!(g.tab_separator, "|", "left out of nerd_font: the plain one");

        let raw: serde_json::Value =
            serde_json::from_str(r#"{"name": "x", "chrome": {"nerd_font": {"tab_cap": "x"}}}"#)
                .unwrap();
        assert_eq!(Theme::unknown_keys(&raw), vec!["chrome.nerd_font.tab_cap"]);
    }

    /// The options round-trip through the file form, and a misspelled one
    /// is reported like a misspelled color key.
    #[test]
    fn chrome_round_trips_and_reports_unknown_options() {
        let flat = Theme::load_builtin("flat").unwrap();
        let file: ThemeFile = flat.clone().into();
        let again = Theme::from_json(&serde_json::to_string(&file).unwrap()).unwrap();
        assert_eq!(again.chrome, flat.chrome);

        let raw: serde_json::Value =
            serde_json::from_str(r#"{"name": "x", "chrome": {"gutter_seperator": false}}"#)
                .unwrap();
        assert_eq!(Theme::unknown_keys(&raw), vec!["chrome.gutter_seperator"]);
    }

    /// The new chrome color keys default to what painted those cells before,
    /// and keep following it through `extends`: a theme that only recolors
    /// `editor.bg` must not get a gutter and an explorer in its base's
    /// background.
    #[test]
    fn chrome_colors_follow_their_fallbacks_through_extends() {
        let dark = Theme::load_builtin("dark").unwrap();
        assert_eq!(dark.file_explorer_bg, dark.editor_bg);
        assert_eq!(dark.file_explorer_fg, dark.editor_fg);
        assert_eq!(dark.file_explorer_border_fg, dark.split_separator_fg);
        assert_eq!(dark.file_explorer_border_focused_fg, dark.cursor);
        assert_eq!(dark.file_explorer_indicator_fg, dark.diagnostic_warning_fg);
        assert_eq!(dark.gutter_separator_fg, dark.line_number_fg);
        assert_eq!(dark.tab_separator_fg, dark.tab_inactive_fg);
        assert_eq!(dark.syntax_number, dark.syntax_constant);
        assert_eq!(dark.syntax_attribute, dark.syntax_constant);
        assert_eq!(dark.syntax_property, dark.syntax_variable);
        assert_eq!(
            dark.current_line_number_fg, None,
            "unset keeps the old look"
        );

        let child = Theme::from_json(
            r#"{"name": "child", "extends": "builtin://dark",
                "editor": {"bg": [1, 2, 3]}, "syntax": {"constant": [4, 5, 6]}}"#,
        )
        .unwrap();
        assert_eq!(child.line_number_bg, Color::Rgb(1, 2, 3));
        assert_eq!(child.file_explorer_bg, Color::Rgb(1, 2, 3));
        assert_eq!(child.syntax_number, Color::Rgb(4, 5, 6));
        assert_eq!(child.syntax_attribute, Color::Rgb(4, 5, 6));

        let styled = Theme::from_json(
            r#"{"name": "n", "extends": "builtin://dark",
                "editor": {"current_line_number_fg": {"color": [9, 9, 9], "modifier": ["bold"]}}}"#,
        )
        .unwrap();
        assert_eq!(styled.current_line_number_fg, Some(Color::Rgb(9, 9, 9)));
        assert_eq!(
            styled.resolve_modifier_key("editor.current_line_number_fg"),
            Modifier::BOLD
        );
    }

    /// The dock's headings have a key of their own: a theme that leaves it
    /// out gets the gutter's subdued grey (`editor.line_number_fg`), and one
    /// that sets it recolors headings alone.
    #[test]
    fn dock_heading_fg_falls_back_to_the_gutter() {
        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json).unwrap();
            if names_key(&raw, "ui.dock_heading_fg") {
                continue;
            }
            let theme = Theme::from_json(builtin.json).unwrap();
            assert_eq!(
                theme.dock_heading_fg, theme.line_number_fg,
                "Theme '{}' dock heading color",
                builtin.name
            );
        }
        let theme = Theme::from_json(
            r#"{"name": "headings", "extends": "builtin://dark",
                "ui": {"dock_heading_fg": [150, 160, 170]}}"#,
        )
        .unwrap();
        assert_eq!(theme.dock_heading_fg, Color::Rgb(150, 160, 170));
        let theme = Theme::from_json(
            r#"{"name": "gutter", "extends": "builtin://dark",
                "editor": {"line_number_fg": [90, 91, 92]}}"#,
        )
        .unwrap();
        assert_eq!(theme.dock_heading_fg, Color::Rgb(90, 91, 92));
    }

    /// Explorer folder names have a key of their own (#3697): a theme that
    /// leaves it out keeps the old look (`syntax.keyword`), and one that sets
    /// it recolors folders without touching code keywords.
    #[test]
    fn file_explorer_directory_fg_falls_back_to_keyword() {
        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json).unwrap();
            if names_key(&raw, "ui.file_explorer_directory_fg") {
                continue; // a theme that colors folders on purpose
            }
            let theme = Theme::from_json(builtin.json).unwrap();
            assert_eq!(
                theme.file_explorer_directory_fg, theme.syntax_keyword,
                "Theme '{}' changed its folder color",
                builtin.name
            );
        }
        let theme = Theme::from_json(
            r#"{"name": "folders", "extends": "builtin://dark",
                "syntax": {"keyword": [237, 65, 65]},
                "ui": {"file_explorer_directory_fg": [200, 209, 217]}}"#,
        )
        .unwrap();
        assert_eq!(theme.syntax_keyword, Color::Rgb(237, 65, 65));
        assert_eq!(theme.file_explorer_directory_fg, Color::Rgb(200, 209, 217));
        let theme = Theme::from_json(
            r#"{"name": "kw", "extends": "builtin://dark",
                "syntax": {"keyword": [237, 65, 65]}}"#,
        )
        .unwrap();
        assert_eq!(theme.file_explorer_directory_fg, Color::Rgb(237, 65, 65));
    }

    /// The web explorer's mark on the active tab's file follows the cursor
    /// color unless a theme names it, and the light theme names one that
    /// reads on its light ground (the accent it used to borrow was a pale
    /// fill, near white once brightened as text).
    #[test]
    fn file_explorer_current_fg_falls_back_to_cursor() {
        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json).unwrap();
            if names_key(&raw, "ui.file_explorer_current_fg") {
                continue;
            }
            let theme = Theme::from_json(builtin.json).unwrap();
            assert_eq!(
                theme.file_explorer_current_fg, theme.cursor,
                "Theme '{}' changed its current-file color",
                builtin.name
            );
        }
        let light = Theme::load_builtin(THEME_LIGHT).expect("light builtin");
        assert_eq!(light.file_explorer_current_fg, Color::Rgb(0, 92, 170));
        let theme = Theme::from_json(
            r#"{"name": "cur", "extends": "builtin://light",
                "ui": {"file_explorer_current_fg": [200, 0, 0]}}"#,
        )
        .unwrap();
        assert_eq!(theme.file_explorer_current_fg, Color::Rgb(200, 0, 0));
    }

    #[test]
    fn test_all_builtin_themes_set_a_distinct_pinned_band() {
        for builtin in BUILTIN_THEMES {
            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));
            assert_ne!(
                theme.file_explorer_pinned_bg, theme.editor_bg,
                "Theme '{}' paints the pinned band on the panel ground",
                builtin.name
            );
            assert_ne!(
                theme.file_explorer_pinned_bg, theme.current_line_bg,
                "Theme '{}' paints the pinned band on the unfocused cursor's ground",
                builtin.name
            );
        }
    }

    /// Regression for #2312: occurrence highlighting must use a
    /// theme-appropriate background in *every* shipped theme. A theme that
    /// omits `ui.semantic_highlight_bg` silently inherits the global default
    /// (a fixed dark color), which is invisible on dark high-contrast themes
    /// and an inverted block on light themes. Each builtin must therefore
    /// either define its own highlight color or opt into a modifier-only
    /// highlight (e.g. `reversed`/`bold`), and the resulting highlight must be
    /// visibly distinct from the editor background.
    #[test]
    fn test_all_builtin_themes_define_visible_occurrence_highlight() {
        for builtin in BUILTIN_THEMES {
            let raw: serde_json::Value = serde_json::from_str(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' is not valid JSON: {}", builtin.name, e));
            let ui = raw.get("ui").and_then(|u| u.as_object());
            let has_bg = ui.is_some_and(|u| u.contains_key("semantic_highlight_bg"));
            let has_modifier = ui.is_some_and(|u| u.contains_key("semantic_highlight_modifier"));
            assert!(
                has_bg || has_modifier,
                "Theme '{}' must explicitly define `ui.semantic_highlight_bg` (or a \
                 `semantic_highlight_modifier`) so occurrence highlighting is theme-appropriate \
                 instead of falling back to the hard-wired global default (#2312)",
                builtin.name
            );

            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));
            // When the highlight relies purely on a color (no SGR modifier such
            // as reversed/bold to make it stand out), that color must differ
            // from the editor background, otherwise the highlight is invisible.
            if theme
                .resolve_modifier_key("ui.semantic_highlight_bg")
                .is_empty()
            {
                assert_ne!(
                    theme.semantic_highlight_bg, theme.editor_bg,
                    "Theme '{}': occurrence-highlight background equals the editor background \
                     (highlight would be invisible) and no modifier compensates (#2312)",
                    builtin.name
                );
            }
        }
    }

    /// Perceived brightness (ITU-R BT.709 luma) on the 0..255 scale.
    ///
    /// The same weights [`relative_luminance`] uses for picking a light-vs-dark
    /// theme base, rescaled — one definition of "how bright is this", not two.
    fn brightness((r, g, b): (u8, u8, u8)) -> f64 {
        relative_luminance(r, g, b) * 255.0
    }

    /// Backgrounds closer than this in perceived brightness read as "the same
    /// tint" when they sit next to each other on screen.
    const MIN_BRIGHTNESS_DELTA: f64 = 20.0;

    /// Regression for #3011, and for the 256-color invisibility that predates
    /// it: the occurrence highlight must actually be *seen*.
    ///
    /// Two separations are required of every builtin, and neither is waivable
    /// by a modifier — a modifier is an extra cue, never a substitute for a
    /// visible background, and on terminals that render underlines faintly it
    /// is no cue at all:
    ///
    /// 1. against `editor.bg`, or the highlight is invisible outright;
    /// 2. against `editor.selection_bg`, or a selection and its highlighted
    ///    matches cannot be told apart while both are on screen.
    ///
    /// Both are checked **after 256-color quantization** as well as in
    /// truecolor, because quantization is where this actually broke for users:
    /// on master `high-contrast`'s highlight `[0,25,55]` and its `editor.bg`
    /// `[0,0,0]` both quantize to palette index 16, so on a plain
    /// `xterm-256color`/tmux session the highlight painted the background
    /// colour and vanished. `solarized-dark` did the same; `dracula` and `nord`
    /// came within 6.9 luma of it. `painted_rgb` models exactly what the
    /// terminal is sent, so the assertion sees what the user sees.
    #[test]
    fn test_builtin_highlight_is_visible_and_distinct() {
        use crate::color_support::{painted_rgb, ColorCapability};

        for builtin in BUILTIN_THEMES {
            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));

            // A modifier the selection does not itself carry is the only way a
            // theme that owns no highlight colour at all (the terminal-palette
            // themes) can be distinguished — and even then only from the
            // selection, never from the editor background.
            let distinguishing_modifier = theme
                .resolve_modifier_key("ui.semantic_highlight_bg")
                .difference(theme.selection_modifier);

            for capability in [ColorCapability::TrueColor, ColorCapability::Color256] {
                let Some(highlight) = painted_rgb(theme.semantic_highlight_bg, capability) else {
                    // No colour of its own: the modifier has to carry it.
                    assert!(
                        !distinguishing_modifier.is_empty(),
                        "Theme '{}': the occurrence highlight resolves to a terminal-palette \
                         colour and carries no modifier the selection lacks, so nothing marks \
                         it at all (#3011)",
                        builtin.name
                    );
                    continue;
                };

                for (name, other) in [
                    ("editor background", theme.editor_bg),
                    ("selection background", theme.selection_bg),
                ] {
                    let Some(other_rgb) = painted_rgb(other, capability) else {
                        continue;
                    };
                    let delta = (brightness(highlight) - brightness(other_rgb)).abs();
                    assert!(
                        delta >= MIN_BRIGHTNESS_DELTA,
                        "Theme '{}' at {:?}: the occurrence highlight {:?} is only {:.1} apart \
                         in perceived brightness from the {} {:?} (need {:.1}) — it has to be \
                         visible as a background in its own right, and no modifier substitutes \
                         for that (#3011)",
                        builtin.name,
                        capability,
                        highlight,
                        delta,
                        name,
                        other_rgb,
                        MIN_BRIGHTNESS_DELTA
                    );
                }
            }
        }
    }

    /// Issue #1900: the selection has to be seen where it starts — on the
    /// cursor line — and on a 256-color terminal as well as a truecolor one.
    ///
    /// The truecolor separation between `editor.selection_bg` and the two
    /// grounds it is drawn on (`editor.bg`, `editor.current_line_bg`) is the
    /// theme author's design. 256-color quantization may coarsen it but must
    /// not erase it: the painted selection keeps at least that separation, up
    /// to [`MIN_BRIGHTNESS_DELTA`]. On master `high-contrast` — the default
    /// theme — painted its selection `#00005F` against the cursor line's
    /// `#121212`, 0.6 apart in luma where truecolor has 40: on a plain
    /// `xterm-256color`/tmux session a selection simply did not show.
    #[test]
    fn test_builtin_selection_survives_256_color() {
        use crate::color_support::{painted_rgb, ColorCapability};

        for builtin in BUILTIN_THEMES {
            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));
            let Some(selection) = painted_rgb(theme.selection_bg, ColorCapability::TrueColor)
            else {
                continue; // A terminal-palette selection (reverse video) is the terminal's.
            };
            let painted_selection = painted_rgb(theme.selection_bg, ColorCapability::Color256)
                .expect("an RGB colour quantizes to a palette entry");

            for (name, ground) in [
                ("editor background", theme.editor_bg),
                ("current line background", theme.current_line_bg),
            ] {
                let Some(ground_rgb) = painted_rgb(ground, ColorCapability::TrueColor) else {
                    continue;
                };
                let painted_ground = painted_rgb(ground, ColorCapability::Color256)
                    .expect("an RGB colour quantizes to a palette entry");
                let designed = (brightness(selection) - brightness(ground_rgb)).abs();
                let painted = (brightness(painted_selection) - brightness(painted_ground)).abs();
                let required = designed.min(MIN_BRIGHTNESS_DELTA);
                assert!(
                    painted >= required,
                    "Theme '{}': at 256 colours the selection {:?} is only {:.1} apart from the \
                     {} {:?} (truecolor has {:.1}; need {:.1}) — quantization erased the \
                     selection (#1900)",
                    builtin.name,
                    painted_selection,
                    painted,
                    name,
                    painted_ground,
                    designed,
                    required
                );
            }
        }
    }

    /// The counterpart to the visibility rule above: a highlight far enough
    /// from `editor.bg` to be seen necessarily sits where syntax foregrounds
    /// live, so some cells collide. `repaired_fg` repairs those, and this
    /// asserts the repair actually lands — every syntax colour of every
    /// builtin ends up clearing `MIN_CONTRAST_RATIO` over the highlight, either
    /// on its own or after repair.
    ///
    /// Without the repair this is unsatisfiable: an RGB-cube search over the
    /// values that meet the visibility rule tops out at 1.42:1 for dracula and
    /// 2.67:1 for solarized-dark, both below the 3.0:1 bar.
    #[test]
    fn test_builtin_highlight_never_erases_syntax_colors() {
        use crate::color_support::{
            contrast_ratio, painted_rgb, repaired_fg, ColorCapability, MIN_CONTRAST_RATIO,
        };

        for builtin in BUILTIN_THEMES {
            let theme = Theme::from_json(builtin.json)
                .unwrap_or_else(|e| panic!("Theme '{}' failed to parse: {}", builtin.name, e));

            let bg = theme.semantic_highlight_bg;
            let Some(bg_rgb) = painted_rgb(bg, ColorCapability::TrueColor) else {
                continue; // Terminal-palette highlight: the RGB isn't ours to know.
            };

            for (name, fg) in [
                ("editor.fg", theme.editor_fg),
                ("syntax.comment", theme.syntax_comment),
                ("syntax.constant", theme.syntax_constant),
                ("syntax.function", theme.syntax_function),
                ("syntax.keyword", theme.syntax_keyword),
                ("syntax.operator", theme.syntax_operator),
                ("syntax.string", theme.syntax_string),
                ("syntax.type", theme.syntax_type),
                ("syntax.variable", theme.syntax_variable),
                ("syntax.variable_builtin", theme.syntax_variable_builtin),
            ] {
                let painted = repaired_fg(fg, bg).unwrap_or(fg);
                let Some(fg_rgb) = painted_rgb(painted, ColorCapability::TrueColor) else {
                    continue;
                };
                let ratio = contrast_ratio(fg_rgb, bg_rgb);
                assert!(
                    ratio >= MIN_CONTRAST_RATIO,
                    "Theme '{}': {} ends up at {:?} over the occurrence highlight {:?}, a \
                     contrast ratio of {:.2}:1 (need {:.1}:1) — marking a word must not erase it",
                    builtin.name,
                    name,
                    fg_rgb,
                    bg_rgb,
                    ratio,
                    MIN_CONTRAST_RATIO
                );
            }
        }
    }

    /// A theme JSON that extends `dark` and sets `key` to `value`.
    fn extending_dark_with(key: &str, value: serde_json::Value) -> String {
        let (section, field) = split_theme_key(key).unwrap();
        let mut raw = serde_json::json!({ "name": "one-key", "extends": "builtin://dark" });
        raw[section][field] = value;
        raw.to_string()
    }

    #[test]
    fn every_color_key_accepts_a_color_with_attributes() {
        // No key is special: each takes a bare color or a `{color, modifier}`
        // bundle, in a theme with a base and in a standalone one alike.
        let bundle =
            serde_json::json!({ "color": [1, 2, 3], "modifier": ["italic", "underlined"] });
        let wanted = Modifier::ITALIC | Modifier::UNDERLINED;
        for &key in Theme::COLOR_KEYS {
            let extended = Theme::from_json(&extending_dark_with(key, bundle.clone()))
                .unwrap_or_else(|e| panic!("{key}: {e}"));
            assert_eq!(
                extended.resolve_theme_key(key),
                Some(Color::Rgb(1, 2, 3)),
                "{key}"
            );
            assert_eq!(extended.resolve_modifier_key(key), wanted, "{key}");

            let (section, field) = split_theme_key(key).unwrap();
            let alone = standalone(serde_json::json!({ section: { field: bundle.clone() } }));
            assert_eq!(
                alone.resolve_theme_key(key),
                Some(Color::Rgb(1, 2, 3)),
                "{key}"
            );
            assert_eq!(alone.resolve_modifier_key(key), wanted, "{key}");
        }
    }

    #[test]
    fn diagnostic_background_can_be_underlined() {
        // The motivating case (issue #3494): diagnostics drawn as an
        // underline. Bundling a modifier with the diagnostic color used to
        // fail the whole theme.
        let theme = Theme::from_json(
            r#"{
                "name": "underlined-diagnostics",
                "extends": "builtin://dark",
                "diagnostic": {
                    "error_bg": { "color": "Default", "modifier": ["underlined"] }
                }
            }"#,
        )
        .unwrap();
        assert_eq!(theme.diagnostic_error_bg, Color::Reset);
        assert_eq!(
            theme.resolve_modifier_key("diagnostic.error_bg"),
            Modifier::UNDERLINED
        );
        // Only the key that asked for it.
        assert!(theme
            .resolve_modifier_key("diagnostic.warning_bg")
            .is_empty());
    }

    #[test]
    fn key_attributes_survive_the_theme_file_round_trip() {
        let mut theme = Theme::load_builtin(THEME_DARK).unwrap();
        theme.set_modifier_key("diagnostic.error_bg", Modifier::UNDERLINED);
        theme.set_modifier_key("ui.status_bar_fg", Modifier::BOLD);
        let file: ThemeFile = theme.clone().into();
        let json = serde_json::to_string(&file).unwrap();
        let back = Theme::from_json(&json).unwrap();
        assert_eq!(
            back.resolve_modifier_key("diagnostic.error_bg"),
            Modifier::UNDERLINED
        );
        assert_eq!(
            back.resolve_modifier_key("ui.status_bar_fg"),
            Modifier::BOLD
        );
        assert!(back.resolve_modifier_key("ui.status_bar_bg").is_empty());
    }

    #[test]
    fn clearing_attributes_leaves_no_entry() {
        let mut theme = Theme::load_builtin(THEME_DARK).unwrap();
        assert!(theme.set_modifier_key("diagnostic.error_bg", Modifier::BOLD));
        assert!(theme.set_modifier_key("diagnostic.error_bg", Modifier::empty()));
        assert!(theme.key_modifiers.is_empty());
        assert!(!theme.set_modifier_key("diagnostic.nonsense", Modifier::BOLD));
    }

    #[test]
    fn a_bare_color_override_clears_attributes_on_any_key() {
        let mut base_raw: serde_json::Value = serde_json::from_str(&extending_dark_with(
            "ui.status_bar_fg",
            serde_json::json!({ "color": [1, 2, 3], "modifier": ["bold"] }),
        ))
        .unwrap();
        assert_eq!(
            Theme::from_json(&base_raw.to_string())
                .unwrap()
                .resolve_modifier_key("ui.status_bar_fg"),
            Modifier::BOLD
        );
        base_raw["ui"]["status_bar_fg"] = serde_json::json!([1, 2, 3]);
        assert!(Theme::from_json(&base_raw.to_string())
            .unwrap()
            .resolve_modifier_key("ui.status_bar_fg")
            .is_empty());
    }

    #[test]
    fn attribute_only_key_wins_over_its_color_bundle() {
        // `editor.selection_modifier` predates bundles; a theme that gives
        // both gets the attribute-only key's value, in either key order and
        // with or without a base.
        for extends in [None, Some("builtin://dark")] {
            let mut raw = serde_json::json!({
                "name": "both",
                "editor": {
                    "selection_modifier": ["reversed"],
                    "selection_bg": { "color": [1, 2, 3], "modifier": ["bold"] }
                }
            });
            if let Some(base) = extends {
                raw["extends"] = serde_json::json!(base);
            }
            let theme = Theme::from_json(&raw.to_string()).unwrap();
            assert_eq!(theme.selection_modifier, Modifier::REVERSED, "{extends:?}");
        }
        // Without the attribute-only key, the bundle sets it.
        let theme = Theme::from_json(&extending_dark_with(
            "editor.selection_bg",
            serde_json::json!({ "color": [1, 2, 3], "modifier": ["bold"] }),
        ))
        .unwrap();
        assert_eq!(theme.selection_modifier, Modifier::BOLD);
    }

    #[test]
    fn unknown_keys_are_reported_and_aliases_are_not() {
        let raw = serde_json::json!({
            "name": "typos",
            "editor": { "bg": [0, 0, 0], "selection_modifier": ["bold"] },
            "ui": { "popup_fg": [1, 1, 1], "status_bar_colour": [1, 1, 1] },
            "diagnostic": { "error_modifier": ["underlined"] }
        });
        assert_eq!(
            Theme::unknown_keys(&raw),
            vec![
                "ui.status_bar_colour".to_string(),
                "diagnostic.error_modifier".to_string()
            ]
        );
    }

    /// #3802: top-level keys a theme cannot set are reported like nested
    /// ones; `$schema` and the real top-level keys are not.
    #[test]
    fn unknown_top_level_keys_are_reported() {
        let raw = serde_json::json!({
            "$schema": "x",
            "name": "t",
            "extends": "dark",
            "chrome": {},
            "file_icons": {},
            "editor": {},
            "foo": 1
        });
        assert_eq!(Theme::unknown_keys(&raw), vec!["foo".to_string()]);
    }

    /// #3802: a color name Fresh cannot read is ignored (with a warning):
    /// the key keeps what it would be without it, not White, and the rest of
    /// the theme still loads.
    #[test]
    fn unknown_color_name_is_ignored_for_that_key() {
        let dark = Theme::load_builtin("dark").unwrap();
        for (key, value) in [
            ("editor.bg", serde_json::json!("notacolor")),
            (
                "syntax.keyword",
                serde_json::json!({ "color": "Purple", "modifier": ["bold"] }),
            ),
        ] {
            let mut raw: serde_json::Value =
                serde_json::from_str(&extending_dark_with(key, value)).unwrap();
            raw["ui"]["tab_active_fg"] = serde_json::json!([1, 2, 3]);
            let theme = Theme::from_json(&raw.to_string()).unwrap_or_else(|e| panic!("{key}: {e}"));
            assert_eq!(
                theme.resolve_theme_key(key),
                dark.resolve_theme_key(key),
                "{key} keeps the base theme's value"
            );
            assert_eq!(theme.tab_active_fg, Color::Rgb(1, 2, 3), "the rest loads");
        }

        // A standalone theme: the key falls back as if it were left out.
        let without = Theme::from_json(r#"{"name": "s", "editor": {"fg": [9, 9, 9]}}"#).unwrap();
        let with_bad =
            Theme::from_json(r#"{"name": "s", "editor": {"fg": [9, 9, 9], "bg": "Bluish"}}"#)
                .unwrap();
        assert_eq!(with_bad.editor_bg, without.editor_bg);
        assert_ne!(with_bad.editor_bg, Color::White);

        let theme = Theme::from_json(
            r#"{"name": "x", "file_icons": {"by_extension": {"rs": {"glyph": "R", "color": "Rust"}}}}"#,
        )
        .unwrap();
        let rs = &theme.file_icons.by_extension["rs"];
        assert_eq!(rs.glyph.as_deref(), Some("R"));
        assert_eq!(rs.color, None);

        // A value of the wrong JSON type still refuses the theme.
        let err =
            Theme::from_json(&extending_dark_with("editor.bg", serde_json::json!(5))).unwrap_err();
        assert!(err.contains("editor.bg"), "{err}");
    }

    /// #3802: an unknown color in a `{color, modifier}` bundle drops only
    /// the color; the key keeps its base color and takes the modifiers.
    #[test]
    fn unknown_color_in_a_bundle_keeps_its_modifiers() {
        let dark = Theme::load_builtin("dark").unwrap();
        assert!(!dark
            .resolve_modifier_key("syntax.keyword")
            .contains(Modifier::ITALIC));
        let theme = Theme::from_json(&extending_dark_with(
            "syntax.keyword",
            serde_json::json!({ "color": "#zzz", "modifier": ["italic", "bold"] }),
        ))
        .unwrap();
        assert_eq!(
            theme.resolve_theme_key("syntax.keyword"),
            dark.resolve_theme_key("syntax.keyword"),
            "the color is the base theme's"
        );
        assert_eq!(
            theme.resolve_modifier_key("syntax.keyword"),
            Modifier::ITALIC | Modifier::BOLD,
            "the modifiers still apply"
        );

        // A standalone theme too.
        let theme = Theme::from_json(
            r#"{"name": "s", "editor": {"fg": [9, 9, 9]},
                "syntax": {"comment": {"color": "Bluish", "modifier": ["italic"]}}}"#,
        )
        .unwrap();
        assert_eq!(
            theme.resolve_modifier_key("syntax.comment"),
            Modifier::ITALIC
        );
    }

    /// #3802: hex strings and any letter case load, as ported themes use them.
    #[test]
    fn hex_and_case_insensitive_color_names_load() {
        for (value, expected) in [
            ("#ff8000", Color::Rgb(255, 128, 0)),
            ("#FF8000", Color::Rgb(255, 128, 0)),
            ("#f80", Color::Rgb(255, 136, 0)),
            ("lightblue", Color::LightBlue),
            ("DARKGRAY", Color::DarkGray),
            ("Default", Color::Reset),
            ("reset", Color::Reset),
            ("White", Color::White),
        ] {
            let theme =
                Theme::from_json(&extending_dark_with("editor.bg", serde_json::json!(value)))
                    .unwrap_or_else(|e| panic!("{value}: {e}"));
            assert_eq!(theme.editor_bg, expected, "{value}");
        }
        for bad in ["#ff80", "#gggggg", "#", "#ff80001"] {
            assert_eq!(ColorDef::named_color(bad), None, "{bad}");
        }
    }

    /// #3802: theme files are JSONC, like `config.json`.
    #[test]
    fn theme_json_accepts_comments_and_trailing_commas() {
        let theme = Theme::from_json(
            r#"{
                // a comment
                "name": "commented",
                "extends": "dark", /* block */
                "editor": { "bg": [1, 2, 3], },
            }"#,
        )
        .unwrap();
        assert_eq!(theme.editor_bg, Color::Rgb(1, 2, 3));
    }

    #[test]
    fn popup_fg_alias_overrides_in_a_theme_with_a_base() {
        let theme = Theme::from_json(&extending_dark_with(
            "ui.popup_fg",
            serde_json::json!([1, 2, 3]),
        ))
        .unwrap();
        assert_eq!(theme.popup_text_fg, Color::Rgb(1, 2, 3));
    }

    #[test]
    fn an_invalid_value_is_reported_by_key() {
        let err = Theme::from_json(&extending_dark_with(
            "diagnostic.error_bg",
            serde_json::json!({ "colour": [1, 2, 3] }),
        ))
        .unwrap_err();
        assert!(err.contains("`diagnostic.error_bg`"), "{err}");
    }

    #[test]
    fn attribute_only_key_survives_a_fallback_of_its_color_key() {
        // A standalone theme that leaves out `semantic_highlight_bg` (so it
        // falls back) but names the attribute-only key keeps the attributes.
        let theme = standalone(serde_json::json!({
            "ui": { "semantic_highlight_modifier": ["bold"] }
        }));
        assert_eq!(theme.semantic_highlight_modifier, Modifier::BOLD);
    }

    #[test]
    fn recoloring_keeps_attributes_set_by_an_attribute_only_key() {
        // A selection drawn with reverse video through the attribute-only
        // `editor.selection_modifier`; recoloring the selection keeps it.
        let theme = Theme::from_json(
            r#"{
                "name": "recolored",
                "extends": "builtin://terminal",
                "editor": { "selection_modifier": ["reversed"], "selection_bg": "Blue" },
                "ui": { "semantic_highlight_bg": "Blue" }
            }"#,
        )
        .unwrap();
        assert!(theme.selection_modifier.contains(Modifier::REVERSED));
        assert!(theme.semantic_highlight_modifier.contains(Modifier::BOLD));
        // A bundle states the attributes, so it replaces them.
        let bundled = Theme::from_json(
            r#"{
                "name": "recolored",
                "extends": "builtin://terminal",
                "editor": { "selection_bg": { "color": "Blue", "modifier": ["italic"] } }
            }"#,
        )
        .unwrap();
        assert_eq!(bundled.selection_modifier, Modifier::ITALIC);
    }
}
