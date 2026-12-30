//! The editor's Settings for a client that draws them (`settings.pages`,
//! `settings.entry`, `settings.entry_save`, `settings.save`): the editor's
//! settings screen's own state (`view::settings::SettingsState`), built from
//! its schema, the workspace's configuration, the layers each value comes
//! from and the editor's themes, does the work; the client draws its pages
//! and controls and hands back what was edited. An entry is built, saved
//! and deleted by the screen's entry editor, and an edit written to a layer
//! by its save.

use crate::config::Config;
use crate::config_io::{ConfigLayer, ConfigResolver, DirectoryContext};
use crate::view::settings::entry_dialog::EntryDialogState;
use crate::view::settings::items::{
    build_item_from_value, control_to_value, map_display_value, object_array_row, SettingControl,
    SettingItem, SettingsPage, ThemeOption,
};
use crate::view::settings::schema::{SettingSchema, SettingType};
use crate::view::settings::SettingsState;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use std::collections::HashMap;
use std::path::Path;

const SCHEMA_JSON: &str = include_str!("../../../plugins/config-schema.json");

/// A layer a client edits, by its name.
fn layer_of(name: Option<&str>) -> Result<ConfigLayer> {
    match name.unwrap_or("user") {
        "user" => Ok(ConfigLayer::User),
        "project" => Ok(ConfigLayer::Project),
        other => Err(err(
            Code::BadRequest,
            format!("{other}: not a layer settings are edited in"),
        )),
    }
}

fn layer_name(layer: ConfigLayer) -> &'static str {
    match layer {
        ConfigLayer::System => "system",
        ConfigLayer::User => "user",
        ConfigLayer::Project => "project",
        ConfigLayer::Session => "session",
    }
}

/// What a client's Settings are built from: the editor's config folders,
/// the workspace's root, its configuration as the client reads it, and the
/// settings schemas of the client's plugins (its plugin pages) and the
/// status-bar tokens they registered (offered for the status bar).
pub struct Workspace<'a> {
    pub dirs: &'a DirectoryContext,
    pub root: &'a Path,
    pub config: &'a Config,
    pub plugins: &'a HashMap<String, serde_json::Value>,
    pub tokens: &'a HashMap<String, String>,
    /// The web client's skins, `(name, id)`, for `web.skin`'s dropdown.
    pub skins: &'a [(String, String)],
}

/// The settings screen's state for workspace `w`, editing `layer`, as the
/// editor opens it (`open_settings`).
fn state(w: &Workspace, layer: ConfigLayer) -> Result<SettingsState> {
    let mut state = SettingsState::new_with_plugin_schemas(SCHEMA_JSON, w.config, w.plugins)?;
    let resolver = ConfigResolver::new(w.dirs.clone(), w.root.to_path_buf());
    if let Ok(sources) = resolver.get_layer_sources() {
        state.set_layer_sources(sources);
    }
    state.set_project_settings_off(!resolver.folder_is_trusted());
    state.set_theme_options(
        crate::workspace_server::host::themes::settings_theme_options()
            .into_iter()
            .map(|(display, value)| ThemeOption { display, value })
            .collect(),
    );
    state.set_skin_options(
        w.skins
            .iter()
            .map(|(display, value)| ThemeOption {
                display: display.clone(),
                value: value.clone(),
            })
            .collect(),
    );
    state.set_status_bar_tokens(w.tokens.clone());
    state.set_target_layer(layer);
    Ok(state)
}

/// The control the editor builds for a plain value (`value`; none: a new
/// one's) of `schema`, when its values are plain: a toggle, a number, a
/// choice or text. (Status-bar tokens only fill a dual list, which a plain
/// value is not.)
fn plain_control(
    schema: &SettingSchema,
    value: Option<&serde_json::Value>,
) -> Option<SettingControl> {
    match schema.setting_type {
        SettingType::Boolean
        | SettingType::Integer { .. }
        | SettingType::Number { .. }
        | SettingType::String
        | SettingType::Enum { .. } => {
            Some(build_item_from_value(schema, value, &HashMap::new()).control)
        }
        _ => None,
    }
}

/// A control as the client draws it.
fn wire(control: &SettingControl) -> msg::SettingControl {
    use msg::SettingControl as W;
    match control {
        SettingControl::Toggle {
            checked, inherited, ..
        } => W::Toggle {
            checked: *checked,
            inherited: *inherited,
        },
        SettingControl::Number {
            value,
            min,
            max,
            integer,
            percent,
            ..
        } => W::Number {
            value: *value,
            min: *min,
            max: *max,
            integer: *integer,
            percent: *percent,
        },
        SettingControl::Dropdown {
            options,
            values,
            selected,
            ..
        } => W::Dropdown {
            options: options.clone(),
            values: values.clone(),
            selected: *selected,
        },
        SettingControl::Text {
            value, placeholder, ..
        } => W::Text {
            value: value.clone(),
            placeholder: placeholder.clone(),
        },
        SettingControl::TextList { items, integer, .. } => W::TextList {
            items: items.clone(),
            integer: *integer,
        },
        SettingControl::DualList {
            options,
            included,
            excluded,
            ..
        } => W::DualList {
            options: options
                .iter()
                .map(|(value, name)| msg::SettingOption {
                    value: value.clone(),
                    name: name.clone(),
                })
                .collect(),
            included: included.clone(),
            excluded: excluded.clone(),
        },
        SettingControl::Map {
            entries,
            value_schema,
            display_field,
            no_add,
            ..
        } => W::Map {
            inline: value_schema.as_deref().and_then(|s| {
                Some(msg::InlineValues {
                    values: entries
                        .iter()
                        .map(|(_, v)| plain_control(s, Some(v)).map(|c| wire(&c)))
                        .collect::<Option<Vec<_>>>()?,
                    blank: Box::new(wire(&plain_control(s, None)?)),
                })
            }),
            entries: entries
                .iter()
                .map(|(key, value)| msg::SettingEntry {
                    key: key.clone(),
                    value: value.clone(),
                })
                .collect(),
            previews: entries
                .iter()
                .map(|(_, v)| map_display_value(display_field.as_deref(), v))
                .collect(),
            no_add: *no_add,
            editable: value_schema.is_some(),
        },
        SettingControl::ObjectArray {
            items,
            item_schema,
            display_field,
            ..
        } => W::ObjectArray {
            items: items.clone(),
            rows: items
                .iter()
                .map(|v| {
                    let (text, detail) = object_array_row(display_field.as_deref(), v);
                    msg::SettingRow { text, detail }
                })
                .collect(),
            editable: item_schema.is_some(),
        },
        SettingControl::Json { text, .. } => W::Json { text: text.clone() },
        SettingControl::Complex { type_name } => W::Complex {
            type_name: type_name.clone(),
        },
    }
}

/// `control` as the client edited it, onto the screen's control (its
/// label and schemas kept). A setting a client edited as JSON is JSON.
fn apply(control: &mut SettingControl, edited: msg::SettingControl) {
    use msg::SettingControl as W;
    match (control, edited) {
        (
            SettingControl::Toggle {
                checked, inherited, ..
            },
            W::Toggle {
                checked: c,
                inherited: i,
            },
        ) => {
            *checked = c;
            *inherited = i;
        }
        (SettingControl::Number { value, .. }, W::Number { value: v, .. }) => *value = v,
        (SettingControl::Dropdown { selected, .. }, W::Dropdown { selected: s, .. }) => {
            *selected = s
        }
        (SettingControl::Text { value, .. }, W::Text { value: v, .. }) => *value = v,
        (SettingControl::TextList { items, .. }, W::TextList { items: v, .. }) => *items = v,
        (SettingControl::DualList { included, .. }, W::DualList { included: v, .. }) => {
            *included = v
        }
        (
            SettingControl::Map {
                entries,
                value_schema,
                ..
            },
            W::Map {
                entries: v, inline, ..
            },
        ) => {
            *entries = match (inline, value_schema.as_deref()) {
                // Edited in its rows: each value read from its control, an
                // entry left without a key dropped.
                (Some(inline), Some(schema)) => v
                    .into_iter()
                    .zip(inline.values)
                    .filter(|(e, _)| !e.key.is_empty())
                    .filter_map(|(e, edited)| {
                        let mut c = plain_control(schema, None)?;
                        apply(&mut c, edited);
                        Some((e.key, control_to_value(&c)))
                    })
                    .collect(),
                _ => v.into_iter().map(|e| (e.key, e.value)).collect(),
            }
        }
        (SettingControl::ObjectArray { items, .. }, W::ObjectArray { items: v, .. }) => *items = v,
        (SettingControl::Json { text, .. }, W::Json { text: v }) => *text = v,
        (control, W::Json { text }) => {
            let label = control.label().unwrap_or_default().to_string();
            *control = SettingControl::Json { label, text };
        }
        _ => {}
    }
}

fn item(i: &SettingItem) -> msg::SettingItem {
    msg::SettingItem {
        path: i.path.clone(),
        name: i.name.clone(),
        description: i.description.clone(),
        control: wire(&i.control),
        default: i.default.clone(),
        modified: i.modified,
        layer: layer_name(i.layer_source).to_string(),
        read_only: i.read_only,
        nullable: i.nullable,
        is_null: i.is_null,
        section: i.section_label.clone().or_else(|| i.section.clone()),
    }
}

fn page(p: &SettingsPage) -> msg::SettingsPage {
    msg::SettingsPage {
        name: p.name.clone(),
        display_name: p.display_name.clone(),
        path: p.path.clone(),
        description: p.description.clone(),
        items: p.items.iter().map(item).collect(),
        subpages: p.subpages.iter().map(page).collect(),
        parent: p.parent.clone(),
    }
}

fn pages(state: &SettingsState) -> msg::SettingsPages {
    msg::SettingsPages {
        pages: state.pages.iter().map(page).collect(),
        layer: layer_name(state.target_layer).to_string(),
    }
}

/// `settings.pages`.
pub fn get(w: &Workspace, r: msg::SettingsPagesGet) -> Result<msg::SettingsPages> {
    Ok(pages(&state(w, layer_of(r.layer.as_deref())?)?))
}

/// The screen with the page setting at `path` selected and holding the
/// client's `control` for it.
fn selected(
    mut state: SettingsState,
    path: &str,
    control: msg::SettingControl,
) -> Result<SettingsState> {
    let at = state
        .pages
        .iter()
        .enumerate()
        .find_map(|(c, p)| p.items.iter().position(|i| i.path == path).map(|i| (c, i)));
    let Some((category, index)) = at else {
        return Err(err(Code::NotFound, format!("{path}: no such setting")));
    };
    state.selected_category = category;
    state.selected_item = index;
    if let Some(i) = state.current_item_mut() {
        apply(&mut i.control, control);
    }
    Ok(state)
}

/// The entry editor for `entry` of the selected setting.
fn dialog(state: &SettingsState, path: &str, entry: Option<usize>) -> Result<EntryDialogState> {
    state
        .current_item()
        .and_then(|i| state.entry_dialog_for(i, entry))
        .ok_or_else(|| err(Code::NotFound, format!("{path}: no such entry")))
}

/// The selected setting's entry editors as the client has them open, one
/// over another: the first opened on the setting's entry, each next on the
/// entry of its field in the one below (as the editor opens a nested
/// entry), each holding the fields as the client edited them.
fn opened(state: &mut SettingsState, path: &str, levels: Vec<msg::EntryLevel>) -> Result<()> {
    let missing = || err(Code::NotFound, format!("{path}: no such entry"));
    for level in levels {
        if state.entry_dialog_stack.is_empty() {
            let d = dialog(state, path, level.entry)?;
            state.entry_dialog_stack.push(d);
        } else {
            let depth = state.entry_dialog_stack.len();
            if let Some(below) = state.entry_dialog_stack.last_mut() {
                below.selected_item = below
                    .items
                    .iter()
                    .position(|i| i.path == level.field)
                    .ok_or_else(missing)?;
                below.focus_on_buttons = false;
            }
            state.open_nested_entry_dialog_at(level.entry);
            if state.entry_dialog_stack.len() == depth {
                return Err(missing());
            }
        }
        let d = state.entry_dialog_stack.last_mut().ok_or_else(missing)?;
        for edit in level.items {
            if let Some(i) = d.items.iter_mut().find(|i| i.path == edit.path) {
                apply(&mut i.control, edit.control);
                i.is_null = edit.is_null;
            }
        }
    }
    if state.entry_dialog_stack.is_empty() {
        return Err(missing());
    }
    Ok(())
}

/// `settings.entry`.
pub fn entry(w: &Workspace, r: msg::SettingsEntryGet) -> Result<msg::SettingsEntry> {
    let mut state = selected(state(w, ConfigLayer::User)?, &r.path, r.control)?;
    opened(&mut state, &r.path, r.levels)?;
    let d = state
        .entry_dialog()
        .ok_or_else(|| err(Code::NotFound, format!("{}: no such entry", r.path)))?;
    Ok(msg::SettingsEntry {
        items: d.items.iter().map(item).collect(),
        is_new: d.is_new,
        no_delete: d.no_delete,
    })
}

/// `settings.entry_save`.
pub fn entry_save(w: &Workspace, r: msg::SettingsEntrySave) -> Result<msg::SettingsEntrySaved> {
    let mut state = selected(state(w, ConfigLayer::User)?, &r.path, r.control)?;
    let field = r.levels.last().map(|l| l.field.clone()).unwrap_or_default();
    opened(&mut state, &r.path, r.levels)?;
    if r.delete {
        state.delete_entry_dialog();
    } else {
        state.save_entry_dialog();
    }
    // A level over another: its field there, which that level's save writes.
    if let Some(below) = state.entry_dialog() {
        let control = below
            .items
            .iter()
            .find(|i| i.path == field)
            .map(|i| wire(&i.control))
            .ok_or_else(|| err(Code::NotFound, format!("{field}: no such field")))?;
        return Ok(msg::SettingsEntrySaved {
            control,
            changes: Vec::new(),
            deletions: Vec::new(),
        });
    }
    let control = state
        .current_item()
        .map(|i| wire(&i.control))
        .ok_or_else(|| err(Code::NotFound, format!("{}: no such setting", r.path)))?;
    Ok(msg::SettingsEntrySaved {
        control,
        changes: state
            .pending_changes
            .into_iter()
            .map(|(path, value)| msg::SettingChange { path, value })
            .collect(),
        deletions: state.pending_deletions.into_iter().collect(),
    })
}

/// `settings.save`: the edits as the screen records them, written to the
/// layer as its save writes them. Answers the pages after, and the JSON
/// pointers written.
pub fn save(w: &Workspace, r: msg::SettingsSave) -> Result<Vec<String>> {
    let layer = layer_of(Some(&r.layer))?;
    let mut state = state(w, layer)?;
    for msg::SettingChange { path, value } in r.changes {
        state.set_pending_change(&path, value);
    }
    for edit in r.edits {
        let Some(i) = state.item_at(&edit.path) else {
            return Err(err(
                Code::NotFound,
                format!("{}: no such setting", edit.path),
            ));
        };
        let mut control = i.control.clone();
        apply(&mut control, edit.control);
        state.set_pending_change(&edit.path, control_to_value(&control));
    }
    for path in r.deletions {
        state.pending_changes.remove(&path);
        state.pending_deletions.insert(path);
    }
    let written: Vec<String> = state
        .pending_changes
        .keys()
        .chain(state.pending_deletions.iter())
        .cloned()
        .collect();
    if written.is_empty() {
        return Ok(written);
    }
    ConfigResolver::new(w.dirs.clone(), w.root.to_path_buf())
        .save_changes_to_layer(&state.pending_changes, &state.pending_deletions, layer)
        .map_err(|e| err(Code::Failed, format!("settings not saved: {e}")))?;
    Ok(written)
}

/// The pages after a save, from the configuration as it now is.
pub fn after_save(w: &Workspace, layer: &str) -> Result<msg::SettingsPages> {
    Ok(pages(&state(w, layer_of(Some(layer))?)?))
}
