use crate::TS;
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};

/// Menu state context — provides named boolean states for menu item conditions.
///
/// Both `when` conditions (controlling enabled/disabled state) and `checkbox`
/// states (controlling checkmark display) look up values here.  The editor
/// computes these values each frame from its internal state and exposes the
/// context to the GUI layer via the `GuiApplication` trait so that
/// platform-native menus can reflect the same state as the TUI menu bar.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct MenuContext {
    states: HashMap<String, bool>,
    /// The contexts plugins have set (`editor.setContext`), true while set,
    /// so a plugin's menu row can name one in `when` or `checkbox`. The
    /// editor's own states take precedence over a plugin context of the same
    /// name.
    plugins: HashSet<String>,
}

impl MenuContext {
    pub fn new() -> Self {
        Self {
            states: HashMap::new(),
            plugins: HashSet::new(),
        }
    }

    /// Set a named boolean state.
    pub fn set(&mut self, name: impl Into<String>, value: bool) -> &mut Self {
        self.states.insert(name.into(), value);
        self
    }

    /// Replace the contexts plugins have set.
    pub fn set_plugin_contexts(&mut self, names: impl IntoIterator<Item = String>) -> &mut Self {
        self.plugins = names.into_iter().collect();
        self
    }

    /// Get a named boolean state: the editor's, else whether a plugin has
    /// set a context of that name (`false` when neither).
    pub fn get(&self, name: &str) -> bool {
        self.states
            .get(name)
            .copied()
            .unwrap_or_else(|| self.plugins.contains(name))
    }

    /// Builder-style setter.
    pub fn with(mut self, name: impl Into<String>, value: bool) -> Self {
        self.set(name, value);
        self
    }
}

/// A menu item (action, separator, or submenu)
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema, PartialEq, Eq, TS)]
#[ts(export)]
#[serde(untagged)]
pub enum MenuItem {
    /// A separator line
    Separator { separator: bool },
    /// An action item
    Action {
        label: String,
        action: String,
        #[serde(default)]
        #[ts(type = "Record<string, any>")]
        args: HashMap<String, serde_json::Value>,
        #[serde(default)]
        when: Option<String>,
        /// Checkbox state condition (e.g., "line_numbers", "line_wrap")
        #[serde(default)]
        checkbox: Option<String>,
    },
    /// A submenu (for future extensibility)
    Submenu { label: String, items: Vec<Self> },
    /// A dynamic submenu whose items are generated at runtime
    /// The `source` field specifies what to generate (e.g., "themes")
    DynamicSubmenu { label: String, source: String },
    /// A disabled info label (no action)
    Label { info: String },
}

/// A top-level menu in the menu bar
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema, PartialEq, Eq, TS)]
#[ts(export)]
pub struct Menu {
    /// Internal identifier for the menu (used for keybinding matching).
    /// This should NOT be translated - use English names like "File", "Edit".
    /// If not set, the label is used for matching (for backward compatibility).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<String>,
    /// Display label for the menu (can be translated)
    pub label: String,
    /// Menu items (actions, separators, or submenus)
    pub items: Vec<MenuItem>,
    /// Context condition for menu visibility (e.g., "file_explorer_focused")
    /// If set, the menu is only shown when this condition evaluates to true
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub when: Option<String>,
}

#[cfg(test)]
mod tests {
    use super::MenuContext;

    #[test]
    fn a_plugin_context_reads_as_set_and_the_editors_own_state_wins() {
        let mut context = MenuContext::new();
        context
            .set("line_wrap", false)
            .set_plugin_contexts(["markdown-rendered".to_string(), "line_wrap".to_string()]);
        assert!(context.get("markdown-rendered"));
        assert!(!context.get("markdown-source"));
        assert!(!context.get("line_wrap"));
        // Set again without it: unset.
        context.set_plugin_contexts([]);
        assert!(!context.get("markdown-rendered"));
    }
}
