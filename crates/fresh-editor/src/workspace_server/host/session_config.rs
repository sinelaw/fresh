//! The configuration a client's plugins read (`config.get`, the plugin
//! API's `getConfig()` and `getPluginConfig()`): the editor's, as it
//! resolves it for the client's workspace, with the client's own session
//! layers over it, laid as the editor lays its own session's
//! ([`crate::app::lay_session_settings`]):
//!
//! - the settings its plugins set for the session (`setSetting`:
//!   `config.set`), checked as the editor checks one
//!   ([`crate::app::with_setting`]) and kept in the editor's
//!   [`RuntimeSettings`], never written to a file;
//! - the defaults of the settings fields its plugins declared
//!   (`defineConfigX`: `config.declare`), each under a field the config
//!   leaves unset. The fields are kept as the editor keeps its plugins'
//!   (a settings schema per plugin), and are the client's Settings'
//!   plugin pages;
//! - the status-bar tokens its plugins registered
//!   (`registerStatusBarElement`: `status.register`), which its Settings
//!   offers for the status bar.
//!
//! A setting written to a config file (`config.save`, `settings.save`)
//! supersedes every client's session value on, under or above it, as a
//! save supersedes the editor's. A client's layers go with it.

use crate::app::{declared_defaults, lay_session_settings, with_setting, RuntimeSettings};
use crate::config::Config;
use crate::workspace_server::host::error::{err, Code};
use anyhow::Result;
use serde_json::Value;
use std::collections::HashMap;
use std::sync::Mutex;

/// One client's session layers.
#[derive(Default)]
struct Layers {
    runtime: RuntimeSettings,
    /// Each plugin's settings schema, as the editor's `plugin_schemas`.
    schemas: HashMap<String, Value>,
    /// The status-bar tokens its plugins registered, by key
    /// (`plugin:token`), each with its title.
    tokens: HashMap<String, String>,
}

/// Every client's session layers, by client.
#[derive(Default)]
pub struct SessionConfigs {
    clients: Mutex<HashMap<u64, Layers>>,
}

impl SessionConfigs {
    /// `config` (the editor's for the client's workspace) with `client`'s
    /// session layers over it.
    pub fn resolve(&self, client: u64, config: &Config) -> Config {
        let mut config = config.clone();
        if let Some(layers) = self.clients.lock().unwrap().get_mut(&client) {
            let defaults = declared_defaults(&layers.schemas);
            lay_session_settings(&mut config, &mut layers.runtime, &defaults, &[]);
        }
        config
    }

    /// `client`'s plugin sets `value` at dot path `path` for the session
    /// (`setSetting`), over `config`, the configuration it reads now:
    /// refused, as the editor refuses it, when that makes no config.
    pub fn set(&self, client: u64, config: &Config, path: &str, value: Value) -> Result<()> {
        if path.split('.').any(str::is_empty) {
            return Err(err(
                Code::BadRequest,
                format!("setSetting({path}): not a dotted setting path"),
            ));
        }
        with_setting(config, path, value.clone())
            .map_err(|e| err(Code::BadRequest, format!("setSetting({path}): {e}")))?;
        self.clients
            .lock()
            .unwrap()
            .entry(client)
            .or_default()
            .runtime
            .set(crate::app::json_pointer_for_dot_path(path), value);
        Ok(())
    }

    /// `client`'s plugin `plugin` declared its settings field `field` by
    /// `method` with `options` (`defineConfigX`; `order`, the order a map's
    /// fields are named in), read as the editor reads it; declared again,
    /// the later field is the one. Refused as the editor refuses it.
    pub fn declare(
        &self,
        client: u64,
        plugin: String,
        method: &str,
        field: &str,
        options: &Value,
        order: &[String],
    ) -> Result<()> {
        use crate::plugin_schemas::{config_field, with_config_field};
        let bad = |e: String| err(Code::BadRequest, e);
        let schema = config_field(method, field, options, order).map_err(bad)?;
        let mut clients = self.clients.lock().unwrap();
        let schemas = &mut clients.entry(client).or_default().schemas;
        let merged = with_config_field(schemas.get(&plugin), field, schema).map_err(bad)?;
        schemas.insert(plugin, merged);
        Ok(())
    }

    /// `client`'s plugin `plugin` registered status-bar token `token`
    /// (`title`), as the editor registers one: Settings then offers it
    /// for the status bar.
    pub fn register_token(
        &self,
        client: u64,
        plugin: &str,
        token: &str,
        title: &str,
    ) -> Result<()> {
        let mut clients = self.clients.lock().unwrap();
        crate::app::register_status_token(
            &mut clients.entry(client).or_default().tokens,
            plugin,
            token,
            title,
        )
        .map_err(|e| err(Code::BadRequest, e))
    }

    /// The status-bar tokens `client`'s plugins registered, by key.
    pub fn tokens(&self, client: u64) -> HashMap<String, String> {
        self.clients
            .lock()
            .unwrap()
            .get(&client)
            .map(|l| l.tokens.clone())
            .unwrap_or_default()
    }

    /// The settings schemas of `client`'s plugins, by plugin.
    pub fn schemas(&self, client: u64) -> HashMap<String, Value> {
        self.clients
            .lock()
            .unwrap()
            .get(&client)
            .map(|l| l.schemas.clone())
            .unwrap_or_default()
    }

    /// The setting at JSON pointer `pointer` was written to a config file:
    /// every client's session value on, under or above it is superseded.
    pub fn saved(&self, pointer: &str) {
        let changed = [pointer.to_string()];
        for layers in self.clients.lock().unwrap().values_mut() {
            layers.runtime.supersede(&changed);
        }
    }

    /// `client` is gone, and its session with it.
    pub fn drop_client(&self, client: u64) {
        self.clients.lock().unwrap().remove(&client);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn plugin_settings(config: &Config, plugin: &str) -> Value {
        serde_json::to_value(config)
            .unwrap()
            .pointer(&format!("/plugins/{plugin}/settings"))
            .cloned()
            .unwrap_or(Value::Null)
    }

    /// What a client's plugins read is the editor's configuration with
    /// the client's session over it, laid as the editor lays its own: the
    /// declared defaults under what the user set, `setSetting` over both;
    /// another client's session is its own.
    #[test]
    fn a_clients_plugins_read_the_config_with_their_session_over_it() {
        let s = SessionConfigs::default();
        let mut disk = Config::default();
        disk.plugins.entry("p".into()).or_default().settings = json!({"user": "mine"});
        s.declare(
            1,
            "p".into(),
            "defineConfigString",
            "user",
            &json!({"default": "default"}),
            &[],
        )
        .unwrap();
        s.declare(
            1,
            "p".into(),
            "defineConfigBoolean",
            "flag",
            &json!({"default": true}),
            &[],
        )
        .unwrap();
        // Read as the editor reads it: a bad call is refused.
        assert!(s
            .declare(
                1,
                "p".into(),
                "defineConfigBoolean",
                "x",
                &json!({"default": 1}),
                &[]
            )
            .is_err());
        assert_eq!(
            s.schemas(1)["p"]["properties"]["flag"],
            json!({"type": "boolean", "default": true})
        );
        let now = s.resolve(1, &disk);
        assert_eq!(
            plugin_settings(&now, "p"),
            json!({"user": "mine", "flag": true})
        );
        s.set(1, &now, "plugins.p.settings.flag", json!(false))
            .unwrap();
        s.set(1, &now, "editor.tab_size", json!(7)).unwrap();
        let now = s.resolve(1, &disk);
        assert_eq!(
            plugin_settings(&now, "p"),
            json!({"user": "mine", "flag": false})
        );
        assert_eq!(now.editor.tab_size, 7);
        // Not another client's.
        assert_eq!(
            plugin_settings(&s.resolve(2, &disk), "p"),
            json!({"user": "mine"})
        );

        // Refused as the editor refuses it: no config of that shape.
        assert!(s.set(1, &now, "editor.tab_size", json!("wide")).is_err());
        assert!(s.set(1, &now, "editor..tab_size", json!(2)).is_err());
        assert_eq!(s.resolve(1, &disk).editor.tab_size, 7);

        // Written to a file: the session's value there is the file's now.
        s.saved("/editor/tab_size");
        assert_eq!(
            s.resolve(1, &disk).editor.tab_size,
            Config::default().editor.tab_size
        );
        // Gone with its client.
        s.drop_client(1);
        assert_eq!(
            plugin_settings(&s.resolve(1, &disk), "p"),
            json!({"user": "mine"})
        );
    }
}
