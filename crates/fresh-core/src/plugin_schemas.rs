//! Validation for plugin-provided config schemas.
//!
//! Plugins register config fields at load time by calling one of the
//! strongly-typed `editor.defineConfigBoolean / Integer / Number /
//! String / Enum / StringArray(...)` methods from TypeScript. Each
//! call sends an `AddPluginConfigField` command to the host. The host
//! accumulates fields into a per-plugin JSON Schema fragment stored in
//! `Editor::plugin_schemas`, pre-populates the declared default into
//! `plugins.<name>.settings.<field>`, and the Settings UI uses the
//! accumulated schema to render a per-plugin sub-category.
//!
//! Trust boundary: schemas reach the host already validated per-field
//! on the JS-binding side (where errors are thrown back to plugin
//! authors). This module re-validates defensively before merging into
//! the runtime tree:
//!
//! 1. Top-level must be a JSON object with `"type": "object"`.
//! 2. No `$ref`s allowed (cross-tree references would let a plugin
//!    pull types out of the host schema namespace).
//! 3. No `x-enum-from` extension (would let a plugin point at host
//!    config paths like `/languages` — explicit design decision).
//!
//! The fields themselves are read here too ([`config_field`]), so every
//! client's plugin host checks a `defineConfigX` call, and builds its
//! field, as the editor does.

use serde_json::Value;

/// Validate a plugin-supplied JSON Schema. Returns `Ok(())` if safe to
/// merge into the host's runtime schema tree; otherwise an error
/// describing why.
pub fn validate_plugin_schema(value: &Value) -> Result<(), String> {
    let obj = value
        .as_object()
        .ok_or_else(|| "schema root must be an object".to_string())?;

    match obj.get("type") {
        Some(Value::String(s)) if s == "object" => {}
        _ => return Err("schema root must have \"type\": \"object\"".to_string()),
    }

    check_no_forbidden_keys(value)?;

    // Allow empty `properties` so a brand-new plugin that hasn't yet
    // sent its first AddPluginConfigField doesn't fail validation.
    let _ = obj
        .get("properties")
        .and_then(|p| p.as_object())
        .ok_or_else(|| "schema must declare \"properties\"".to_string())?;
    Ok(())
}

fn check_no_forbidden_keys(value: &Value) -> Result<(), String> {
    match value {
        Value::Object(m) => {
            for (k, v) in m {
                if k == "$ref" {
                    return Err("plugin schemas may not use $ref".to_string());
                }
                if k == "x-enum-from" {
                    return Err(
                        "plugin schemas may not use x-enum-from (host coupling)".to_string()
                    );
                }
                check_no_forbidden_keys(v)?;
            }
        }
        Value::Array(a) => {
            for v in a {
                check_no_forbidden_keys(v)?;
            }
        }
        _ => {}
    }
    Ok(())
}

// ─── The `defineConfigX` fields ───────────────────────────────────────
// One reading of a plugin's `defineConfigX(name, options)`, whichever
// client's plugin host makes the call: the options checked as the editor
// checks them, and the field's JSON Schema (its `default` in it) built.

use serde_json::{json, Map};

type Options = Map<String, Value>;

/// The schema of the settings field `name` a plugin declares with
/// `method` (`defineConfigBoolean`, `defineConfigInteger`,
/// `defineConfigNumber`, `defineConfigString`, `defineConfigEnum`,
/// `defineConfigStringArray`, `defineConfigMap`) and `options`; or why the
/// call is refused, as the plugin is told. `order` is the order a map's
/// `value` names its fields in (a JSON object's keys may come sorted).
pub fn config_field(
    method: &str,
    name: &str,
    options: &Value,
    order: &[String],
) -> Result<Value, String> {
    let bad = |what: String| format!("{method}(\"{name}\"): {what}");
    let opts = options
        .as_object()
        .ok_or_else(|| bad("options must be an object".into()))?;
    let allowed: &[&str] = match method {
        "defineConfigBoolean" | "defineConfigString" | "defineConfigStringArray" => {
            &["default", "description"]
        }
        "defineConfigInteger" | "defineConfigNumber" => {
            &["default", "description", "minimum", "maximum"]
        }
        "defineConfigEnum" => &["default", "description", "values"],
        "defineConfigMap" => &["default", "value", "displayField", "description"],
        other => return Err(format!("{other}: not a defineConfig method")),
    };
    for k in opts.keys() {
        if !allowed.contains(&k.as_str()) {
            return Err(bad(format!(
                "unknown option `{k}` (allowed: {})",
                allowed.join(", ")
            )));
        }
    }
    let mut field = match method {
        "defineConfigBoolean" => match opts.get("default") {
            Some(Value::Bool(b)) => json!({"type": "boolean", "default": b}),
            _ => return Err(bad("`default` (boolean) is required".into())),
        },
        "defineConfigString" => match opts.get("default") {
            Some(Value::String(s)) => json!({"type": "string", "default": s}),
            _ => return Err(bad("`default` (string) is required".into())),
        },
        "defineConfigInteger" => {
            let int = |k: &str| -> Result<Option<i64>, String> {
                opts.get(k)
                    .map(|v| {
                        v.as_i64()
                            .ok_or_else(|| bad(format!("`{k}` must be an integer")))
                    })
                    .transpose()
            };
            let default = int("default")?.ok_or_else(|| bad("`default` is required".into()))?;
            let (min, max) = (int("minimum")?, int("maximum")?);
            check_range(
                &bad,
                default as f64,
                min.map(|v| v as f64),
                max.map(|v| v as f64),
            )?;
            ranged(json!({"type": "integer", "default": default}), min, max)
        }
        "defineConfigNumber" => {
            let num = |k: &str| -> Result<Option<f64>, String> {
                opts.get(k)
                    .map(|v| {
                        v.as_f64()
                            .ok_or_else(|| bad(format!("`{k}` must be a number")))
                    })
                    .transpose()
            };
            let default = num("default")?.ok_or_else(|| bad("`default` is required".into()))?;
            let (min, max) = (num("minimum")?, num("maximum")?);
            check_range(&bad, default, min, max)?;
            ranged(json!({"type": "number", "default": default}), min, max)
        }
        "defineConfigEnum" => {
            let values = match opts.get("values") {
                Some(Value::Array(a)) if !a.is_empty() => a
                    .iter()
                    .map(|v| {
                        v.as_str()
                            .map(str::to_string)
                            .ok_or_else(|| bad("`values` must be an array of strings".into()))
                    })
                    .collect::<Result<Vec<_>, _>>()?,
                _ => return Err(bad("`values` (non-empty string[]) is required".into())),
            };
            let default = match opts.get("default") {
                Some(Value::String(s)) => s.clone(),
                _ => return Err(bad("`default` (string) is required".into())),
            };
            if !values.contains(&default) {
                return Err(bad(format!("`default` must be one of {values:?}")));
            }
            json!({"type": "string", "enum": values, "default": default})
        }
        "defineConfigStringArray" => match opts.get("default") {
            Some(Value::Array(a)) => {
                if !a.iter().all(Value::is_string) {
                    return Err(bad("`default` entries must all be strings".into()));
                }
                json!({"type": "array", "items": {"type": "string"}, "default": a})
            }
            _ => return Err(bad("`default` (string[]) is required".into())),
        },
        _ => map_field(&bad, opts, order)?,
    };
    if let Some(d) = opts.get("description").and_then(Value::as_str) {
        field["description"] = json!(d);
    }
    Ok(field)
}

/// What a `defineConfigX` call answers: `current`, the setting's value in
/// the configuration, when it is one the field (`schema`, from
/// [`config_field`]) takes, else the field's default. (A list keeps its
/// strings; a map's entries are read over the default's by name.)
pub fn config_field_value(schema: &Value, current: Option<&Value>) -> Value {
    let default = schema.get("default").cloned().unwrap_or(Value::Null);
    let Some(v) = current else { return default };
    if let (Some(Value::Object(_)), Value::Object(have), Value::Object(mut out)) =
        (schema.get("additionalProperties"), v, default.clone())
    {
        out.extend(have.iter().map(|(k, e)| (k.clone(), e.clone())));
        return Value::Object(out);
    }
    let taken = match schema.get("type").and_then(Value::as_str) {
        Some("boolean") => v.is_boolean(),
        Some("integer") => v.is_i64(),
        Some("number") => v.is_number(),
        Some("string") => match schema.get("enum").and_then(Value::as_array) {
            Some(values) => v.is_string() && values.contains(v),
            None => v.is_string(),
        },
        Some("array") => {
            return match v.as_array() {
                Some(a) => Value::Array(a.iter().filter(|x| x.is_string()).cloned().collect()),
                None => default,
            }
        }
        Some("object") => v.is_object(),
        _ => false,
    };
    if taken {
        v.clone()
    } else {
        default
    }
}

/// A plugin's settings schema (`existing`, none at first) with field
/// `field` (`schema`) added, replacing one of that name, checked as
/// [`validate_plugin_schema`] checks it.
pub fn with_config_field(
    existing: Option<&Value>,
    field: &str,
    schema: Value,
) -> Result<Value, String> {
    let mut out = existing
        .cloned()
        .unwrap_or_else(|| json!({"type": "object", "properties": {}}));
    match out.get_mut("properties").and_then(Value::as_object_mut) {
        Some(props) => {
            props.insert(field.to_string(), schema);
        }
        None => return Err("schema must declare \"properties\"".into()),
    }
    validate_plugin_schema(&out)?;
    Ok(out)
}

fn check_range(
    bad: &dyn Fn(String) -> String,
    default: f64,
    min: Option<f64>,
    max: Option<f64>,
) -> Result<(), String> {
    if let Some(min) = min.filter(|m| default < *m) {
        return Err(bad(format!("default ({default}) is below minimum ({min})")));
    }
    if let Some(max) = max.filter(|m| default > *m) {
        return Err(bad(format!("default ({default}) is above maximum ({max})")));
    }
    if let (Some(min), Some(max)) = (min, max) {
        if min > max {
            return Err(bad(format!(
                "minimum ({min}) is greater than maximum ({max})"
            )));
        }
    }
    Ok(())
}

fn ranged<T: serde::Serialize>(mut field: Value, min: Option<T>, max: Option<T>) -> Value {
    if let Some(v) = min {
        field["minimum"] = json!(v);
    }
    if let Some(v) = max {
        field["maximum"] = json!(v);
    }
    field
}

/// Whether `v` is a value of a `defineConfigMap` field type.
fn map_field_matches(ty: &str, v: &Value) -> bool {
    match ty {
        "string" => v.is_string(),
        "string[]" => v.as_array().is_some_and(|a| a.iter().all(Value::is_string)),
        "boolean" => v.is_boolean(),
        // A whole number may arrive as a float (a JS value computed by division).
        "integer" => v.is_i64() || v.is_u64() || v.as_f64().is_some_and(|f| f.fract() == 0.0),
        "number" => v.is_number(),
        _ => false,
    }
}

/// A `defineConfigMap` field: named entries, each a record of the typed
/// fields `value` names (in `order`), `displayField` the one a row shows.
fn map_field(
    bad: &dyn Fn(String) -> String,
    opts: &Options,
    order: &[String],
) -> Result<Value, String> {
    let spec = match opts.get("value") {
        Some(Value::Object(m)) if !m.is_empty() => m,
        _ => {
            return Err(bad(
                "`value` (an object naming each entry's fields) is required".into(),
            ))
        }
    };
    let mut properties = Map::new();
    let mut types: Vec<(String, String)> = Vec::new();
    for (field, s) in spec {
        let (ty, description) = match s {
            Value::String(t) => (t.clone(), None),
            Value::Object(o) => (
                o.get("type")
                    .and_then(Value::as_str)
                    .unwrap_or("")
                    .to_string(),
                o.get("description")
                    .and_then(Value::as_str)
                    .map(str::to_string),
            ),
            _ => (String::new(), None),
        };
        let mut schema = match ty.as_str() {
            "string" => json!({ "type": "string" }),
            "string[]" => json!({ "type": "array", "items": { "type": "string" } }),
            "boolean" => json!({ "type": "boolean" }),
            "integer" => json!({ "type": "integer" }),
            "number" => json!({ "type": "number" }),
            _ => {
                return Err(bad(format!(
                    "field `{field}` has type {ty:?}; use \"string\", \"string[]\", \"boolean\", \"integer\" or \"number\""
                )))
            }
        };
        if let Some(d) = description {
            schema["description"] = json!(d);
        }
        if let Some(i) = order.iter().position(|f| f == field) {
            schema["x-order"] = json!(i);
        }
        properties.insert(field.clone(), schema);
        types.push((field.clone(), ty));
    }
    let display = opts.get("displayField").and_then(Value::as_str);
    if let Some(df) = display {
        if !properties.contains_key(df) {
            return Err(bad(format!(
                "`displayField` {df:?} is not one of the fields in `value`"
            )));
        }
    }
    let default = match opts.get("default") {
        Some(Value::Object(m)) => m,
        _ => return Err(bad("`default` (an object of entries) is required".into())),
    };
    for (key, entry) in default {
        let entry = entry
            .as_object()
            .ok_or_else(|| bad(format!("default entry `{key}` must be an object")))?;
        for (field, v) in entry {
            let Some((_, ty)) = types.iter().find(|(f, _)| f == field) else {
                return Err(bad(format!(
                    "default entry `{key}` has field `{field}`, which `value` does not name"
                )));
            };
            if !map_field_matches(ty, v) {
                return Err(bad(format!(
                    "default entry `{key}`: field `{field}` must be {ty}"
                )));
            }
        }
    }
    let mut value = json!({"type": "object", "properties": properties});
    if let Some(df) = display {
        value["x-display-field"] = json!(format!("/{df}"));
    }
    Ok(json!({"type": "object", "additionalProperties": value, "default": default}))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn rejects_non_object_root() {
        assert!(validate_plugin_schema(&json!("hello")).is_err());
        assert!(validate_plugin_schema(&json!([])).is_err());
    }

    #[test]
    fn rejects_missing_object_type() {
        assert!(validate_plugin_schema(&json!({})).is_err());
        assert!(validate_plugin_schema(&json!({"type": "string"})).is_err());
    }

    #[test]
    fn rejects_refs() {
        let schema = json!({
            "type": "object",
            "properties": {"foo": {"$ref": "#/$defs/Bar"}}
        });
        assert!(validate_plugin_schema(&schema).is_err());
    }

    #[test]
    fn rejects_x_enum_from() {
        let schema = json!({
            "type": "object",
            "properties": {"lang": {"type": "string", "x-enum-from": "/languages"}}
        });
        assert!(validate_plugin_schema(&schema).is_err());
    }

    #[test]
    fn accepts_valid_schema() {
        let schema = json!({
            "type": "object",
            "properties": {
                "auto_enable": {"type": "boolean", "default": false},
                "max_items": {"type": "integer", "minimum": 1, "default": 3}
            }
        });
        assert!(validate_plugin_schema(&schema).is_ok());
    }

    #[test]
    fn accepts_empty_properties() {
        let schema = json!({"type": "object", "properties": {}});
        assert!(validate_plugin_schema(&schema).is_ok());
    }

    /// A `defineConfigX` call is read as the editor reads it: its field's
    /// schema, or the error the plugin is thrown.
    #[test]
    fn config_fields_are_built_and_checked() {
        let f = |m: &str, o: Value| config_field(m, "f", &o, &[]);
        assert_eq!(
            f(
                "defineConfigInteger",
                json!({"default": 3, "minimum": 1, "description": "d"})
            )
            .unwrap(),
            json!({"type": "integer", "default": 3, "minimum": 1, "description": "d"})
        );
        assert_eq!(
            f(
                "defineConfigEnum",
                json!({"default": "a", "values": ["a", "b"]})
            )
            .unwrap(),
            json!({"type": "string", "enum": ["a", "b"], "default": "a"})
        );
        assert_eq!(
            f("defineConfigBoolean", json!({"default": 1})).unwrap_err(),
            "defineConfigBoolean(\"f\"): `default` (boolean) is required"
        );
        assert!(f(
            "defineConfigNumber",
            json!({"default": 0.5, "minimum": 1.0})
        )
        .is_err());
        assert!(f("defineConfigString", json!({"default": "", "extra": 1})).is_err());
        assert!(f("defineConfigEnum", json!({"default": "c", "values": ["a"]})).is_err());
        // A map's fields in the order the plugin named them.
        let map = config_field(
            "defineConfigMap",
            "m",
            &json!({"default": {"x": {"cmd": "a"}}, "value": {"cmd": "string", "args": "string[]"}, "displayField": "cmd"}),
            &["cmd".into(), "args".into()],
        )
        .unwrap();
        assert_eq!(
            map["additionalProperties"]["properties"]["args"]["x-order"],
            json!(1)
        );
        assert_eq!(
            map["additionalProperties"]["x-display-field"],
            json!("/cmd")
        );
        assert!(config_field(
            "defineConfigMap",
            "m",
            &json!({"default": {"x": {"cmd": 1}}, "value": {"cmd": "string"}}),
            &[],
        )
        .is_err());
    }

    /// The call answers the user's value when the field takes it, else
    /// the default.
    #[test]
    fn a_config_field_answers_the_users_value_it_takes() {
        let e = json!({"type": "string", "enum": ["a", "b"], "default": "a"});
        assert_eq!(config_field_value(&e, Some(&json!("b"))), json!("b"));
        assert_eq!(config_field_value(&e, Some(&json!("z"))), json!("a"));
        assert_eq!(config_field_value(&e, None), json!("a"));
        let list = json!({"type": "array", "items": {"type": "string"}, "default": []});
        assert_eq!(
            config_field_value(&list, Some(&json!(["x", 1]))),
            json!(["x"])
        );
        let int = json!({"type": "integer", "default": 2});
        assert_eq!(config_field_value(&int, Some(&json!(1.5))), json!(2));
        let map = json!({
            "type": "object",
            "additionalProperties": {"type": "object"},
            "default": {"a": {"x": 1}, "b": {"x": 2}}
        });
        assert_eq!(
            config_field_value(&map, Some(&json!({"a": {"x": 9}, "c": {"x": 3}}))),
            json!({"a": {"x": 9}, "b": {"x": 2}, "c": {"x": 3}})
        );
    }

    #[test]
    fn a_field_is_added_to_a_plugins_schema_and_checked() {
        let one = with_config_field(None, "a", json!({"type": "boolean"})).unwrap();
        let two = with_config_field(Some(&one), "b", json!({"type": "string"})).unwrap();
        assert_eq!(two["properties"].as_object().unwrap().len(), 2);
        assert!(with_config_field(Some(&two), "c", json!({"$ref": "#/x"})).is_err());
    }
}
